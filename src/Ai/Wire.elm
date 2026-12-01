module Ai.Wire exposing
    ( Spec, send
    , Options, defaultOptions, sendWith
    , RawSpec, sendRaw
    , apiError
    )

{-| A call to a provider is one HTTP POST, and this module is where that
POST is made, so that everything else about a call can be built and tested as
plain data.

A spec is one POST described as data: the full URL, the headers (credentials
included) and the JSON body, with nothing sent. A test can compare a `Spec`
against the one it expects, which it cannot do with a `Task`. Building a spec
purely and handing it here to be sent therefore lets every request be checked
without a network.

Sending resolves the answer into a value or an `Error` by one rule, whatever
the provider. The value is whatever the caller's decoder reads: a chat model's
`Ai.Types.Response`, or `Ai.SystemOne`'s typed answers. The rule:

  - A 2xx body is read by the caller's decoder. A body the decoder rejects
    becomes `Transport (Http.BadBody …)`.
  - A non-2xx answer becomes `OutOfCredit` or `ApiError`, as `apiError`
    decides. It never becomes `Transport (Http.BadStatus …)`.
  - A bad URL, a timeout or a network failure becomes `Transport` carrying the
    matching `Http.Error`.

The error parser is a function the caller supplies that turns the body of a
non-2xx answer into a readable message. Each provider lays out its error bodies
differently, so the parser is given with each call rather than fixed here.
Whether the account is out of credit is decided from the raw body, never from
what the parser makes of it, so a parser may discard whatever it does not need.

`send` sends a `Spec` and waits at most one minute for the answer. `sendWith`
does the same with a timeout given in `Options`, for a model that can take
longer than that to answer. `sendRaw` sends a `RawSpec`, whose body is text
already rendered, for a wire format whose exact bytes `Json.Encode` cannot
produce; its error parser is given the status as well as the body.

Every request goes through `elm/http`, which sends with `XMLHttpRequest`, so a
runtime without one cannot send.

@docs Spec, send
@docs Options, defaultOptions, sendWith
@docs RawSpec, sendRaw
@docs apiError

-}

import Http
import Json.Decode as D
import Json.Encode as E
import Ai.Types exposing (Error(..), quotaExhausted)
import Task exposing (Task)


{-| One HTTP POST described as data: where it goes, with which headers, carrying
which JSON body. Nothing is sent until it is given to `send` or `sendWith`.
-}
type alias Spec =
    { url : String
    , headers : List ( String, String )
    , body : E.Value
    }


{-| How a request is sent, as distinct from what it contains. `timeoutMs` is how
long to wait for the answer, in milliseconds, before failing with
`Transport Http.Timeout`.
-}
type alias Options =
    { timeoutMs : Int
    }


{-| The options `send` uses: a timeout of one minute.
-}
defaultOptions : Options
defaultOptions =
    { timeoutMs = 60000 }


{-| Sends a `Spec` as a POST and resolves the answer into the value `decoder`
reads or an `Error`, waiting at most one minute. The decoder reads a 2xx body and the error
parser turns a non-2xx body into a message, by the rule in the module
documentation.
-}
send : (String -> String) -> D.Decoder a -> Spec -> Task Error a
send =
    sendWith defaultOptions


{-| Sends a `Spec` as `send` does, waiting at most the timeout in `options`.
-}
sendWith : Options -> (String -> String) -> D.Decoder a -> Spec -> Task Error a
sendWith options errorMessage decoder spec =
    post options
        (\_ body -> errorMessage body)
        decoder
        spec.url
        spec.headers
        (Http.jsonBody spec.body)


{-| One HTTP POST described as data, like a `Spec`, except that the body is the
exact text to send rather than a JSON value.

A `Content-Type` among the headers gives the type of the body. Without one the
body is sent as `application/json`.

-}
type alias RawSpec =
    { url : String
    , headers : List ( String, String )
    , body : String
    }


{-| Sends a `RawSpec` as a POST and resolves the answer as `send` does, waiting
at most the timeout in `options`. `errorMessage` is given the status as well as
the body.

A `Content-Type` header, in any letter case, is taken out of the headers and
becomes the type of the body. `elm/http` sets a content type from the body
itself, and a second `Content-Type` header would be joined to that one rather
than replace it. Without one the body is sent as `application/json`.

-}
sendRaw : Options -> (Int -> String -> String) -> D.Decoder a -> RawSpec -> Task Error a
sendRaw options errorMessage decoder spec =
    let
        isContentType ( name, _ ) =
            String.toLower name == "content-type"

        contentType =
            spec.headers
                |> List.filter isContentType
                |> List.head
                |> Maybe.map Tuple.second
                |> Maybe.withDefault "application/json"
    in
    post options
        errorMessage
        decoder
        spec.url
        (List.filter (not << isContentType) spec.headers)
        (Http.stringBody contentType spec.body)


{-| Sends a POST of `body` to `url` with `headers`, waiting at most the timeout in
`options`. The task succeeds with the value that `decoder` reads from a 2xx
body, and otherwise fails with the `Error` the answer amounts to by the rule in
the module documentation, with `errorMessage` turning a non-2xx body into a
message.
-}
post :
    Options
    -> (Int -> String -> String)
    -> D.Decoder a
    -> String
    -> List ( String, String )
    -> Http.Body
    -> Task Error a
post options errorMessage decoder url headers body =
    Http.task
        { method = "POST"
        , headers = List.map (\( name, value ) -> Http.header name value) headers
        , url = url
        , body = body
        , resolver = Http.stringResolver (resolve errorMessage decoder)
        , timeout = Just (toFloat options.timeoutMs)
        }


{-| Returns the outcome of one HTTP answer: the value that `decoder` reads
from a 2xx body, or the `Error` the answer amounts to.

A 2xx body that `decoder` rejects becomes `Transport (Http.BadBody …)`. A
non-2xx answer is handed to `apiError`, so it is never
`Transport (Http.BadStatus …)`.

-}
resolve :
    (Int -> String -> String)
    -> D.Decoder a
    -> Http.Response String
    -> Result Error a
resolve errorMessage decoder response =
    case response of
        Http.BadUrl_ url ->
            Err (Transport (Http.BadUrl url))

        Http.Timeout_ ->
            Err (Transport Http.Timeout)

        Http.NetworkError_ ->
            Err (Transport Http.NetworkError)

        Http.BadStatus_ metadata body ->
            Err (apiError errorMessage metadata.statusCode body)

        Http.GoodStatus_ _ body ->
            D.decodeString decoder body
                |> Result.mapError (D.errorToString >> Http.BadBody >> Transport)


{-| Returns the error a non-2xx answer becomes, given the error parser, the
status and the raw body. It is `OutOfCredit` when `Ai.Types.quotaExhausted`
finds that the status and body say the account has no credit, and `ApiError`
otherwise. Either way it carries the status and the message `errorMessage`
makes from them.

The credit check is made on the raw body and never looks at the message
`errorMessage` makes, so a parser that keeps only part of the body cannot lose
the marker that says the account has no credit.

-}
apiError : (Int -> String -> String) -> Int -> String -> Error
apiError errorMessage status body =
    let
        failure =
            { status = status, message = errorMessage status body }
    in
    if quotaExhausted status body then
        OutOfCredit failure

    else
        ApiError failure
