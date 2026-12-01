module Ai.OpenAiCompat exposing
    ( Profile, Auth(..), chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| Many providers accept the same JSON for a chat call, the format of OpenAI's
Chat Completions endpoint, and this module is one codec that speaks it on behalf
of all of them.

A codec translates between the provider-neutral `Request` and `Response` of
`Ai.Types` and one wire format, which is the JSON a provider's endpoint accepts
and returns, including the shape of its error bodies. The providers that share
this wire format are called Family A. They agree on the body of a request and
of a response, and differ only in where the endpoint is, how the credential is
sent, a few extra headers, the name of the field that limits the length of the
reply, and what the provider supports. Those differences are gathered into one
record, a `Profile`, so a Family A provider is nothing more than a profile, and
`chatModel` turns a profile and a model name into a `ChatModel`.

The rest of the module is the codec itself, as three pure functions that know
nothing about any one provider except what the profile tells them.
`requestSpec` builds the HTTP request for a call without sending it,
`responseDecoder` reads a successful reply, and `errorMessage` reads the
message out of a failed one.

@docs Profile, Auth, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Capabilities, Request, Response)
import Ai.Wire as Wire


{-| Everything that distinguishes one Family A provider from another.

`provider` is the provider key, the short lowercase name such as `"groq"` that
a chat model built from this profile reports as `Identity.provider`.

The URL of a call is `baseUrl` followed directly by `chatPath`, with no
separator added, so `chatPath` supplies its own leading `/`. It may carry more
than a path, such as a query string naming an API version.

`maxTokensField` is the name of the JSON field that carries the request's
`maxTokens`. Most providers call it `"max_tokens"`, but not all do, so the
profile names it.

`extraHeaders` are sent exactly as given, after the credential and any
idempotency key.

`capabilities` are reported by every chat model built from the profile,
whatever its model name.

-}
type alias Profile =
    { provider : String
    , baseUrl : String
    , chatPath : String
    , auth : Auth
    , extraHeaders : List ( String, String )
    , maxTokensField : String
    , capabilities : Capabilities
    }


{-| How a provider's credential is sent with each request.

`Bearer` carries a token, sent as an `Authorization: Bearer <token>` header.

`Header` carries the name and the value of one header, sent as given, for a
provider that expects its credential under a header of its own.

`NoAuth` sends no credential, for an endpoint that needs none.

-}
type Auth
    = Bearer String
    | Header String String
    | NoAuth


{-| The state a Family A chat model keeps behind its `ChatModel`: the profile of
its provider and the model name it asks for.
-}
type alias Rep =
    { profile : Profile
    , model : String
    }


{-| Creates a chat model that sends requests for the model named `model` to the
provider described by `profile`.

The request it sends on a call is exactly the one `requestSpec` builds, so its
`spec` shows what its `call` would send. Changing its model name keeps the
profile.

-}
chatModel : Profile -> String -> ChatModel
chatModel profile model =
    Api.chatModel
        { call =
            \request rep ->
                Wire.send errorMessage
                    (responseDecoder rep.model)
                    (requestSpec rep.profile rep.model request)
        , spec = \request rep -> requestSpec rep.profile rep.model request
        , identity = \rep -> { provider = rep.profile.provider, model = rep.model }
        , capabilities = \rep -> rep.profile.capabilities
        , withModel = \m rep -> { rep | model = m }
        }
        { profile = profile, model = model }


{-| Builds the HTTP request that asks the provider described by `profile` to
answer `request` with the model named `model`, without sending it.

The headers are the credential, if the profile has one, then an
`Idempotency-Key` header if the request carries a key, then the profile's
`extraHeaders`. The body always holds `model`, `messages` and the reply length
limit; `temperature` is left out when the request has none, and `stop` when it
has no stop sequences.

-}
requestSpec : Profile -> String -> Request -> Wire.Spec
requestSpec profile model request =
    { url = profile.baseUrl ++ profile.chatPath
    , headers =
        List.filterMap identity
            [ case profile.auth of
                Bearer token ->
                    Just ( "Authorization", "Bearer " ++ token )

                Header name value ->
                    Just ( name, value )

                NoAuth ->
                    Nothing
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
            ++ profile.extraHeaders
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model", E.string model )
                , Just ( "messages", E.list identity (encodeMessages request) )
                , Just ( profile.maxTokensField, E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop", E.list E.string stops )
                ]
            )
    }


{-| Returns the request's conversation as Chat Completions messages.

This format has no separate field for the system prompt, so the prompt goes
first as a message with role `"system"`, or is left out when it is empty.

-}
encodeMessages : Request -> List E.Value
encodeMessages request =
    let
        system =
            if String.isEmpty request.system then
                []

            else
                [ message "system" request.system ]
    in
    system
        ++ List.map
            (\m ->
                message
                    (case m.role of
                        Types.User ->
                            "user"

                        Types.Assistant ->
                            "assistant"
                    )
                    m.content
            )
            request.messages


{-| Encodes one message with the given role and text.
-}
message : String -> String -> E.Value
message role content =
    E.object [ ( "role", E.string role ), ( "content", E.string content ) ]


{-| Produces a decoder for the body of a successful reply, given the model name
the request asked for.

The reply text is the content of the first choice, and a `null` content reads
as the empty string. Only the reply text is required. A body with no `model`
reports `requestedModel`, missing token counts read as zero, and a missing
finish reason reads as `Stop`.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "choices"
            (D.index 0 (D.at [ "message", "content" ] (D.oneOf [ D.string, D.null "" ])))
        )
        (D.oneOf [ D.field "model" D.string, D.succeed requestedModel ])
        (D.oneOf
            [ D.field "usage"
                (D.map3 Types.Usage
                    (D.oneOf [ D.field "prompt_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "completion_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.at [ "prompt_tokens_details", "cached_tokens" ] D.int, D.succeed 0 ])
                )
            , D.succeed { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "choices" (D.index 0 (D.field "finish_reason" D.string))
                |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


{-| Returns the finish reason a provider's string stands for, keeping any string
it does not recognise as `Other`. `"tool_calls"` and `"function_call"` both mean
`ToolUse`.
-}
finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "stop" ->
            Types.Stop

        "length" ->
            Types.Length

        "tool_calls" ->
            Types.ToolUse

        "function_call" ->
            Types.ToolUse

        "content_filter" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Returns the message in the body of a failed reply.

The message is read from `{"error": {"message": ...}}` or, failing that, from
`{"error": "..."}`. Any other body, including one that is not JSON, is
returned whole.

-}
errorMessage : String -> String
errorMessage body =
    D.decodeString
        (D.field "error"
            (D.oneOf [ D.field "message" D.string, D.string ])
        )
        body
        |> Result.withDefault body
