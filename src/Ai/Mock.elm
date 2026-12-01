module Ai.Mock exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| A chat model for development and testing, which talks to a mock server
instead of a real provider, so that nothing needs a provider account or an API
key.

The mock server has its own small JSON wire format, which belongs to no
provider, on a single route, `/v1/chat`. A request names the model, and carries
the system prompt, the messages as a role and text each, the token limit and,
when they are set, the temperature and the stop sequences. A reply carries the
text, the model name and the input and output token counts. An error reply
carries its message as a string under `error`. The `mock-llm-server.py` script
at the root of this project answers in this format on that route.

This module is the codec for that format, meaning it translates between the
neutral types in `Ai.Types` and the format's JSON. `requestSpec` turns a
`Request` into the HTTP call to make, `responseDecoder` and `errorMessage` read
what comes back, and `chatModel` puts the three together as a `ChatModel` whose
provider key is `"mock"`.

The format is simpler than any real provider's, and three of its rules differ
from theirs. The system prompt is always sent, even when it is empty. A reply
must carry its token counts, and one without them fails to decode. And the
format has no finish reason, so every response reports `Stop`.

@docs Config, chatModel

The codec's three parts are exposed so that the exact request, and the reading
of a reply, can be checked without sending anything.

@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Request, Response)
import Ai.Wire as Wire


{-| Where the mock server is, and which model name to ask it for.

`baseUrl` is the server's address without the route, which is appended to it.
`apiKey`, when present, is sent as an `X-Api-Key` header, and `Nothing` sends
no key at all. Unlike every other codec, this one keeps the model name in its
configuration, so `model` is the field that `Ai.ChatModel.withModel` replaces.

-}
type alias Config =
    { baseUrl : String
    , apiKey : Maybe String
    , model : String
    }


{-| Creates a chat model that sends each request to the mock server that
`config` describes, asking for the model name in `config`.

Its identity is provider key `"mock"` with that model name. Its capabilities
are `Types.chatOnly`: a system prompt, and no tool calling, vision or
structured output.

-}
chatModel : Config -> ChatModel
chatModel config =
    Api.chatModel
        { call = \request rep -> Wire.send errorMessage (responseDecoder rep.model) (requestSpec rep request)
        , spec = \request rep -> requestSpec rep request
        , identity = \rep -> { provider = "mock", model = rep.model }
        , capabilities = \_ -> Types.chatOnly
        , withModel = \model rep -> { rep | model = model }
        }
        config


{-| Returns the HTTP call that would send `request` to the mock server that
`config` describes, as data, without sending it.

The URL is `baseUrl` followed by `/v1/chat`. The headers are `X-Api-Key` when
`config` has a key, then `Idempotency-Key` when `request` has one. The body
names the model in `config`. It always includes the system prompt, even an
empty one, and leaves out the temperature when it is `Nothing` and the stop
sequences when there are none.

-}
requestSpec : Config -> Request -> Wire.Spec
requestSpec config request =
    { url = config.baseUrl ++ "/v1/chat"
    , headers =
        List.filterMap identity
            [ Maybe.map (Tuple.pair "X-Api-Key") config.apiKey
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model", E.string config.model )
                , Just ( "system", E.string request.system )
                , Just ( "messages", E.list encodeMessage request.messages )
                , Just ( "max_tokens", E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop_sequences", E.list E.string stops )
                ]
            )
    }


{-| Encodes one message as an object holding its `role`, `"user"` or
`"assistant"`, and its text as `content`.
-}
encodeMessage : Types.Message -> E.Value
encodeMessage message =
    E.object
        [ ( "role"
          , E.string
                (case message.role of
                    Types.User ->
                        "user"

                    Types.Assistant ->
                        "assistant"
                )
          )
        , ( "content", E.string message.content )
        ]


{-| Produces a decoder for the body of a successful reply from the mock server.
`requestedModel` is reported as the model name when the reply does not carry
one.

The token counts under `usage` are required, so a body without them fails to
decode. The format has no finish reason, so every response reports `Stop`.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "content" D.string)
        (D.oneOf [ D.field "model" D.string, D.succeed requestedModel ])
        (D.field "usage"
            (D.map3 Types.Usage
                (D.field "input_tokens" D.int)
                (D.field "output_tokens" D.int)
                (D.oneOf [ D.field "cached_input_tokens" D.int, D.succeed 0 ])
            )
        )
        (D.succeed Types.Stop)


{-| Returns the message from an error body of the form `{"error": "..."}`, or
the whole of `body` when it is not of that form.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.field "error" D.string) body
        |> Result.withDefault body
