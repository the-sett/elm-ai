module Ai.Anthropic exposing
    ( Transport(..), chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| A codec translates between the provider-neutral `Request` and `Response` of
`Ai.Types` and one provider's wire format, the JSON its endpoint accepts and
returns. This module is the codec for Anthropic's Messages format, which is how
Claude is reached in all three of the ways it is offered: through Anthropic's
own API, through AWS Bedrock and through Google Vertex AI.

A provider key is the lowercase string that names a provider; a chat model
reports it as the `provider` of its `Identity`, and `Ai.Registry.init` reads it
to choose which provider to build. The provider keys whose models speak the
Messages format are known together as Family B.

The three routes differ in the URL, in how the caller is authenticated, and in
where two values travel: the model name and the version of the Messages format
being spoken. The request body is the same on every route except for one
leading field. On `Direct` that field is `model` and carries the model name,
and the format version goes in a header. On `Bedrock` and `Vertex` that field
is `anthropic_version` and carries the route's own format version, and the
model name goes in the URL instead. A `Transport` names the route, and
`requestSpec` builds the URL, headers and body that route expects. This is a
transport in the sense of an endpoint variant, unrelated to the `Transport`
error of `Ai.Types`.

On the way back, a reply is the same on every route. Its text blocks are
joined, usage is read if present, and the stop reason is mapped onto the
neutral `FinishReason`. An error body is reduced to its message.

`chatModel` seals a transport and a model name into a `ChatModel`. The other
three values are the pieces it is built from, exposed so that they can be
used and tested on their own.

@docs Transport, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Request, Response)
import Ai.Wire as Wire


{-| A route to an endpoint that speaks the Messages format, together with
what that route needs to address and authenticate a request.

`Direct` is Anthropic's own API at `baseUrl`, authenticated by `apiKey`. The
model name goes in the body and the format version in a header. Every request
also carries Anthropic's opt-in header for cross-origin requests. Its provider
key is `"anthropic"`.

`Bedrock` sends no credentials of any kind. Whatever listens at `gatewayUrl`
must sign each request with AWS's SigV4 signature and forward it to Bedrock.
The model name goes in the URL and the format version in the body. Its
provider key is `"anthropic_bedrock"`.

`Vertex` is Google Vertex AI at `baseUrl`, for the Google Cloud `project` and
`location` given. `accessToken` is an OAuth access token, sent as a bearer
token exactly as given; it is never obtained or refreshed here, so a new token
means a new chat model. The model name goes in the URL and the format version
in the body. Its provider key is `"google_anthropic_vertex"`.

-}
type Transport
    = Direct { baseUrl : String, apiKey : String }
    | Bedrock { gatewayUrl : String }
    | Vertex { baseUrl : String, accessToken : String, project : String, location : String }


{-| The representation a chat model from this module keeps: the route and the
model name.
-}
type alias Rep =
    { transport : Transport
    , model : String
    }


{-| Creates a chat model that asks for the model named `model` over
`transport`.

The provider key it reports depends on the transport, as listed under
`Transport`. Its capabilities are the same on every route: tool calling,
vision and a system prompt, but not structured output. Only the model name can
be changed afterwards, with `ChatModel.withModel`.

-}
chatModel : Transport -> String -> ChatModel
chatModel transport model =
    Api.chatModel
        { call =
            \request rep ->
                Wire.send errorMessage
                    (responseDecoder rep.model)
                    (requestSpec rep.transport rep.model request)
        , spec = \request rep -> requestSpec rep.transport rep.model request
        , identity =
            \rep ->
                { provider =
                    case rep.transport of
                        Direct _ ->
                            "anthropic"

                        Bedrock _ ->
                            "anthropic_bedrock"

                        Vertex _ ->
                            "google_anthropic_vertex"
                , model = rep.model
                }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = True
                , structuredOutput = False
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { transport = transport, model = model }


{-| Returns the URL, headers and body of the Messages call that sends `request`
to the model named `model` over `transport`, without sending it.

An `Idempotency-Key` header is added whenever `request` has an idempotency
key. On `Bedrock` and `Vertex` the model name is placed in the URL exactly as
given, without percent-encoding.

-}
requestSpec : Transport -> String -> Request -> Wire.Spec
requestSpec transport model request =
    let
        idempotency =
            Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
    in
    case transport of
        Direct { baseUrl, apiKey } ->
            { url = baseUrl ++ "/v1/messages"
            , headers =
                List.filterMap identity
                    [ Just ( "X-Api-Key", apiKey )
                    , Just ( "Anthropic-Version", "2023-06-01" )
                    , Just ( "Anthropic-Dangerous-Direct-Browser-Access", "true" )
                    , idempotency
                    ]
            , body = encodeBody [ ( "model", E.string model ) ] request
            }

        Bedrock { gatewayUrl } ->
            { url = gatewayUrl ++ "/model/" ++ model ++ "/invoke"
            , headers = List.filterMap identity [ idempotency ]
            , body = encodeBody [ ( "anthropic_version", E.string "bedrock-2023-05-31" ) ] request
            }

        Vertex { baseUrl, accessToken, project, location } ->
            { url =
                baseUrl
                    ++ "/v1/projects/"
                    ++ project
                    ++ "/locations/"
                    ++ location
                    ++ "/publishers/anthropic/models/"
                    ++ model
                    ++ ":rawPredict"
            , headers =
                List.filterMap identity
                    [ Just ( "Authorization", "Bearer " ++ accessToken )
                    , idempotency
                    ]
            , body = encodeBody [ ( "anthropic_version", E.string "vertex-2023-10-16" ) ] request
            }


{-| Builds the Messages body for `request`, with `transportFields` placed
first.

The body is the same on every route except for those leading fields, which
carry the model name or the format version. The system prompt is left out
when it is empty, as are the temperature when it is `Nothing` and the stop
sequences when there are none.

-}
encodeBody : List ( String, E.Value ) -> Request -> E.Value
encodeBody transportFields request =
    E.object
        (transportFields
            ++ List.filterMap identity
                [ if String.isEmpty request.system then
                    Nothing

                  else
                    Just ( "system", E.string request.system )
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


{-| Builds one message of the body, with its content as a plain string.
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


{-| Produces a decoder for a Messages reply, reporting `requestedModel` as the
model name when the reply does not name one.

The text of all the text blocks in `content` is joined into one string, and
any other kind of block contributes nothing. Missing usage counts are read as
zero, and a missing stop reason as `Stop`. The decoder fails if `content` is
missing or a block in it has no `type`.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "content" (D.list textBlock) |> D.map (String.join ""))
        (D.oneOf [ D.field "model" D.string, D.succeed requestedModel ])
        (D.oneOf
            [ D.field "usage"
                (D.map3 Types.Usage
                    (D.oneOf [ D.field "input_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "output_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "cache_read_input_tokens" D.int, D.succeed 0 ])
                )
            , D.succeed { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "stop_reason" D.string |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


{-| A decoder for one content block of a reply: its text if it is a text
block, and the empty string otherwise.
-}
textBlock : D.Decoder String
textBlock =
    D.field "type" D.string
        |> D.andThen
            (\kind ->
                case kind of
                    "text" ->
                        D.field "text" D.string

                    _ ->
                        D.succeed ""
            )


{-| Returns the neutral finish reason for a Messages stop reason.

Both `end_turn` and `stop_sequence` become `Stop`, and `refusal` becomes
`Filtered`. A stop reason not recognised here is kept as `Other`.

-}
finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "end_turn" ->
            Types.Stop

        "stop_sequence" ->
            Types.Stop

        "max_tokens" ->
            Types.Length

        "tool_use" ->
            Types.ToolUse

        "refusal" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Returns the message in the error body `body`, or `body` itself when no
message can be found.

The message is read from `error.message`, which is where the Messages format
puts it, or failing that from a top-level `message`.

-}
errorMessage : String -> String
errorMessage body =
    D.decodeString
        (D.oneOf
            [ D.at [ "error", "message" ] D.string
            , D.field "message" D.string
            ]
        )
        body
        |> Result.withDefault body
