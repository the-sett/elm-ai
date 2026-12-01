module Ai.BedrockConverse exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| AWS Bedrock runs models from several vendors behind one chat format, the
Converse API, and this module lets a chat model speak it.

It is a codec: it translates between the provider-neutral `Request` and
`Response` of `Ai.Types` and the JSON that Converse accepts and returns.
`requestSpec` builds a request, `responseDecoder` reads a reply,
`errorMessage` reads an error body, and `chatModel` seals all three, with a
`Config` and a model name, into a `ChatModel`. Sealing packages the codec
together with its configuration and model name so that only the operations of
`ChatModel` can be seen from outside.

Bedrock requires every request to be authenticated, normally with a SigV4
signature. SigV4 is AWS's request-signing scheme: a signature over the
request's contents, computed from a secret access key. This module computes no
signature and sends no credentials of any kind. It relies instead on a signing
gateway, which is a service at `gatewayUrl` that adds the signature and
forwards the request to Bedrock. The bodies sent and expected back are
Converse's own, so a gateway need do nothing but sign and forward. This package
does not include a gateway.

Converse carries the content of a message as a list of blocks, each of which
may be text or something else. The neutral types carry text only, so the
system prompt and each message go out as a list holding one text block, and in
a reply only the text blocks are read.

A provider key is the lowercase string that names a provider, as in a
`"provider:model"` string and in `Identity.provider`. Provider keys that share
one wire format form a family, served by a single codec, and this module is the
codec of the family labelled D. Two provider keys belong to it,
`"bedrock_converse"` and `"bedrock"`. They send identical requests and differ
only in the provider key the chat model reports as its identity, which is
`Config`'s `providerKey`.


# Building a chat model

@docs Config, chatModel


# The codec

These are the three pure functions that `chatModel` is assembled from. They can
be called directly, for example to inspect a request without sending it.

@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Request, Response)
import Ai.Wire as Wire


{-| The settings a Converse chat model is built from: where its signing gateway
is, and which provider key it reports.

Requests go to `gatewayUrl` followed by `/model/{model name}/converse`, so
`gatewayUrl` should not end with a slash. `providerKey` becomes the `provider`
of the chat model's identity and changes nothing that is sent. It is meant to
be `"bedrock_converse"` or `"bedrock"`, but any string is accepted.

-}
type alias Config =
    { gatewayUrl : String
    , providerKey : String
    }


{-| The representation a Converse chat model is sealed over: its `Config`, and
the model name, which is the one part that can be replaced after sealing.
-}
type alias Rep =
    { config : Config
    , model : String
    }


{-| Creates a chat model that sends Converse requests for the model named
`model` through the signing gateway in `config`.

Its capabilities report tool calling, vision and a system prompt, but not
structured output, whichever provider key it reports. They describe what
Bedrock supports, not what this package can send: a request carries text only.

-}
chatModel : Config -> String -> ChatModel
chatModel config model =
    Api.chatModel
        { call =
            \request rep ->
                Wire.send errorMessage
                    (responseDecoder rep.model)
                    (requestSpec rep.config rep.model request)
        , spec = \request rep -> requestSpec rep.config rep.model request
        , identity = \rep -> { provider = rep.config.providerKey, model = rep.model }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = True
                , structuredOutput = False
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { config = config, model = model }


{-| Returns the URL, headers and JSON body of one Converse call carrying
`request` to the model named `model`, without sending anything.

The model name goes into the URL path exactly as given, without
percent-encoding. The only header is `Idempotency-Key`, present when `request`
has an idempotency key. The body leaves out `system` when the system prompt is
empty, and within `inferenceConfig` leaves out `temperature` when it is
`Nothing` and `stopSequences` when there are none.

-}
requestSpec : Config -> String -> Request -> Wire.Spec
requestSpec config model request =
    { url = config.gatewayUrl ++ "/model/" ++ model ++ "/converse"
    , headers =
        List.filterMap identity
            [ Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey ]
    , body =
        E.object
            (List.filterMap identity
                [ if String.isEmpty request.system then
                    Nothing

                  else
                    Just ( "system", E.list identity [ textBlock request.system ] )
                , Just ( "messages", E.list encodeMessage request.messages )
                , Just
                    ( "inferenceConfig"
                    , E.object
                        (List.filterMap identity
                            [ Just ( "maxTokens", E.int request.maxTokens )
                            , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                            , case request.stopSequences of
                                [] ->
                                    Nothing

                                stops ->
                                    Just ( "stopSequences", E.list E.string stops )
                            ]
                        )
                    )
                ]
            )
    }


{-| Encodes one message as a Converse message: its role, and its text as a
content list of one text block.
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
        , ( "content", E.list identity [ textBlock message.content ] )
        ]


{-| Encodes `text` as a Converse text content block.
-}
textBlock : String -> E.Value
textBlock text =
    E.object [ ( "text", E.string text ) ]


{-| Produces a decoder for a Converse response body, which reports
`requestedModel` as the model name because a Converse reply does not name one.

The reply text is the text blocks of `output.message.content` joined with
nothing between them. A block without text contributes nothing, and a body
without that path fails to decode. A missing token count decodes as zero, a
missing `stopReason` as `Stop`. A present `stopReason` becomes a
`FinishReason` as follows: `"end_turn"` and `"stop_sequence"` are `Stop`,
`"max_tokens"` is `Length`, `"tool_use"` is `ToolUse`, `"content_filtered"` and
`"guardrail_intervened"` are `Filtered`, and anything else is `Other`, carrying
Converse's own string.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.at [ "output", "message", "content" ]
            (D.list (D.oneOf [ D.field "text" D.string, D.succeed "" ]))
            |> D.map (String.join "")
        )
        (D.succeed requestedModel)
        (D.oneOf
            [ D.field "usage"
                (D.map3 Types.Usage
                    (D.oneOf [ D.field "inputTokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "outputTokens" D.int, D.succeed 0 ])
                    (D.succeed 0)
                )
            , D.succeed { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "stopReason" D.string |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


{-| Translates a Converse `stopReason` into a `FinishReason`. Ending the turn
and hitting a stop sequence are both `Stop`, and a content filter and a
guardrail intervention are both `Filtered`. A reason not recognised here is kept
as `Other`, carrying Converse's own string.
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

        "content_filtered" ->
            Types.Filtered

        "guardrail_intervened" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Returns the top-level `message` string of an AWS error body, or the whole
body unchanged when it is not JSON with such a field.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.field "message" D.string) body
        |> Result.withDefault body
