module Ai.Cohere exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| Cohere's v2 chat API has a wire format of its own, and this module is the
codec that translates between it and the neutral `Request` and `Response` of
`Ai.Types`. A wire format is the JSON an endpoint accepts and returns for a chat
call, error bodies included; a codec is a module that builds the request for one
format and reads its replies.

On the way out the format looks like OpenAI's Chat Completions: a `model`, a
list of `messages` each with a `role` and text `content`, and `max_tokens`. The
system prompt travels as a leading message with role `"system"`, and is left
out when it is the empty string. The replies are what set it apart, in three
ways. The reply text is not a string but a list of content blocks under
`message.content`, and only the blocks with a `text` field carry text. The
finish reason is an upper-case word such as `"COMPLETE"` or `"MAX_TOKENS"`. The
token counts are nested one level down, under `usage.tokens`, with
`usage.billed_units` as a second place they may appear. A reply also names no
model, so the `Response` reports the model name that was asked for.

Every call is a POST to `/v2/chat` under the configured base URL, with the API
key as a bearer token. The provider key this codec reports is `"cohere"`.

@docs Config, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Request, Response)
import Ai.Wire as Wire


{-| What a Cohere chat model needs in order to reach the API: where it is and
the key to present.

`baseUrl` is the root of the API, such as `https://api.cohere.com`, without a
trailing slash; `/v2/chat` is appended to it. `apiKey` is sent as an
`Authorization: Bearer` header.

-}
type alias Config =
    { baseUrl : String
    , apiKey : String
    }


{-| The representation a Cohere chat model keeps behind its `ChatModel`: the
configuration and the model name, which is the only part `withModel` changes.
-}
type alias Rep =
    { config : Config
    , model : String
    }


{-| Creates a chat model that sends requests for `model` to the Cohere API
described by `config`.

Its identity reports the provider key `"cohere"`. Its capabilities claim tool
calling, structured output and a system prompt, but not vision; they describe
the provider, not what a `Request` can carry.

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
        , identity = \rep -> { provider = "cohere", model = rep.model }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = False
                , structuredOutput = True
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { config = config, model = model }


{-| Builds the URL, headers and JSON body of the v2 chat call that asks `model`
to answer `request`, without sending it.

The request's idempotency key, when it has one, is sent as an
`Idempotency-Key` header. `temperature` is left out of the body when the
request has none, and `stop_sequences` when the list is empty.

-}
requestSpec : Config -> String -> Request -> Wire.Spec
requestSpec config model request =
    { url = config.baseUrl ++ "/v2/chat"
    , headers =
        List.filterMap identity
            [ Just ( "Authorization", "Bearer " ++ config.apiKey )
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model", E.string model )
                , Just ( "messages", E.list identity (encodeMessages request) )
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


{-| Returns the body's `messages` list: the system prompt as a leading
`"system"` message unless it is empty, then the request's messages in order.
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


{-| Builds one message object from a role name and its text.
-}
message : String -> String -> E.Value
message role content =
    E.object [ ( "role", E.string role ), ( "content", E.string content ) ]


{-| Produces a decoder for a v2 chat response body that reports
`requestedModel` as the model, since the body names none.

The text is the `text` of every block in `message.content`, joined with nothing
between them; a block without a `text` field adds nothing. A body with no
`message.content` list fails to decode. The token counts come from
`usage.tokens`, or from `usage.billed_units` if that fails, or are zero if
there is no `usage` at all. A missing `finish_reason` is read as `Stop`.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.at [ "message", "content" ]
            (D.list (D.oneOf [ D.field "text" D.string, D.succeed "" ]))
            |> D.map (String.join "")
        )
        (D.succeed requestedModel)
        (D.oneOf
            [ D.field "usage" (D.field "tokens" usageDecoder)
            , D.field "usage" (D.field "billed_units" usageDecoder)
            , D.succeed { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "finish_reason" D.string |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


{-| A decoder for one of the objects that hold token counts, reading a missing
`input_tokens` or `output_tokens` as zero.
-}
usageDecoder : D.Decoder Types.Usage
usageDecoder =
    D.map3 Types.Usage
        (D.oneOf [ D.field "input_tokens" D.int, D.succeed 0 ])
        (D.oneOf [ D.field "output_tokens" D.int, D.succeed 0 ])
        (D.succeed 0)


{-| Returns the neutral finish reason for one of Cohere's upper-case ones.
`"COMPLETE"` and `"STOP_SEQUENCE"` are both `Stop`, `"MAX_TOKENS"` is `Length`,
`"TOOL_CALL"` is `ToolUse`, and any other is kept as `Other` with Cohere's own
word.
-}
finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "COMPLETE" ->
            Types.Stop

        "STOP_SEQUENCE" ->
            Types.Stop

        "MAX_TOKENS" ->
            Types.Length

        "TOOL_CALL" ->
            Types.ToolUse

        other ->
            Types.Other other


{-| Returns the top-level `message` string of a Cohere error body, or the
whole body when it has none.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.field "message" D.string) body
        |> Result.withDefault body
