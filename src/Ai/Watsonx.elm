module Ai.Watsonx exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| IBM watsonx.ai answers chat requests in a format of its own, and this module
translates between that format and the provider-neutral `Request` and
`Response` of `Ai.Types`.

The format is close to OpenAI's Chat Completions. The conversation goes as a
list of role-tagged messages, and the reply comes back as a list of `choices`
with a `finish_reason` and token `usage`. What differs is the envelope around
it. The model name is sent as `model_id`. Every request must name a watsonx
project, as `project_id`. The API version, a date such as `"2024-05-31"`, is a
query parameter on the URL. A failure is reported as a list of errors rather
than a single message.

Authentication is by an IBM Cloud IAM token, a bearer token issued by IBM
Cloud's identity and access management service. This module never obtains or
refreshes one. The token is a plain string fixed in `Config` when the chat
model is built, and `ChatModel.withModel` changes only the model name, so a new
token means building a new chat model.

A chat model built here reports the provider key `"ibm"`. A provider key is the
lowercase string that names a provider. A chat model reports it as the
`provider` of its `Identity`, and `Ai.Registry.init` reads it as the part
before the colon in a `"provider:model"` string. The capabilities of a chat
model built here say that watsonx supports tool calling and a system prompt,
but not images or structured output.

@docs Config, chatModel

The three functions a chat model built by `chatModel` is made of, exposed so
that each can be used on its own.

@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Request, Response)
import Ai.Wire as Wire


{-| Everything needed to reach one watsonx project, apart from the model name.

`baseUrl` is the regional endpoint with no path and no trailing slash, such as
`https://us-south.ml.cloud.ibm.com`. `accessToken` is the IAM token, sent as an
`Authorization: Bearer` header on every request. `version` is the API version
date, placed in the URL exactly as given; there is no default here.

-}
type alias Config =
    { baseUrl : String
    , accessToken : String
    , projectId : String
    , version : String
    }


{-| What a chat model built by this module holds: its configuration and the
model name, which is the only part `withModel` replaces.
-}
type alias Rep =
    { config : Config
    , model : String
    }


{-| Creates a chat model that sends requests for the model named `model` to the
watsonx project described by `config`.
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
        , identity = \rep -> { provider = "ibm", model = rep.model }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = False
                , structuredOutput = False
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { config = config, model = model }


{-| Builds the URL, headers and body of one watsonx chat call for `request`,
asking for the model named `model`, without sending anything.

The system prompt becomes a leading message with the role `"system"`, and is
left out when it is empty. `temperature` is sent only when the request has one,
and `stop` only when the request has stop sequences. The request's idempotency
key, when present, is sent as an `Idempotency-Key` header.

-}
requestSpec : Config -> String -> Request -> Wire.Spec
requestSpec config model request =
    { url = config.baseUrl ++ "/ml/v1/text/chat?version=" ++ config.version
    , headers =
        List.filterMap identity
            [ Just ( "Authorization", "Bearer " ++ config.accessToken )
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model_id", E.string model )
                , Just ( "project_id", E.string config.projectId )
                , Just ( "messages", E.list identity (encodeMessages request) )
                , Just ( "max_tokens", E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop", E.list E.string stops )
                ]
            )
    }


{-| Returns the request's conversation as watsonx messages, preceded by the
system prompt as a `"system"` message unless that prompt is empty.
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


{-| Builds one watsonx message from a role name and its text.
-}
message : String -> String -> E.Value
message role content =
    E.object [ ( "role", E.string role ), ( "content", E.string content ) ]


{-| Produces a decoder for the body of a successful watsonx chat response,
reporting `requestedModel` as the model name when the body names none.

The reply text is the content of the first choice's message, and a `null`
content is read as the empty string. The model name is taken from `model_id`,
then from `model`. Missing token counts are read as zero, and a missing finish
reason as `Stop`. The body fails to decode only when it has no first choice
whose message content is a string or `null`.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "choices"
            (D.index 0 (D.at [ "message", "content" ] (D.oneOf [ D.string, D.null "" ])))
        )
        (D.oneOf
            [ D.field "model_id" D.string
            , D.field "model" D.string
            , D.succeed requestedModel
            ]
        )
        (D.oneOf
            [ D.field "usage"
                (D.map3 Types.Usage
                    (D.oneOf [ D.field "prompt_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "completion_tokens" D.int, D.succeed 0 ])
                    (D.succeed 0)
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


{-| Returns the neutral finish reason for a watsonx `finish_reason` string,
keeping any string it does not recognise in `Other`.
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

        other ->
            Types.Other other


{-| Returns the message of the first entry in the `errors` list of a watsonx
error body, or the whole body unchanged when it does not have that shape.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString
        (D.field "errors" (D.index 0 (D.field "message" D.string)))
        body
        |> Result.withDefault body
