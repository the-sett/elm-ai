module Ai.Gemini exposing
    ( Transport(..), chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| Google's Gemini models can be reached through two different endpoints that
accept the same request body, and this module is the one translation between
that body and the provider-neutral types in `Ai.Types`.

The body and the reply both follow Gemini's `generateContent` wire format,
which is the JSON a `generateContent` endpoint accepts and returns. This module
is the codec for that format, meaning it turns a neutral `Request` into the body
and the reply back into a neutral `Response`. The provider keys it serves,
`"google_genai"` and `"google_vertexai"`, are together called Family C.

What differs between the two endpoints is only where the request is sent and
how it proves who is sending it. That choice is a `Transport`: the Generative
Language API, authenticated by an API key, or Vertex AI, authenticated by an
access token and addressed by a Google Cloud project and location. The
transport also decides which of the two provider keys the chat model reports.
Everything else, the body and the reading of the reply and of an error, is the
same for both.

The model name travels in the URL, never in the body. `requestSpec` builds the
request as data, `responseDecoder` reads a reply, `errorMessage` reads an error
body, and `chatModel` seals a transport and a model name into a `ChatModel`
built from those three.

@docs Transport, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Types as Types exposing (Request, Response)
import Ai.Wire as Wire


{-| The endpoint a Gemini request is sent to, and the credential it carries.

In both constructors `baseUrl` is everything before the path shown below, and
may include a path prefix of its own. It must not end with a slash, because the
path is appended to it exactly as given.

`GenAi` is the Generative Language API. `apiKey` is sent in an
`X-Goog-Api-Key` header, and the request goes to
`{baseUrl}/v1beta/models/{model}:generateContent`. A chat model built on it
reports the provider key `"google_genai"`.

`Vertex` is Vertex AI. `accessToken` is an OAuth access token, sent as
`Authorization: Bearer {accessToken}`, and the request goes to
`{baseUrl}/v1/projects/{project}/locations/{location}/publishers/google/models/{model}:generateContent`.
The token is used as given and never refreshed, so a new token means building a
new chat model. A chat model built on it reports the provider key
`"google_vertexai"`.

-}
type Transport
    = GenAi { baseUrl : String, apiKey : String }
    | Vertex { baseUrl : String, accessToken : String, project : String, location : String }


{-| The representation a Gemini chat model is sealed over: the transport and the
model name. Only the model name can be replaced once sealed.
-}
type alias Rep =
    { transport : Transport
    , model : String
    }


{-| Creates a chat model that sends requests for `model` through `transport`.

Its capabilities report tool calling, vision, structured output and a system
prompt as all supported. These describe the provider; a `Request` carries text
only, so none of the first three can be used through this package.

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
                        GenAi _ ->
                            "google_genai"

                        Vertex _ ->
                            "google_vertexai"
                , model = rep.model
                }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = True
                , structuredOutput = True
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { transport = transport, model = model }


{-| Returns the URL, headers and body of one `generateContent` call asking
`model` to answer `request`, sent through `transport`. Nothing is sent.

The body is the same for both transports. The request's idempotency key, when
it has one, is added as an `Idempotency-Key` header.

-}
requestSpec : Transport -> String -> Request -> Wire.Spec
requestSpec transport model request =
    let
        idempotency =
            Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
    in
    case transport of
        GenAi { baseUrl, apiKey } ->
            { url = baseUrl ++ "/v1beta/models/" ++ model ++ ":generateContent"
            , headers =
                List.filterMap identity
                    [ Just ( "X-Goog-Api-Key", apiKey ), idempotency ]
            , body = encodeBody request
            }

        Vertex { baseUrl, accessToken, project, location } ->
            { url =
                baseUrl
                    ++ "/v1/projects/"
                    ++ project
                    ++ "/locations/"
                    ++ location
                    ++ "/publishers/google/models/"
                    ++ model
                    ++ ":generateContent"
            , headers =
                List.filterMap identity
                    [ Just ( "Authorization", "Bearer " ++ accessToken ), idempotency ]
            , body = encodeBody request
            }


{-| Builds the `generateContent` body for `request`.

The system prompt goes in a `system_instruction` block as a single text part,
and the block is left out when the prompt is empty. The messages go in
`contents`. `maxOutputTokens` is always sent in `generationConfig`, while
`temperature` is left out when it is `Nothing` and `stopSequences` when the list
is empty.

-}
encodeBody : Request -> E.Value
encodeBody request =
    E.object
        (List.filterMap identity
            [ if String.isEmpty request.system then
                Nothing

              else
                Just
                    ( "system_instruction"
                    , E.object [ ( "parts", E.list identity [ textPart request.system ] ) ]
                    )
            , Just ( "contents", E.list encodeContent request.messages )
            , Just
                ( "generationConfig"
                , E.object
                    (List.filterMap identity
                        [ Just ( "maxOutputTokens", E.int request.maxTokens )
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


{-| Builds one entry of `contents` from `message`, with its text as a single
part. Gemini calls the assistant's role `"model"`, so `Assistant` is sent as
that.
-}
encodeContent : Types.Message -> E.Value
encodeContent message =
    E.object
        [ ( "role"
          , E.string
                (case message.role of
                    Types.User ->
                        "user"

                    Types.Assistant ->
                        "model"
                )
          )
        , ( "parts", E.list identity [ textPart message.content ] )
        ]


{-| Builds a part holding only `text`.
-}
textPart : String -> E.Value
textPart text =
    E.object [ ( "text", E.string text ) ]


{-| Produces a decoder for the body of a successful `generateContent` reply,
reporting `requestedModel` as the model name when the body gives none.

Gemini may return several candidate replies, and only the first is read. Its
reply text is the text of all its parts joined together, with any part that
holds no text contributing nothing. The body must contain
`candidates[0].content.parts`, and one without it fails to decode.

The model name is read from `modelVersion`. Token usage is read from
`usageMetadata`, and any count that is missing is zero.

The finish reason is read from the first candidate's `finishReason`. `"STOP"`
gives `Stop` and `"MAX_TOKENS"` gives `Length`. The reasons Gemini gives for
withholding content, `"SAFETY"`, `"RECITATION"`, `"BLOCKLIST"`,
`"PROHIBITED_CONTENT"` and `"SPII"`, all give `Filtered`. Any other reason is
kept as `Other`, with Gemini's own string. Nothing gives `ToolUse`. When the
field is missing or cannot be read as a string, the finish reason is `Stop`.

-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "candidates"
            (D.index 0
                (D.at [ "content", "parts" ]
                    (D.list (D.oneOf [ D.field "text" D.string, D.succeed "" ]))
                )
            )
            |> D.map (String.join "")
        )
        (D.oneOf [ D.field "modelVersion" D.string, D.succeed requestedModel ])
        (D.oneOf
            [ D.field "usageMetadata"
                (D.map3 Types.Usage
                    (D.oneOf [ D.field "promptTokenCount" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "candidatesTokenCount" D.int, D.succeed 0 ])
                    (D.succeed 0)
                )
            , D.succeed { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "candidates" (D.index 0 (D.field "finishReason" D.string))
                |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


{-| Returns the neutral finish reason for Gemini's `reason`.

`"STOP"` is `Stop` and `"MAX_TOKENS"` is `Length`. The reasons Gemini gives for
withholding content, `"SAFETY"`, `"RECITATION"`, `"BLOCKLIST"`,
`"PROHIBITED_CONTENT"` and `"SPII"`, are all `Filtered`. Any other reason is
kept as `Other`, with Gemini's own string. Nothing becomes `ToolUse`.

-}
finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "STOP" ->
            Types.Stop

        "MAX_TOKENS" ->
            Types.Length

        "SAFETY" ->
            Types.Filtered

        "RECITATION" ->
            Types.Filtered

        "BLOCKLIST" ->
            Types.Filtered

        "PROHIBITED_CONTENT" ->
            Types.Filtered

        "SPII" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Returns the message in a Google error body, which is the string at
`error.message`, or the whole of `body` when there is no such string.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.at [ "error", "message" ] D.string) body
        |> Result.withDefault body
