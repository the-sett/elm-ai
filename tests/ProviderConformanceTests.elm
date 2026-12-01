module ProviderConformanceTests exposing (suite)

{-| These tests pin down what each provider sends and receives, so that a
change to what a chat call sends for the standard request, or to how the
sample replies are read, fails a test instead of failing a call at run time.
The request they pin is the one each provider constructor builds for a single
standard request that fills in every optional part, at the provider's default
endpoint wherever it has one. They also pin one sample reply and one sample
error for each provider format and a handful of the reasons a provider gives
for stopping. Other request shapes (assistant messages, several messages, an
empty system prompt, no temperature, no stop sequences), base-URL overrides
and most of the ways a reply can vary are not tested.

The wire format of a provider is the JSON its endpoint accepts and returns for
a chat call, including the shape of its error bodies. Providers that share one
wire format share one codec, the module that translates between that format
and the provider-neutral types in `Ai.Types`, and such a group is called a
family. The families are labelled A to E below: A is OpenAI Chat Completions,
B is Anthropic Messages, C is Gemini `generateContent`, D is Bedrock Converse,
and E holds Cohere and watsonx, two unrelated formats with one provider each.

A chat model is sealed: once built, the provider behind it and its
configuration are hidden, and only the operations of `ChatModel` can be used on
it. One of those operations, `spec`, returns the URL, headers and JSON body that
the chat model would POST for a request, without sending anything. Every codec
sends exactly that spec when it makes a call, so comparing specs tests what goes
over the wire with no network at all.

A golden is a test that states one exact expected output. The tests here fall
into five groups.

The request goldens build a chat model with each of the 27 provider
constructors in `Ai.Providers`, and one with `Ai.Mock`, and ask each for the
spec of the same standard request. Each golden states the whole URL, the full
header list in order, and the body as the exact string `Json.Encode` writes
with no indentation, so a reordered or renamed field fails as surely as a
missing one. Each also checks what `toString` reports as the provider key and
model name, because a sealed chat model offers no way to inspect its
representation directly.

The response goldens decode a reply body with each family codec's
`responseDecoder`, and the error goldens reduce an error body to its message
with each codec's `errorMessage`, `Ai.Mock`'s included. These call the codecs
directly rather than through a chat model. Their sample bodies have the
shapes `mock-llm-server.py` returns on the routes where it imitates each
provider (for the mock, its own format). The tests do not run the server
itself.

The finish-reason tests check that codecs map a provider's own reasons for
stopping onto `FinishReason`, and that a reason no codec knows is kept as
`Other` with the provider's string.

The seal tests check the operations that work on a sealed chat model: that
`withModel` changes the model name that `toString` reports for `anthropic` and
the model name in the URL for `googleGenAi`, and that `capabilities` tells two
providers apart.

-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Ai.Anthropic as Anthropic
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.BedrockConverse as Converse
import Ai.Cohere as Cohere
import Ai.Gemini as Gemini
import Ai.Mock as Mock
import Ai.OpenAiCompat as Compat
import Ai.Providers as Providers
import Ai.Types as Types
import Ai.Watsonx as Watsonx
import Test exposing (Test, describe, test)


{-| The whole conformance suite: the request, response, error, finish-reason
and seal tests.
-}
suite : Test
suite =
    describe "Provider conformance"
        [ describe "request specs through the sealed interface"
            (List.map goldenTest goldens)
        , describe "response decoding (verbatim emulation captures)"
            (List.map responseTest responseSamples)
        , describe "error schemas unwrap to their message"
            (List.map errorTest errorSamples)
        , describe "finish-reason normalization" finishReasonTests
        , describe "the existential seal" sealTests
        ]



-- THE STANDARD REQUEST ---------------------------------------------------------


{-| The idempotency key of the standard request. Its value is arbitrary; every
request golden expects it back unchanged as the last header.
-}
ik : String
ik =
    "exec:s1:node#0@root:e0:a1"


{-| The one request every request golden is built from. It fills in every
part a codec would leave out when empty or absent (the system prompt, the
temperature, the stop sequences and the idempotency key), so each golden shows
where its codec puts all of them.
-}
standardRequest : Types.Request
standardRequest =
    { system = "You are helpful."
    , messages = [ { role = Types.User, content = "Hello" } ]
    , maxTokens = 256
    , temperature = Just 0.5
    , stopSequences = [ "END" ]
    , idempotencyKey = Just ik
    }



-- REQUEST GOLDENS: ALL 27 PROVIDER KEYS AND THE MOCK ----------------------------


{-| One request golden: a chat model and the exact spec it must return for the
standard request.

`name` serves twice. It is the test's name, and it is also the string
`toString` must produce for `model`, so it has to be the provider key and model
name joined by a colon. `body` is the JSON body as the exact text written with
no indentation.

-}
type alias Golden =
    { name : String
    , model : ChatModel
    , url : String
    , headers : List ( String, String )
    , body : String
    }


{-| Creates a test that asks `golden.model` for the spec of the standard
request and passes only if the URL, the header list, the encoded body and the
`toString` rendering all equal what `golden` states.
-}
goldenTest : Golden -> Test
goldenTest golden =
    test golden.name <|
        \_ ->
            let
                s =
                    Api.spec standardRequest golden.model
            in
            Expect.all
                [ \_ -> s.url |> Expect.equal golden.url
                , \_ -> s.headers |> Expect.equal golden.headers
                , \_ -> E.encode 0 s.body |> Expect.equal golden.body
                , \_ -> Api.toString golden.model |> Expect.equal golden.name
                ]
                ()


{-| The `Idempotency-Key` header every codec adds for the standard request.
-}
idh : ( String, String )
idh =
    ( "Idempotency-Key", ik )


{-| The headers expected from a provider that sends the API key from `bc` as a
bearer token.
-}
bearerHeaders : List ( String, String )
bearerHeaders =
    [ ( "Authorization", "Bearer test-key" ), idh ]


{-| The headers expected from a provider configured with the access token
`"test-token"` rather than an API key, which it sends as a bearer token.
-}
tokenHeaders : List ( String, String )
tokenHeaders =
    [ ( "Authorization", "Bearer test-token" ), idh ]


{-| Returns a configuration for `model` with the API key `"test-key"` and no
base-URL override, so the provider's default endpoint is the one tested.
-}
bc : String -> Providers.BearerConfig
bc model =
    { apiKey = "test-key", model = model, baseUrl = Nothing }


{-| Returns the Family A body expected for the standard request and `model`,
with the token limit in `max_tokens`.
-}
familyABody : String -> String
familyABody =
    familyABodyWith "max_tokens"


{-| Returns the Family A body expected for the standard request and `model`,
with the token limit in the field named `maxTokensField`.

The field name is an argument because the `openai` provider sends
`max_completion_tokens` where every other Family A provider sends `max_tokens`.

-}
familyABodyWith : String -> String -> String
familyABodyWith maxTokensField model =
    String.replace "MODEL" model
        ("{\"model\":\"MODEL\",\"messages\":[{\"role\":\"system\",\"content\":\"You are helpful.\"},{\"role\":\"user\",\"content\":\"Hello\"}],\""
            ++ maxTokensField
            ++ "\":256,\"temperature\":0.5,\"stop\":[\"END\"]}"
        )


{-| Returns the Family B body expected for the standard request, opening with
the JSON member `lead`.

The request bodies of the three Family B providers differ only in that first
member; their URLs and headers differ too. Anthropic's own
API names the model in the body. Bedrock and Vertex carry the model name in the
URL, and in its place the body opens with an `anthropic_version` member.

-}
anthropicBody : String -> String
anthropicBody lead =
    String.replace "LEAD"
        lead
        "{LEAD,\"system\":\"You are helpful.\",\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop_sequences\":[\"END\"]}"


{-| The Family C body expected for the standard request. It names no model,
because both Gemini providers carry the model name in the URL.
-}
geminiBody : String
geminiBody =
    "{\"system_instruction\":{\"parts\":[{\"text\":\"You are helpful.\"}]},\"contents\":[{\"role\":\"user\",\"parts\":[{\"text\":\"Hello\"}]}],\"generationConfig\":{\"maxOutputTokens\":256,\"temperature\":0.5,\"stopSequences\":[\"END\"]}}"


{-| The Family D body expected for the standard request. Like the Gemini body it
names no model, which travels in the URL.
-}
converseBody : String
converseBody =
    "{\"system\":[{\"text\":\"You are helpful.\"}],\"messages\":[{\"role\":\"user\",\"content\":[{\"text\":\"Hello\"}]}],\"inferenceConfig\":{\"maxTokens\":256,\"temperature\":0.5,\"stopSequences\":[\"END\"]}}"


{-| Returns the Cohere body expected for the standard request and `model`.
-}
cohereBody : String -> String
cohereBody model =
    String.replace "MODEL"
        model
        "{\"model\":\"MODEL\",\"messages\":[{\"role\":\"system\",\"content\":\"You are helpful.\"},{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop_sequences\":[\"END\"]}"


{-| The watsonx body expected for the standard request, for the model name
`"granite-test"` and the project id `"test-project"` that the `ibm` golden
configures.
-}
watsonxBody : String
watsonxBody =
    "{\"model_id\":\"granite-test\",\"project_id\":\"test-project\",\"messages\":[{\"role\":\"system\",\"content\":\"You are helpful.\"},{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop\":[\"END\"]}"


{-| The body `Ai.Mock` is expected to send for the standard request, for the
model name `"mock-llm-1"`.
-}
mockBody : String
mockBody =
    "{\"model\":\"mock-llm-1\",\"system\":\"You are helpful.\",\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop_sequences\":[\"END\"]}"


{-| The request goldens: one for each of the 27 provider constructors, grouped
by family, and one for the mock.
-}
goldens : List Golden
goldens =
    [ -- Family A: OpenAI Chat Completions
      { name = "openai:gpt-test"
      , model = Providers.openAi (bc "gpt-test")
      , url = "https://api.openai.com/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABodyWith "max_completion_tokens" "gpt-test"
      }
    , { name = "azure_openai:gpt-test"
      , model =
            Providers.azureOpenAi
                { resource = "res"
                , deployment = "dep"
                , apiVersion = "2024-06-01"
                , apiKey = "test-key"
                , model = "gpt-test"
                , baseUrl = Nothing
                }
      , url = "https://res.openai.azure.com/openai/deployments/dep/chat/completions?api-version=2024-06-01"
      , headers = [ ( "api-key", "test-key" ), idh ]
      , body = familyABody "gpt-test"
      }
    , { name = "azure_ai:model-test"
      , model =
            Providers.azureAi
                { endpoint = "https://res.services.ai.azure.com"
                , apiVersion = "2024-05-01-preview"
                , apiKey = "test-key"
                , model = "model-test"
                }
      , url = "https://res.services.ai.azure.com/models/chat/completions?api-version=2024-05-01-preview"
      , headers = [ ( "api-key", "test-key" ), idh ]
      , body = familyABody "model-test"
      }
    , { name = "groq:llama-test"
      , model = Providers.groq (bc "llama-test")
      , url = "https://api.groq.com/openai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "llama-test"
      }
    , { name = "fireworks:accounts/fireworks/models/test"
      , model = Providers.fireworks (bc "accounts/fireworks/models/test")
      , url = "https://api.fireworks.ai/inference/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "accounts/fireworks/models/test"
      }
    , { name = "deepseek:deepseek-test"
      , model = Providers.deepSeek (bc "deepseek-test")
      , url = "https://api.deepseek.com/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "deepseek-test"
      }
    , { name = "xai:grok-test"
      , model = Providers.xai (bc "grok-test")
      , url = "https://api.x.ai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "grok-test"
      }
    , { name = "perplexity:sonar-test"
      , model = Providers.perplexity (bc "sonar-test")
      , url = "https://api.perplexity.ai/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "sonar-test"
      }
    , { name = "openrouter:vendor/model-test"
      , model = Providers.openRouter (bc "vendor/model-test")
      , url = "https://openrouter.ai/api/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }
    , { name = "together:vendor/model-test"
      , model = Providers.together (bc "vendor/model-test")
      , url = "https://api.together.xyz/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }
    , { name = "baseten:model-test"
      , model = Providers.baseten (bc "model-test")
      , url = "https://inference.baseten.co/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "model-test"
      }
    , { name = "upstage:solar-test"
      , model = Providers.upstage (bc "solar-test")
      , url = "https://api.upstage.ai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "solar-test"
      }
    , { name = "litellm:model-test"
      , model =
            Providers.liteLlm
                { baseUrl = "http://localhost:4000", apiKey = Just "test-key", model = "model-test" }
      , url = "http://localhost:4000/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "model-test"
      }
    , { name = "nvidia:vendor/model-test"
      , model = Providers.nvidia (bc "vendor/model-test")
      , url = "https://integrate.api.nvidia.com/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }
    , { name = "meta:llama-test"
      , model = Providers.meta (bc "llama-test")
      , url = "https://api.llama.com/compat/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "llama-test"
      }
    , { name = "mistralai:mistral-test"
      , model = Providers.mistralAi (bc "mistral-test")
      , url = "https://api.mistral.ai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "mistral-test"
      }
    , { name = "ollama:local-test"
      , model = Providers.ollama { model = "local-test", baseUrl = Nothing }
      , url = "http://localhost:11434/v1/chat/completions"
      , headers = [ idh ]
      , body = familyABody "local-test"
      }
    , { name = "huggingface:vendor/model-test"
      , model = Providers.huggingFace (bc "vendor/model-test")
      , url = "https://router.huggingface.co/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }

    -- Family B: Anthropic Messages
    , { name = "anthropic:claude-test"
      , model = Providers.anthropic (bc "claude-test")
      , url = "https://api.anthropic.com/v1/messages"
      , headers =
            [ ( "X-Api-Key", "test-key" )
            , ( "Anthropic-Version", "2023-06-01" )
            , ( "Anthropic-Dangerous-Direct-Browser-Access", "true" )
            , idh
            ]
      , body = anthropicBody "\"model\":\"claude-test\""
      }
    , { name = "anthropic_bedrock:anthropic.claude-test"
      , model =
            Providers.anthropicBedrock
                { gatewayUrl = "https://gw.example", model = "anthropic.claude-test" }
      , url = "https://gw.example/model/anthropic.claude-test/invoke"
      , headers = [ idh ]
      , body = anthropicBody "\"anthropic_version\":\"bedrock-2023-05-31\""
      }
    , { name = "google_anthropic_vertex:claude-test"
      , model =
            Providers.googleAnthropicVertex
                { accessToken = "test-token"
                , project = "proj"
                , location = "us-central1"
                , model = "claude-test"
                , baseUrl = Nothing
                }
      , url = "https://us-central1-aiplatform.googleapis.com/v1/projects/proj/locations/us-central1/publishers/anthropic/models/claude-test:rawPredict"
      , headers = tokenHeaders
      , body = anthropicBody "\"anthropic_version\":\"vertex-2023-10-16\""
      }

    -- Family C: Gemini generateContent
    , { name = "google_genai:gemini-test"
      , model = Providers.googleGenAi (bc "gemini-test")
      , url = "https://generativelanguage.googleapis.com/v1beta/models/gemini-test:generateContent"
      , headers = [ ( "X-Goog-Api-Key", "test-key" ), idh ]
      , body = geminiBody
      }
    , { name = "google_vertexai:gemini-test"
      , model =
            Providers.googleVertexAi
                { accessToken = "test-token"
                , project = "proj"
                , location = "us-central1"
                , model = "gemini-test"
                , baseUrl = Nothing
                }
      , url = "https://us-central1-aiplatform.googleapis.com/v1/projects/proj/locations/us-central1/publishers/google/models/gemini-test:generateContent"
      , headers = tokenHeaders
      , body = geminiBody
      }

    -- Family D: Bedrock Converse
    , { name = "bedrock_converse:amazon.model-test"
      , model =
            Providers.bedrockConverse
                { gatewayUrl = "https://gw.example", model = "amazon.model-test" }
      , url = "https://gw.example/model/amazon.model-test/converse"
      , headers = [ idh ]
      , body = converseBody
      }
    , { name = "bedrock:amazon.model-test"
      , model =
            Providers.bedrock
                { gatewayUrl = "https://gw.example", model = "amazon.model-test" }
      , url = "https://gw.example/model/amazon.model-test/converse"
      , headers = [ idh ]
      , body = converseBody
      }

    -- Family E: one-offs
    , { name = "cohere:command-test"
      , model = Providers.cohere (bc "command-test")
      , url = "https://api.cohere.com/v2/chat"
      , headers = bearerHeaders
      , body = cohereBody "command-test"
      }
    , { name = "ibm:granite-test"
      , model =
            Providers.ibm
                { baseUrl = "https://us-south.ml.cloud.ibm.com"
                , accessToken = "test-token"
                , projectId = "test-project"
                , model = "granite-test"
                , version = Nothing
                }
      , url = "https://us-south.ml.cloud.ibm.com/ml/v1/text/chat?version=2024-05-31"
      , headers = tokenHeaders
      , body = watsonxBody
      }

    -- and the development mock
    , { name = "mock:mock-llm-1"
      , model =
            Mock.chatModel
                { baseUrl = "http://localhost:9000", apiKey = Nothing, model = "mock-llm-1" }
      , url = "http://localhost:9000/v1/chat"
      , headers = [ idh ]
      , body = mockBody
      }
    ]



-- RESPONSE GOLDENS -------------------------------------------------------------


{-| Creates a test, called `name`, that decodes `json` with `decoder` and passes
only if the result is exactly `expected`.
-}
responseTest : ( String, D.Decoder Types.Response, ( String, Types.Response ) ) -> Test
responseTest ( name, decoder, ( json, expected ) ) =
    test name <|
        \_ ->
            D.decodeString decoder json
                |> Expect.equal (Ok expected)


{-| The response goldens, one for each family codec: a test name, the codec's
decoder given the model name that was requested, and a reply body with the
`Response` it must decode to.
-}
responseSamples : List ( String, D.Decoder Types.Response, ( String, Types.Response ) )
responseSamples =
    [ ( "openai chat.completion"
      , Compat.responseDecoder "gpt-test"
      , ( """{"id": "chatcmpl-mock", "object": "chat.completion", "model": "gpt-test", "choices": [{"index": 0, "message": {"role": "assistant", "content": "55"}, "finish_reason": "stop"}], "usage": {"prompt_tokens": 22, "completion_tokens": 1, "total_tokens": 23}}"""
        , { content = "55"
          , model = "gpt-test"
          , usage = { inputTokens = 22, outputTokens = 1, cachedInputTokens = 0 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "anthropic message"
      , Anthropic.responseDecoder "claude-test"
      , ( """{"id": "msg-mock", "type": "message", "role": "assistant", "model": "claude-test", "content": [{"type": "text", "text": "web: primary source\\nweb: recent survey"}], "stop_reason": "end_turn", "usage": {"input_tokens": 14, "output_tokens": 6}}"""
        , { content = "web: primary source\nweb: recent survey"
          , model = "claude-test"
          , usage = { inputTokens = 14, outputTokens = 6, cachedInputTokens = 0 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "gemini generateContent"
      , Gemini.responseDecoder "gemini-test"
      , ( """{"candidates": [{"content": {"parts": [{"text": "1. gather sources on 'topic X'  2. draft  3. review"}], "role": "model"}, "finishReason": "STOP", "index": 0}], "usageMetadata": {"promptTokenCount": 16, "candidatesTokenCount": 10, "totalTokenCount": 26}, "modelVersion": "gemini-test"}"""
        , { content = "1. gather sources on 'topic X'  2. draft  3. review"
          , model = "gemini-test"
          , usage = { inputTokens = 16, outputTokens = 10, cachedInputTokens = 0 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "bedrock converse"
      , Converse.responseDecoder "test.converse-model"
      , ( """{"output": {"message": {"role": "assistant", "content": [{"text": "docs: internal design note"}]}}, "stopReason": "end_turn", "usage": {"inputTokens": 14, "outputTokens": 4, "totalTokens": 18}, "metrics": {"latencyMs": 1}}"""
        , { content = "docs: internal design note"
          , model = "test.converse-model"
          , usage = { inputTokens = 14, outputTokens = 4, cachedInputTokens = 0 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "cohere v2 chat"
      , Cohere.responseDecoder "command-test"
      , ( """{"id": "chat-mock", "message": {"role": "assistant", "content": [{"type": "text", "text": "72"}]}, "finish_reason": "COMPLETE", "usage": {"billed_units": {"input_tokens": 22, "output_tokens": 1}, "tokens": {"input_tokens": 22, "output_tokens": 1}}}"""
        , { content = "72"
          , model = "command-test"
          , usage = { inputTokens = 22, outputTokens = 1, cachedInputTokens = 0 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "watsonx text chat"
      , Watsonx.responseDecoder "granite-test"
      , ( """{"id": "chat-mock", "model_id": "granite-test", "choices": [{"index": 0, "message": {"role": "assistant", "content": "Draft v1: a synthesis of the findings."}, "finish_reason": "stop"}], "usage": {"prompt_tokens": 14, "completion_tokens": 7, "total_tokens": 21}, "created": 0}"""
        , { content = "Draft v1: a synthesis of the findings."
          , model = "granite-test"
          , usage = { inputTokens = 14, outputTokens = 7, cachedInputTokens = 0 }
          , finishReason = Types.Stop
          }
        )
      )
    ]



-- ERROR SCHEMA GOLDENS -----------------------------------------------------------


{-| Creates a test, called `name`, that passes only if `parse` reduces `body` to
the message `"simulated LLM outage"`.
-}
errorTest : ( String, String -> String, String ) -> Test
errorTest ( name, parse, body ) =
    test name <|
        \_ ->
            parse body |> Expect.equal "simulated LLM outage"


{-| The error goldens, one for each codec including the mock: a test name, the
codec's `errorMessage`, and an error body in that codec's shape whose message is
`"simulated LLM outage"`.
-}
errorSamples : List ( String, String -> String, String )
errorSamples =
    [ ( "openai error envelope"
      , Compat.errorMessage
      , """{"error": {"message": "simulated LLM outage", "type": "server_error", "code": null}}"""
      )
    , ( "anthropic error envelope"
      , Anthropic.errorMessage
      , """{"type": "error", "error": {"type": "api_error", "message": "simulated LLM outage"}}"""
      )
    , ( "gemini error envelope"
      , Gemini.errorMessage
      , """{"error": {"code": 500, "message": "simulated LLM outage", "status": "INTERNAL"}}"""
      )
    , ( "bedrock error envelope"
      , Converse.errorMessage
      , """{"message": "simulated LLM outage"}"""
      )
    , ( "cohere error envelope"
      , Cohere.errorMessage
      , """{"message": "simulated LLM outage"}"""
      )
    , ( "watsonx error envelope"
      , Watsonx.errorMessage
      , """{"errors": [{"code": "server_error", "message": "simulated LLM outage"}], "trace": "mock"}"""
      )
    , ( "mock error envelope"
      , Mock.errorMessage
      , """{"error": "simulated LLM outage"}"""
      )
    ]



-- FINISH-REASON NORMALIZATION -----------------------------------------------------


{-| The finish-reason tests: bodies from the OpenAI, Anthropic, Gemini, Bedrock
Converse and Cohere codecs whose reason for stopping is something other than a
normal stop, each with the `FinishReason` it must decode to, and one reason no
codec knows, which must be kept as `Other`.
-}
finishReasonTests : List Test
finishReasonTests =
    let
        expectReason decoder json reason =
            \_ ->
                D.decodeString decoder json
                    |> Result.map .finishReason
                    |> Expect.equal (Ok reason)
    in
    [ test "openai length -> Length" <|
        expectReason (Compat.responseDecoder "m")
            """{"choices": [{"message": {"content": "x"}, "finish_reason": "length"}]}"""
            Types.Length
    , test "openai tool_calls -> ToolUse" <|
        expectReason (Compat.responseDecoder "m")
            """{"choices": [{"message": {"content": null}, "finish_reason": "tool_calls"}]}"""
            Types.ToolUse
    , test "anthropic max_tokens -> Length" <|
        expectReason (Anthropic.responseDecoder "m")
            """{"content": [{"type": "text", "text": "x"}], "stop_reason": "max_tokens"}"""
            Types.Length
    , test "gemini SAFETY -> Filtered" <|
        expectReason (Gemini.responseDecoder "m")
            """{"candidates": [{"content": {"parts": [{"text": "x"}]}, "finishReason": "SAFETY"}]}"""
            Types.Filtered
    , test "bedrock guardrail_intervened -> Filtered" <|
        expectReason (Converse.responseDecoder "m")
            """{"output": {"message": {"content": [{"text": "x"}]}}, "stopReason": "guardrail_intervened"}"""
            Types.Filtered
    , test "cohere MAX_TOKENS -> Length" <|
        expectReason (Cohere.responseDecoder "m")
            """{"message": {"content": [{"type": "text", "text": "x"}]}, "finish_reason": "MAX_TOKENS"}"""
            Types.Length
    , test "unknown reasons survive verbatim" <|
        expectReason (Compat.responseDecoder "m")
            """{"choices": [{"message": {"content": "x"}, "finish_reason": "flagged"}]}"""
            (Types.Other "flagged")
    ]



-- THE SEAL -----------------------------------------------------------------------


{-| The seal tests, of the operations that work on a sealed chat model: that
`withModel` changes the model name both in what `toString` reports and in a URL
that carries it, and that `capabilities` reports tool calling for `openai` but
not for `perplexity`.
-}
sealTests : List Test
sealTests =
    [ test "withModel re-seals with the new model in the identity" <|
        \_ ->
            Providers.anthropic (bc "claude-test")
                |> Api.withModel "claude-next"
                |> Api.toString
                |> Expect.equal "anthropic:claude-next"
    , test "withModel re-seals URL-embedded models too" <|
        \_ ->
            Providers.googleGenAi (bc "gemini-test")
                |> Api.withModel "gemini-next"
                |> Api.spec standardRequest
                |> .url
                |> Expect.equal
                    "https://generativelanguage.googleapis.com/v1beta/models/gemini-next:generateContent"
    , test "capabilities are the typed alternative to identity dispatch" <|
        \_ ->
            ( Api.capabilities (Providers.openAi (bc "gpt-test")) |> .toolCalling
            , Api.capabilities (Providers.perplexity (bc "sonar-test")) |> .toolCalling
            )
                |> Expect.equal ( True, False )
    ]
