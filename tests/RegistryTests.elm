module RegistryTests exposing (suite)

{-| These tests make sure that a `"provider:model"` string given to
`Ai.Registry.init` builds the chat model it names, or fails with a message that
says what to fix.

A provider key is the lowercase string naming a provider, such as `"openai"` or
`"google_vertexai"`, and a model name is what that provider calls one of its
models. `init` reads the provider key before the first colon and treats the rest
as the model name. Given no colon at all, it guesses the provider key from how
the model name begins, which is what `Ai.Registry.inferProvider` does. What each
provider needs to be built, such as an API key, a settings record or a gateway
URL, it takes from a `Secrets` record.

The tests establish five things. Every one of the 28 provider keys, the 27 real
providers and `"mock"`, resolves to a chat model that reports that key, given a
`Secrets` with everything set. With nothing set, each kind of missing setting
fails with its exact message, naming the `Secrets` field to set, and an unknown
key fails with a message naming it. The two providers that need no setting of
any kind, `ollama` and `mock`, resolve with nothing set. A model name containing
colons survives parsing whole. Every prefix `inferProvider` knows gives its
provider key, a name matching none gives `Nothing`, and `init` resolves a bare
model name through the same guess.

The `baseUrls` override is not exercised: every `Secrets` here leaves it empty.
Inference is tested only on lowercase names, although it ignores case.

-}

import Dict
import Expect
import Ai.ChatModel as Api
import Ai.Registry as Registry
import Test exposing (Test, describe, test)


{-| The provider keys that `fullSecrets` gives an API key in `Secrets.apiKeys`:
every key that requires one, plus `litellm`, which uses one when it is present
and works without. `azure_openai` and `azure_ai` need their settings records as
well as the key.

`mock` also uses an API key when one is present and works without, but it is
not listed here; it is among the keys that need none, in `allProviders`.

-}
keyedProviders : List String
keyedProviders =
    [ "openai"
    , "azure_openai"
    , "azure_ai"
    , "groq"
    , "fireworks"
    , "deepseek"
    , "xai"
    , "perplexity"
    , "openrouter"
    , "together"
    , "baseten"
    , "upstage"
    , "litellm"
    , "nvidia"
    , "meta"
    , "mistralai"
    , "huggingface"
    , "anthropic"
    , "google_genai"
    , "cohere"
    ]


{-| Every provider key `init` accepts: the keyed providers, then those that
need no API key. These are `ollama`, which takes none, `mock`, which uses one
when it is present but can be built without, the AWS Bedrock and Vertex AI
keys, and `ibm`.
-}
allProviders : List String
allProviders =
    keyedProviders
        ++ [ "ollama"
           , "anthropic_bedrock"
           , "google_anthropic_vertex"
           , "google_vertexai"
           , "bedrock_converse"
           , "bedrock"
           , "ibm"
           , "mock"
           ]


{-| A `Secrets` holding a placeholder value for every setting any provider
key needs, so that every key in `allProviders` can be built from it. Only
`baseUrls` is left empty, so every provider uses either its default endpoint or
the placeholder endpoint in its own settings: `bedrockGatewayUrl` for the three
Bedrock keys, `liteLlmBaseUrl` for `litellm`, `azureAi` for `azure_ai` and
`watsonx` for `ibm`.
-}
fullSecrets : Registry.Secrets
fullSecrets =
    { apiKeys = Dict.fromList (List.map (\p -> ( p, "test-key" )) keyedProviders)
    , baseUrls = Dict.empty
    , azureOpenAi = Just { resource = "res", deployment = "dep", apiVersion = "2024-06-01" }
    , azureAi = Just { endpoint = "https://e.services.ai.azure.com", apiVersion = "v" }
    , vertex = Just { accessToken = "t", project = "proj", location = "us-central1" }
    , watsonx =
        Just { baseUrl = "https://us-south.ml.cloud.ibm.com", projectId = "p", accessToken = "t" }
    , bedrockGatewayUrl = Just "https://gw.example"
    , liteLlmBaseUrl = Just "http://localhost:4000"
    }


{-| The registry tests: resolution of every provider key, the error for each
kind of missing setting, the providers that need no setting, model names with
colons, and provider inference.
-}
suite : Test
suite =
    describe "Registry"
        [ describe "every registry key resolves with full secrets"
            (List.map resolvesTest allProviders)
        , describe "missing secrets are named"
            [ errTest "openai:gpt-test" "missing api key for 'openai': set Secrets.apiKeys"
            , errTest "azure_openai:gpt-test" "missing Azure OpenAI settings: set Secrets.azureOpenAi"
            , errTest "azure_ai:m" "missing Azure AI settings: set Secrets.azureAi"
            , errTest "google_vertexai:gemini-test" "missing Vertex AI settings: set Secrets.vertex"
            , errTest "google_anthropic_vertex:claude-test" "missing Vertex AI settings: set Secrets.vertex"
            , errTest "bedrock_converse:amazon.m"
                "missing Bedrock signing-gateway url for 'bedrock_converse': set Secrets.bedrockGatewayUrl"
            , errTest "litellm:m" "missing LiteLLM proxy url: set Secrets.liteLlmBaseUrl"
            , errTest "ibm:granite-test" "missing watsonx settings: set Secrets.watsonx"
            , errTest "nope:m" "unknown provider 'nope'"
            ]
        , describe "credential-free providers resolve against empty secrets"
            [ test "ollama" <|
                \_ ->
                    Registry.init Registry.empty "ollama:local-test"
                        |> Result.map Api.toString
                        |> Expect.equal (Ok "ollama:local-test")
            , test "mock, at its default endpoint" <|
                \_ ->
                    Registry.init Registry.empty "mock:mock-llm-1"
                        |> Result.map
                            (Api.spec
                                { system = ""
                                , messages = []
                                , maxTokens = 1
                                , temperature = Nothing
                                , stopSequences = []
                                , idempotencyKey = Nothing
                                }
                                >> .url
                            )
                        |> Expect.equal (Ok "http://localhost:9000/v1/chat")
            ]
        , describe "model names containing colons survive parsing"
            [ test "openai:ft:gpt-test:custom" <|
                \_ ->
                    Registry.init fullSecrets "openai:ft:gpt-test:custom"
                        |> Result.map Api.toString
                        |> Expect.equal (Ok "openai:ft:gpt-test:custom")
            ]
        , describe "provider inference (mirrors langchain)"
            (List.map inferTest inferCases
                ++ [ test "bare model resolves through inference" <|
                        \_ ->
                            Registry.init fullSecrets "claude-sonnet-test"
                                |> Result.map Api.toString
                                |> Expect.equal (Ok "anthropic:claude-sonnet-test")
                   , test "uninferrable bare model errors" <|
                        \_ ->
                            Registry.init fullSecrets "mystery-model"
                                |> Expect.err
                   ]
            )
        ]


{-| Creates a test that `provider`, given with a model name and `fullSecrets`,
resolves to a chat model whose identity reports `provider` as its key.
-}
resolvesTest : String -> Test
resolvesTest provider =
    test provider <|
        \_ ->
            Registry.init fullSecrets (provider ++ ":test-model")
                |> Result.map (Api.identity >> .provider)
                |> Expect.equal (Ok provider)


{-| Creates a test that the model specification `spec`, resolved against
`Registry.empty`, fails with exactly the message `expected`.
-}
errTest : String -> String -> Test
errTest spec expected =
    test spec <|
        \_ ->
            Registry.init Registry.empty spec
                |> Expect.equal (Err expected)


{-| Creates a test that `inferProvider` guesses `expected` as the provider key
for the bare model name `model`.
-}
inferTest : ( String, Maybe String ) -> Test
inferTest ( model, expected ) =
    test ("infer " ++ model) <|
        \_ ->
            Registry.inferProvider model |> Expect.equal expected


{-| Bare model names paired with the provider key `inferProvider` should guess
for each. Every prefix it recognises appears once, and the last name matches
none of them.
-}
inferCases : List ( String, Maybe String )
inferCases =
    [ ( "gpt-4o", Just "openai" )
    , ( "o1-mini", Just "openai" )
    , ( "o3", Just "openai" )
    , ( "chatgpt-4o-latest", Just "openai" )
    , ( "text-davinci-003", Just "openai" )
    , ( "claude-sonnet-4-5", Just "anthropic" )
    , ( "command-r-plus", Just "cohere" )
    , ( "accounts/fireworks/models/llama", Just "fireworks" )
    , ( "gemini-2.5-pro", Just "google_vertexai" )
    , ( "amazon.titan-text", Just "bedrock" )
    , ( "anthropic.claude-3-sonnet", Just "bedrock" )
    , ( "meta.llama3-70b", Just "bedrock" )
    , ( "mistral-large", Just "mistralai" )
    , ( "mixtral-8x7b", Just "mistralai" )
    , ( "deepseek-chat", Just "deepseek" )
    , ( "grok-4", Just "xai" )
    , ( "sonar-pro", Just "perplexity" )
    , ( "solar-pro", Just "upstage" )
    , ( "mystery-model", Nothing )
    ]
