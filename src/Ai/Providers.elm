module Ai.Providers exposing
    ( BearerConfig
    , openAi, azureOpenAi, azureAi, groq, fireworks, deepSeek, xai, perplexity
    , openRouter, together, baseten, upstage, liteLlm, nvidia, meta, mistralAi
    , ollama, huggingFace
    , anthropic, anthropicBedrock, googleAnthropicVertex
    , googleGenAi, googleVertexAi
    , bedrockConverse, bedrock
    , cohere, ibm
    )

{-| Every provider this package can talk to has a constructor here, which builds
a chat model for it from the caller's credentials and a model name.

A provider is a service that runs models and answers chat requests over HTTP.
Each is named by a provider key, a lowercase string such as `"openai"` or
`"google_vertexai"`, and there are 27 of them, one per constructor. The same
service reached two ways counts as two providers: Claude through Anthropic's
own API is `"anthropic"`, and Claude on AWS Bedrock is `"anthropic_bedrock"`.
Every constructor returns the same `ChatModel` type, and the chat model's
`identity` reports the constructor's provider key. The constructor names follow
the keys, so `deepSeek` is `"deepseek"` and `googleGenAi` is `"google_genai"`.

A constructor knows everything about a provider that is the same for every
account: its default endpoint, how the credential travels, which wire format it
speaks and what it supports. The caller supplies the rest, which is why the
configuration records differ from one constructor to the next. The providers
that need nothing but an API key and a model name share `BearerConfig`.

A wire format is the JSON a provider's endpoint accepts and returns. Providers
are grouped into families by wire format, labelled A to E below, and each
family has a codec module that translates between its format and the
provider-neutral types in `Ai.Types`. So the constructors here are thin: each
chooses its family's codec and gives it the right configuration.

A base-URL override is an optional `baseUrl` field. `Nothing` means the
provider's public default endpoint and `Just` sends requests somewhere else,
such as a proxy or a local test server. For most providers the default is a
fixed string in this module. For `azureOpenAi` it is built from the
configuration's `resource`, and for `googleAnthropicVertex` and `googleVertexAi`
from its `location`.
The override replaces the default whole and the codec appends its own path to
it, so an override takes the same form as the default it replaces. Six
constructors have no default endpoint and take a required one instead: `azureAi`
as `endpoint`, `liteLlm` and `ibm` as `baseUrl`, and the three AWS Bedrock
constructors as `gatewayUrl`.

AWS requires every Bedrock request to carry a SigV4 signature, which this
package does not compute. The three Bedrock constructors, `anthropicBedrock`,
`bedrockConverse` and `bedrock`, therefore take a `gatewayUrl` and send no
credentials at all. Whatever listens at that URL must sign each request and
forward it to AWS.

Credentials are plain strings, fixed when the chat model is built. Nothing here
obtains or refreshes a token, so when an access token expires the remedy is to
build a new chat model with a new one.

The capabilities a chat model reports describe what the provider supports, and
they are fixed per provider key, not per model name. They say nothing about what
this package can send, which is text only. This module chooses the capabilities
of the Family A providers; for every other family the codec fixes them.

@docs BearerConfig


# The OpenAI-compatible providers (Family A)

Eighteen providers speak OpenAI's Chat Completions format and differ only in
endpoint, in how the credential travels, in the name of the token-limit field
and in the capabilities they report. Those differences are gathered into a
profile: the provider key, base URL, chat path, credential, extra headers,
token-limit field name and capabilities. Each constructor here builds a profile
and hands it to `Ai.OpenAiCompat`, which does the rest. `openAi`, `azureOpenAi`
and `azureAi` report tool calling, vision and structured output; `perplexity`
reports none of the three; the rest report tool calling only.

@docs openAi, azureOpenAi, azureAi, groq, fireworks, deepSeek, xai, perplexity
@docs openRouter, together, baseten, upstage, liteLlm, nvidia, meta, mistralAi
@docs ollama, huggingFace


# Anthropic Messages (Family B)

These three constructors reach Claude through Anthropic's own API, AWS Bedrock
and Google Vertex AI, and all use the codec in `Ai.Anthropic`. They send the
same Messages body except for its first field. The direct route names the model
there, while Bedrock and Vertex put the model name in the URL and use that field
for the format version, `anthropic_version`.

@docs anthropic, anthropicBedrock, googleAnthropicVertex


# Gemini generateContent (Family C)

These two constructors reach Gemini through Google's Generative Language API
and through Google Vertex AI. Both send the same `generateContent` body, using
the codec in `Ai.Gemini`, and differ only in endpoint and credential.

@docs googleGenAi, googleVertexAi


# Bedrock Converse (Family D)

These two constructors reach models on AWS Bedrock through its Converse
format, using the codec in `Ai.BedrockConverse`. They send identical requests
and differ only in the provider key they report.

@docs bedrockConverse, bedrock


# One-offs (Family E)

These two constructors reach Cohere and IBM watsonx.ai, whose formats are
unrelated to each other and to every family above, so each has a codec of its
own: `Ai.Cohere` and `Ai.Watsonx`.

@docs cohere, ibm

-}

import Ai.Anthropic as Anthropic
import Ai.ChatModel exposing (ChatModel)
import Ai.BedrockConverse as Converse
import Ai.Cohere as CohereCodec
import Ai.Gemini as Gemini
import Ai.OpenAiCompat as Compat
import Ai.Types as Types exposing (Capabilities)
import Ai.Watsonx as WatsonxCodec


{-| The configuration for a provider that needs only an API key and a model
name, with an optional base-URL override.

`apiKey` travels however the provider expects it. For most providers that is
an `Authorization: Bearer` header, but `anthropic` sends it as `X-Api-Key` and
`googleGenAi` as `X-Goog-Api-Key`.

-}
type alias BearerConfig =
    { apiKey : String
    , model : String
    , baseUrl : Maybe String
    }



-- CAPABILITY PRESETS ---------------------------------------------------------


{-| The capabilities of a provider that supports tool calling, vision,
structured output and a system prompt.
-}
fullCaps : Capabilities
fullCaps =
    { toolCalling = True, vision = True, structuredOutput = True, systemPrompt = True }


{-| The capabilities of a provider that supports tool calling and a system
prompt, but not vision or structured output.
-}
toolCaps : Capabilities
toolCaps =
    let
        base =
            Types.chatOnly
    in
    { base | toolCalling = True }



-- FAMILY A: THE OPENAI-COMPATIBLE FLEET --------------------------------------


{-| Builds a Family A chat model for a provider configured by a `BearerConfig`.

`provider` is the provider key, and `defaultBaseUrl` is the endpoint used when
the configuration has no override. The API key is sent as an
`Authorization: Bearer` header, and the token limit as `max_tokens`.

-}
bearer : String -> String -> Capabilities -> BearerConfig -> ChatModel
bearer provider defaultBaseUrl capabilities config =
    Compat.chatModel
        { provider = provider
        , baseUrl = Maybe.withDefault defaultBaseUrl config.baseUrl
        , chatPath = "/chat/completions"
        , auth = Compat.Bearer config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = capabilities
        }
        config.model


{-| Creates a chat model for OpenAI's own API, `https://api.openai.com/v1` by
default.

It sends the token limit as `max_completion_tokens`, where every other
OpenAI-compatible provider here sends `max_tokens`.

-}
openAi : BearerConfig -> ChatModel
openAi config =
    Compat.chatModel
        { provider = "openai"
        , baseUrl = Maybe.withDefault "https://api.openai.com/v1" config.baseUrl
        , chatPath = "/chat/completions"
        , auth = Compat.Bearer config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_completion_tokens"
        , capabilities = fullCaps
        }
        config.model


{-| Creates a chat model for one deployment on Azure OpenAI.

Requests go to
`https://{resource}.openai.azure.com/openai/deployments/{deployment}/chat/completions`,
with `apiVersion` as the `api-version` query parameter and the key in an
`api-key` header. A `baseUrl` override replaces the
`https://{resource}.openai.azure.com` part.

The request is addressed to the deployment, not to `model`. `model` is sent in
the body and reported as the chat model's model name, but it does not choose
the deployment, so changing it with `withModel` leaves the requests going to
the same deployment.

-}
azureOpenAi :
    { resource : String
    , deployment : String
    , apiVersion : String
    , apiKey : String
    , model : String
    , baseUrl : Maybe String
    }
    -> ChatModel
azureOpenAi config =
    Compat.chatModel
        { provider = "azure_openai"
        , baseUrl =
            Maybe.withDefault
                ("https://" ++ config.resource ++ ".openai.azure.com")
                config.baseUrl
        , chatPath =
            "/openai/deployments/"
                ++ config.deployment
                ++ "/chat/completions?api-version="
                ++ config.apiVersion
        , auth = Compat.Header "api-key" config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = fullCaps
        }
        config.model


{-| Creates a chat model for an Azure AI Foundry model-inference endpoint, such
as `https://{resource}.services.ai.azure.com`.

There is no default endpoint. Requests go to `/models/chat/completions` under
`endpoint`, with `apiVersion` as the `api-version` query parameter and the key
in an `api-key` header.

-}
azureAi :
    { endpoint : String
    , apiVersion : String
    , apiKey : String
    , model : String
    }
    -> ChatModel
azureAi config =
    Compat.chatModel
        { provider = "azure_ai"
        , baseUrl = config.endpoint
        , chatPath = "/models/chat/completions?api-version=" ++ config.apiVersion
        , auth = Compat.Header "api-key" config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = fullCaps
        }
        config.model


{-| Creates a chat model for Groq, `https://api.groq.com/openai/v1` by default.
-}
groq : BearerConfig -> ChatModel
groq =
    bearer "groq" "https://api.groq.com/openai/v1" toolCaps


{-| Creates a chat model for Fireworks AI,
`https://api.fireworks.ai/inference/v1` by default.
-}
fireworks : BearerConfig -> ChatModel
fireworks =
    bearer "fireworks" "https://api.fireworks.ai/inference/v1" toolCaps


{-| Creates a chat model for DeepSeek, `https://api.deepseek.com/v1` by default.
-}
deepSeek : BearerConfig -> ChatModel
deepSeek =
    bearer "deepseek" "https://api.deepseek.com/v1" toolCaps


{-| Creates a chat model for xAI, `https://api.x.ai/v1` by default.
-}
xai : BearerConfig -> ChatModel
xai =
    bearer "xai" "https://api.x.ai/v1" toolCaps


{-| Creates a chat model for Perplexity, `https://api.perplexity.ai` by default.
It is the one OpenAI-compatible provider here that reports no tool calling.
-}
perplexity : BearerConfig -> ChatModel
perplexity =
    bearer "perplexity" "https://api.perplexity.ai" Types.chatOnly


{-| Creates a chat model for OpenRouter, `https://openrouter.ai/api/v1` by
default.
-}
openRouter : BearerConfig -> ChatModel
openRouter =
    bearer "openrouter" "https://openrouter.ai/api/v1" toolCaps


{-| Creates a chat model for Together AI, `https://api.together.xyz/v1` by
default.
-}
together : BearerConfig -> ChatModel
together =
    bearer "together" "https://api.together.xyz/v1" toolCaps


{-| Creates a chat model for Baseten, `https://inference.baseten.co/v1` by
default.
-}
baseten : BearerConfig -> ChatModel
baseten =
    bearer "baseten" "https://inference.baseten.co/v1" toolCaps


{-| Creates a chat model for Upstage, `https://api.upstage.ai/v1` by default.
-}
upstage : BearerConfig -> ChatModel
upstage =
    bearer "upstage" "https://api.upstage.ai/v1" toolCaps


{-| Creates a chat model for a LiteLLM proxy at `baseUrl`. LiteLLM is itself an
OpenAI-compatible gateway, so it is reached like any other Family A provider.

There is no default endpoint. With `Just` a key, the key is sent as an
`Authorization: Bearer` header; with `Nothing`, no credential is sent.

-}
liteLlm : { baseUrl : String, apiKey : Maybe String, model : String } -> ChatModel
liteLlm config =
    Compat.chatModel
        { provider = "litellm"
        , baseUrl = config.baseUrl
        , chatPath = "/chat/completions"
        , auth =
            case config.apiKey of
                Just key ->
                    Compat.Bearer key

                Nothing ->
                    Compat.NoAuth
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = toolCaps
        }
        config.model


{-| Creates a chat model for NVIDIA NIM, `https://integrate.api.nvidia.com/v1`
by default.
-}
nvidia : BearerConfig -> ChatModel
nvidia =
    bearer "nvidia" "https://integrate.api.nvidia.com/v1" toolCaps


{-| Creates a chat model for Meta's Llama API through its OpenAI-compatible
endpoint, `https://api.llama.com/compat/v1` by default.
-}
meta : BearerConfig -> ChatModel
meta =
    bearer "meta" "https://api.llama.com/compat/v1" toolCaps


{-| Creates a chat model for Mistral, `https://api.mistral.ai/v1` by default.
-}
mistralAi : BearerConfig -> ChatModel
mistralAi =
    bearer "mistralai" "https://api.mistral.ai/v1" toolCaps


{-| Creates a chat model for an Ollama server through its OpenAI-compatible
endpoint, `http://localhost:11434/v1` by default. No credential is sent, and
there is no field to give one.
-}
ollama : { model : String, baseUrl : Maybe String } -> ChatModel
ollama config =
    Compat.chatModel
        { provider = "ollama"
        , baseUrl = Maybe.withDefault "http://localhost:11434/v1" config.baseUrl
        , chatPath = "/chat/completions"
        , auth = Compat.NoAuth
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = toolCaps
        }
        config.model


{-| Creates a chat model for Hugging Face's inference providers through the
Hugging Face router's OpenAI-compatible endpoint,
`https://router.huggingface.co/v1` by default.
-}
huggingFace : BearerConfig -> ChatModel
huggingFace =
    bearer "huggingface" "https://router.huggingface.co/v1" toolCaps



-- FAMILY B: ANTHROPIC MESSAGES ------------------------------------------------


{-| Creates a chat model for Claude through Anthropic's own API,
`https://api.anthropic.com` by default. The API key is sent as `X-Api-Key`.
-}
anthropic : BearerConfig -> ChatModel
anthropic config =
    Anthropic.chatModel
        (Anthropic.Direct
            { baseUrl = Maybe.withDefault "https://api.anthropic.com" config.baseUrl
            , apiKey = config.apiKey
            }
        )
        config.model


{-| Creates a chat model for Claude on AWS Bedrock, sending unsigned requests to
the signing gateway at `gatewayUrl`.
-}
anthropicBedrock : { gatewayUrl : String, model : String } -> ChatModel
anthropicBedrock config =
    Anthropic.chatModel (Anthropic.Bedrock { gatewayUrl = config.gatewayUrl }) config.model


{-| Creates a chat model for Claude on Google Vertex AI, in the Google Cloud
`project` and `location` given.

`accessToken` is an OAuth access token, sent as an `Authorization: Bearer`
header. The default endpoint is `https://{location}-aiplatform.googleapis.com`.

-}
googleAnthropicVertex :
    { accessToken : String
    , project : String
    , location : String
    , model : String
    , baseUrl : Maybe String
    }
    -> ChatModel
googleAnthropicVertex config =
    Anthropic.chatModel
        (Anthropic.Vertex
            { baseUrl = vertexBaseUrl config.location config.baseUrl
            , accessToken = config.accessToken
            , project = config.project
            , location = config.location
            }
        )
        config.model



-- FAMILY C: GEMINI GENERATECONTENT --------------------------------------------


{-| Creates a chat model for Gemini through Google's Generative Language API,
`https://generativelanguage.googleapis.com` by default. The API key is sent as
`X-Goog-Api-Key`, not as a bearer token.
-}
googleGenAi : BearerConfig -> ChatModel
googleGenAi config =
    Gemini.chatModel
        (Gemini.GenAi
            { baseUrl = Maybe.withDefault "https://generativelanguage.googleapis.com" config.baseUrl
            , apiKey = config.apiKey
            }
        )
        config.model


{-| Creates a chat model for Gemini on Google Vertex AI, in the Google Cloud
`project` and `location` given.

`accessToken` is an OAuth access token, sent as an `Authorization: Bearer`
header. The default endpoint is `https://{location}-aiplatform.googleapis.com`.

-}
googleVertexAi :
    { accessToken : String
    , project : String
    , location : String
    , model : String
    , baseUrl : Maybe String
    }
    -> ChatModel
googleVertexAi config =
    Gemini.chatModel
        (Gemini.Vertex
            { baseUrl = vertexBaseUrl config.location config.baseUrl
            , accessToken = config.accessToken
            , project = config.project
            , location = config.location
            }
        )
        config.model


{-| Returns `override` when there is one, and otherwise the Vertex AI endpoint
for `location`, `https://{location}-aiplatform.googleapis.com`.
-}
vertexBaseUrl : String -> Maybe String -> String
vertexBaseUrl location override =
    Maybe.withDefault ("https://" ++ location ++ "-aiplatform.googleapis.com") override



-- FAMILY D: BEDROCK CONVERSE ---------------------------------------------------


{-| Creates a chat model for a model on AWS Bedrock through the Converse API,
sending unsigned requests to the signing gateway at `gatewayUrl`. It reports
the provider key `"bedrock_converse"`.
-}
bedrockConverse : { gatewayUrl : String, model : String } -> ChatModel
bedrockConverse config =
    Converse.chatModel
        { gatewayUrl = config.gatewayUrl, providerKey = "bedrock_converse" }
        config.model


{-| Creates the same chat model as `bedrockConverse`, sending identical requests,
except that it reports the provider key `"bedrock"`.
-}
bedrock : { gatewayUrl : String, model : String } -> ChatModel
bedrock config =
    Converse.chatModel
        { gatewayUrl = config.gatewayUrl, providerKey = "bedrock" }
        config.model



-- FAMILY E: ONE-OFFS -------------------------------------------------------------


{-| Creates a chat model for Cohere's v2 chat API, `https://api.cohere.com` by
default. The API key is sent as an `Authorization: Bearer` header.
-}
cohere : BearerConfig -> ChatModel
cohere config =
    CohereCodec.chatModel
        { baseUrl = Maybe.withDefault "https://api.cohere.com" config.baseUrl
        , apiKey = config.apiKey
        }
        config.model


{-| Creates a chat model for IBM watsonx.ai at `baseUrl`, for which there is no
default.

`accessToken` is an IBM Cloud IAM token, sent as an `Authorization: Bearer`
header, and `projectId` is the watsonx project every request names. `version`
is the date of the API version to use, sent as a query parameter, and is
`"2024-05-31"` when `Nothing`.

-}
ibm :
    { baseUrl : String
    , accessToken : String
    , projectId : String
    , model : String
    , version : Maybe String
    }
    -> ChatModel
ibm config =
    WatsonxCodec.chatModel
        { baseUrl = config.baseUrl
        , accessToken = config.accessToken
        , projectId = config.projectId
        , version = Maybe.withDefault "2024-05-31" config.version
        }
        config.model
