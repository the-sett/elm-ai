module Ai.Registry exposing
    ( Secrets, empty
    , init, inferProvider
    )

{-| Chooses a chat model from a string at run time, so that which provider and
model to use can come from configuration, a command line, or a string that
`ChatModel.toString` produced earlier, rather than from a constructor call
written into the code.

The string is a model specification of the form `"provider:model"`: a provider
key, a colon, and a model name. A provider key is the lowercase name this
package gives one way of reaching a provider, such as `"openai"`, `"groq"` or
`"anthropic_bedrock"`. There is one for each constructor in `Ai.Providers`,
plus `"mock"` for `Ai.Mock`. The model name is whatever the provider calls the
model. Everything before the first colon is the provider key and everything
after it, colons included, is the model name. A specification with no colon at
all is a bare model name, and its provider key is guessed from how the name
begins.

    Registry.init secrets "anthropic:claude-sonnet-4-5"
    Registry.init secrets "gpt-5.2" -- provider key inferred as "openai"

A string does not carry credentials or endpoints, so `init` also takes a
`Secrets` record holding everything any provider might need. Each provider
reads only its own part of it, and a provider whose part is missing gives an
`Err` that names the `Secrets` field to set.

This is the only module that chooses an implementation from a provider key.
Most of it is one `case` over the provider keys, each branch gathering that
provider's settings from `Secrets` and calling its constructor.

@docs Secrets, empty

Turning a specification into a chat model:

@docs init, inferProvider

-}

import Dict exposing (Dict)
import Ai.ChatModel exposing (ChatModel)
import Ai.Mock as Mock
import Ai.Providers as Providers


{-| The credentials and settings `init` may need to build a chat model for any
provider key. Every field is optional, and a provider uses only the fields that
concern it.

`apiKeys` maps a provider key to that provider's API key. `azure_openai` and
`azure_ai` need a key here as well as their settings records; `litellm` and
`mock` use one if it is present and work without.

`baseUrls` maps a provider key to an endpoint that replaces the provider's
default. It is ignored for `azure_ai`, `litellm` and `ibm`, whose endpoints come
from `azureAi`, `liteLlmBaseUrl` and `watsonx`.

`vertex` serves both Vertex AI keys, `google_vertexai` and
`google_anthropic_vertex`. `watsonx` serves the key `ibm`. The access tokens in
both are used as given and never refreshed, so a new token means calling `init`
again.

`bedrockGatewayUrl` serves all three AWS Bedrock keys, `anthropic_bedrock`,
`bedrock_converse` and `bedrock`. A Bedrock chat model sends no credentials;
it sends each request to this URL, and whatever listens there must sign it for
AWS and forward it. A `baseUrls` entry for one of these keys takes precedence
over it.

`liteLlmBaseUrl` is the address of the LiteLLM proxy, and `litellm` cannot be
built without it.

-}
type alias Secrets =
    { apiKeys : Dict String String
    , baseUrls : Dict String String
    , azureOpenAi : Maybe { resource : String, deployment : String, apiVersion : String }
    , azureAi : Maybe { endpoint : String, apiVersion : String }
    , vertex : Maybe { accessToken : String, project : String, location : String }
    , watsonx : Maybe { baseUrl : String, projectId : String, accessToken : String }
    , bedrockGatewayUrl : Maybe String
    , liteLlmBaseUrl : Maybe String
    }


{-| A `Secrets` with nothing set. Against it `init` can build only `"mock:…"` and
`"ollama:…"` chat models, because `mock` and `ollama` are the only provider keys
that need no setting of any kind, and each uses its default endpoint.
-}
empty : Secrets
empty =
    { apiKeys = Dict.empty
    , baseUrls = Dict.empty
    , azureOpenAi = Nothing
    , azureAi = Nothing
    , vertex = Nothing
    , watsonx = Nothing
    , bedrockGatewayUrl = Nothing
    , liteLlmBaseUrl = Nothing
    }


{-| Builds the chat model a model specification names, taking whatever its
provider needs from `secrets`.

The `Err` message says what is wrong: a bare model name from which no provider
key can be inferred, a provider key that is not one of the known ones, or a
setting the provider needs that `secrets` does not have, naming the field to
set. Provider keys are matched exactly, so they must be lowercase.

A model name that itself contains a colon must be given with its provider key,
because a bare name with a colon in it is read as a provider key and a model
name.

-}
init : Secrets -> String -> Result String ChatModel
init secrets spec =
    parse spec
        |> Result.andThen
            (\( provider, model ) -> construct secrets provider model)


{-| Splits a model specification into its provider key and model name,
inferring the provider key when the specification is a bare model name.
-}
parse : String -> Result String ( String, String )
parse spec =
    case String.split ":" spec of
        [ bare ] ->
            case inferProvider bare of
                Just provider ->
                    Ok ( provider, bare )

                Nothing ->
                    Err
                        ("cannot infer a provider from model '"
                            ++ bare
                            ++ "'; use the 'provider:model' form"
                        )

        provider :: rest ->
            Ok ( provider, String.join ":" rest )

        -- Unreachable: String.split never returns an empty list, so an empty
        -- specification is a bare model name and fails inference above.
        [] ->
            Err "empty model specification"


{-| Guesses the provider key for a bare model name from how the name begins,
ignoring case, or returns `Nothing` when no known beginning matches.

  - `gpt-`, `o1`, `o3`, `chatgpt` or `text-davinci` gives `openai`.
  - `claude` gives `anthropic`.
  - `command` gives `cohere`.
  - `accounts/fireworks` gives `fireworks`.
  - `gemini` gives `google_vertexai`.
  - `amazon.`, `anthropic.` or `meta.` gives `bedrock`.
  - `mistral` or `mixtral` gives `mistralai`.
  - `deepseek` gives `deepseek`.
  - `grok` gives `xai`.
  - `sonar` gives `perplexity`.
  - `solar` gives `upstage`.

A guess settles which settings `init` then needs. A `gemini` name is built for
Vertex AI and so needs `Secrets.vertex`, not an API key, and a `claude` name is
built for Anthropic directly, not for Bedrock or Vertex.

-}
inferProvider : String -> Maybe String
inferProvider model =
    let
        lower =
            String.toLower model

        prefixed prefixes =
            List.any (\p -> String.startsWith p lower) prefixes
    in
    if prefixed [ "gpt-", "o1", "o3", "chatgpt", "text-davinci" ] then
        Just "openai"

    else if prefixed [ "claude" ] then
        Just "anthropic"

    else if prefixed [ "command" ] then
        Just "cohere"

    else if prefixed [ "accounts/fireworks" ] then
        Just "fireworks"

    else if prefixed [ "gemini" ] then
        Just "google_vertexai"

    else if prefixed [ "amazon.", "anthropic.", "meta." ] then
        Just "bedrock"

    else if prefixed [ "mistral", "mixtral" ] then
        Just "mistralai"

    else if prefixed [ "deepseek" ] then
        Just "deepseek"

    else if prefixed [ "grok" ] then
        Just "xai"

    else if prefixed [ "sonar" ] then
        Just "perplexity"

    else if prefixed [ "solar" ] then
        Just "upstage"

    else
        Nothing



-- CONSTRUCTION ----------------------------------------------------------------


{-| Builds the chat model for provider key `provider` and model name `model`
from `secrets`, or returns an error naming the unknown provider key or the
`Secrets` field that must be set.

Most providers need only an API key, and go through `withKey`, which also
passes on any `baseUrls` entry for the key.

-}
construct : Secrets -> String -> String -> Result String ChatModel
construct secrets provider model =
    let
        override =
            Dict.get provider secrets.baseUrls

        withKey make =
            case Dict.get provider secrets.apiKeys of
                Just apiKey ->
                    Ok (make { apiKey = apiKey, model = model, baseUrl = override })

                Nothing ->
                    Err ("missing api key for '" ++ provider ++ "': set Secrets.apiKeys")
    in
    case provider of
        "mock" ->
            Ok
                (Mock.chatModel
                    { baseUrl = Maybe.withDefault "http://localhost:9000" override
                    , apiKey = Dict.get provider secrets.apiKeys
                    , model = model
                    }
                )

        "openai" ->
            withKey Providers.openAi

        "azure_openai" ->
            case ( secrets.azureOpenAi, Dict.get provider secrets.apiKeys ) of
                ( Just azure, Just apiKey ) ->
                    Ok
                        (Providers.azureOpenAi
                            { resource = azure.resource
                            , deployment = azure.deployment
                            , apiVersion = azure.apiVersion
                            , apiKey = apiKey
                            , model = model
                            , baseUrl = override
                            }
                        )

                ( Nothing, _ ) ->
                    Err "missing Azure OpenAI settings: set Secrets.azureOpenAi"

                ( _, Nothing ) ->
                    Err "missing api key for 'azure_openai': set Secrets.apiKeys"

        "azure_ai" ->
            case ( secrets.azureAi, Dict.get provider secrets.apiKeys ) of
                ( Just azure, Just apiKey ) ->
                    Ok
                        (Providers.azureAi
                            { endpoint = azure.endpoint
                            , apiVersion = azure.apiVersion
                            , apiKey = apiKey
                            , model = model
                            }
                        )

                ( Nothing, _ ) ->
                    Err "missing Azure AI settings: set Secrets.azureAi"

                ( _, Nothing ) ->
                    Err "missing api key for 'azure_ai': set Secrets.apiKeys"

        "groq" ->
            withKey Providers.groq

        "fireworks" ->
            withKey Providers.fireworks

        "deepseek" ->
            withKey Providers.deepSeek

        "xai" ->
            withKey Providers.xai

        "perplexity" ->
            withKey Providers.perplexity

        "openrouter" ->
            withKey Providers.openRouter

        "together" ->
            withKey Providers.together

        "baseten" ->
            withKey Providers.baseten

        "upstage" ->
            withKey Providers.upstage

        "litellm" ->
            case secrets.liteLlmBaseUrl of
                Just baseUrl ->
                    Ok
                        (Providers.liteLlm
                            { baseUrl = baseUrl
                            , apiKey = Dict.get provider secrets.apiKeys
                            , model = model
                            }
                        )

                Nothing ->
                    Err "missing LiteLLM proxy url: set Secrets.liteLlmBaseUrl"

        "nvidia" ->
            withKey Providers.nvidia

        "meta" ->
            withKey Providers.meta

        "mistralai" ->
            withKey Providers.mistralAi

        "ollama" ->
            Ok (Providers.ollama { model = model, baseUrl = override })

        "huggingface" ->
            withKey Providers.huggingFace

        "anthropic" ->
            withKey Providers.anthropic

        "anthropic_bedrock" ->
            withGateway secrets "anthropic_bedrock" model Providers.anthropicBedrock

        "google_anthropic_vertex" ->
            withVertex secrets model override Providers.googleAnthropicVertex

        "google_genai" ->
            withKey Providers.googleGenAi

        "google_vertexai" ->
            withVertex secrets model override Providers.googleVertexAi

        "bedrock_converse" ->
            withGateway secrets "bedrock_converse" model Providers.bedrockConverse

        "bedrock" ->
            withGateway secrets "bedrock" model Providers.bedrock

        "cohere" ->
            withKey Providers.cohere

        "ibm" ->
            case secrets.watsonx of
                Just w ->
                    Ok
                        (Providers.ibm
                            { baseUrl = w.baseUrl
                            , accessToken = w.accessToken
                            , projectId = w.projectId
                            , model = model
                            , version = Nothing
                            }
                        )

                Nothing ->
                    Err "missing watsonx settings: set Secrets.watsonx"

        unknown ->
            Err ("unknown provider '" ++ unknown ++ "'")


{-| Builds an AWS Bedrock chat model with `make`, pointed at the signing
gateway given for `provider` in `baseUrls`, or failing that at
`bedrockGatewayUrl`, or returns an error when neither is set.
-}
withGateway :
    Secrets
    -> String
    -> String
    -> ({ gatewayUrl : String, model : String } -> ChatModel)
    -> Result String ChatModel
withGateway secrets provider model make =
    case
        Dict.get provider secrets.baseUrls
            |> maybeOr secrets.bedrockGatewayUrl
    of
        Just gatewayUrl ->
            Ok (make { gatewayUrl = gatewayUrl, model = model })

        Nothing ->
            Err
                ("missing Bedrock signing-gateway url for '"
                    ++ provider
                    ++ "': set Secrets.bedrockGatewayUrl"
                )


{-| Builds a Vertex AI chat model with `make` from `Secrets.vertex`, with
`override` as its base-URL override, or returns an error when `Secrets.vertex`
is not set.
-}
withVertex :
    Secrets
    -> String
    -> Maybe String
    ->
        ({ accessToken : String, project : String, location : String, model : String, baseUrl : Maybe String }
         -> ChatModel
        )
    -> Result String ChatModel
withVertex secrets model override make =
    case secrets.vertex of
        Just v ->
            Ok
                (make
                    { accessToken = v.accessToken
                    , project = v.project
                    , location = v.location
                    , model = model
                    , baseUrl = override
                    }
                )

        Nothing ->
            Err "missing Vertex AI settings: set Secrets.vertex"


{-| Returns `preferred` if it holds a value, and `fallback` otherwise.
-}
maybeOr : Maybe a -> Maybe a -> Maybe a
maybeOr fallback preferred =
    case preferred of
        Just _ ->
            preferred

        Nothing ->
            fallback
