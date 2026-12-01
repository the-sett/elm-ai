# elm-ai

Elm code that talks to a large language model should not have to change when
the model's provider does. `elm-ai` gives every provider's chat model the same
Elm type, so a program is written once against that type and the provider is
chosen when the model is built.

It covers 27 providers, from OpenAI and Anthropic to a local Ollama, over plain
`elm/http`, and depends on nothing beyond `elm/core`, `elm/http` and
`elm/json`. Beside the chat models it has one client of a different kind,
`Ai.SystemOne`, for TypeSafe's Jev: see *Beyond chat: System One* below.

```elm
import Ai.ChatModel as ChatModel
import Ai.Providers as Providers
import Ai.Types as Ai
import Task

model =
    Providers.anthropic { apiKey = key, model = "claude-sonnet-4-5", baseUrl = Nothing }

ask : Cmd Msg
ask =
    ChatModel.call
        { system = "You are a concise assistant."
        , messages = [ { role = Ai.User, content = "What is an existential type?" } ]
        , maxTokens = 512
        , temperature = Nothing
        , stopSequences = []
        , idempotencyKey = Nothing
        }
        model
        |> Task.attempt GotAnswer
```

Using a different provider means building `model` with a different
constructor, such as `Providers.groq` or `Providers.ollama`, and a model name
that provider runs. The code that uses `model` does not change.


## The ideas it is built on

**A chat model is one sealed type.** Providers differ in almost everything: the
URL they are reached at, how the credential travels, where the system prompt
goes, how the reply and its errors are laid out. Together these make up a
provider's wire format, meaning the JSON its endpoint accepts and returns,
including the shape of its error bodies. `elm-ai` puts all of that inside the
value. An `Ai.ChatModel.ChatModel` holds a provider's configuration and the
code for its wire format, but its type mentions neither. Two chat models from
different providers have the same type and can be stored, passed around and
swapped for one another. Once built, what can be learned about one is only what
the functions in `Ai.ChatModel` return.

**A chat model and a model name are different things.** A *chat model* is a
`ChatModel` value. A *model name* is what a provider calls one of the models it
runs, such as `"claude-sonnet-4-5"` or `"gpt-5.2"`. Each chat model asks for
exactly one model name, and `withModel` changes it. The model name is the only
thing that can be changed after a chat model is built. Keys, tokens and URLs
are fixed, so a new credential means building a new chat model.

**One conversation shape for every provider.** `Ai.Types` defines a `Request`
(a system prompt, a list of user and assistant messages, a token limit, and
optional temperature, stop sequences and idempotency key) and a `Response` (the
reply text, the model name the provider reports, token usage, and why
generation stopped). Every provider is translated to and from these shapes. They
carry text only: tool calls, images and structured output cannot be sent or
received through a chat model. (Typed answers come from a different kind of
model, through `Ai.SystemOne`.)

**Every call is a description plus one send.** For any request, a chat model
can say exactly what it would send, meaning the URL, headers and JSON body,
without sending it. `spec` returns that description and `call` sends it. In
every chat model this package builds, both come from the same description, so
what `spec` shows is what `call` sends, which lets a provider be tested and
inspected with no network at all.

**Identity is for recording, capabilities are for behaviour.** `identity`
returns the provider and model name behind a chat model, for log lines, cache
keys and display. `capabilities` returns four flags saying what the provider
supports: tool calling, vision, structured output and a system prompt. Code that
needs to behave differently for different providers asks the capabilities, not
the identity. The flags describe the provider as a whole, not each model it
runs.


## Operations

These are the functions in `Ai.ChatModel` that work on a chat model.

- `call` gives a `Task` that sends a request and succeeds with the `Response`.
- `spec` gives the URL, headers and body `call` would send, without sending.
- `identity` gives the provider and model name, as `{ provider, model }`.
- `capabilities` gives the provider's four capability flags.
- `withModel` gives the same chat model asking for a different model name.
- `toString` gives the provider and model name as one `"provider:model"`
  string.


## Getting a chat model

There are three ways.

**From a constructor.** `Ai.Providers` has one function per provider. Most take
an API key, a model name and an optional base URL, where `Nothing` means the
provider's public endpoint. Those whose endpoint belongs to you (`azureAi`,
`liteLlm`, `ibm`, and the three AWS Bedrock constructors) take a required
endpoint instead.

**From a string.** `Ai.Registry.init secrets "anthropic:claude-sonnet-4-5"`
builds a chat model from a `"provider:model"` string and a `Secrets` record
holding whatever keys and settings the providers need. A bare model name also
works where the provider can be told from it, so `"gpt-5.2"` resolves to
`openai` and `"claude-…"` to `anthropic`. The result is an `Err` naming what is
missing when a key or setting is absent. `toString` produces strings that `init`
reads back.

**A mock.** `Ai.Mock` builds a chat model that talks to `mock-llm-server.py`,
a development server included in this repository.

### Providers

The 27 providers share six wire formats. Each wire format has its own module,
which the provider constructors use and which can also be used directly.

Below, each wire format is followed by its module and then by its providers,
as they are named in `"provider:model"` strings.

- **OpenAI Chat Completions**, `Ai.OpenAiCompat`: `openai`, `azure_openai`,
  `azure_ai`, `groq`, `fireworks`, `deepseek`, `xai`, `perplexity`,
  `openrouter`, `together`, `baseten`, `upstage`, `litellm`, `nvidia`, `meta`,
  `mistralai`, `ollama`, `huggingface`.
- **Anthropic Messages**, `Ai.Anthropic`: `anthropic`, `anthropic_bedrock`,
  `google_anthropic_vertex`.
- **Gemini `generateContent`**, `Ai.Gemini`: `google_genai`,
  `google_vertexai`.
- **Bedrock Converse**, `Ai.BedrockConverse`: `bedrock_converse`, `bedrock`.
- **Cohere Chat**, `Ai.Cohere`: `cohere`.
- **watsonx.ai chat**, `Ai.Watsonx`: `ibm`.


## Failures

A call fails with an `Ai.Types.Error`. It is `Transport` when no answer came
back that could be used, `ApiError { status, message }` when the provider
answered with an error, or `OutOfCredit { status, message }` when that error
says the account has run out of credit.

What a caller usually needs is not which of those it was but what to do next.
`Ai.Types.kind` reduces any error to an `ErrorKind`:

- `RateLimited` is status 429. Retry after a backoff.
- `QuotaExhausted` means the account is out of credit. Stop; someone must add
  credit.
- `Timeout` means the client timed out, or status 408. Retry.
- `Transient` is a network error, status 409, or 500 and above. Retry.
- `Invalid` is any other status, a bad URL, or a reply that could not be read.
  Do not send it again unchanged.

Some providers answer both "slow down" and "out of credit" with status 429, and
the two need opposite handling. So whether an error means out of credit is
decided by `Ai.Types.quotaExhausted` from the full body of the error response,
not from the message a provider's error parser extracts from it. It recognises
only the markers OpenAI and Anthropic use, so an out-of-credit answer from any
other provider is classified by its status like any other error. The one
exception is `Ai.SystemOne`, which treats TypeSafe's status 402 as out of
credit.


## Beyond chat: System One

TypeSafe's Jev is a *System One* model: it does not write text, it answers
typed questions about a piece of state with calibrated probabilities. You send
a `state` (text or any JSON) and a set of questions, each a **Noul** (yes/no,
answered with the probability of yes), a **Choice** (one of up to 255 named
options, with a probability each and a confidence) or a **Score** (a position
on 2 to 10 ordered levels, with a probability each and a confidence).

It has no system prompt, messages, token limit or temperature, and it cannot
stand in for a chat model or be replaced by one, so it is not a `ChatModel`.
`Ai.SystemOne` is its own API, sharing everything below the request's shape:
it is sent by `Ai.Wire`, fails with an `Ai.Types.Error`, and `Ai.Types.kind`
classifies its failures as for any chat call.

Questions are built as a pipeline, like a JSON decoder, and the same value
reads the answers back into your own type, so no decoder is written by hand:

```elm
import Ai.SystemOne as SystemOne

type Department = Billing | Technical | Sales

type alias Triage =
    { department : SystemOne.Choice Department
    , frustration : SystemOne.Score
    , urgent : Float
    }

triage : SystemOne.Questions Triage
triage =
    SystemOne.succeed Triage
        |> SystemOne.ask
            (SystemOne.choice (SystemOne.text "Which team should handle this?")
                [ SystemOne.option "billing" Billing (SystemOne.text "Payments, refunds")
                , SystemOne.option "technical" Technical (SystemOne.text "Bugs, outages")
                , SystemOne.bareOption "sales" Sales
                ]
            )
        |> SystemOne.askNamed "frustration"
            (SystemOne.score (SystemOne.text "How frustrated is the customer?")
                (List.map SystemOne.text [ "Calm", "Frustrated", "Very angry" ])
            )
        |> SystemOne.askNamed "urgent"
            (SystemOne.noul (SystemOne.text "Does this convey urgency?"))

ask : String -> Cmd Msg
ask ticket =
    SystemOne.call { apiKey = key, model = "jev-latest", baseUrl = Nothing }
        (SystemOne.text ticket)
        triage
        |> Task.attempt GotTriage      -- Result Ai.Types.Error (SystemOne.Answers Triage)
```

Each question is keyed by its position, `q0`, `q1`, …; `askNamed` appends a
readable name, `q2_urgent`, for logs. A response that does not fit the
questions, such as a Choice answered with an option that was not offered,
fails as `Transport (Http.BadBody …)`. `answersDecoder` reads a response as it
stands, keyed by question, for logging or for questions made at run time.


## Where it runs

**Under Node.** `elm/http` needs an `XMLHttpRequest`, which Node does not have.
Install one as a global before starting the Elm program. The example in
`examples/ask-openai.js` uses `xhr2`. Whatever is installed must fire the
`load` event for a completed exchange with any status, so that the body of a
429 reaches the error classification, and fire `error` or `timeout` only for an
exchange that never completed.

**In a browser.** Nothing needs installing, but most providers either refuse
calls from a web page or would expose the API key to it. Point the provider's
base URL at your own server, which adds the key and forwards the call.

**AWS Bedrock.** The three Bedrock providers send no credentials. They expect
their endpoint to be a gateway that signs each request with AWS's SigV4 scheme
and forwards it. This package does not include such a gateway.


## Limits worth knowing

- A chat model's `call` gives up after at most 60 seconds. A reasoning model
  working on a long prompt can take longer. `Ai.Wire.sendWith` sends a spec
  with a different timeout, for code that takes a `spec` and sends it itself,
  using the `responseDecoder` and `errorMessage` that each wire-format module
  exposes. `Ai.Wire.sendRaw` sends a body already rendered to a string, for a
  format whose exact bytes `elm/json` cannot produce; its error parser is also
  given the status.
- Out-of-credit detection covers OpenAI and Anthropic, and TypeSafe's 402, only,
  as described under Failures.
- Credentials are never fetched or refreshed. Vertex and watsonx access tokens
  are strings given when the chat model is built, so an expired token means
  building a new one.
- Messages are text only, as described above. A provider whose capabilities
  include tool calling still cannot be sent a tool through this package.


## Develop

Tooling is pnpm, pinned in `package.json`, so `corepack pnpm …` works without a
global install. The only dependency allowed to run an install script is `elm`,
which fetches its binary. `elm` and `elm-test` are pinned to exact versions,
because their version numbers look like prereleases and resolve differently
under a caret range across pnpm releases.

```bash
pnpm install
pnpm check      # ./check.sh: build the package with its docs, and the examples
pnpm test       # ./test.sh: every provider's wire format, the registry,
                # and the failure classification
pnpm preview    # elm-doc-preview on http://localhost:8000, live-reloading
                # (pnpm preview --no-browser --port 8123 to pass flags)
```

To run the example against the real OpenAI API:

```bash
cd examples && cp example.env .env   # put a real OPENAI_API_KEY in .env
node ask-openai.js "What is an existential type? One sentence."
```

`mock-llm-server.py` answers on port 9000 in each provider family's real wire
format. Start it with `python3 mock-llm-server.py`, then set
`OPENAI_BASE_URL=http://localhost:9000/openai/v1` to run the same example
against it instead of the real API. The example still insists on an
`OPENAI_API_KEY`, but any value not beginning `sk-your-` will do.

`examples/ask-jev.js` asks Jev to triage one support message, against the real
API with `JEV_API_KEY` set, or against the mock's System One route with
`JEV_BASE_URL=http://localhost:9000/typesafe` (any key will do). Asking the mock
for the model `mock-error-402`, `-422`, `-429` or `-529` answers with that
error in TypeSafe's format:

```bash
cd examples && node ask-jev.js "My payouts have been failing for 3 days. Help!"
```
