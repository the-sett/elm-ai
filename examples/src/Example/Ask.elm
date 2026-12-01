port module Example.Ask exposing (main)

{-| The smallest complete program that uses this package against a real
provider: it sends one prompt to OpenAI and reports the answer.

It is a worker, a program with no view that does its work in response to
whatever starts it, here called the host. The host supplies an API key, a
model name, a prompt and an optional base URL as flags, and receives exactly
one report on the `done` port. The worker builds a chat model with
`Ai.Providers.openAi`, makes one call through `Ai.ChatModel.call`, and sends
the outcome. Nothing after the chat model is built depends on which provider
it is.

The base URL decides where the request goes. Pointed at an emulation endpoint,
a route that answers in OpenAI's own format without being OpenAI, the same
worker runs without the real API. `mock-llm-server.py`, at the project root,
serves one at `http://localhost:9000/openai/v1`.

`elm/http` sends requests through `XMLHttpRequest`, which Node does not
provide. `ask-openai.js`, in `examples/`, is a Node host that installs one
before starting the worker, reads the API key, model and base URL from the
environment and the prompt from its command-line arguments, and prints what
arrives on `done`. From `examples/`:

    cp example.env .env        # then put your real OPENAI_API_KEY in .env
    node ask-openai.js "What is an existential type? One sentence."

-}

import Ai.ChatModel as ChatModel exposing (ChatModel)
import Ai.Providers as Providers
import Ai.Types as Types
import Task


{-| Sends the outcome of the call out to the host, once, when the call
finishes.

When `ok` is `True` the provider answered, and `output` is the reply text
followed by the chat model's `"provider:model"` string and the number of
tokens in and out. When `ok` is `False` the call failed, and `output` is the
`"provider:model"` string followed by a description of the error.

-}
port done : { ok : Bool, output : String } -> Cmd msg


{-| The settings the host starts the worker with. A `baseUrl` of `Nothing`
sends the request to OpenAI's public endpoint; a `Just` replaces that endpoint's
base URL, the part before `/chat/completions`.
-}
type alias Flags =
    { apiKey : String
    , model : String
    , prompt : String
    , baseUrl : Maybe String
    }


{-| The one thing that can happen to the worker: the answer to its call.

`GotResponse` carries the chat model the call was made with, so that the
report can name it, together with the reply or the error.

-}
type Msg
    = GotResponse ChatModel (Result Types.Error Types.Response)


{-| The worker program. It makes its one call as soon as it starts and sends one
report on `done` when the call finishes, and does nothing after that.
-}
main : Program Flags () Msg
main =
    Platform.worker
        { init = init
        , update = update
        , subscriptions = \_ -> Sub.none
        }


{-| Builds an OpenAI chat model from the flags and starts the call: `prompt` as
the one user message, a fixed system prompt asking for concise answers, and a
limit of 512 tokens on the reply.
-}
init : Flags -> ( (), Cmd Msg )
init flags =
    let
        chatModel =
            Providers.openAi
                { apiKey = flags.apiKey
                , model = flags.model
                , baseUrl = flags.baseUrl
                }
    in
    ( ()
    , ChatModel.call
        { system = "You are a concise assistant."
        , messages = [ { role = Types.User, content = flags.prompt } ]
        , maxTokens = 512
        , temperature = Nothing
        , stopSequences = []
        , idempotencyKey = Nothing
        }
        chatModel
        |> Task.attempt (GotResponse chatModel)
    )


{-| Sends the outcome of the call on `done`.
-}
update : Msg -> () -> ( (), Cmd Msg )
update (GotResponse chatModel result) _ =
    ( ()
    , done <|
        case result of
            Ok response ->
                { ok = True
                , output =
                    response.content
                        ++ "\n\n["
                        ++ ChatModel.toString chatModel
                        ++ " · "
                        ++ String.fromInt response.usage.inputTokens
                        ++ " tokens in, "
                        ++ String.fromInt response.usage.outputTokens
                        ++ " tokens out]"
                }

            Err error ->
                { ok = False
                , output =
                    ChatModel.toString chatModel ++ ": " ++ Types.errorToString error
                }
    )
