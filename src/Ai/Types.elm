module Ai.Types exposing
    ( Identity, identityToString
    , Request, Message, Role(..)
    , Response, Usage, FinishReason(..)
    , Capabilities, chatOnly
    , Error(..), errorToString
    , ErrorKind(..), kind, quotaExhausted
    )

{-| The shapes that a chat request, its reply and its failure take whichever
provider answers the call, and the few functions that interpret them.

A provider is a service that runs large language models and answers chat
requests over HTTP. Each provider has its own wire format: the JSON its endpoint
accepts and returns, including the shape of its error bodies. A codec is code
that translates between one wire format and the types in this module. Because
every codec translates into the same types, code that builds a request, reads a
reply or reacts to a failure is the same for every provider.

The types are deliberately small. A conversation is a system prompt and a list
of text messages, and a reply is text. Nothing here can carry a tool call, an
image or a structured-output schema, so a feature a provider offers beyond plain
text chat cannot be asked for through these types, even where `Capabilities`
says the provider supports it.

Lengths are counted in tokens. A token is a fragment of text, typically a few
characters, and is the unit in which providers limit a reply and bill for a
call.

A chat model, an `Ai.ChatModel.ChatModel` value, is one provider, the
configuration needed to reach it, and one of its model names, ready to be sent
requests. Two records describe a chat model rather than a single call. An
`Identity` says which provider and which model name are behind it, and is for
recording and display: log lines, cache keys, test assertions. `Capabilities`
says what the provider supports, and is the way to ask whether it can do
something instead of inspecting its `Identity`.

A failed call gives an `Error`, which says what went wrong. Every `Error` also
has an `ErrorKind`, which says what the caller can do about it: retry after a
pause, retry, give up on this request, or wait for a person to add credit. Code
reacting to a failure branches on the kind, which is the same for every
provider, and not on the error itself.


# Identity

@docs Identity, identityToString


# Requests

@docs Request, Message, Role


# Responses

@docs Response, Usage, FinishReason


# Capabilities

@docs Capabilities, chatOnly


# Errors

@docs Error, errorToString
@docs ErrorKind, kind, quotaExhausted

-}

import Http


{-| The provider and model name behind a chat model, such as
`{ provider = "anthropic", model = "claude-sonnet-4-5" }`.

`provider` is a provider key: the lowercase string, such as `"openai"` or
`"anthropic_bedrock"`, that `Ai.Registry.init` accepts before the colon. The
same service reached two ways has two keys. `model` is the name the provider
uses for one of the models it runs.

-}
type alias Identity =
    { provider : String
    , model : String
    }


{-| Returns the identity as `"provider:model"`.

`Ai.Registry.init` splits such a string at its first colon, so it resolves to a
chat model with the same provider and model name, given the secrets that
provider needs.

-}
identityToString : Identity -> String
identityToString id =
    id.provider ++ ":" ++ id.model


{-| One chat call's input: the conversation so far and the limits on the reply.

`system` is the system prompt, instructions to the model that sit outside the
conversation. Each codec puts it wherever its wire format expects, and an empty
string means there is none. `maxTokens` limits the length of the reply, not of
the request. A `temperature` of `Nothing` leaves the provider's default in place.

`idempotencyKey`, when present, is sent as an `Idempotency-Key` header whether
or not the provider honours it. A provider that does can recognise a call it has
already answered, so give a retried call the same key and a different request a
different one.

-}
type alias Request =
    { system : String
    , messages : List Message
    , maxTokens : Int
    , temperature : Maybe Float
    , stopSequences : List String
    , idempotencyKey : Maybe String
    }


{-| One turn of the conversation: who said it, and what they said, as text.
-}
type alias Message =
    { role : Role
    , content : String
    }


{-| Who a message in the conversation came from: the person using the model
(`User`) or the model itself (`Assistant`).

There is no system role. The system prompt is the `system` field of a
`Request`, not a message.

-}
type Role
    = User
    | Assistant


{-| The reply to one successful chat call.

`content` is all the text of the reply; any part of it that is not text
contributes nothing. `model` is the model name the provider reports having
used, which need not be the name that was requested. Where the provider's
answer does not name a model, it is the requested name.

-}
type alias Response =
    { content : String
    , model : String
    , usage : Usage
    , finishReason : FinishReason
    }


{-| The number of tokens one call consumed: `inputTokens` for the request and
`outputTokens` for the reply. `cachedInputTokens` is the part of
`inputTokens` the provider served from its prompt cache.

A count the provider does not report is zero, so zero can mean unknown as well
as none.

-}
type alias Usage =
    { inputTokens : Int
    , outputTokens : Int
    , cachedInputTokens : Int
    }


{-| Why the model stopped generating its reply.

`Stop` means the model finished, or produced one of the request's stop
sequences. It is also what a reply that gives no reason is taken to mean.

`Length` means the reply reached the request's `maxTokens` and was cut short.

`ToolUse` means the model stopped in order to call a tool. No `Request` can
offer a tool, so this occurs only if a provider reports it anyway.

`Filtered` means the provider's content filter withheld or cut short the reply.

`Other` carries, verbatim, a reason the provider gave that is none of these.

-}
type FinishReason
    = Stop
    | Length
    | ToolUse
    | Filtered
    | Other String


{-| What a provider supports, as one flag per feature.

The flags describe the provider as a whole, not any one of its models, so a
flag can be set for a provider whose particular model lacks the feature.

They also describe the provider, not what can be sent to it. `toolCalling`
(letting the model call functions the caller defines), `vision` (accepting
images) and `structuredOutput` (replying in a given JSON schema) can all be set,
but no `Request` can use any of them. `systemPrompt` says whether the provider
accepts a system prompt.

-}
type alias Capabilities =
    { toolCalling : Bool
    , vision : Bool
    , structuredOutput : Bool
    , systemPrompt : Bool
    }


{-| The capabilities of a provider that supports plain text chat with a system
prompt, and nothing else.
-}
chatOnly : Capabilities
chatOnly =
    { toolCalling = False
    , vision = False
    , structuredOutput = False
    , systemPrompt = True
    }


{-| How a chat call failed.

`Transport` is a failure that is not an error answer from the provider: the
call timed out, the network failed, the URL was malformed, or a successful
answer's body could not be read as a `Response`. `Ai.Wire`, which sends the
call of every chat model this package builds, reports a non-successful HTTP
status as `ApiError` or `OutOfCredit`, never as
`Transport (Http.BadStatus _)`. A chat model sealed by other code with
`Ai.ChatModel.chatModel` may return any `Error`.

`ApiError` is an answer with a non-successful status. `message` is the error
message the codec extracted from the provider's error body.

`OutOfCredit` is such an answer whose body says the account has no credit left.
It is kept apart from `ApiError` because a provider can use the same status for
it as for a rate limit, 429 in OpenAI's case, and the two need opposite
handling: a rate limit clears if the caller waits, and an empty balance does not
clear until a person adds credit. `quotaExhausted` decides it from the whole
raw body, so `message` need not show why.

-}
type Error
    = Transport Http.Error
    | ApiError { status : Int, message : String }
    | OutOfCredit { status : Int, message : String }


{-| What a failure means for the caller, whichever provider it came from.

The statuses named below are those of an `ApiError`. An `OutOfCredit` error is
`QuotaExhausted` whatever its status, 429 included.

`RateLimited` is an `ApiError` with a 429 status. The provider wants calls to
slow down, and the same request can be expected to succeed after a pause.

`QuotaExhausted` is an `OutOfCredit` error. Retrying cannot help until a person
adds credit to the account.

`Timeout` is a call that ran out of time, either on the client or with a 408
status.

`Transient` is a failure that may not happen again: a network error, a 409
status or any status from 500 up. An `Http.BadStatus` inside `Transport` is also
`Transient`, though it arises only in an `Error` built outside `Ai.Wire`, which
never produces one.

`Invalid` is a failure that sending the same request again will repeat: any
other status, including 400, 401, 403 and 404, a malformed URL, or a successful
answer whose body could not be read.

-}
type ErrorKind
    = RateLimited
    | QuotaExhausted
    | Timeout
    | Transient
    | Invalid


{-| Returns what `error` means for the caller, by the rules given under
`ErrorKind`.

A 400 is `Invalid` rather than `Transient`, so code that retries transient
failures never re-sends unchanged a request the provider has rejected.

-}
kind : Error -> ErrorKind
kind error =
    case error of
        Transport Http.Timeout ->
            Timeout

        Transport Http.NetworkError ->
            Transient

        Transport (Http.BadUrl _) ->
            Invalid

        Transport (Http.BadStatus _) ->
            Transient

        Transport (Http.BadBody _) ->
            Invalid

        OutOfCredit _ ->
            QuotaExhausted

        ApiError { status } ->
            if status == 429 then
                RateLimited

            else if status == 408 then
                Timeout

            else if status == 409 || status >= 500 then
                Transient

            else
                Invalid


{-| Returns whether an error answer with `status` and `body` says the account is
out of credit.

`body` must be the raw body as received, not a message extracted from it,
because the marker that says so can lie outside the message. Each marker counts
only with the status it arrives with, so a body that merely quotes one, such as
an echoed prompt, under another status does not trip it:

  - 429 with `insufficient_quota` or `credit_balance_exhausted` in the body, as
    OpenAI sends;
  - 400 with `credit balance is too low` in the body, as Anthropic sends.

These are the only markers recognised, so a body that says the account is out
of credit in any other way, or under any other status, is not detected. In
particular, `RESOURCE_EXHAUSTED` is not a marker.

-}
quotaExhausted : Int -> String -> Bool
quotaExhausted status body =
    case status of
        429 ->
            String.contains "insufficient_quota" body
                || String.contains "credit_balance_exhausted" body

        400 ->
            String.contains "credit balance is too low" body

        _ ->
            False


{-| Returns a human-readable description of `error`.

`ApiError` and `OutOfCredit` read the same, as the status and the message, so
`kind` is the way to tell them apart.

-}
errorToString : Error -> String
errorToString error =
    case error of
        Transport Http.Timeout ->
            "request timed out"

        Transport Http.NetworkError ->
            "network error"

        Transport (Http.BadUrl url) ->
            "bad url: " ++ url

        Transport (Http.BadStatus status) ->
            "unexpected status " ++ String.fromInt status

        Transport (Http.BadBody detail) ->
            "unexpected response body: " ++ detail

        ApiError { status, message } ->
            "api error " ++ String.fromInt status ++ ": " ++ message

        OutOfCredit { status, message } ->
            "api error " ++ String.fromInt status ++ ": " ++ message
