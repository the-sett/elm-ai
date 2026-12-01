module Ai.ChatModel exposing
    ( ChatModel, ChatModelCons, chatModel
    , call, spec, identity, capabilities, withModel, toString
    )

{-| One type for a chat model from any provider, so that code using a model
never depends on which provider is behind it.

A chat model takes a conversation and returns the next reply. Providers differ
in what they need to know to do that: one needs an API key and a base URL,
another a resource, a deployment and an API version, another a project, a
location and an access token. Each implementation keeps that configuration in
a type of its own, called its representation.

A `ChatModel` is sealed, which means it holds its representation but its type
does not mention it. Two chat models built from quite different configurations
therefore have the same type, and can be stored, passed around and swapped for
one another. Once a model is sealed, the only things that can be learned about
it are what the functions in this module return.

Two names need keeping apart. A chat model is a `ChatModel` value. A model name
is what a provider calls the particular model it runs, such as
`"claude-sonnet-4-5"`. One chat model always asks for one model name, and
`withModel` changes which.

A request can be used in two ways. `call` sends it and returns the reply. `spec`
returns what `call` would send, meaning the URL, the headers and the body,
without sending anything, so that a provider can be tested and inspected with no
network.

`identity` says which provider and model name are behind a chat model. It is for
recording and display, such as log lines and cache keys, and not for choosing
behaviour. A difference in what a model can do is expressed by `capabilities`.

Most code obtains a ready-made chat model from `Ai.Providers`, `Ai.Registry` or
`Ai.Mock`. A new implementation is sealed with `chatModel`, from the operations
described by `ChatModelCons`.


# The sealed interface

@docs ChatModel, ChatModelCons, chatModel


# Using a model

@docs call, spec, identity, capabilities, withModel, toString

-}

import Ai.Internal.Existential as E
import Ai.Types as Types exposing (Capabilities, Identity, Request, Response)
import Ai.Wire as Wire
import Task exposing (Task)


{-| A chat model from any provider, as one type that is the same whichever
provider is behind it.

Any two chat models can be swapped for one another, and what can be learned about
one is exactly what the functions in this module return. A value is obtained from
`Ai.Providers`, `Ai.Registry` or `Ai.Mock`, or by sealing a new implementation
with `chatModel`.

-}
type ChatModel
    = ChatModel ChatModelIF


{-| The operations of a sealed chat model, each already applied to the model's
representation, which is why none of them mentions it.
-}
type alias ChatModelIF =
    { call : Request -> Task Types.Error Response
    , spec : Request -> Wire.Spec
    , identity : Identity
    , capabilities : Capabilities
    , withModel : String -> ChatModel
    }


{-| The operations an implementation supplies in order to be sealed: each
operation of a `ChatModel`, written over the implementation's own
representation `rep`.

`spec` must return exactly what `call` sends for the same request, because
callers rely on `spec` to see what `call` will do. `identity` must report the
model name that `withModel` last set. Neither rule can be stated in these types.

`withModel` returns a new representation rather than a new `ChatModel`.
Sealing the result is done by `chatModel`, so an implementation never deals
with sealing itself.

-}
type alias ChatModelCons rep =
    { call : Request -> rep -> Task Types.Error Response
    , spec : Request -> rep -> Wire.Spec
    , identity : rep -> Identity
    , capabilities : rep -> Capabilities
    , withModel : String -> rep -> rep
    }


{-| Seals an implementation into a `ChatModel`, given its operations `cons` and
its starting representation.

Every representation that `withModel` produces is sealed with the same
operations.

-}
chatModel : ChatModelCons rep -> rep -> ChatModel
chatModel cons =
    E.impl ChatModelIF
        |> E.add (\rep request -> cons.call request rep)
        |> E.add (\rep request -> cons.spec request rep)
        |> E.add cons.identity
        |> E.add cons.capabilities
        |> E.wrap (\raise rep model -> cons.withModel model rep |> raise)
        |> E.map ChatModel
        |> E.init (\raise rep -> raise rep)


{-| Creates a task that sends `request` to the model's provider and succeeds
with the reply.
-}
call : Request -> ChatModel -> Task Types.Error Response
call request (ChatModel model) =
    model.call request


{-| Returns the URL, headers and body that `call` would send for `request`,
without sending anything.
-}
spec : Request -> ChatModel -> Wire.Spec
spec request (ChatModel model) =
    model.spec request


{-| Returns the provider and model name behind a chat model, for recording and
display rather than for choosing behaviour.
-}
identity : ChatModel -> Identity
identity (ChatModel model) =
    model.identity


{-| Returns what the model's provider supports, such as a system prompt or tool
calling.

The flags describe the provider, not the model name, so a feature can be marked
as supported even though some of the provider's models lack it.

-}
capabilities : ChatModel -> Capabilities
capabilities (ChatModel model) =
    model.capabilities


{-| Returns a chat model that asks its provider for the model called `name`,
with its configuration otherwise unchanged.
-}
withModel : String -> ChatModel -> ChatModel
withModel name (ChatModel model) =
    model.withModel name


{-| Returns the provider and model name as one `"provider:model"` string, the
form that `Ai.Registry.init` reads.
-}
toString : ChatModel -> String
toString model =
    Types.identityToString (identity model)
