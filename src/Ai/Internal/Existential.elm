module Ai.Internal.Existential exposing (impl, add, wrap, map, init)

{-| This module builds functions that package a private state together with the
operations over it, so that the result's type does not mention the state and
some of its operations can return another value of that same result type.

The state is called the _representation_, or `rep`: whatever one
implementation needs to keep, of whatever type it chooses. To _seal_ a
representation is to apply every operation to it and put the resulting record
of already-applied operations inside an opaque type. The opaque type's
definition names only the operations, so once a value is sealed its
representation's type exists but cannot be named, and the operations are the
only way to learn anything about it or do anything with it. This is what
_existential_ means here.

One fact shapes the whole module. An operation that changes the state, such as
one that returns a copy with one setting altered, must return a sealed value,
not a bare representation, because a bare representation is not something the
holder of a sealed value can use. So that operation needs the function that
seals, while that function is itself being defined out of the operations. That
function is called `raise`, of type `rep -> sealed`, and the combinators here
exist to define it in terms of itself.

A sealing function is built as a pipeline. Every stage of it is a function
that is given `raise` and a representation and returns a partly built record:

  - `impl` starts from the record's constructor, before any field is supplied.
  - `add` supplies the next field from an operation that reads the
    representation.
  - `wrap` supplies the next field from an operation that is also given
    `raise`, so it can seal a new representation.
  - `map` applies a function, normally the opaque type's constructor, to the
    finished record.
  - `init` defines `raise` as the finished pipeline and hands it to a starting
    function.

Fields are supplied in the order of the record constructor's arguments, which
for a record alias is the order its fields are declared in. For example, a
counter whose one changing operation adds to its total:

    type Counter
        = Counter CounterOps

    type alias CounterOps =
        { count : Int
        , plus : Int -> Counter
        }

    counter : Int -> Counter
    counter =
        E.impl CounterOps
            |> E.add identity
            |> E.wrap (\raise n k -> raise (n + k))
            |> E.map Counter
            |> E.init (\raise n -> raise n)

@docs impl, add, wrap, map, init

-}


{-| Starts a pipeline from `constructor`, a function that takes a record's
fields one argument at a time and builds the record. Each later `add` or `wrap`
supplies the next argument.
-}
impl : t -> (raise -> rep -> t)
impl constructor =
    \_ _ -> constructor


{-| Supplies the next field of the record built by `pipeline`, computed by
`method` from `raise` and the representation, so that the field can seal a new
representation.

The field is computed while the sealed value is being built, and `raise` builds
a sealed value, so a field that calls `raise` straight away never finishes
being built. Such a field must be a function, and call `raise` only when it is
itself called.

-}
wrap : (raise -> rep -> t) -> (raise -> rep -> (t -> q)) -> (raise -> rep -> q)
wrap method pipeline raise rep =
    method raise rep |> pipeline raise rep


{-| Supplies the next field of the record built by `pipeline`, computed by
`method` from the representation alone.
-}
add : (rep -> t) -> (raise -> rep -> (t -> q)) -> (raise -> rep -> q)
add method pipeline raise rep =
    method rep |> pipeline raise rep


{-| Applies `op` to the record that `pipeline` builds. Sealing uses this to wrap
the finished record in its opaque type.
-}
map : (a -> b) -> (raise -> rep -> a) -> (raise -> rep -> b)
map op pipeline raise rep =
    pipeline raise rep |> op


{-| Returns what `initRep` makes of `flags`, given `raise`, the function that
seals a representation by running the finished `pipeline` on it.

`raise` is defined as `pipeline raise`, so every representation it seals,
including one a `wrap` field produces later, gets the same operations. Passing
`\raise rep -> raise rep` as `initRep` makes the result the sealing function
itself, taking the starting representation as `flags`.

-}
init : ((rep -> sealed) -> flags -> output) -> ((rep -> sealed) -> rep -> sealed) -> flags -> output
init initRep pipeline flags =
    let
        raise : rep -> sealed
        raise rep =
            pipeline raise rep
    in
    initRep raise flags
