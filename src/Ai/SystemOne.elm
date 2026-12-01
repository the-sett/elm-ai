module Ai.SystemOne exposing
    ( Config, defaultBaseUrl, identity
    , Content, text, json
    , Question, noul, noulWith
    , Option, option, bareOption, choice, Choice
    , score, Score
    , Questions, succeed, ask, askNamed, map, keys
    , Answers, call, callWith, spec
    , Answer(..), answersDecoder, decoder
    , errorMessage, apiError
    )

{-| Asks a System One model typed questions about a piece of state, and reads
back typed answers. The first System One model is TypeSafe's Jev, reached at
`POST https://api.typesafe.ai/v1/systemone`, and it is the one this module
talks to.

Jev is not a chat model, and this module is not an `Ai.ChatModel`. A chat model
continues a conversation with text. Jev takes a _state_, which is text or any
JSON value, and a set of _questions_ about it, and answers each question with a
decision and the probabilities behind it. It has no system prompt, no
messages, no token limit and no temperature, and it does not write text. The
two cannot stand in for each other, so they do not share a type.

What they do share is everything below the shape of a request: a call is sent
by `Ai.Wire`, fails with an `Ai.Types.Error`, and is classified by
`Ai.Types.kind`, exactly as a chat call is. Code that retries chat calls
retries these the same way.


# Questions

There are three kinds of question.

  - A **Noul** asks yes or no, and is answered with the probability of yes,
    from 0 to 1.
  - A **Choice** picks one of a set of named options, and is answered with the
    option chosen, a probability for every option and a confidence.
  - A **Score** places the state on a list of ordered levels, and is answered
    with a probability-weighted position that can fall between levels, a
    probability for every level and a confidence.

Questions are put together with `succeed` and `ask`, in the style of a JSON
decoder pipeline. The same value describes the questions to send and reads
their answers back into a type of the caller's own, so no decoder is written
by hand and none can drift from the questions it reads:

    type Department
        = Billing
        | Technical
        | Sales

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
                    [ SystemOne.option "billing" Billing (SystemOne.text "Payments, invoicing, refunds")
                    , SystemOne.option "technical" Technical (SystemOne.text "Bugs, outages, integrations")
                    , SystemOne.bareOption "sales" Sales
                    ]
                )
            |> SystemOne.ask
                (SystemOne.score (SystemOne.text "How frustrated is the customer?")
                    (List.map SystemOne.text [ "Calm", "Frustrated", "Very angry" ])
                )
            |> SystemOne.askNamed "urgent"
                (SystemOne.noul (SystemOne.text "Does this message convey urgency?"))

`SystemOne.call config (SystemOne.text ticket) triage` then succeeds with an
`Answers Triage`.

@docs Content, text, json
@docs Question, noul, noulWith
@docs Option, option, bareOption, choice, Choice
@docs score, Score
@docs Questions, succeed, ask, askNamed, map, keys


# Calling

@docs Config, defaultBaseUrl, identity
@docs Answers, call, callWith, spec


# Reading answers without a `Questions`

@docs Answer, answersDecoder, decoder


# Failures

@docs errorMessage, apiError

-}

import Ai.Types as Types exposing (Error(..), Identity, Usage)
import Ai.Wire as Wire
import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E
import Task exposing (Task)



-- THE NEUTRAL HALF
--
-- What a System One question is and what its answer means, with no knowledge
-- of any vendor's JSON. The TypeSafe half below turns a `Form` into JSON and
-- JSON into an `Answer`; nothing in this half names a JSON field.


{-| Text or structured data, in any place a question or its state accepts
either: the state itself, a question's instructions, a Choice option's
description, a Score level, and the criteria of a Noul.

Structured instructions are how the model is pointed at data: put the question
in one field and the data it refers to in others, and name those fields in
backticks in the question.

-}
type Content
    = Content E.Value


{-| Content that is plain text.
-}
text : String -> Content
text =
    Content << E.string


{-| Content that is a JSON value, usually an object or an array.

A JSON `null` is accepted here, but TypeSafe rejects a `null` state with status
422, so the state should always be text or a non-null value.

-}
json : E.Value -> Content
json =
    Content


{-| The shape of one question, as the model is asked it.
-}
type Form
    = NoulForm Content { true : Maybe Content, false : Maybe Content }
    | ChoiceForm Content (List ( String, Maybe Content ))
    | ScoreForm Content (List Content)


{-| One question, which is answered with a value of type `a`: a `Float` for a
Noul, a `Choice o` for a Choice, and a `Score` for a Score.

A question is sent only as part of a `Questions`, by `ask` or `askNamed`.

-}
type Question a
    = Question Form (Answer -> Result String a)


{-| A yes-or-no question with the given instructions, answered with the
probability that the answer is yes, from 0 to 1.
-}
noul : Content -> Question Float
noul instructions =
    noulWith instructions { true = Nothing, false = Nothing }


{-| A yes-or-no question as `noul`, with a description of what a yes and what a
no mean. Either may be left out.
-}
noulWith : Content -> { true : Maybe Content, false : Maybe Content } -> Question Float
noulWith instructions criteria =
    Question (NoulForm instructions criteria)
        (\answer ->
            case answer of
                NoulAnswer yes ->
                    Ok yes

                _ ->
                    Err (mismatch "noul" answer)
        )


{-| One option of a Choice: the name the model sees, the value of the caller's
own type it stands for, and optionally a description.
-}
type Option o
    = Option String o (Maybe Content)


{-| An option named `name`, standing for `value`, with a description.

The name is part of what the model reads, so it should say what the option
is. Option names within one Choice should be distinct; when two are equal, an
answer naming it is read as the first.

-}
option : String -> o -> Content -> Option o
option name value description =
    Option name value (Just description)


{-| An option as `option`, with no description, for an option whose name says
all there is to say. It is sent with a `null` description.
-}
bareOption : String -> o -> Option o
bareOption name value =
    Option name value Nothing


{-| A question that picks one of `options`, answered with a `Choice` over the
options' values.

TypeSafe accepts at most 255 options, and answers a request with more with
status 422. For options known only at run time, such as a list of ids, use
`String` as the value type: `option id id description`.

-}
choice : Content -> List (Option o) -> Question (Choice o)
choice instructions options =
    Question
        (ChoiceForm instructions (List.map (\(Option name _ description) -> ( name, description )) options))
        (readChoice options)


{-| The answer to a Choice.

`choice` is the value of the most probable option. `probabilities` gives every
option's value with its probability, in the order the options were given.
`confidence`, from 0 to 1, is how certain the model is, derived by the
provider from the probabilities; it is reported as given, not recomputed.

-}
type alias Choice o =
    { choice : o
    , probabilities : List ( o, Float )
    , confidence : Float
    }


readChoice : List (Option o) -> Answer -> Result String (Choice o)
readChoice options answer =
    case answer of
        ChoiceAnswer given ->
            case List.filter (\(Option name _ _) -> name == given.choice) options of
                (Option _ chosen _) :: _ ->
                    options
                        |> List.map
                            (\(Option name value _) ->
                                Dict.get name given.probabilities
                                    |> Maybe.map (Tuple.pair value)
                                    |> Result.fromMaybe ("no probability for option \"" ++ name ++ "\"")
                            )
                        |> combine
                        |> Result.map
                            (\probabilities ->
                                { choice = chosen
                                , probabilities = probabilities
                                , confidence = given.confidence
                                }
                            )

                [] ->
                    Err ("the chosen option \"" ++ given.choice ++ "\" is not one of the options asked about")

        _ ->
            Err (mismatch "choice" answer)


{-| A question that places the state on `levels`, given in order, answered with
a `Score`.

A Score should have at least two levels, and TypeSafe accepts at most ten. The
levels are the caller's to keep, so a `Score` does not repeat them.

-}
score : Content -> List Content -> Question Score
score instructions levels =
    let
        count =
            List.length levels
    in
    Question (ScoreForm instructions levels) (readScore count)


{-| The answer to a Score.

`score` is the probability-weighted level, counting the first level as 0, and
can fall between two levels. `probabilities` gives the probability of each
level, in level order. `confidence` is as for a `Choice`.

A score is good for testing against a threshold, and not for recovering an
exact quantity by interpolating between levels.

-}
type alias Score =
    { score : Float
    , probabilities : List Float
    , confidence : Float
    }


readScore : Int -> Answer -> Result String Score
readScore count answer =
    case answer of
        ScoreAnswer given ->
            if Dict.size given.probabilities /= count then
                Err
                    ("expected probabilities for "
                        ++ String.fromInt count
                        ++ " levels, got "
                        ++ String.fromInt (Dict.size given.probabilities)
                    )

            else
                List.range 0 (count - 1)
                    |> List.map
                        (\level ->
                            Dict.get (String.fromInt level) given.probabilities
                                |> Result.fromMaybe ("no probability for level " ++ String.fromInt level)
                        )
                    |> combine
                    |> Result.map
                        (\probabilities ->
                            { score = given.score
                            , probabilities = probabilities
                            , confidence = given.confidence
                            }
                        )

        _ ->
            Err (mismatch "score" answer)


{-| A set of questions asked together about one state, whose answers are read
into a value of type `a`.
-}
type Questions a
    = Questions
        { asked : List ( String, Form )
        , read : Dict String Answer -> Result String a
        }


{-| No questions, answered with `value`. The start of every pipeline of `ask`s.

A request must carry at least one question; TypeSafe answers one with none
with status 422.

-}
succeed : a -> Questions a
succeed value =
    Questions { asked = [], read = \_ -> Ok value }


{-| Adds `question` to the set, and applies its answer to the function the set
is answered with so far.

The question's key, which names it in the request and its answer in the
response, is its position: `q0`, `q1`, and so on. Keys are never shown to the
model, so they cannot change an answer.

-}
ask : Question x -> Questions (x -> b) -> Questions b
ask =
    askKeyed ""


{-| Adds a question as `ask` does, with `name` appended to its key so that a
logged request or response says which question is which: the third question
asked with `askNamed "urgent"` is keyed `q2_urgent`.

The name is lower-cased, every character other than a letter, a digit or `_`
becomes `_`, runs of `_` become one, and `_` is trimmed from both ends; a name
left empty adds nothing. The position stays in front, so keys are distinct
whatever the names.

-}
askNamed : String -> Question x -> Questions (x -> b) -> Questions b
askNamed name =
    askKeyed (sanitise name)


askKeyed : String -> Question x -> Questions (x -> b) -> Questions b
askKeyed suffix (Question form readOne) (Questions set) =
    let
        key =
            "q"
                ++ String.fromInt (List.length set.asked)
                ++ (if String.isEmpty suffix then
                        ""

                    else
                        "_" ++ suffix
                   )

        readThis answers =
            case Dict.get key answers of
                Just answer ->
                    readOne answer |> Result.mapError (\problem -> "question " ++ key ++ ": " ++ problem)

                Nothing ->
                    Err ("no answer to question " ++ key)
    in
    Questions
        { asked = ( key, form ) :: set.asked
        , read = \answers -> Result.map2 (<|) (set.read answers) (readThis answers)
        }


{-| Transforms the value a set of questions is answered with.
-}
map : (a -> b) -> Questions a -> Questions b
map f (Questions set) =
    Questions { asked = set.asked, read = set.read >> Result.map f }


{-| Returns the keys of the questions in the set, in the order they were asked.
-}
keys : Questions a -> List String
keys (Questions set) =
    List.reverse set.asked |> List.map Tuple.first


sanitise : String -> String
sanitise name =
    name
        |> String.toLower
        |> String.map
            (\c ->
                if Char.isLower c || Char.isDigit c then
                    c

                else
                    '_'
            )
        |> String.split "_"
        |> List.filter (not << String.isEmpty)
        |> String.join "_"


{-| One answer as it comes back, before it is read into the type its question
asked for. Its `probabilities` are keyed as on the wire: by option name for a
Choice, and by level index, `"0"` upwards, for a Score. A Score's `legend`
maps each level index back to the level's text.
-}
type Answer
    = NoulAnswer Float
    | ChoiceAnswer { choice : String, probabilities : Dict String Float, confidence : Float }
    | ScoreAnswer { score : Float, legend : Dict String String, probabilities : Dict String Float, confidence : Float }


mismatch : String -> Answer -> String
mismatch expected answer =
    let
        actual =
            case answer of
                NoulAnswer _ ->
                    "noul"

                ChoiceAnswer _ ->
                    "choice"

                ScoreAnswer _ ->
                    "score"
    in
    "expected a " ++ expected ++ " answer, got a " ++ actual ++ " answer"


combine : List (Result e a) -> Result e (List a)
combine =
    List.foldr (Result.map2 (::)) (Ok [])


{-| The answers to one call, with the model that gave them and the tokens the
call consumed.

`model` is the versioned name of the model that answered, such as
`"jev-1.13.0"`, even when an alias such as `"jev-latest"` was asked for. TypeSafe
bills input tokens only.

-}
type alias Answers a =
    { answers : a
    , model : String
    , usage : Usage
    }



-- THE TYPESAFE HALF
--
-- TypeSafe's endpoint, credentials, JSON field names and error bodies.


{-| Where to reach TypeSafe and which model to ask.

`model` is a model name such as `"jev-latest"`, or a pinned version such as
`"jev-1.13.0"` for answers that must not move when the alias does. `baseUrl` is
the API's address without a path, and `Nothing` means `defaultBaseUrl`.

-}
type alias Config =
    { apiKey : String
    , model : String
    , baseUrl : Maybe String
    }


{-| TypeSafe's public API, `"https://api.typesafe.ai"`.
-}
defaultBaseUrl : String
defaultBaseUrl =
    "https://api.typesafe.ai"


{-| The provider key `"typesafe"` and the model name in `config`, for log lines
and cache keys.
-}
identity : Config -> Identity
identity config =
    { provider = "typesafe", model = config.model }


{-| Creates a task that asks `questions` about `state` and succeeds with their
answers, waiting at most one minute.

A failure is an `Ai.Types.Error`, resolved by `Ai.Wire` as for any chat call,
with one addition that `apiError` describes: status 402 means the account is
out of credit. A 2xx answer that cannot be read into the questions' type, such
as a Choice answered with an option that was not offered, fails as
`Transport (Http.BadBody …)`.

-}
call : Config -> Content -> Questions a -> Task Error (Answers a)
call =
    callWith Wire.defaultOptions


{-| Creates a task as `call` does, waiting at most the timeout in `options`.
-}
callWith : Wire.Options -> Config -> Content -> Questions a -> Task Error (Answers a)
callWith options config state questions =
    Wire.sendWith options errorMessage (decoder questions) (spec config state questions)
        |> Task.mapError outOfCredit


{-| Returns the URL, headers and body that `call` would send, without sending
anything.
-}
spec : Config -> Content -> Questions a -> Wire.Spec
spec config state (Questions set) =
    { url = Maybe.withDefault defaultBaseUrl config.baseUrl ++ "/v1/systemone"
    , headers = [ ( "Authorization", "Bearer " ++ config.apiKey ) ]
    , body =
        E.object
            [ ( "state", encodeContent state )
            , ( "model", E.string config.model )
            , ( "questions"
              , E.object (List.reverse set.asked |> List.map (Tuple.mapSecond encodeForm))
              )
            ]
    }


encodeContent : Content -> E.Value
encodeContent (Content value) =
    value


encodeForm : Form -> E.Value
encodeForm form =
    case form of
        NoulForm instructions criteria ->
            let
                given =
                    List.filterMap Basics.identity
                        [ Maybe.map (\c -> ( "true", encodeContent c )) criteria.true
                        , Maybe.map (\c -> ( "false", encodeContent c )) criteria.false
                        ]
            in
            E.object
                (( "type", E.string "noul" )
                    :: ( "instructions", encodeContent instructions )
                    :: (if List.isEmpty given then
                            []

                        else
                            [ ( "criteria", E.object given ) ]
                       )
                )

        ChoiceForm instructions options ->
            E.object
                [ ( "type", E.string "choice" )
                , ( "instructions", encodeContent instructions )
                , ( "criteria"
                  , E.object
                        (List.map
                            (\( name, description ) ->
                                ( name, Maybe.map encodeContent description |> Maybe.withDefault E.null )
                            )
                            options
                        )
                  )
                ]

        ScoreForm instructions levels ->
            E.object
                [ ( "type", E.string "score" )
                , ( "instructions", encodeContent instructions )
                , ( "criteria", E.list encodeContent levels )
                ]


{-| Reads a successful response body as it stands, each answer keyed by its
question's key, without reference to the questions asked.

This is the faithful view of a response, for logging and inspection, and for
questions made at run time in numbers a record type cannot hold. Missing token
counts read as zero.

-}
answersDecoder : D.Decoder (Answers (Dict String Answer))
answersDecoder =
    D.map3 Answers
        (D.field "answers" (D.dict answerDecoder))
        (D.field "model" D.string)
        usageDecoder


{-| Reads a successful response body into the type `questions` is answered
with. This is the decoder `call` uses.

It fails when an answer is missing, is of a different kind from its question,
names an option that was not offered, lacks the probability of an option or a
level, or has a different number of level probabilities from the levels asked
about.

-}
decoder : Questions a -> D.Decoder (Answers a)
decoder (Questions set) =
    answersDecoder
        |> D.andThen
            (\response ->
                case set.read response.answers of
                    Ok value ->
                        D.succeed { answers = value, model = response.model, usage = response.usage }

                    Err problem ->
                        D.fail problem
            )


answerDecoder : D.Decoder Answer
answerDecoder =
    D.field "type" D.string
        |> D.andThen
            (\kind ->
                case kind of
                    "noul" ->
                        D.map NoulAnswer (D.field "noul" D.float)

                    "choice" ->
                        D.map3 (\c p conf -> ChoiceAnswer { choice = c, probabilities = p, confidence = conf })
                            (D.field "choice" D.string)
                            (D.field "probabilities" (D.dict D.float))
                            (D.field "confidence" D.float)

                    "score" ->
                        D.map4 (\s l p conf -> ScoreAnswer { score = s, legend = l, probabilities = p, confidence = conf })
                            (D.field "score" D.float)
                            (D.field "legend" (D.dict D.string))
                            (D.field "probabilities" (D.dict D.float))
                            (D.field "confidence" D.float)

                    other ->
                        D.fail ("unknown answer type \"" ++ other ++ "\"")
            )


usageDecoder : D.Decoder Usage
usageDecoder =
    let
        count name =
            D.oneOf [ D.field name D.int, D.succeed 0 ]
    in
    D.oneOf
        [ D.field "usage" (D.map3 Usage (count "input_tokens") (count "output_tokens") (D.succeed 0))
        , D.succeed { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 }
        ]


{-| Returns the message in a TypeSafe error body.

TypeSafe answers in two shapes. Most errors carry an object, and read as its
`error_type` and `message`:

    {"detail":{"error_type":"authentication_error","message":"Cannot authenticate …"}}

A request that fails validation carries a list of problems, and reads as each
problem's location and message, separated by `"; "`:

    {"detail":[{"type":"missing","loc":["body","state"],"msg":"Field required", …}]}

A body in neither shape is returned as it stands.

-}
errorMessage : String -> String
errorMessage body =
    let
        described =
            D.map2
                (\errorType message ->
                    case errorType of
                        Just t ->
                            t ++ ": " ++ message

                        Nothing ->
                            message
                )
                (D.maybe (D.field "error_type" D.string))
                (D.field "message" D.string)

        location =
            D.list (D.oneOf [ D.string, D.map String.fromInt D.int ])
                |> D.map (String.join ".")

        problem =
            D.map2 (\loc msg -> loc ++ ": " ++ msg)
                (D.oneOf [ D.field "loc" location, D.succeed "request" ])
                (D.field "msg" D.string)

        detail =
            D.field "detail"
                (D.oneOf
                    [ described
                    , D.map (String.join "; ") (D.list problem)
                    , D.string
                    ]
                )
    in
    D.decodeString detail body |> Result.withDefault body


{-| Returns the error a non-2xx answer with `status` and `body` becomes, as
`Ai.Wire.apiError` decides with `errorMessage` as the parser, and one rule of
TypeSafe's own: status 402, Payment Required, is `OutOfCredit`.

TypeSafe does not document what an account with no credit is answered with,
and 402 is the status HTTP reserves for it. `OutOfCredit` is
`Ai.Types.QuotaExhausted`, which a caller can pause on until credit is added,
where an unrecognised 402 would be `Invalid` and fail for good. This rule
belongs to this module alone and does not change how any chat provider's 402
is classified.

-}
apiError : Int -> String -> Error
apiError status body =
    Wire.apiError (\_ -> errorMessage) status body |> outOfCredit


outOfCredit : Error -> Error
outOfCredit error =
    case error of
        ApiError failure ->
            if failure.status == 402 then
                OutOfCredit failure

            else
                error

        _ ->
            error
