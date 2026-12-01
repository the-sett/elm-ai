port module Example.AskJev exposing (main)

{-| The smallest complete program that asks TypeSafe's Jev questions: it
triages one support message and reports the typed answers.

Like `Example.Ask`, it is a worker started by a Node host, `ask-jev.js`, which
supplies an API key, a model name, an optional base URL and the message as
flags, and receives one report on the `done` port. It asks three questions
about the message at once, a Choice, a Score and a Noul, and reads the answers
straight into the `Triage` record: no decoder is written by hand.

Pointed at `mock-llm-server.py`'s System One route,
`http://localhost:9000/typesafe`, it runs without the real API. Asking the
mock for the model `mock-error-402` shows how an empty balance is reported.
From `examples/`:

    node ask-jev.js "My payouts have been failing for 3 days. Help!"

-}

import Ai.SystemOne as SystemOne
import Ai.Types as Types
import Task


{-| Sends the outcome out to the host, once. `output` is the triage when `ok` is
`True`, and a description of the error when it is `False`.
-}
port done : { ok : Bool, output : String } -> Cmd msg


type alias Flags =
    { apiKey : String
    , model : String
    , baseUrl : Maybe String
    , message : String
    }


type Department
    = Billing
    | Technical
    | Sales


type alias Triage =
    { department : SystemOne.Choice Department
    , frustration : SystemOne.Score
    , urgent : Float
    }


type Msg
    = Answered (Result Types.Error (SystemOne.Answers Triage))


main : Program Flags SystemOne.Config Msg
main =
    Platform.worker
        { init = init
        , update = update
        , subscriptions = \_ -> Sub.none
        }


frustrationLevels : List String
frustrationLevels =
    [ "Calm, just stating facts", "Frustrated but civil", "Very angry, strong language" ]


{-| The three questions, and how their answers fill a `Triage`.
-}
triage : SystemOne.Questions Triage
triage =
    SystemOne.succeed Triage
        |> SystemOne.askNamed "department"
            (SystemOne.choice (SystemOne.text "Which team should handle this message?")
                [ SystemOne.option "billing" Billing (SystemOne.text "Payments, invoicing, refunds, subscriptions")
                , SystemOne.option "technical" Technical (SystemOne.text "Bugs, outages, integrations")
                , SystemOne.option "sales" Sales (SystemOne.text "Pricing, upgrades, new accounts")
                ]
            )
        |> SystemOne.askNamed "frustration"
            (SystemOne.score (SystemOne.text "How frustrated does the customer appear?")
                (List.map SystemOne.text frustrationLevels)
            )
        |> SystemOne.askNamed "urgent"
            (SystemOne.noul (SystemOne.text "Does the message convey urgency or time-sensitivity?"))


init : Flags -> ( SystemOne.Config, Cmd Msg )
init flags =
    let
        config =
            { apiKey = flags.apiKey, model = flags.model, baseUrl = flags.baseUrl }
    in
    ( config
    , SystemOne.call config (SystemOne.text flags.message) triage
        |> Task.attempt Answered
    )


update : Msg -> SystemOne.Config -> ( SystemOne.Config, Cmd Msg )
update (Answered result) config =
    ( config
    , done <|
        case result of
            Ok response ->
                { ok = True, output = report response }

            Err error ->
                { ok = False
                , output =
                    Types.identityToString (SystemOne.identity config)
                        ++ ": "
                        ++ Types.errorToString error
                        ++ " ["
                        ++ kindName (Types.kind error)
                        ++ "]"
                }
    )


report : SystemOne.Answers Triage -> String
report response =
    let
        t =
            response.answers
    in
    String.join "\n"
        [ "department  "
            ++ departmentName t.department.choice
            ++ "  (confidence "
            ++ String.fromFloat t.department.confidence
            ++ "; "
            ++ String.join ", "
                (List.map (\( d, p ) -> departmentName d ++ " " ++ String.fromFloat p) t.department.probabilities)
            ++ ")"
        , "frustration "
            ++ String.fromFloat t.frustration.score
            ++ " of 0-"
            ++ String.fromInt (List.length frustrationLevels - 1)
            ++ "  (confidence "
            ++ String.fromFloat t.frustration.confidence
            ++ ")"
        , "urgent      " ++ String.fromFloat t.urgent
        , ""
        , "[typesafe:"
            ++ response.model
            ++ " · "
            ++ String.fromInt response.usage.inputTokens
            ++ " tokens in]"
        ]


departmentName : Department -> String
departmentName department =
    case department of
        Billing ->
            "billing"

        Technical ->
            "technical"

        Sales ->
            "sales"


kindName : Types.ErrorKind -> String
kindName kind =
    case kind of
        Types.RateLimited ->
            "RateLimited"

        Types.QuotaExhausted ->
            "QuotaExhausted"

        Types.Timeout ->
            "Timeout"

        Types.Transient ->
            "Transient"

        Types.Invalid ->
            "Invalid"
