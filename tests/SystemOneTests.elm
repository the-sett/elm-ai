module SystemOneTests exposing (suite)

{-| These tests pin down what `Ai.SystemOne` sends to TypeSafe's System One
endpoint and how it reads what comes back, with no network.

The request goldens state the whole URL, the headers and the body as the exact
string `Json.Encode` writes, for the three question kinds, both kinds of
question key, structured instructions and a `null` option description.

The response tests read two bodies: the quickstart example from TypeSafe's
documentation, and a response captured from the live API on 2026-09-28 for the
same questions this module's triage example asks. Each is read both into a
typed record through `decoder` and as it stands through `answersDecoder`, and
the two views must agree. Then every rule by which a typed read can fail is
checked on a body altered to break it.

The error tests reduce TypeSafe's two error-body shapes, both captured from the
live API, to a message, and classify the statuses TypeSafe documents, together
with the 402 that this module alone treats as out of credit.

-}

import Ai.SystemOne as SystemOne exposing (Answer(..), Questions)
import Ai.Types as Types exposing (Error(..), ErrorKind(..))
import Dict
import Expect
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)


type Department
    = Billing
    | Technical
    | Sales


type alias Triage =
    { department : SystemOne.Choice Department
    , frustration : SystemOne.Score
    , urgent : Float
    }


departments : List (SystemOne.Option Department)
departments =
    [ SystemOne.option "billing" Billing (SystemOne.text "Payments, invoicing, refunds")
    , SystemOne.option "technical" Technical (SystemOne.text "Bugs, outages, integrations")
    , SystemOne.bareOption "sales" Sales
    ]


{-| The triage questions: a Choice keyed by position alone, a Score and a Noul
with readable keys, the Noul with structured instructions and both criteria.
-}
triage : Questions Triage
triage =
    SystemOne.succeed Triage
        |> SystemOne.ask (SystemOne.choice (SystemOne.text "Which team should handle this?") departments)
        |> SystemOne.askNamed "frustration"
            (SystemOne.score (SystemOne.text "How frustrated is the customer?")
                (List.map SystemOne.text [ "Calm", "Frustrated", "Very angry" ])
            )
        |> SystemOne.askNamed "urgent"
            (SystemOne.noulWith
                (SystemOne.json
                    (E.object
                        [ ( "question", E.string "Does `msg` convey urgency?" )
                        , ( "msg", E.string "see state" )
                        ]
                    )
                )
                { true = Just (SystemOne.text "Explicitly time-sensitive")
                , false = Just (SystemOne.text "No urgency expressed")
                }
            )


config : SystemOne.Config
config =
    { apiKey = "ts-test", model = "jev-latest", baseUrl = Nothing }


ticket : String
ticket =
    "Hi, I have been trying to connect my Stripe account for 3 days and the integration keeps failing. I am losing sales. Please help ASAP."


{-| The response the live API gave to `triage` about `ticket`, verbatim.
-}
liveResponse : String
liveResponse =
    """{"model":"jev-1.13.0","answers":{"q0":{"type":"choice","choice":"technical","confidence":0.9,"probabilities":{"sales":0.0,"billing":0.07,"technical":0.93}},"q1_frustration":{"type":"score","score":1.05,"confidence":0.92,"legend":{"0":"Calm","1":"Frustrated","2":"Very angry"},"probabilities":{"0":0.0,"1":0.95,"2":0.05}},"q2_urgent":{"type":"noul","noul":0.8}},"usage":{"input_tokens":449,"output_tokens":77}}"""


{-| The quickstart response from TypeSafe's documentation, with its keys
renamed to the positions `triage` asks under. Its probabilities include a
whole-number `1.0` written as such, and its Noul is exactly 1.
-}
docsResponse : String
docsResponse =
    """{"model":"jev-1.13.0","answers":{"q0":{"type":"choice","choice":"technical","confidence":0.78,"probabilities":{"technical":0.85,"sales":0.0,"billing":0.15}},"q1_frustration":{"type":"score","score":1.0,"confidence":1.0,"legend":{"0":"Calm, just stating facts","1":"Frustrated but civil","2":"Very angry, strong language"},"probabilities":{"0":0.0,"1":1,"2":0.0}},"q2_urgent":{"type":"noul","noul":1.0}},"usage":{"input_tokens":392,"output_tokens":65}}"""


{-| A single-Noul response with `answer` as the answer under key `q0`.
-}
single : String -> String
single answer =
    """{"model":"jev-1.13.0","answers":{"q0":""" ++ answer ++ """},"usage":{"input_tokens":1,"output_tokens":1}}"""


expectFailure : String -> Result D.Error a -> Expect.Expectation
expectFailure fragment result =
    case result of
        Ok _ ->
            Expect.fail ("expected a decode failure mentioning " ++ fragment)

        Err err ->
            D.errorToString err
                |> String.contains fragment
                |> Expect.equal True
                |> Expect.onFail (D.errorToString err)


suite : Test
suite =
    describe "Ai.SystemOne"
        [ describe "request"
            [ test "url and headers" <|
                \_ ->
                    SystemOne.spec config (SystemOne.text ticket) triage
                        |> (\s -> ( s.url, s.headers ))
                        |> Expect.equal
                            ( "https://api.typesafe.ai/v1/systemone"
                            , [ ( "Authorization", "Bearer ts-test" ) ]
                            )
            , test "a base url override replaces the host" <|
                \_ ->
                    SystemOne.spec { config | baseUrl = Just "http://localhost:9000/typesafe" } (SystemOne.text "x") triage
                        |> .url
                        |> Expect.equal "http://localhost:9000/typesafe/v1/systemone"
            , test "body golden" <|
                \_ ->
                    SystemOne.spec config (SystemOne.text "s") triage
                        |> .body
                        |> E.encode 0
                        |> Expect.equal
                            ("""{"state":"s","model":"jev-latest","questions":{"""
                                ++ """"q0":{"type":"choice","instructions":"Which team should handle this?","criteria":{"billing":"Payments, invoicing, refunds","technical":"Bugs, outages, integrations","sales":null}},"""
                                ++ """"q1_frustration":{"type":"score","instructions":"How frustrated is the customer?","criteria":["Calm","Frustrated","Very angry"]},"""
                                ++ """"q2_urgent":{"type":"noul","instructions":{"question":"Does `msg` convey urgency?","msg":"see state"},"criteria":{"true":"Explicitly time-sensitive","false":"No urgency expressed"}}}}"""
                            )
            , test "a noul without criteria sends none, and a structured state is sent as given" <|
                \_ ->
                    SystemOne.spec config
                        (SystemOne.json (E.object [ ( "items", E.list E.string [ "apple" ] ) ]))
                        (SystemOne.succeed identity |> SystemOne.ask (SystemOne.noul (SystemOne.text "Is `items[0]` a fruit?")))
                        |> .body
                        |> E.encode 0
                        |> Expect.equal """{"state":{"items":["apple"]},"model":"jev-latest","questions":{"q0":{"type":"noul","instructions":"Is `items[0]` a fruit?"}}}"""
            , test "a noul with one criterion sends only that one" <|
                \_ ->
                    SystemOne.spec config
                        (SystemOne.text "s")
                        (SystemOne.succeed identity
                            |> SystemOne.ask (SystemOne.noulWith (SystemOne.text "q") { true = Nothing, false = Just (SystemOne.text "no") })
                        )
                        |> .body
                        |> E.encode 0
                        |> Expect.equal """{"state":"s","model":"jev-latest","questions":{"q0":{"type":"noul","instructions":"q","criteria":{"false":"no"}}}}"""
            , test "identity" <|
                \_ ->
                    SystemOne.identity config
                        |> Expect.equal { provider = "typesafe", model = "jev-latest" }
            ]
        , describe "question keys"
            [ test "positional and named keys, in order" <|
                \_ -> SystemOne.keys triage |> Expect.equal [ "q0", "q1_frustration", "q2_urgent" ]
            , test "two questions with the same name get distinct keys" <|
                \_ ->
                    SystemOne.succeed Tuple.pair
                        |> SystemOne.askNamed "urgent" (SystemOne.noul (SystemOne.text "a"))
                        |> SystemOne.askNamed "urgent" (SystemOne.noul (SystemOne.text "b"))
                        |> SystemOne.keys
                        |> Expect.equal [ "q0_urgent", "q1_urgent" ]
            , test "names are sanitised" <|
                \_ ->
                    SystemOne.succeed (\a b c -> ( a, b, c ))
                        |> SystemOne.askNamed "  Is it URGENT?? (yes/no) " (SystemOne.noul (SystemOne.text "a"))
                        |> SystemOne.askNamed "__café__" (SystemOne.noul (SystemOne.text "b"))
                        |> SystemOne.askNamed "!!!" (SystemOne.noul (SystemOne.text "c"))
                        |> SystemOne.keys
                        |> Expect.equal [ "q0_is_it_urgent_yes_no", "q1_caf", "q2" ]
            , test "map keeps the questions" <|
                \_ ->
                    SystemOne.map .urgent triage
                        |> SystemOne.keys
                        |> Expect.equal [ "q0", "q1_frustration", "q2_urgent" ]
            ]
        , describe "responses"
            [ test "the live response reads into the typed record" <|
                \_ ->
                    D.decodeString (SystemOne.decoder triage) liveResponse
                        |> Expect.equal
                            (Ok
                                { answers =
                                    { department =
                                        { choice = Technical
                                        , probabilities = [ ( Billing, 0.07 ), ( Technical, 0.93 ), ( Sales, 0.0 ) ]
                                        , confidence = 0.9
                                        }
                                    , frustration = { score = 1.05, probabilities = [ 0.0, 0.95, 0.05 ], confidence = 0.92 }
                                    , urgent = 0.8
                                    }
                                , model = "jev-1.13.0"
                                , usage = { inputTokens = 449, outputTokens = 77, cachedInputTokens = 0 }
                                }
                            )
            , test "the docs response reads into the typed record" <|
                \_ ->
                    D.decodeString (SystemOne.decoder triage) docsResponse
                        |> Result.map (\r -> ( r.answers.department.choice, r.answers.frustration.probabilities, r.answers.urgent ))
                        |> Expect.equal (Ok ( Technical, [ 0.0, 1.0, 0.0 ], 1.0 ))
            , test "map transforms the typed answers" <|
                \_ ->
                    D.decodeString (SystemOne.decoder (SystemOne.map (.department >> .choice) triage)) liveResponse
                        |> Result.map .answers
                        |> Expect.equal (Ok Technical)
            , test "the untyped view agrees with the typed one" <|
                \_ ->
                    D.decodeString SystemOne.answersDecoder liveResponse
                        |> Result.map (.answers >> Dict.toList)
                        |> Expect.equal
                            (Ok
                                [ ( "q0"
                                  , ChoiceAnswer
                                        { choice = "technical"
                                        , probabilities = Dict.fromList [ ( "billing", 0.07 ), ( "sales", 0.0 ), ( "technical", 0.93 ) ]
                                        , confidence = 0.9
                                        }
                                  )
                                , ( "q1_frustration"
                                  , ScoreAnswer
                                        { score = 1.05
                                        , legend = Dict.fromList [ ( "0", "Calm" ), ( "1", "Frustrated" ), ( "2", "Very angry" ) ]
                                        , probabilities = Dict.fromList [ ( "0", 0.0 ), ( "1", 0.95 ), ( "2", 0.05 ) ]
                                        , confidence = 0.92
                                        }
                                  )
                                , ( "q2_urgent", NoulAnswer 0.8 )
                                ]
                            )
            , test "missing usage reads as zero" <|
                \_ ->
                    D.decodeString SystemOne.answersDecoder """{"model":"m","answers":{}}"""
                        |> Result.map .usage
                        |> Expect.equal (Ok { inputTokens = 0, outputTokens = 0, cachedInputTokens = 0 })
            ]
        , describe "a typed read fails when"
            [ test "an answer is missing" <|
                \_ ->
                    D.decodeString (SystemOne.decoder triage)
                        (single """{"type":"choice","choice":"sales","confidence":1,"probabilities":{"billing":0,"technical":0,"sales":1}}""")
                        |> expectFailure "no answer to question q1_frustration"
            , test "an answer is of another kind" <|
                \_ ->
                    D.decodeString (SystemOne.decoder (SystemOne.succeed identity |> SystemOne.ask (SystemOne.score (SystemOne.text "q") []))) (single """{"type":"noul","noul":0.5}""")
                        |> expectFailure "question q0: expected a score answer, got a noul answer"
            , test "a choice names an option not offered" <|
                \_ ->
                    D.decodeString (SystemOne.decoder (SystemOne.succeed identity |> SystemOne.ask (SystemOne.choice (SystemOne.text "q") departments)))
                        (single """{"type":"choice","choice":"legal","confidence":1,"probabilities":{"legal":1,"billing":0,"technical":0,"sales":0}}""")
                        |> expectFailure "the chosen option \"legal\" is not one of the options asked about"
            , test "a choice lacks an option's probability" <|
                \_ ->
                    D.decodeString (SystemOne.decoder (SystemOne.succeed identity |> SystemOne.ask (SystemOne.choice (SystemOne.text "q") departments)))
                        (single """{"type":"choice","choice":"billing","confidence":1,"probabilities":{"billing":1,"technical":0}}""")
                        |> expectFailure "no probability for option \"sales\""
            , test "a score has too few level probabilities" <|
                \_ ->
                    D.decodeString (SystemOne.decoder (SystemOne.succeed identity |> SystemOne.ask (SystemOne.score (SystemOne.text "q") [ SystemOne.text "a", SystemOne.text "b", SystemOne.text "c" ])))
                        (single """{"type":"score","score":0.5,"confidence":0.5,"legend":{"0":"a","1":"b"},"probabilities":{"0":0.5,"1":0.5}}""")
                        |> expectFailure "expected probabilities for 3 levels, got 2"
            , test "a score's level probabilities are not keyed 0 to n-1" <|
                \_ ->
                    D.decodeString (SystemOne.decoder (SystemOne.succeed identity |> SystemOne.ask (SystemOne.score (SystemOne.text "q") [ SystemOne.text "a", SystemOne.text "b" ])))
                        (single """{"type":"score","score":0.5,"confidence":0.5,"legend":{},"probabilities":{"0":0.5,"2":0.5}}""")
                        |> expectFailure "no probability for level 1"
            , test "an answer has an unknown type" <|
                \_ ->
                    D.decodeString SystemOne.answersDecoder (single """{"type":"rank","rank":[]}""")
                        |> expectFailure "unknown answer type \"rank\""
            ]
        , describe "errors"
            [ test "an error object reads as its type and message" <|
                \_ ->
                    SystemOne.errorMessage """{"detail":{"error_type":"authentication_error","message":"Cannot authenticate with the server. Please check your API key and try again."}}"""
                        |> Expect.equal "authentication_error: Cannot authenticate with the server. Please check your API key and try again."
            , test "a validation error reads as each problem's location and message" <|
                \_ ->
                    SystemOne.errorMessage """{"detail":[{"type":"missing","loc":["body","state"],"msg":"Field required","input":{}},{"type":"too_short","loc":["body","questions",0],"msg":"Too short"}]}"""
                        |> Expect.equal "body.state: Field required; body.questions.0: Too short"
            , test "a string detail reads as itself" <|
                \_ -> SystemOne.errorMessage """{"detail":"Not Found"}""" |> Expect.equal "Not Found"
            , test "any other body is returned as it stands" <|
                \_ -> SystemOne.errorMessage "upstream overloaded" |> Expect.equal "upstream overloaded"
            , describe "kinds" <|
                List.map
                    (\( status, expected ) ->
                        test (String.fromInt status) <|
                            \_ ->
                                SystemOne.apiError status """{"detail":{"error_type":"x","message":"y"}}"""
                                    |> Types.kind
                                    |> Expect.equal expected
                    )
                    [ ( 400, Invalid )
                    , ( 401, Invalid )
                    , ( 402, QuotaExhausted )
                    , ( 422, Invalid )
                    , ( 429, RateLimited )
                    , ( 529, Transient )
                    ]
            , test "402 is OutOfCredit with the parsed message" <|
                \_ ->
                    SystemOne.apiError 402 """{"detail":{"error_type":"billing_error","message":"No credit"}}"""
                        |> Expect.equal (OutOfCredit { status = 402, message = "billing_error: No credit" })
            , test "a 429 mentioning credit is still a rate limit" <|
                \_ ->
                    SystemOne.apiError 429 """{"detail":{"error_type":"rate_limit_error","message":"Out of credit? No: slow down."}}"""
                        |> Types.kind
                        |> Expect.equal RateLimited
            ]
        ]
