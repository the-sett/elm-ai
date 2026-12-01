module MockProtocolTests exposing (suite)

{-| Tests that `Ai.Mock` writes requests and reads replies in the JSON format
that `mock-llm-server.py` speaks on its `/v1/chat` route.

That format belongs to no real provider. `Ai.Mock` and the server are its only
two ends, so nothing else says what it is, and these tests fix it by comparing
the codec against exact strings. Nothing is sent. The request tests inspect the
HTTP call that `Mock.requestSpec` returns as data, and the reply tests hand
fixed bodies to `Mock.responseDecoder` and `Mock.errorMessage`.

The request tests fix the URL, the order of the headers, and the whole body,
including that the temperature is left out when it is `Nothing`. The reply
tests fix how three sample replies decode, that a reply, which carries no
finish reason, is reported as finishing with `Stop`, that a reply without
token counts is rejected rather than read as zero, and that an error body is
reduced to its message.

A change to the codec that alters one of these rules therefore fails here.
Some rules are not tested: how stop sequences are encoded, since no test
request has any; that an empty system prompt is still sent; which model name a
reply that names none reports; and that `Mock.errorMessage` returns the whole
body when it is not of the form `{"error": ...}`. A change to the server does
not fail here either, because the server is never contacted: the reply bodies
below are written in the form its `/v1/chat` route produces, and have to be
kept in step with it by hand.

-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Ai.Mock as Mock
import Ai.Types as Types
import Test exposing (Test, describe, test)


{-| The configuration every request test uses: the mock server at the address
it listens on by default, no API key, and the model name `mock-llm-1`.
-}
config : Mock.Config
config =
    { baseUrl = "http://localhost:9000"
    , apiKey = Nothing
    , model = "mock-llm-1"
    }


{-| The request every request test starts from.

It sets a temperature and an idempotency key, so that both appear in what
`Mock.requestSpec` returns. Its stop sequences are empty, which is why the body
the tests expect has no `stop_sequences` field.

-}
request : Types.Request
request =
    { system = "You are a reviewer."
    , messages =
        [ { role = Types.User, content = "Draft v1" }
        , { role = Types.Assistant, content = "55" }
        ]
    , maxTokens = 512
    , temperature = Just 0.5
    , stopSequences = []
    , idempotencyKey = Just "exec:s1:node#0@root:e0:a1"
    }


{-| Every test of the mock format: the request tests, one decoding test for each
of `responseSamples`, and the tests for a reply without token counts and for an
error body.
-}
suite : Test
suite =
    describe "Mock <-> mock-llm /v1/chat wire protocol"
        [ describe "request spec"
            [ test "url" <|
                \_ ->
                    (Mock.requestSpec config request).url
                        |> Expect.equal "http://localhost:9000/v1/chat"
            , test "idempotency key travels as a header" <|
                \_ ->
                    (Mock.requestSpec config request).headers
                        |> Expect.equal [ ( "Idempotency-Key", "exec:s1:node#0@root:e0:a1" ) ]
            , test "api key travels as X-Api-Key when present" <|
                \_ ->
                    (Mock.requestSpec { config | apiKey = Just "secret" } request).headers
                        |> Expect.equal
                            [ ( "X-Api-Key", "secret" )
                            , ( "Idempotency-Key", "exec:s1:node#0@root:e0:a1" )
                            ]
            , test "full body" <|
                \_ ->
                    E.encode 0 (Mock.requestSpec config request).body
                        |> Expect.equal
                            ("{\"model\":\"mock-llm-1\",\"system\":\"You are a reviewer.\","
                                ++ "\"messages\":[{\"role\":\"user\",\"content\":\"Draft v1\"},"
                                ++ "{\"role\":\"assistant\",\"content\":\"55\"}],"
                                ++ "\"max_tokens\":512,\"temperature\":0.5}"
                            )
            , test "temperature is omitted when Nothing" <|
                \_ ->
                    E.encode 0
                        (Mock.requestSpec config
                            { request | temperature = Nothing, messages = [], system = "s", idempotencyKey = Nothing }
                        ).body
                        |> Expect.equal
                            "{\"model\":\"mock-llm-1\",\"system\":\"s\",\"messages\":[],\"max_tokens\":512}"
            ]
        , describe "response bodies (verbatim mock-server captures)"
            (List.map responseTest responseSamples)
        , test "a malformed response is rejected" <|
            \_ ->
                D.decodeString (Mock.responseDecoder "mock-llm-1") """{"content": "hi"}"""
                    |> Expect.err
        , test "error bodies unwrap to their message" <|
            \_ ->
                Mock.errorMessage """{"error": "simulated LLM outage"}"""
                    |> Expect.equal "simulated LLM outage"
        ]


{-| Creates a test called `name` that decodes `json` as the reply to a request
for `mock-llm-1`, and expects exactly `expected`.
-}
responseTest : ( String, String, Types.Response ) -> Test
responseTest ( name, json, expected ) =
    test name <|
        \_ ->
            D.decodeString (Mock.responseDecoder "mock-llm-1") json
                |> Expect.equal (Ok expected)


{-| Reply bodies in the form the mock server's `/v1/chat` route produces, each
with the name of its test and the `Response` it must decode to.

The contents are the server's scripted answers to a planner, a web search and a
reviewer system prompt, and each output token count is the number of words in
the content, as the server counts them. The web search answer spans two lines,
so it also checks that a newline escaped in the JSON decodes to a real one.

-}
responseSamples : List ( String, String, Types.Response )
responseSamples =
    [ ( "planner"
      , """{"content": "1. gather sources on 'topic X'  2. draft  3. review", "model": "mock-llm-1", "usage": {"input_tokens": 16, "output_tokens": 10}}"""
      , { content = "1. gather sources on 'topic X'  2. draft  3. review"
        , model = "mock-llm-1"
        , usage = { inputTokens = 16, outputTokens = 10, cachedInputTokens = 0 }
        , finishReason = Types.Stop
        }
      )
    , ( "web search (multi-line content)"
      , """{"content": "web: primary source\\nweb: recent survey", "model": "mock-llm-1", "usage": {"input_tokens": 14, "output_tokens": 6}}"""
      , { content = "web: primary source\nweb: recent survey"
        , model = "mock-llm-1"
        , usage = { inputTokens = 14, outputTokens = 6, cachedInputTokens = 0 }
        , finishReason = Types.Stop
        }
      )
    , ( "reviewer"
      , """{"content": "55", "model": "mock-llm-1", "usage": {"input_tokens": 22, "output_tokens": 1}}"""
      , { content = "55"
        , model = "mock-llm-1"
        , usage = { inputTokens = 22, outputTokens = 1, cachedInputTokens = 0 }
        , finishReason = Types.Stop
        }
      )
    ]
