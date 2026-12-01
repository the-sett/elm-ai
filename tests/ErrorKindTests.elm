module ErrorKindTests exposing (suite)

{-| Tests that a failed call is classified by what it means for the caller, and
in particular that an account with no credit left, when its error body carries
one of the recognised markers, is not mistaken for one that is sending too
fast.

A failed call is an `Error`, and `Ai.Types.kind` maps it to an `ErrorKind`,
which says what the failure means for the caller: in particular, whether
sending the same request again could succeed. The first group of tests fixes
that mapping for a selection of cases rather than all of them. It covers the
statuses 400, 401, 403, 404, 408, 409, 429, 500, 502, 503 and 529. It covers
four kinds of `Transport` failure, which is a failure other than an error
answer from the provider: a network error, a timeout, a malformed URL, and a
successful answer whose body could not be read. And it checks that an
`OutOfCredit` error with status 429 is `QuotaExhausted` rather than
`RateLimited`.

A provider can answer 429 for two reasons that need opposite handling. One is a
rate limit: the caller is sending too fast and should back off and retry. The
other is being out of credit: the account's balance is empty, and no amount of
retrying will help until credit is added. The status cannot tell them apart;
only the error body can. `Ai.Types.quotaExhausted` looks for the markers a
provider puts in that body, and the second group of tests fixes which markers
count and under which status. Under 429 the markers are `insufficient_quota`
and `credit_balance_exhausted`. `quotaExhausted` also treats the phrase "credit
balance is too low" as a marker under 400, where it separates an out-of-credit
answer from an ordinary rejected request.

The third group checks that `Ai.Wire.apiError` makes that decision on the whole
raw body. The error parser it is given reduces OpenAI's body to its message,
and OpenAI's markers are not in the message, so a decision taken on the parsed
message would call an empty balance a rate limit. The group also checks that
`Ai.Types.errorToString` renders an out-of-credit error as it renders any other
API error, as the status and the message.

-}

import Ai.OpenAiCompat as Compat
import Ai.Types as Types exposing (Error(..), ErrorKind(..))
import Ai.Wire as Wire
import Expect
import Http
import Test exposing (Test, describe, test)


{-| An out-of-credit error body in OpenAI's format. Its `error` object carries
both of the markers recognised under 429, `insufficient_quota` as its `type`
and `credit_balance_exhausted` as its `code`, and neither appears in its
`message`.
-}
openAiQuotaBody : String
openAiQuotaBody =
    """{"error":{"message":"You have no credits remaining. Add credits to continue using the API at https://platform.openai.com/settings/organization/billing/.","type":"insufficient_quota","param":null,"code":"credit_balance_exhausted"}}"""


{-| An error body in OpenAI's format for an ordinary rate limit, with the same
shape as `openAiQuotaBody` but none of its out-of-credit markers.
-}
openAiRateBody : String
openAiRateBody =
    """{"error":{"message":"Rate limit reached for gpt-5-mini.","type":"requests","param":null,"code":"rate_limit_exceeded"}}"""


{-| An out-of-credit error body in Anthropic's format. Its one marker is the
phrase "credit balance is too low", which, unlike OpenAI's markers, sits inside
its `message`.
-}
anthropicCreditBody : String
anthropicCreditBody =
    """{"type":"error","error":{"type":"invalid_request_error","message":"Your credit balance is too low to access the Anthropic API. Please go to Plans & Billing to upgrade or purchase credits."}}"""


{-| Returns the message the OpenAI-format codec's error parser takes from
`body`, ignoring the status, in the form `Ai.Wire.apiError` expects.

For the bodies in this module that is `error.message` alone, so the
out-of-credit markers are gone from what it returns.

-}
compat : Int -> String -> String
compat _ body =
    Compat.errorMessage body


{-| The whole test suite: error kinds by status and transport failure, the
out-of-credit markers, and `Ai.Wire.apiError` deciding on the raw body.
-}
suite : Test
suite =
    describe "Ai.Types.kind and Wire.apiError"
        [ describe "status and transport classification"
            [ test "429 is RateLimited" <|
                \_ -> Types.kind (ApiError { status = 429, message = "" }) |> Expect.equal RateLimited
            , test "408 is Timeout" <|
                \_ -> Types.kind (ApiError { status = 408, message = "" }) |> Expect.equal Timeout
            , test "409 is Transient" <|
                \_ -> Types.kind (ApiError { status = 409, message = "" }) |> Expect.equal Transient
            , test "5xx is Transient" <|
                \_ ->
                    List.map (\status -> Types.kind (ApiError { status = status, message = "" })) [ 500, 502, 503, 529 ]
                        |> Expect.equal [ Transient, Transient, Transient, Transient ]
            , test "400 is Invalid — a rejected request is not re-sent unchanged" <|
                \_ -> Types.kind (ApiError { status = 400, message = "" }) |> Expect.equal Invalid
            , test "401/403/404 are Invalid" <|
                \_ ->
                    List.map (\status -> Types.kind (ApiError { status = status, message = "" })) [ 401, 403, 404 ]
                        |> Expect.equal [ Invalid, Invalid, Invalid ]
            , test "a network error is Transient" <|
                \_ -> Types.kind (Transport Http.NetworkError) |> Expect.equal Transient
            , test "a client timeout is Timeout" <|
                \_ -> Types.kind (Transport Http.Timeout) |> Expect.equal Timeout
            , test "an undecodable body is Invalid" <|
                \_ -> Types.kind (Transport (Http.BadBody "x")) |> Expect.equal Invalid
            , test "a bad url is Invalid" <|
                \_ -> Types.kind (Transport (Http.BadUrl "x")) |> Expect.equal Invalid
            , test "OutOfCredit is QuotaExhausted" <|
                \_ -> Types.kind (OutOfCredit { status = 429, message = "" }) |> Expect.equal QuotaExhausted
            ]
        , describe "quotaExhausted markers"
            [ test "OpenAI's production body, on 429" <|
                \_ -> Types.quotaExhausted 429 openAiQuotaBody |> Expect.equal True
            , test "either OpenAI marker alone suffices" <|
                \_ ->
                    ( Types.quotaExhausted 429 """{"error":{"type":"insufficient_quota"}}"""
                    , Types.quotaExhausted 429 """{"error":{"code":"credit_balance_exhausted"}}"""
                    )
                        |> Expect.equal ( True, True )
            , test "a plain rate limit is not a quota failure" <|
                \_ -> Types.quotaExhausted 429 openAiRateBody |> Expect.equal False
            , test "the OpenAI marker under another status does not count" <|
                \_ ->
                    List.map (\status -> Types.quotaExhausted status openAiQuotaBody) [ 200, 400, 500 ]
                        |> Expect.equal [ False, False, False ]
            , test "Anthropic's low-balance 400" <|
                \_ -> Types.quotaExhausted 400 anthropicCreditBody |> Expect.equal True
            , test "an ordinary 400 is not a quota failure" <|
                \_ -> Types.quotaExhausted 400 """{"error":{"message":"Unsupported parameter: 'temperature'"}}""" |> Expect.equal False
            ]
        , describe "Wire.apiError decides on the raw body"
            [ test "the quota body becomes OutOfCredit even though the parser keeps only the message" <|
                \_ ->
                    Wire.apiError compat 429 openAiQuotaBody
                        |> Expect.equal
                            (OutOfCredit
                                { status = 429
                                , message = "You have no credits remaining. Add credits to continue using the API at https://platform.openai.com/settings/organization/billing/."
                                }
                            )
            , test "a rate-limit body stays ApiError" <|
                \_ ->
                    Wire.apiError compat 429 openAiRateBody
                        |> Expect.equal (ApiError { status = 429, message = "Rate limit reached for gpt-5-mini." })
            , test "the message renders as any API error does" <|
                \_ ->
                    Types.errorToString (OutOfCredit { status = 429, message = "no credit" })
                        |> Expect.equal "api error 429: no credit"
            ]
        ]
