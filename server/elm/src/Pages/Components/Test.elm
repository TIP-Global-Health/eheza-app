module Pages.Components.Test exposing (all)

{-| The download badge and the text under it, shared by the Completion,
Statistical Queries and Scoreboard pages.

The expected reasons are the phrases `Utils.WebData.errorString` gives for
each error, written out.

-}

import App.Types exposing (Language(..))
import Dict
import Expect
import Http
import Pages.Components.Utils exposing (syncExplanation, syncStatusAndProgress)
import Test exposing (Test, describe, test)


downloadingExplanation : String
downloadingExplanation =
    "Downloading data from the server. Please wait until the download completes before selecting a report."


badStatus : String -> Http.Error
badStatus body =
    Http.BadStatus
        { url = "http://localhost/api/reports-data"
        , status = { code = 500, message = "Internal Server Error" }
        , headers = Dict.empty
        , body = body
        }


{-| Every shape of `Http.Error`, with the plain-words reason the page should
give for it.
-}
errorsWithReasons : List ( String, Http.Error, String )
errorsWithReasons =
    [ ( "a bad URL", Http.BadUrl "not a url", "URL is not valid." )
    , ( "a reply the page cannot read"
      , Http.BadPayload "Expecting an OBJECT with a field named `data`"
            { url = "http://localhost/api/reports-data"
            , status = { code = 200, message = "OK" }
            , headers = Dict.empty
            , body = "[]"
            }
      , "Expecting an OBJECT with a field named `data`"
      )
    , ( "a server error with a message", badStatus "{\"title\": \"Database connection lost\"}", "Database connection lost" )
    , ( "a server error without a message", badStatus "<html>Bad gateway</html>", "Internal Server Error" )
    , ( "a network error", Http.NetworkError, "There was a network error." )
    , ( "a timeout", Http.Timeout, "The network request timed out." )
    ]


statusTests : Test
statusTests =
    describe "syncStatusAndProgress"
        [ test "When a download batch fails, the badge reads FAILED instead of PENDING" <|
            \_ ->
                -- The first batch failed, so nothing was downloaded and the
                -- remaining count was never learned.
                syncStatusAndProgress 0 Nothing (Just Http.Timeout)
                    |> Tuple.first
                    |> Expect.equal "FAILED"
        , test "A failure after some batches have arrived also shows FAILED, not a frozen IN PROCESS" <|
            \_ ->
                syncStatusAndProgress 40 (Just 60) (Just Http.NetworkError)
                    |> Tuple.first
                    |> Expect.equal "FAILED"
        , describe "Every kind of failure reads FAILED" <|
            List.map
                (\( name, error, _ ) ->
                    test name <|
                        \_ ->
                            syncStatusAndProgress 40 (Just 60) (Just error)
                                |> Tuple.first
                                |> Expect.equal "FAILED"
                )
                errorsWithReasons
        , test "Downloads that succeed end at COMPLETED" <|
            \_ ->
                syncStatusAndProgress 100 (Just 0) Nothing
                    |> Expect.equal ( "COMPLETED", "100 / 100" )
        , test "A download with nothing to download ends at COMPLETED" <|
            \_ ->
                syncStatusAndProgress 0 (Just 0) Nothing
                    |> Expect.equal ( "COMPLETED", "0 / 0" )
        , test "A download in progress without a failure reads IN PROCESS" <|
            \_ ->
                syncStatusAndProgress 40 (Just 60) Nothing
                    |> Expect.equal ( "IN PROCESS", "40 / 100" )
        , test "Before any batch has come back without a failure the badge reads PENDING" <|
            \_ ->
                syncStatusAndProgress 0 Nothing Nothing
                    |> Expect.equal ( "PENDING", "0 / 0" )
        ]


explanationTests : Test
explanationTests =
    describe "syncExplanation"
        [ describe "The page says that the download failed and gives the reason in plain words" <|
            List.map
                (\( name, error, reason ) ->
                    test name <|
                        \_ ->
                            let
                                explanation =
                                    syncExplanation English (Just error)
                            in
                            Expect.all
                                [ \text -> Expect.equal True (String.contains reason text)
                                , \text -> Expect.equal True (String.contains "fail" (String.toLower text))
                                ]
                                explanation
                )
                errorsWithReasons
        , test "The page says to reload the page to try again" <|
            \_ ->
                syncExplanation English (Just Http.Timeout)
                    |> String.toLower
                    |> String.contains "reload"
                    |> Expect.equal True
        , test "The page no longer asks the user to wait once a batch failed" <|
            \_ ->
                syncExplanation English (Just Http.NetworkError)
                    |> String.toLower
                    |> String.contains "wait"
                    |> Expect.equal False
        , test "A failed download is not explained as a download in progress" <|
            \_ ->
                syncExplanation English (Just Http.NetworkError)
                    |> Expect.notEqual downloadingExplanation
        , describe "The reason is given in every language" <|
            List.map
                (\( name, language ) ->
                    test name <|
                        \_ ->
                            -- No translation exists yet for these phrases, so
                            -- every language falls back to the English text.
                            syncExplanation language (Just Http.Timeout)
                                |> String.contains "The network request timed out."
                                |> Expect.equal True
                )
                [ ( "English", English ), ( "Kinyarwanda", Kinyarwanda ), ( "Kirundi", Kirundi ), ( "Somali", Somali ) ]
        , test "Without a failure the page still asks the user to wait for the download" <|
            \_ ->
                syncExplanation English Nothing
                    |> Expect.equal downloadingExplanation
        ]


{-| A server error with neither a JSON title nor a status message, as over
HTTP/2, or with a blank title.
-}
serverErrorWithoutMessageTests : Test
serverErrorWithoutMessageTests =
    let
        error body =
            Http.BadStatus
                { url = "http://localhost/api/reports-data"
                , status = { code = 504, message = "" }
                , headers = Dict.empty
                , body = body
                }
    in
    describe "A server error with no message"
        [ test "gives the status code as the reason" <|
            \_ ->
                syncExplanation English (Just (error "<html>Gateway Timeout</html>"))
                    |> String.contains "The server answered with error 504"
                    |> Expect.equal True
        , test "with a blank title also gives the status code" <|
            \_ ->
                syncExplanation English (Just (error "{\"title\": \" \"}"))
                    |> String.contains "The server answered with error 504"
                    |> Expect.equal True
        ]


all : Test
all =
    describe "Pages.Components.Utils"
        [ statusTests
        , serverErrorWithoutMessageTests
        , explanationTests
        ]
