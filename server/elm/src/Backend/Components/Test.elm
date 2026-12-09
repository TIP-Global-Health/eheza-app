module Backend.Components.Test exposing (all)

{-| The batch-download loop, driven through each page's own `update`, so the
Completion, Statistical Queries and Scoreboard configs are all exercised.

Each scenario feeds batch responses into the page's `update`, then reads the
page data the way its view does: the badge from `syncStatusAndProgress` and
the text from `syncExplanation`. The tests therefore pin what the user sees,
not where the failure is recorded.

-}

import App.Types exposing (Language(..), Site(..))
import Backend.Completion.Model exposing (CompletionData)
import Backend.Completion.Update
import Backend.Components.Model exposing (ReportParams, SelectedEntity(..))
import Backend.Model exposing (ModelBackend, emptyModelBackend)
import Backend.Reports.Model exposing (ReportsData)
import Backend.Reports.Update
import Backend.Scoreboard.Model exposing (ScoreboardData)
import Backend.Scoreboard.Update
import Dict
import EverySet
import Expect
import Http
import Json.Decode
import Json.Encode
import Pages.Components.Utils exposing (syncExplanation, syncStatusAndProgress)
import RemoteData exposing (RemoteData(..))
import Test exposing (Test, describe, test)


{-| One page's view of the download loop, with its own types closed over.

  - `fresh`: the model right after the page data arrived, before any batch.
  - `undecodable`: the model when the page data failed to decode.
  - `batch n`: a successful batch with no records and `n` still to come.
  - `respond`: feeds a raw batch response with no payload of its own
    (a failure, `Loading` or `NotAsked`).
  - `badge` / `explanation`: what the page shows, or `Nothing` when the page
    holds no data (none loaded, or it failed to decode).

-}
type alias Page =
    { name : String
    , fresh : ModelBackend
    , undecodable : ModelBackend
    , batch : Int -> ModelBackend -> ModelBackend
    , respond : (Http.Error -> RemoteData Http.Error Never) -> Http.Error -> ModelBackend -> ModelBackend
    , badge : ModelBackend -> Maybe ( String, String )
    , explanation : Language -> ModelBackend -> Maybe String
    , dataPresent : ModelBackend -> String
    }


emptyParams : ReportParams
emptyParams =
    { province = Nothing
    , district = Nothing
    , sector = Nothing
    , cell = Nothing
    , village = Nothing
    , healthCenter = Nothing
    }


{-| Turns a payload-free response into one of the page's own `WebData`
types. `Never` has no values, so a `Success` cannot reach here.
-}
retype : RemoteData Http.Error Never -> RemoteData Http.Error a
retype response =
    RemoteData.map never response


{-| Describes what the page holds, to check a response did not create or
clobber page data it should leave alone.
-}
describeData : Maybe (Result Json.Decode.Error a) -> String
describeData data =
    case data of
        Just (Err _) ->
            "decode error"

        Just (Ok _) ->
            "loaded"

        Nothing ->
            "nothing"


decodeError : Json.Decode.Error
decodeError =
    Json.Decode.Failure "Expecting an OBJECT" Json.Encode.null


okData : Maybe (Result Json.Decode.Error a) -> Maybe a
okData =
    Maybe.andThen Result.toMaybe



-- COMPLETION


completionData : CompletionData
completionData =
    { site = SiteRwanda
    , entityName = "Nyange"
    , entityType = EntityHealthCenter
    , params = emptyParams
    , acuteIllnessData = []
    , childScoreboardData = []
    , hivData = []
    , homeVisitData = []
    , ncdData = []
    , nutritionIndividualData = []
    , nutritionGroupData = []
    , prenatalData = []
    , tuberculosisData = []
    , wellChildData = []
    , remainingForDownload = Nothing
    , downloadError = Nothing
    }


completionDownloaded : CompletionData -> Int
completionDownloaded data =
    List.length data.acuteIllnessData
        + List.length data.childScoreboardData
        + List.length data.hivData
        + List.length data.homeVisitData
        + List.length data.ncdData
        + List.length data.nutritionIndividualData
        + List.length data.nutritionGroupData
        + List.length data.prenatalData
        + List.length data.tuberculosisData
        + List.length data.wellChildData


completionUpdate : Backend.Completion.Model.Msg -> ModelBackend -> ModelBackend
completionUpdate msg model =
    (Backend.Completion.Update.update "http://localhost" "token" msg model).model


completionPage : Page
completionPage =
    { name = "Completion"
    , fresh = { emptyModelBackend | completionData = Just (Ok completionData) }
    , undecodable = { emptyModelBackend | completionData = Just (Err decodeError) }
    , batch =
        \remaining ->
            completionUpdate
                (Backend.Completion.Model.HandleSyncResponse
                    (Success
                        { acuteIllnessData = []
                        , childScoreboardData = []
                        , hivData = []
                        , homeVisitData = []
                        , ncdData = []
                        , nutritionIndividualData = []
                        , nutritionGroupData = []
                        , prenatalData = []
                        , tuberculosisData = []
                        , wellChildData = []
                        , totalRemaining = remaining
                        , lastIdSynced = 100
                        }
                    )
                )
    , respond =
        \toResponse error ->
            completionUpdate (Backend.Completion.Model.HandleSyncResponse (retype (toResponse error)))
    , badge =
        \model ->
            okData model.completionData
                |> Maybe.map (\data -> syncStatusAndProgress (completionDownloaded data) data.remainingForDownload data.downloadError)
    , explanation =
        \language model ->
            okData model.completionData
                |> Maybe.map (\data -> syncExplanation language data.downloadError)
    , dataPresent = .completionData >> describeData
    }



-- STATISTICAL QUERIES


reportsData : ReportsData
reportsData =
    { site = SiteRwanda
    , features = EverySet.empty
    , entityName = "Nyange"
    , entityType = EntityHealthCenter
    , params = emptyParams
    , records = []
    , nutritionReportData = Nothing
    , remainingForDownload = Nothing
    , downloadError = Nothing
    }


reportsUpdate : Backend.Reports.Model.Msg -> ModelBackend -> ModelBackend
reportsUpdate msg model =
    (Backend.Reports.Update.update "http://localhost" "token" msg model).model


reportsPage : Page
reportsPage =
    { name = "Statistical Queries"
    , fresh = { emptyModelBackend | reportsData = Just (Ok reportsData) }
    , undecodable = { emptyModelBackend | reportsData = Just (Err decodeError) }
    , batch =
        \remaining ->
            reportsUpdate
                (Backend.Reports.Model.HandleSyncResponse
                    (Success { records = [], totalRemaining = remaining, lastIdSynced = 100 })
                )
    , respond =
        \toResponse error ->
            reportsUpdate (Backend.Reports.Model.HandleSyncResponse (retype (toResponse error)))
    , badge =
        \model ->
            okData model.reportsData
                |> Maybe.map (\data -> syncStatusAndProgress (List.length data.records) data.remainingForDownload data.downloadError)
    , explanation =
        \language model ->
            okData model.reportsData
                |> Maybe.map (\data -> syncExplanation language data.downloadError)
    , dataPresent = .reportsData >> describeData
    }



-- SCOREBOARD


{-| Burundi, so one page runs on a site other than Rwanda. The download loop
should not care.
-}
scoreboardData : ScoreboardData
scoreboardData =
    { site = SiteBurundi
    , entityName = "Nyange"
    , entityType = EntityVillage
    , params = emptyParams
    , records = []
    , remainingForDownload = Nothing
    , downloadError = Nothing
    }


scoreboardUpdate : Backend.Scoreboard.Model.Msg -> ModelBackend -> ModelBackend
scoreboardUpdate msg model =
    (Backend.Scoreboard.Update.update "http://localhost" "token" msg model).model


scoreboardPage : Page
scoreboardPage =
    { name = "Scoreboard"
    , fresh = { emptyModelBackend | scoreboardData = Just (Ok scoreboardData) }
    , undecodable = { emptyModelBackend | scoreboardData = Just (Err decodeError) }
    , batch =
        \remaining ->
            scoreboardUpdate
                (Backend.Scoreboard.Model.HandleSyncResponse
                    (Success { records = [], totalRemaining = remaining, lastIdSynced = 100 })
                )
    , respond =
        \toResponse error ->
            scoreboardUpdate (Backend.Scoreboard.Model.HandleSyncResponse (retype (toResponse error)))
    , badge =
        \model ->
            okData model.scoreboardData
                |> Maybe.map (\data -> syncStatusAndProgress (List.length data.records) data.remainingForDownload data.downloadError)
    , explanation =
        \language model ->
            okData model.scoreboardData
                |> Maybe.map (\data -> syncExplanation language data.downloadError)
    , dataPresent = .scoreboardData >> describeData
    }



-- ERRORS


serverError : Http.Error
serverError =
    Http.BadStatus
        { url = "http://localhost/api/reports-data"
        , status = { code = 500, message = "Internal Server Error" }
        , headers = Dict.empty
        , body = "{\"title\": \"Database connection lost\"}"
        }


fail : Http.Error -> RemoteData Http.Error Never
fail =
    Failure


status : Maybe ( String, String ) -> Maybe String
status =
    Maybe.map Tuple.first



-- TESTS


pageTests : Page -> Test
pageTests page =
    let
        failed error =
            page.respond fail error
    in
    describe page.name
        [ test "When a download batch fails, the badge reads FAILED instead of PENDING or IN PROCESS" <|
            \_ ->
                -- The very first batch fails: before it, the badge read
                -- PENDING 0 / 0, and it must not stay there.
                page.fresh
                    |> failed Http.Timeout
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "FAILED")
        , test "A failure after some batches have arrived also shows FAILED, not a frozen IN PROCESS" <|
            \_ ->
                -- One batch arrives with 7 records still to come, then the
                -- next batch fails on a lost connection.
                page.fresh
                    |> page.batch 7
                    |> failed Http.NetworkError
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "FAILED")
        , test "A failure after several batches also shows FAILED" <|
            \_ ->
                page.fresh
                    |> page.batch 20
                    |> page.batch 10
                    |> failed serverError
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "FAILED")
        , test "The page gives the reason for the failure in plain words" <|
            \_ ->
                -- The server's message ("title" of the error body) must
                -- reach the text under the badge. The expected phrases are
                -- what `Utils.WebData.errorString` gives for these errors,
                -- written out because that module does not expose it.
                page.fresh
                    |> page.batch 7
                    |> failed serverError
                    |> page.explanation English
                    |> Maybe.map (String.contains "Database connection lost")
                    |> Expect.equal (Just True)
        , test "The page gives the reason for a failed first batch" <|
            \_ ->
                page.fresh
                    |> failed Http.Timeout
                    |> page.explanation English
                    |> Maybe.map (String.contains "The network request timed out.")
                    |> Expect.equal (Just True)
        , test "The page no longer asks the user to wait once a batch failed" <|
            \_ ->
                page.fresh
                    |> failed Http.NetworkError
                    |> page.explanation English
                    |> Maybe.map (String.toLower >> String.contains "wait")
                    |> Expect.equal (Just False)
        , test "Downloads that succeed load as before and end at COMPLETED" <|
            \_ ->
                page.fresh
                    |> page.batch 20
                    |> page.batch 10
                    |> page.batch 0
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "COMPLETED")
        , test "A successful download in progress shows IN PROCESS" <|
            \_ ->
                page.fresh
                    |> page.batch 7
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "IN PROCESS")
        , test "A successful download keeps asking the user to wait while it runs" <|
            \_ ->
                -- Guard: the explanation for a healthy download is unchanged.
                page.fresh
                    |> page.batch 7
                    |> page.explanation English
                    |> Expect.equal (Just "Downloading data from the server. Please wait until the download completes before selecting a report.")
        , test "Before any batch has come back the badge reads PENDING" <|
            \_ ->
                page.fresh
                    |> page.badge
                    |> Expect.equal (Just ( "PENDING", "0 / 0" ))
        , test "A response still loading is not a failure" <|
            \_ ->
                page.fresh
                    |> page.batch 7
                    |> page.respond (always Loading) Http.Timeout
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "IN PROCESS")
        , test "A response not asked for is not a failure" <|
            \_ ->
                page.fresh
                    |> page.respond (always NotAsked) Http.Timeout
                    |> page.badge
                    |> status
                    |> Expect.equal (Just "PENDING")
        , test "A failed batch when the page holds no data does not invent any" <|
            \_ ->
                emptyModelBackend
                    |> failed Http.Timeout
                    |> page.dataPresent
                    |> Expect.equal "nothing"
        , test "A failed batch leaves page data that failed to decode as a decode error" <|
            \_ ->
                -- The page shows its own decode error in this case; a failed
                -- batch must not replace it with something else.
                page.undecodable
                    |> failed Http.Timeout
                    |> page.dataPresent
                    |> Expect.equal "decode error"
        ]


all : Test
all =
    describe "Batch download loop"
        [ pageTests completionPage
        , pageTests reportsPage
        , pageTests scoreboardPage
        ]
