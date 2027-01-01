module SyncManager.Test exposing (all)

import Activity.Model exposing (Activity(..), ChildActivity(..))
import AssocList as Dict
import Backend.Dashboard.Model exposing (DashboardStatsRaw)
import Backend.WellChildActivity.Model exposing (WellChildActivity(..))
import Device.Model exposing (Device)
import EverySet
import Expect
import Http
import Json.Encode
import List.Zipper as Zipper exposing (Zipper)
import Pages.Page exposing (Page(..), SessionPage(..), UserPage(..))
import RemoteData
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Encoder
import SyncManager.Model
    exposing
        ( BackendAuthorityEntity(..)
        , BackendGeneralEntity(..)
        , DownloadPhotosStatus(..)
        , DownloadSyncResponse
        , IndexDbQueryUploadPhotoResultRecord
        , IndexDbSaveError(..)
        , Model
        , Msg(..)
        , Site(..)
        , SyncCycle(..)
        , SyncInfoAuthority
        , SyncInfoStatus(..)
        , SyncStatus(..)
        , UploadFileError(..)
        , UploadMethod(..)
        , UploadRec
        , downloadRequestTimeout
        , emptySyncInfoAuthority
        , emptyUploadRec
        )
import SyncManager.Update
import SyncManager.Utils exposing (determineDownloadPhotosStatus, determineSyncStatus, getSyncSpeedForSubscriptions, pageAllowsBackgroundRefresh, syncInfoAuthorityForPort, syncInfoAuthorityFromPort)
import Test exposing (Test, describe, test)
import TestFixtures exposing (testPerson, testSyncManagerModel)
import Time


testDevice : Device
testDevice =
    { accessToken = ""
    , refreshToken = ""
    , backendUrl = ""
    , deviceId = Nothing
    }


emptyGeneralResponse : DownloadSyncResponse BackendGeneralEntity
emptyGeneralResponse =
    { entities = []
    , revisionCount = 0
    , deviceName = ""
    , rollbarToken = ""
    , site = SiteUnknown
    , features = EverySet.empty
    }


{-| An edit of a person who already has a photo, waiting to be uploaded. The
photo rows are the ones the service worker made for photos taken here.
-}
encodedPersonEdit : List ( Int, String ) -> String
encodedPersonEdit uploadedPhotos =
    { entities =
        [ ( BackendAuthorityPerson
                { uuid = "person-uuid"
                , revision = 7
                , entity = { testPerson | avatarUrl = Just "https://example.com/sites/default/files/styles/patient-photo/public/photo.jpg" }
                }
          , UploadMethodUpdate
          )
        ]
    , remaining = 0
    , uploadPhotos =
        List.indexedMap
            (\index ( localId, url ) ->
                ( localId
                , { uuid = "photo-uuid-" ++ String.fromInt index
                  , photo = url
                  , localId = localId
                  , fileId = Just (100 + index)
                  }
                )
            )
            uploadedPhotos
            |> Dict.fromList
    }
        |> SyncManager.Encoder.encodeIndexDbQueryUploadAuthorityResultRecord 1
        |> Json.Encode.object
        |> Json.Encode.encode 0


{-| A download batch of authority records.
-}
authorityResponse : List BackendAuthorityEntity -> DownloadSyncResponse BackendAuthorityEntity
authorityResponse entities =
    { entities = entities
    , revisionCount = List.length entities
    , deviceName = ""
    , rollbarToken = ""
    , site = SiteUnknown
    , features = EverySet.empty
    }


{-| One person record at the given revision.
-}
personAtRevision : Int -> BackendAuthorityEntity
personAtRevision revision =
    BackendAuthorityPerson { uuid = "person-uuid", revision = revision, entity = testPerson }


{-| The device's health centres, with the sync cycle on the first one.
-}
authorities : String -> List String -> Zipper SyncInfoAuthority
authorities current others =
    authoritiesFrom 0 current others


{-| The same, with the current health centre's revision cursor at `cursor`.
-}
authoritiesFrom : Int -> String -> List String -> Zipper SyncInfoAuthority
authoritiesFrom cursor current others =
    let
        current_ =
            emptySyncInfoAuthority current
    in
    Zipper.from [] { current_ | lastFetchedRevisionId = cursor } (List.map emptySyncInfoAuthority others)


{-| A model whose general download is in flight, issued at time 5000 from `cursor`.
-}
downloadingGeneral : Int -> Model
downloadingGeneral cursor =
    let
        syncInfoGeneral =
            testSyncManagerModel.syncInfoGeneral
    in
    { testSyncManagerModel
        | syncStatus = SyncDownloadGeneral RemoteData.Loading
        , syncInfoGeneral = { syncInfoGeneral | lastFetchedRevisionId = cursor }
        , downloadRequestTime = Time.millisToPosix 5000
    }


{-| A model whose authority download is in flight, issued at `time`.
-}
downloadingAuthority : Zipper SyncInfoAuthority -> Int -> Model
downloadingAuthority zipper time =
    { testSyncManagerModel
        | syncStatus = SyncDownloadAuthority RemoteData.Loading
        , syncInfoAuthorities = Just zipper
        , downloadRequestTime = Time.millisToPosix time
    }


{-| A model whose statistics download is in flight.
-}
downloadingStats : Zipper SyncInfoAuthority -> Model
downloadingStats zipper =
    { testSyncManagerModel
        | syncStatus = SyncDownloadAuthorityDashboardStats RemoteData.Loading
        , syncInfoAuthorities = Just zipper
    }


{-| IndexedDB's acknowledgement that the batch stamped `timestamp` was saved.
-}
authorityBatchSaved : String -> Msg
authorityBatchSaved timestamp =
    Json.Encode.object
        [ ( "table", Json.Encode.string "Authority" )
        , ( "status", Json.Encode.string "Success" )
        , ( "timestamp", Json.Encode.string timestamp )
        ]
        |> SavedAtIndexDbHandle


runUpdate : Msg -> Model -> Model
runUpdate msg model =
    SyncManager.Update.update (Time.millisToPosix 0) DevicePage 0 testDevice msg model
        |> .model


{-| Each authority's revision cursor, in list order.
-}
cursors : Model -> List ( String, Int )
cursors model =
    model.syncInfoAuthorities
        |> Maybe.map (Zipper.toList >> List.map (\authority -> ( authority.uuid, authority.lastFetchedRevisionId )))
        |> Maybe.withDefault []


{-| Each authority's sync status, in list order.
-}
statuses : Model -> List ( String, SyncInfoStatus )
statuses model =
    model.syncInfoAuthorities
        |> Maybe.map (Zipper.toList >> List.map (\authority -> ( authority.uuid, authority.status )))
        |> Maybe.withDefault []


{-| A page of the group session.
-}
groupSessionPage : SessionPage -> Page
groupSessionPage =
    UserPage << SessionPage (toEntityUuid "session-uuid")


{-| The group session's child page, where a child's photo is taken among
their other activities.
-}
childPage : Page
childPage =
    groupSessionPage (ChildPage (toEntityUuid "child-uuid"))


{-| The group session's bulk Photo page, where every child's photo is taken.
-}
bulkPhotoPage : Page
bulkPhotoPage =
    groupSessionPage (ActivityPage (ChildActivity ChildPicture))


{-| Both pages on which sync was paused for photos.
-}
photoPages : List ( String, Page )
photoPages =
    [ ( "child page", childPage ), ( "bulk Photo page", bulkPhotoPage ) ]


{-| Pages that are neither of the two above, including pages of the same group
session and the individual encounters' own photo activity.
-}
otherPages : List ( String, Page )
otherPages =
    [ ( "clinical page", UserPage ClinicalPage )
    , ( "PIN page", PinCodePage )
    , ( "group session activities", groupSessionPage ActivitiesPage )
    , ( "group session attendance", groupSessionPage AttendancePage )
    , ( "group session Height activity", groupSessionPage (ActivityPage (ChildActivity Height)) )
    , ( "group session participants", groupSessionPage ParticipantsPage )
    , ( "group session mother page", groupSessionPage (MotherPage (toEntityUuid "mother-uuid")) )
    , ( "group session progress report", groupSessionPage (ProgressReportPage (toEntityUuid "child-uuid")) )
    , ( "Well Child photo activity", UserPage (WellChildActivityPage (toEntityUuid "encounter-uuid") WellChildPhoto) )
    ]


{-| A model with the sync cycle on, at `status`, holding the device's health
centres with the first one current.
-}
atStage : SyncStatus -> List String -> Model
atStage status healthCenters =
    { testSyncManagerModel
        | syncStatus = status
        , syncCycle = SyncCycleOn
        , syncInfoAuthorities =
            case healthCenters of
                [] ->
                    Nothing

                first :: rest ->
                    Just (authorities first rest)
    }


{-| An upload lane whose IndexedDB query found nothing left to send.
-}
uploadDone : UploadRec a
uploadDone =
    { emptyUploadRec | indexDbRemoteData = RemoteData.Success Nothing }


{-| A model at the same stage once that stage has sent or fetched everything
it had: the shape each stage is left in when nothing remains.
-}
finishStage : Model -> Model
finishStage model =
    let
        finished =
            case model.syncStatus of
                SyncDownloadAuthority _ ->
                    SyncDownloadAuthority (RemoteData.Success (authorityResponse []))

                SyncDownloadAuthorityDashboardStats _ ->
                    SyncDownloadAuthorityDashboardStats (RemoteData.Success (authorityResponse []))

                SyncDownloadGeneral _ ->
                    SyncDownloadGeneral (RemoteData.Success emptyGeneralResponse)

                SyncIdle ->
                    SyncIdle

                SyncReportIncident incident ->
                    SyncReportIncident incident

                SyncUploadAuthority _ ->
                    SyncUploadAuthority uploadDone

                SyncUploadGeneral _ ->
                    SyncUploadGeneral uploadDone

                SyncUploadPhoto _ _ ->
                    SyncUploadPhoto 0 (RemoteData.Success Nothing)

                SyncUploadScreenshot _ _ ->
                    SyncUploadScreenshot 0 (RemoteData.Success Nothing)

                SyncUploadWhatsApp _ ->
                    SyncUploadWhatsApp uploadDone
    in
    { model | syncStatus = finished }


{-| A readable name for the stage a model is at, with the current health
centre for the stages that go through them one by one.
-}
stageName : Model -> String
stageName model =
    let
        healthCenter =
            model.syncInfoAuthorities
                |> Maybe.map (\zipper -> " " ++ (Zipper.current zipper).uuid)
                |> Maybe.withDefault ""
    in
    case model.syncStatus of
        SyncDownloadAuthority _ ->
            "download authority" ++ healthCenter

        SyncDownloadAuthorityDashboardStats _ ->
            "download statistics" ++ healthCenter

        SyncDownloadGeneral _ ->
            "download general"

        SyncIdle ->
            "idle"

        SyncReportIncident _ ->
            "report incident"

        SyncUploadAuthority _ ->
            "upload authority" ++ healthCenter

        SyncUploadGeneral _ ->
            "upload general"

        SyncUploadPhoto _ _ ->
            "upload photo"

        SyncUploadScreenshot _ _ ->
            "upload screenshot"

        SyncUploadWhatsApp _ ->
            "upload whatsapp"


{-| The stages sync goes through on `page` over `ticks` ticks, each stage
finishing its work before the next tick, and the model it ends with.
-}
runSync : Page -> Int -> Model -> ( List String, Model )
runSync page ticks model =
    List.foldl
        (\_ ( visited, current ) ->
            let
                next =
                    determineSyncStatus page (finishStage current)
            in
            ( visited ++ [ stageName next ], next )
        )
        ( [], model )
        (List.range 1 ticks)


{-| Whether a stage is one the photo pages must not start: the photos, the
health centres' records that carry them, the WhatsApp reports, which can refer
to those records, and the downloads.
-}
notStartedOnPhotoPages : String -> Bool
notStartedOnPhotoPages name =
    name == "upload photo" || String.startsWith "upload authority" name || name == "upload whatsapp" || String.startsWith "download" name


{-| Each upload after photos as it is once it has sent everything, on a device
with one health centre.
-}
finishedUploadsAfterPhotos : List ( String, Model )
finishedUploadsAfterPhotos =
    [ ( "screenshots", atStage (SyncUploadScreenshot 0 (RemoteData.Success Nothing)) [ "hc-A" ] )
    , ( "general", atStage (SyncUploadGeneral uploadDone) [ "hc-A" ] )
    , ( "health centre records", atStage (SyncUploadAuthority uploadDone) [ "hc-A" ] )
    , ( "WhatsApp reports", atStage (SyncUploadWhatsApp uploadDone) [ "hc-A" ] )
    ]


{-| The upload lanes that `finishedUploadsAfterPhotos` left where they were on
`page`.
-}
uploadsHeldOn : Page -> List String
uploadsHeldOn page =
    finishedUploadsAfterPhotos
        |> List.filter (\( _, model ) -> stageName (determineSyncStatus page model) == stageName model)
        |> List.map Tuple.first


{-| The stage each photo page moves `model` to in one tick.
-}
nextStageOnPhotoPages : Model -> List ( String, String )
nextStageOnPhotoPages model =
    List.map (\( name, page ) -> ( name, stageName (determineSyncStatus page model) )) photoPages


{-| `stage` for each photo page, to compare with `nextStageOnPhotoPages`.
-}
onBothPhotoPages : a -> List ( String, a )
onBothPhotoPages stage =
    List.map (\( name, _ ) -> ( name, stage )) photoPages


{-| The parts of the model `determineSyncStatus` moves.
-}
syncPosition : Model -> ( SyncStatus, Maybe (Zipper SyncInfoAuthority) )
syncPosition model =
    ( model.syncStatus, model.syncInfoAuthorities )


{-| Whether the photo pages leave a model exactly where it was. Reports the
pages that moved it.
-}
photoPagesLeaveUnchanged : Model -> Expect.Expectation
photoPagesLeaveUnchanged model =
    photoPages
        |> List.filter (\( _, page ) -> syncPosition (determineSyncStatus page model) /= syncPosition model)
        |> List.map Tuple.first
        |> Expect.equal []


{-| A full cycle from idle on a device with two health centres, stage by stage.
-}
fullCycle : List String
fullCycle =
    [ "upload photo"
    , "upload screenshot"
    , "upload general"
    , "upload authority hc-A"
    , "upload authority hc-B"
    , "upload whatsapp"
    , "download general"
    , "download authority hc-A"
    , "download authority hc-B"
    , "download statistics hc-A"
    , "download statistics hc-B"
    , "idle"
    ]


{-| A device and its backend, for running the sync loop through
`SyncManager.Update.update` one tick at a time. The backend answers every
request the moment it is sent, so a request still loading between two ticks is
one that was in flight when the scenario began.

`requests` lists every request a tick sent, by stage. Download requests carry
the revision they download from, for example "download authority hc-A from 1".

-}
type alias World =
    { model : Model
    , time : Int
    , photosWaiting : Int
    , photoFailure : Maybe UploadFileError
    , requests : List String
    }


{-| The time the request in flight at the start of a scenario was sent.
-}
inFlightSince : Int
inFlightSince =
    10000


world : Model -> World
world model =
    { model = model
    , time = inFlightSince
    , photosWaiting = 0
    , photoFailure = Nothing
    , requests = []
    }


{-| The backend holds general revisions up to 3, and health centre revisions
up to 4 for hc-A and 2 for hc-B. Each download reply carries one revision.
-}
generalTop : Int
generalTop =
    3


authorityTop : String -> Int
authorityTop uuid =
    if uuid == "hc-A" then
        4

    else
        2


catchmentAreaAtRevision : Int -> BackendGeneralEntity
catchmentAreaAtRevision revision =
    BackendGeneralCatchmentArea { uuid = "catchment-area-uuid", revision = revision, entity = { name = "" } }


uploadedPhoto : IndexDbQueryUploadPhotoResultRecord
uploadedPhoto =
    { uuid = "photo-uuid", photo = "/cache-upload/images/photo.jpg", localId = 1, fileId = Just 100 }


{-| `world` with `msg` handled on `page`.
-}
deliver : Page -> Msg -> World -> World
deliver page msg current =
    { current
        | model =
            SyncManager.Update.update (Time.millisToPosix current.time) page 0 testDevice msg current.model
                |> .model
    }


{-| The backend's reply to the request in flight, if there is one, handled on
`page`. A download reply is followed by IndexedDB's acknowledgement that it was
saved; an upload query is answered with nothing to upload.
-}
answer : Page -> World -> World
answer page current =
    let
        model =
            current.model

        requestTime =
            Time.posixToMillis model.downloadRequestTime

        deliverAll msgs current_ =
            List.foldl (deliver page) current_ msgs

        whenQuerying record msg =
            if RemoteData.isLoading record.indexDbRemoteData then
                deliverAll [ msg ] current

            else
                current
    in
    case model.syncStatus of
        SyncDownloadAuthority RemoteData.Loading ->
            case model.syncInfoAuthorities of
                Just zipper ->
                    let
                        requested =
                            Zipper.current zipper

                        batch =
                            if requested.lastFetchedRevisionId < authorityTop requested.uuid then
                                [ personAtRevision (requested.lastFetchedRevisionId + 1) ]

                            else
                                []
                    in
                    deliverAll
                        [ BackendAuthorityFetchHandle zipper model.downloadRequestTime (RemoteData.Success (authorityResponse batch))
                        , authorityBatchSaved (String.fromInt requestTime)
                        ]
                        current

                Nothing ->
                    current

        SyncDownloadAuthorityDashboardStats RemoteData.Loading ->
            case model.syncInfoAuthorities of
                Just zipper ->
                    deliverAll [ BackendAuthorityDashboardStatsFetchHandle zipper (RemoteData.Success (authorityResponse [])) ] current

                Nothing ->
                    current

        SyncDownloadGeneral RemoteData.Loading ->
            let
                base =
                    model.syncInfoGeneral.lastFetchedRevisionId

                response =
                    if base < generalTop then
                        { emptyGeneralResponse | entities = [ catchmentAreaAtRevision (base + 1) ], revisionCount = generalTop - base - 1 }

                    else
                        emptyGeneralResponse
            in
            deliverAll
                [ BackendGeneralFetchHandle base model.downloadRequestTime (RemoteData.Success response)
                , BackendGeneralFetchedDataSavedHandle (String.fromInt requestTime)
                ]
                current

        SyncUploadAuthority record ->
            whenQuerying record (BackendUploadAuthority Nothing)

        SyncUploadGeneral record ->
            whenQuerying record (BackendUploadGeneral Nothing)

        SyncUploadPhoto _ RemoteData.Loading ->
            case current.photoFailure of
                Just error ->
                    deliverAll [ BackendUploadPhotoHandle (RemoteData.Failure error) ] current

                Nothing ->
                    if current.photosWaiting > 0 then
                        deliverAll [ BackendUploadPhotoHandle (RemoteData.Success (Just uploadedPhoto)) ]
                            { current | photosWaiting = current.photosWaiting - 1 }

                    else
                        deliverAll [ BackendUploadPhotoHandle (RemoteData.Success Nothing) ] current

        SyncUploadScreenshot _ RemoteData.Loading ->
            deliverAll [ BackendUploadScreenshotHandle (RemoteData.Success Nothing) ] current

        SyncUploadWhatsApp record ->
            whenQuerying record (BackendUploadWhatsApp Nothing)

        _ ->
            current


{-| Whether a stage is waiting on a request: a download or photo request, or
an IndexedDB query for records to upload.
-}
isWaiting : Model -> Bool
isWaiting model =
    case model.syncStatus of
        SyncDownloadAuthority webData ->
            RemoteData.isLoading webData

        SyncDownloadAuthorityDashboardStats webData ->
            RemoteData.isLoading webData

        SyncDownloadGeneral webData ->
            RemoteData.isLoading webData

        SyncIdle ->
            False

        SyncReportIncident _ ->
            False

        SyncUploadAuthority record ->
            RemoteData.isLoading record.indexDbRemoteData

        SyncUploadGeneral record ->
            RemoteData.isLoading record.indexDbRemoteData

        SyncUploadPhoto _ webData ->
            RemoteData.isLoading webData

        SyncUploadScreenshot _ webData ->
            RemoteData.isLoading webData

        SyncUploadWhatsApp record ->
            RemoteData.isLoading record.indexDbRemoteData


{-| The request a stage sends, with the revision a download starts from.
-}
requestName : Model -> String
requestName model =
    case model.syncStatus of
        SyncDownloadAuthority _ ->
            stageName model ++ " from " ++ String.fromInt (Maybe.withDefault 0 (Maybe.map (Zipper.current >> .lastFetchedRevisionId) model.syncInfoAuthorities))

        SyncDownloadGeneral _ ->
            stageName model ++ " from " ++ String.fromInt model.syncInfoGeneral.lastFetchedRevisionId

        _ ->
            stageName model


{-| The request a tick sent, if any: the stage started waiting, moved on to
another stage that waits, or a download was sent again at a later time.
-}
sentRequest : Model -> Model -> List String
sentRequest before after =
    if
        isWaiting after
            && (not (isWaiting before)
                    || requestName before
                    /= requestName after
                    || before.downloadRequestTime
                    /= after.downloadRequestTime
               )
    then
        [ requestName after ]

    else
        []


{-| One tick of the sync loop on `page`, 100 ms after the previous one, and
the backend's reply to what it sent.
-}
tick : Page -> World -> World
tick page current =
    let
        ticked =
            deliver page BackendFetchMain { current | time = current.time + 100 }
    in
    answer page { ticked | requests = current.requests ++ sentRequest current.model ticked.model }


{-| `ticks` ticks on `page`.
-}
stayOn : Page -> Int -> World -> World
stayOn page ticks current =
    List.foldl (\_ -> tick page) current (List.range 1 ticks)


{-| Ticks on `page` until `done`, for at most 100 ticks.
-}
runOnUntil : Page -> (Model -> Bool) -> World -> World
runOnUntil page done =
    let
        go fuel current =
            if fuel <= 0 then
                current

            else
                let
                    next =
                        tick page current
                in
                if done next.model then
                    next

                else
                    go (fuel - 1) next
    in
    go 100


{-| Ticks on `page` until one sends a request, for at most 5 ticks, with the
requests already in `world` cleared.
-}
untilFirstRequest : Page -> World -> World
untilFirstRequest page current =
    let
        go fuel world_ =
            if fuel <= 0 || not (List.isEmpty world_.requests) then
                world_

            else
                go (fuel - 1) (tick page world_)
    in
    go 5 { current | requests = [] }


{-| The nurse opens `page` while the request in flight is still out: it is
answered there, then the page stays open for 20 ticks.
-}
openWithRequestInFlight : Page -> World -> World
openWithRequestInFlight page =
    answer page >> stayOn page 20


{-| What the visit sent, with the requests already in `world` cleared.
-}
requestsDuring : (World -> World) -> World -> List String
requestsDuring visit current =
    visit { current | requests = [] } |> .requests


{-| A model at `status` with its download request sent at `inFlightSince`, on a
device with health centres hc-A and hc-B.
-}
inFlight : SyncStatus -> Model
inFlight status =
    let
        model =
            atStage status [ "hc-A", "hc-B" ]
    in
    { model | downloadRequestTime = Time.millisToPosix inFlightSince }


{-| Each download lane with its request in flight.
-}
downloadsInFlight : List ( String, Model )
downloadsInFlight =
    [ ( "general download", inFlight (SyncDownloadGeneral RemoteData.Loading) )
    , ( "health centre download", inFlight (SyncDownloadAuthority RemoteData.Loading) )
    , ( "statistics download", inFlight (SyncDownloadAuthorityDashboardStats RemoteData.Loading) )
    ]


{-| The photo lane with a photo being sent and `waiting` photos not yet
uploaded, counting that one.
-}
photoInFlight : Int -> World
photoInFlight waiting =
    let
        initial =
            world (inFlight (SyncUploadPhoto 0 RemoteData.Loading))
    in
    { initial | photosWaiting = waiting }


{-| A photo lane whose uploads fail with `error`.
-}
failingPhoto : UploadFileError -> World
failingPhoto error =
    let
        initial =
            photoInFlight 3
    in
    { initial | photoFailure = Just error }


{-| `( name, value )` for each photo page, with the page given to `toValue`.
-}
onEachPhotoPage : (Page -> a) -> List ( String, a )
onEachPhotoPage toValue =
    List.map (\( name, page ) -> ( name, toValue page )) photoPages


{-| What the backend has given the device: the general revision, each health
centre's revision and status.
-}
downloaded : Model -> ( Int, List ( String, Int ), List ( String, SyncInfoStatus ) )
downloaded model =
    ( model.syncInfoGeneral.lastFetchedRevisionId, cursors model, statuses model )


isIdle : Model -> Bool
isIdle model =
    model.syncStatus == SyncIdle


all : Test
all =
    describe "SyncManager"
        [ test "determineDownloadPhotosStatus progresses the photo lane while the data lane is downloading" <|
            \() ->
                determineDownloadPhotosStatus
                    { testSyncManagerModel
                        | syncStatus = SyncDownloadAuthority RemoteData.NotAsked
                        , downloadPhotosStatus = DownloadPhotosIdle
                        , syncCycle = SyncCycleOn
                    }
                    |> .downloadPhotosStatus
                    |> Expect.notEqual DownloadPhotosIdle
        , test "determineDownloadPhotosStatus keeps the photo lane idle when the sync cycle is paused" <|
            \() ->
                determineDownloadPhotosStatus
                    { testSyncManagerModel
                        | syncStatus = SyncIdle
                        , downloadPhotosStatus = DownloadPhotosIdle
                        , syncCycle = SyncCyclePause
                    }
                    |> .downloadPhotosStatus
                    |> Expect.equal DownloadPhotosIdle
        , test "SavedAtIndexDbHandle for a successful DeferredPhotos save kicks the photo lane out of idle" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "DeferredPhotos" )
                            , ( "status", Json.Encode.string "Success" )
                            , ( "timestamp", Json.Encode.string "" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    { testSyncManagerModel
                        | downloadPhotosStatus = DownloadPhotosIdle
                        , syncCycle = SyncCycleOn
                    }
                    |> .model
                    |> .downloadPhotosStatus
                    |> Expect.notEqual DownloadPhotosIdle
        , test "SavedAtIndexDbHandle records a storage-full error for a QuotaExceededError failure" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "Authority" )
                            , ( "status", Json.Encode.string "Failure" )
                            , ( "timestamp", Json.Encode.string "" )
                            , ( "reason", Json.Encode.string "QuotaExceededError" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    testSyncManagerModel
                    |> .model
                    |> .lastSaveError
                    |> Expect.equal (Just IndexDbSaveErrorStorageFull)
        , test "SavedAtIndexDbHandle records a non-quota failure as a generic save error" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "Authority" )
                            , ( "status", Json.Encode.string "Failure" )
                            , ( "timestamp", Json.Encode.string "" )
                            , ( "reason", Json.Encode.string "BulkError" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    testSyncManagerModel
                    |> .model
                    |> .lastSaveError
                    |> Expect.equal (Just (IndexDbSaveErrorOther "BulkError"))
        , test "SavedAtIndexDbHandle clears a previous save error on a successful save" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "AuthorityStats" )
                            , ( "status", Json.Encode.string "Success" )
                            , ( "timestamp", Json.Encode.string "" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    { testSyncManagerModel | lastSaveError = Just IndexDbSaveErrorStorageFull }
                    |> .model
                    |> .lastSaveError
                    |> Expect.equal Nothing

        -- The download lanes complete only on save success, so a batch-save
        -- failure must park the waiting lane back to idle (retried next
        -- cycle) instead of leaving it Loading forever. downloadRequestTime
        -- is set explicitly in each test, so the in-flight request
        -- timestamp is "0".
        , test "SavedAtIndexDbHandle parks a Loading Authority download lane to idle when its batch save fails" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "Authority" )
                            , ( "status", Json.Encode.string "Failure" )
                            , ( "timestamp", Json.Encode.string "0" )
                            , ( "reason", Json.Encode.string "QuotaExceededError" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    { testSyncManagerModel
                        | syncStatus = SyncDownloadAuthority RemoteData.Loading
                        , downloadRequestTime = Time.millisToPosix 0
                    }
                    |> .model
                    |> .syncStatus
                    |> Expect.equal SyncIdle
        , test "SavedAtIndexDbHandle parks a Loading General download lane to idle when its batch save fails" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "General" )
                            , ( "status", Json.Encode.string "Failure" )
                            , ( "timestamp", Json.Encode.string "0" )
                            , ( "reason", Json.Encode.string "QuotaExceededError" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    { testSyncManagerModel
                        | syncStatus = SyncDownloadGeneral RemoteData.Loading
                        , downloadRequestTime = Time.millisToPosix 0
                    }
                    |> .model
                    |> .syncStatus
                    |> Expect.equal SyncIdle
        , test "SavedAtIndexDbHandle ignores a save failure from a superseded (timed-out) request" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "Authority" )
                            , ( "status", Json.Encode.string "Failure" )
                            , ( "timestamp", Json.Encode.string "999" )
                            , ( "reason", Json.Encode.string "QuotaExceededError" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    { testSyncManagerModel
                        | syncStatus = SyncDownloadAuthority RemoteData.Loading
                        , downloadRequestTime = Time.millisToPosix 0
                    }
                    |> .model
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadAuthority RemoteData.Loading)
        , test "a late authority download response is applied while its authority and base revision are unchanged" <|
            \() ->
                downloadingAuthority (authorities "hc-A" [ "hc-B" ]) 5000
                    |> runUpdate
                        (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ])
                            (Time.millisToPosix 1000)
                            (RemoteData.Success (authorityResponse [ personAtRevision 900 ]))
                        )
                    |> runUpdate (authorityBatchSaved "5000")
                    |> cursors
                    |> Expect.equal [ ( "hc-A", 900 ), ( "hc-B", 0 ) ]
        , test "an authority download response is dropped when its authority was removed and re-added since the request" <|
            \() ->
                downloadingAuthority (authorities "hc-A" [ "hc-B" ]) 5000
                    |> runUpdate
                        (BackendAuthorityFetchHandle (authoritiesFrom 5000 "hc-A" [ "hc-B" ])
                            (Time.millisToPosix 5000)
                            (RemoteData.Success (authorityResponse [ personAtRevision 5900 ]))
                        )
                    |> (\model -> ( model.syncStatus, model.downloadAuthorityResponse ))
                    |> Expect.equal ( SyncDownloadAuthority RemoteData.NotAsked, RemoteData.NotAsked )
        , test "a superseded authority download response whose base revision moved is ignored while a newer request is in flight" <|
            \() ->
                downloadingAuthority (authoritiesFrom 500 "hc-A" [ "hc-B" ]) 5000
                    |> runUpdate
                        (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ])
                            (Time.millisToPosix 1000)
                            (RemoteData.Success (authorityResponse [ personAtRevision 500 ]))
                        )
                    |> (\model -> ( model.syncStatus, model.downloadAuthorityResponse ))
                    |> Expect.equal ( SyncDownloadAuthority RemoteData.Loading, RemoteData.NotAsked )
        , test "an authority download response is dropped when its authority is no longer current" <|
            \() ->
                downloadingAuthority (authorities "hc-B" [ "hc-A" ]) 5000
                    |> runUpdate
                        (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ])
                            (Time.millisToPosix 5000)
                            (RemoteData.Success (authorityResponse [ personAtRevision 900 ]))
                        )
                    |> (\model -> ( model.syncStatus, model.downloadAuthorityResponse ))
                    |> Expect.equal ( SyncDownloadAuthority RemoteData.NotAsked, RemoteData.NotAsked )
        , test "a saved authority batch moves the revision cursor of its own authority" <|
            \() ->
                downloadingAuthority (authorities "hc-A" [ "hc-B" ]) 5000
                    |> runUpdate
                        (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ])
                            (Time.millisToPosix 5000)
                            (RemoteData.Success (authorityResponse [ personAtRevision 900 ]))
                        )
                    |> runUpdate (authorityBatchSaved "5000")
                    |> cursors
                    |> Expect.equal [ ( "hc-A", 900 ), ( "hc-B", 0 ) ]
        , test "an authority batch saved after the list changed does not move another authority's cursor" <|
            \() ->
                let
                    model =
                        downloadingAuthority (authorities "hc-B" [ "hc-A" ]) 5000
                in
                { model
                    | downloadAuthorityResponse = RemoteData.Success (authorityResponse [ personAtRevision 900 ])
                    , downloadAuthorityAtRequest = emptySyncInfoAuthority "hc-A"
                }
                    |> runUpdate (authorityBatchSaved "5000")
                    |> (\updated -> ( cursors updated, updated.syncStatus ))
                    |> Expect.equal ( [ ( "hc-B", 0 ), ( "hc-A", 0 ) ], SyncDownloadAuthority RemoteData.NotAsked )
        , test "a late general download response is applied while the base revision is unchanged" <|
            \() ->
                downloadingGeneral 0
                    |> runUpdate (BackendGeneralFetchHandle 0 (Time.millisToPosix 1000) (RemoteData.Success emptyGeneralResponse))
                    |> .downloadGeneralResponse
                    |> Expect.equal (RemoteData.Success emptyGeneralResponse)
        , test "a general download response is dropped when the base revision moved since the request" <|
            \() ->
                downloadingGeneral 500
                    |> runUpdate (BackendGeneralFetchHandle 0 (Time.millisToPosix 5000) (RemoteData.Success emptyGeneralResponse))
                    |> (\model -> ( model.syncStatus, model.downloadGeneralResponse ))
                    |> Expect.equal ( SyncDownloadGeneral RemoteData.NotAsked, RemoteData.NotAsked )
        , test "a failed authority download reply marks the lane failed and leaves the cursors alone" <|
            \() ->
                downloadingAuthority (authorities "hc-A" [ "hc-B" ]) 5000
                    |> runUpdate (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ]) (Time.millisToPosix 5000) (RemoteData.Failure Http.NetworkError))
                    |> (\model -> ( cursors model, model.syncStatus ))
                    |> Expect.equal ( [ ( "hc-A", 0 ), ( "hc-B", 0 ) ], SyncDownloadAuthority (RemoteData.Failure Http.NetworkError) )
        , test "a failed general download reply marks the lane failed and keeps the previous response" <|
            \() ->
                downloadingGeneral 0
                    |> runUpdate (BackendGeneralFetchHandle 0 (Time.millisToPosix 5000) (RemoteData.Failure Http.NetworkError))
                    |> (\model -> ( model.syncStatus, model.downloadGeneralResponse, model.syncInfoGeneral.lastFetchedRevisionId ))
                    |> Expect.equal ( SyncDownloadGeneral (RemoteData.Failure Http.NetworkError), RemoteData.NotAsked, 0 )
        , test "a failed authority reply from a request sent again is ignored while the newer copy is in flight" <|
            \() ->
                downloadingAuthority (authorities "hc-A" [ "hc-B" ]) 5000
                    |> runUpdate (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ]) (Time.millisToPosix 1000) (RemoteData.Failure Http.NetworkError))
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadAuthority RemoteData.Loading)
        , test "a failed general reply from a request sent again is ignored while the newer copy is in flight" <|
            \() ->
                downloadingGeneral 0
                    |> runUpdate (BackendGeneralFetchHandle 0 (Time.millisToPosix 1000) (RemoteData.Failure Http.NetworkError))
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadGeneral RemoteData.Loading)

        -- After 30 seconds a download request is sent again, and both copies
        -- reply. A copy that reaches the cycle once it has moved on to another
        -- lane answers a request that lane no longer waits on.
        , test "an authority reply arriving in the statistics lane is ignored" <|
            \() ->
                downloadingStats (authorities "hc-A" [])
                    |> runUpdate (BackendAuthorityFetchHandle (authorities "hc-A" []) (Time.millisToPosix 0) (RemoteData.Success (authorityResponse [])))
                    |> (\model -> ( model.syncStatus, model.downloadAuthorityResponse ))
                    |> Expect.equal ( SyncDownloadAuthorityDashboardStats RemoteData.Loading, RemoteData.NotAsked )
        , test "an authority reply for an earlier authority arriving in the statistics lane does not restart the authority lane" <|
            \() ->
                downloadingStats (authorities "hc-A" [ "hc-B" ])
                    |> runUpdate (BackendAuthorityFetchHandle (authorities "hc-B" [ "hc-A" ]) (Time.millisToPosix 0) (RemoteData.Success (authorityResponse [])))
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadAuthorityDashboardStats RemoteData.Loading)
        , test "an authority batch acknowledged in the statistics lane does not restart the authority lane" <|
            \() ->
                let
                    model =
                        downloadingStats (authorities "hc-A" [])
                in
                { model
                    | downloadAuthorityResponse = RemoteData.Success (authorityResponse [])
                    , downloadAuthorityAtRequest = emptySyncInfoAuthority "hc-A"
                }
                    |> runUpdate (authorityBatchSaved "0")
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadAuthorityDashboardStats RemoteData.Loading)
        , test "an authority reply arriving in the general lane is ignored" <|
            \() ->
                let
                    model =
                        downloadingGeneral 0
                in
                { model | syncInfoAuthorities = Just (authorities "hc-A" []) }
                    |> runUpdate (BackendAuthorityFetchHandle (authorities "hc-A" []) (Time.millisToPosix 5000) (RemoteData.Success (authorityResponse [])))
                    |> (\updated -> ( updated.syncStatus, updated.downloadAuthorityResponse ))
                    |> Expect.equal ( SyncDownloadGeneral RemoteData.Loading, RemoteData.NotAsked )
        , test "a general reply arriving in the statistics lane is ignored" <|
            \() ->
                downloadingStats (authorities "hc-A" [])
                    |> runUpdate (BackendGeneralFetchHandle 0 (Time.millisToPosix 0) (RemoteData.Success emptyGeneralResponse))
                    |> (\model -> ( model.syncStatus, model.downloadGeneralResponse ))
                    |> Expect.equal ( SyncDownloadAuthorityDashboardStats RemoteData.Loading, RemoteData.NotAsked )
        , test "a general reply arriving in the authority lane is ignored" <|
            \() ->
                downloadingAuthority (authorities "hc-A" []) 5000
                    |> runUpdate (BackendGeneralFetchHandle 0 (Time.millisToPosix 5000) (RemoteData.Success emptyGeneralResponse))
                    |> (\model -> ( model.syncStatus, model.downloadGeneralResponse ))
                    |> Expect.equal ( SyncDownloadAuthority RemoteData.Loading, RemoteData.NotAsked )
        , test "a general batch acknowledged in the authority lane does not restart the authority lane" <|
            \() ->
                let
                    model =
                        downloadingAuthority (authorities "hc-A" []) 0
                in
                { model | downloadGeneralResponse = RemoteData.Success emptyGeneralResponse }
                    |> runUpdate (BackendGeneralFetchedDataSavedHandle "0")
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadAuthority RemoteData.Loading)
        , test "a statistics reply arriving in the authority lane is ignored" <|
            \() ->
                downloadingAuthority (authorities "hc-A" []) 5000
                    |> runUpdate (BackendAuthorityDashboardStatsFetchHandle (authorities "hc-A" []) (RemoteData.Success (authorityResponse [])))
                    |> (\model -> ( model.syncStatus, statuses model ))
                    |> Expect.equal ( SyncDownloadAuthority RemoteData.Loading, [ ( "hc-A", NotAvailable ) ] )
        , test "a statistics reply arriving in the general lane is ignored, also once no health centre is left" <|
            \() ->
                downloadingGeneral 0
                    |> runUpdate (BackendAuthorityDashboardStatsFetchHandle (authorities "hc-A" []) (RemoteData.Success (authorityResponse [])))
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadGeneral RemoteData.Loading)
        , test "a statistics response for an authority that is no longer current leaves the list alone" <|
            \() ->
                { testSyncManagerModel
                    | syncStatus = SyncDownloadAuthorityDashboardStats RemoteData.Loading
                    , syncInfoAuthorities = Just (authorities "hc-B" [ "hc-A" ])
                }
                    |> runUpdate (BackendAuthorityDashboardStatsFetchHandle (authorities "hc-A" []) (RemoteData.Success (authorityResponse [])))
                    |> (\model -> ( model.syncInfoAuthorities, model.syncStatus ))
                    |> Expect.equal ( Just (authorities "hc-B" [ "hc-A" ]), SyncDownloadAuthorityDashboardStats RemoteData.NotAsked )

        -- A failed statistics download must not hold the sync cycle, or the
        -- next cycle's uploads never start. Statistics are retried next cycle.
        , test "a failed statistics download marks its authority failed and moves on to the next one" <|
            \() ->
                downloadingStats (authorities "hc-A" [ "hc-B" ])
                    |> runUpdate (BackendAuthorityDashboardStatsFetchHandle (authorities "hc-A" [ "hc-B" ]) (RemoteData.Failure Http.Timeout))
                    |> (\model -> ( statuses model, Maybe.map (Zipper.current >> .uuid) model.syncInfoAuthorities, model.syncStatus ))
                    |> Expect.equal ( [ ( "hc-A", Error ), ( "hc-B", NotAvailable ) ], Just "hc-B", SyncDownloadAuthorityDashboardStats RemoteData.NotAsked )
        , test "a failed statistics download on the last authority ends the sync cycle" <|
            \() ->
                downloadingStats (authorities "hc-A" [])
                    |> runUpdate (BackendAuthorityDashboardStatsFetchHandle (authorities "hc-A" []) (RemoteData.Failure Http.Timeout))
                    |> .syncStatus
                    |> Expect.equal SyncIdle
        , test "SavedAtIndexDbHandle leaves the download lane alone when another table's save fails" <|
            \() ->
                let
                    saveResult =
                        Json.Encode.object
                            [ ( "table", Json.Encode.string "DeferredPhotos" )
                            , ( "status", Json.Encode.string "Failure" )
                            , ( "timestamp", Json.Encode.string "0" )
                            , ( "reason", Json.Encode.string "QuotaExceededError" )
                            ]
                in
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (SavedAtIndexDbHandle saveResult)
                    { testSyncManagerModel
                        | syncStatus = SyncDownloadAuthority RemoteData.Loading
                        , downloadRequestTime = Time.millisToPosix 0
                    }
                    |> .model
                    |> .syncStatus
                    |> Expect.equal (SyncDownloadAuthority RemoteData.Loading)

        -- Each download lane reports its Http errors against its own
        -- response. The general lane runs before the authority lane, so when
        -- the general batch is saved the authority response still holds the
        -- previous cycle's outcome, and a failure there is not a general
        -- error.
        , test "BackendGeneralFetchedDataSavedHandle reports no error while the authority response still holds a previous failure" <|
            \() ->
                SyncManager.Update.update
                    (Time.millisToPosix 0)
                    DevicePage
                    0
                    testDevice
                    (BackendGeneralFetchedDataSavedHandle "0")
                    { testSyncManagerModel
                        | downloadGeneralResponse = RemoteData.Success emptyGeneralResponse
                        , downloadAuthorityResponse = RemoteData.Failure Http.NetworkError
                        , downloadRequestTime = Time.millisToPosix 0
                    }
                    |> .error
                    |> Expect.equal Nothing

        -- A long catch-up sync can schedule a page reload. It must not fire
        -- while a nurse is logged in and possibly mid-form, or their unsaved
        -- entries are lost; it is only allowed on the pre-login screens.
        , test "background refresh is skipped on a logged-in page" <|
            \() ->
                pageAllowsBackgroundRefresh (UserPage ClinicalPage)
                    |> Expect.equal False
        , test "background refresh is allowed on the PIN page" <|
            \() ->
                pageAllowsBackgroundRefresh PinCodePage
                    |> Expect.equal True
        , test "background refresh is allowed on the device page" <|
            \() ->
                pageAllowsBackgroundRefresh DevicePage
                    |> Expect.equal True
        , -- A photo that came down from the backend has no upload row, so
          -- there is no file ID to send. The key is left out, which leaves
          -- the stored photo alone; sending null would delete it.
          test "an edit that did not re-take the photo sends no photo key" <|
            \() ->
                encodedPersonEdit []
                    |> String.contains "photo"
                    |> Expect.equal False
        , test "an edit that did re-take the photo sends its file ID" <|
            \() ->
                encodedPersonEdit [ ( 7, "/cache-upload/images/photo.jpg" ) ]
                    |> String.contains "\"photo\":100"
                    |> Expect.equal True

        -- A group session's child page and its bulk Photo page hold sync,
        -- except that uploads after photos finish there. The record upload
        -- is not started there, so photos taken go up before their records.
        -- These tests run determineSyncStatus with each stage already done,
        -- which is the shape the update leaves it in once nothing is left.
        , describe "Sync on the group session photo pages"
            [ describe "Opened while any upload after photos runs, each such upload finishes and sync moves on"
                [ test "on a group session's child page, each upload after photos moves on once it finishes" <|
                    \() ->
                        uploadsHeldOn childPage
                            |> Expect.equal []
                , test "on the bulk Photo page, each upload after photos moves on once it finishes" <|
                    \() ->
                        uploadsHeldOn bulkPhotoPage
                            |> Expect.equal []

                -- WhatsApp reports already uploading when the page opens are
                -- an upload after photos: they finish, and sync rests.
                , test "on the photo pages, WhatsApp reports already uploading finish and sync rests" <|
                    \() ->
                        atStage (SyncUploadWhatsApp uploadDone) [ "hc-A" ]
                            |> nextStageOnPhotoPages
                            |> Expect.equal (onBothPhotoPages "idle")

                -- Until the lane's query comes back empty there is still
                -- something to send, so the lane stays where it is.
                , test "on the photo pages, an upload that still has something to send stays where it is" <|
                    \() ->
                        [ atStage (SyncUploadScreenshot 0 RemoteData.Loading) [ "hc-A" ]
                        , atStage (SyncUploadGeneral emptyUploadRec) [ "hc-A" ]
                        , atStage (SyncUploadAuthority { emptyUploadRec | indexDbRemoteData = RemoteData.Success (Just { entities = [], remaining = 3, uploadPhotos = Dict.empty }) }) [ "hc-A" ]
                        , atStage (SyncUploadAuthority { emptyUploadRec | indexDbRemoteData = RemoteData.Loading }) [ "hc-A" ]
                        , atStage (SyncUploadWhatsApp { emptyUploadRec | indexDbRemoteData = RemoteData.Loading }) [ "hc-A" ]
                        ]
                            |> List.map (\model -> \() -> photoPagesLeaveUnchanged model)
                            |> (\checks -> Expect.all checks ())
                ]

            -- The record upload is the health centres' lane, which carries
            -- the photo records. WhatsApp reports can refer to records not
            -- yet uploaded, so they are skipped with it, and sync rests.
            , describe "On those pages the record upload is not started; a cycle that reaches it also skips the WhatsApp reports"
                [ test "on the photo pages, a cycle that reaches the record upload skips it and the WhatsApp reports, and rests" <|
                    \() ->
                        atStage (SyncUploadGeneral uploadDone) [ "hc-A", "hc-B" ]
                            |> nextStageOnPhotoPages
                            |> Expect.equal (onBothPhotoPages "idle")
                , test "on the photo pages, a cycle on a device with no health centre rests once general uploads finish" <|
                    \() ->
                        atStage (SyncUploadGeneral uploadDone) []
                            |> nextStageOnPhotoPages
                            |> Expect.equal (onBothPhotoPages "idle")
                ]
            , describe "If the record upload is already running when one of those pages opens, it finishes"
                [ test "on the photo pages, a record upload already running finishes and sync rests" <|
                    \() ->
                        atStage (SyncUploadAuthority uploadDone) [ "hc-A" ]
                            |> nextStageOnPhotoPages
                            |> Expect.equal (onBothPhotoPages "idle")

                -- Records are uploaded one health centre at a time. The
                -- running record upload has not finished while another
                -- health centre's records are still waiting.
                , test "on the photo pages, a record upload already running sends the next health centre's records before it finishes" <|
                    \() ->
                        atStage (SyncUploadAuthority uploadDone) [ "hc-A", "hc-B" ]
                            |> nextStageOnPhotoPages
                            |> Expect.equal (onBothPhotoPages "upload authority hc-B")
                ]
            , describe "Once the uploads running there finish, sync rests until the nurse leaves"
                [ test "on a group session's child page, sync rests idle once the uploads running there finish" <|
                    \() ->
                        finishedUploadsAfterPhotos
                            |> List.filter (\( _, model ) -> List.drop 20 (Tuple.first (runSync childPage 30 model)) /= List.repeat 10 "idle")
                            |> List.map Tuple.first
                            |> Expect.equal []
                , test "on the bulk Photo page, sync rests idle once the uploads running there finish" <|
                    \() ->
                        finishedUploadsAfterPhotos
                            |> List.filter (\( _, model ) -> List.drop 20 (Tuple.first (runSync bulkPhotoPage 30 model)) /= List.repeat 10 "idle")
                            |> List.map Tuple.first
                            |> Expect.equal []
                ]
            , describe "Photos taken on those pages stay on the device until the nurse leaves, then go up first"
                [ test "on a group session's child page, no photo, record, WhatsApp or download stage starts during the visit" <|
                    \() ->
                        (( "idle", atStage SyncIdle [ "hc-A" ] ) :: finishedUploadsAfterPhotos)
                            |> List.concatMap (\( _, model ) -> Tuple.first (runSync childPage 30 model))
                            |> List.filter notStartedOnPhotoPages
                            |> Expect.equal []
                , test "on the bulk Photo page, no photo, record, WhatsApp or download stage starts during the visit" <|
                    \() ->
                        (( "idle", atStage SyncIdle [ "hc-A" ] ) :: finishedUploadsAfterPhotos)
                            |> List.concatMap (\( _, model ) -> Tuple.first (runSync bulkPhotoPage 30 model))
                            |> List.filter notStartedOnPhotoPages
                            |> Expect.equal []

                -- The same visit, followed by the nurse moving to the
                -- clinical page: the next cycle starts with the photos.
                , test "once the nurse leaves a photo page opened while records uploaded, the next cycle uploads photos first" <|
                    \() ->
                        photoPages
                            |> List.map
                                (\( name, page ) ->
                                    atStage (SyncUploadAuthority uploadDone) [ "hc-A" ]
                                        |> runSync page 30
                                        |> Tuple.second
                                        |> runSync (UserPage ClinicalPage) 1
                                        |> Tuple.first
                                        |> List.head
                                        |> Tuple.pair name
                                )
                            |> Expect.equal (onBothPhotoPages (Just "upload photo"))
                , test "on a photo page opened while sync is idle, nothing is uploaded during the visit" <|
                    \() ->
                        photoPages
                            |> List.concatMap (\( _, page ) -> atStage SyncIdle [ "hc-A" ] |> runSync page 30 |> Tuple.first)
                            |> List.filter ((/=) "idle")
                            |> Expect.equal []
                , test "once the nurse leaves a photo page opened while sync was idle, the next cycle starts with photos" <|
                    \() ->
                        atStage SyncIdle [ "hc-A" ]
                            |> runSync childPage 5
                            |> Tuple.second
                            |> determineSyncStatus (UserPage ClinicalPage)
                            |> stageName
                            |> Expect.equal "upload photo"
                ]

            -- In these stages the photo pages leave sync where it is.
            , describe "Opened while sync is idle, uploading photos or downloading, those pages leave sync where it is"
                [ test "opened while sync is idle, the photo pages keep it idle" <|
                    \() ->
                        photoPagesLeaveUnchanged (atStage SyncIdle [ "hc-A" ])
                , test "opened while photos upload, the photo pages leave the photo lane where it is" <|
                    \() ->
                        Expect.all
                            [ \() -> photoPagesLeaveUnchanged (atStage (SyncUploadPhoto 0 RemoteData.Loading) [ "hc-A" ])
                            , \() -> photoPagesLeaveUnchanged (atStage (SyncUploadPhoto 0 (RemoteData.Success Nothing)) [ "hc-A" ])
                            ]
                            ()
                , test "opened while general data downloads, the photo pages leave the download where it is" <|
                    \() ->
                        photoPagesLeaveUnchanged (atStage (SyncDownloadGeneral (RemoteData.Success emptyGeneralResponse)) [ "hc-A" ])
                , test "opened while health centre data downloads, the photo pages leave the download where it is" <|
                    \() ->
                        photoPagesLeaveUnchanged (atStage (SyncDownloadAuthority (RemoteData.Success (authorityResponse []))) [ "hc-A", "hc-B" ])
                , test "opened while statistics download, the photo pages leave the download where it is" <|
                    \() ->
                        photoPagesLeaveUnchanged (atStage (SyncDownloadAuthorityDashboardStats (RemoteData.Success (authorityResponse []))) [ "hc-A", "hc-B" ])

                -- A sync cycle paused or held on its stage from the device
                -- page stays so on the photo pages, uploads finished or not.
                , test "with the sync cycle paused or held on its stage, the photo pages leave finished uploads where they are" <|
                    \() ->
                        finishedUploadsAfterPhotos
                            |> List.concatMap (\( _, model ) -> [ { model | syncCycle = SyncCyclePause }, { model | syncCycle = SyncCycleStayOnCurrentSyncStatus } ])
                            |> List.map (\model -> \() -> photoPagesLeaveUnchanged model)
                            |> (\checks -> Expect.all checks ())
                ]
            , describe "Upload order is unchanged, except that on those pages the record upload, the WhatsApp reports and the downloads are not started"
                [ test "on the photo pages, uploads after photos keep their order without the record upload, the WhatsApp reports and the downloads" <|
                    \() ->
                        photoPages
                            |> List.map (\( name, page ) -> ( name, Tuple.first (runSync page 2 (atStage (SyncUploadScreenshot 0 (RemoteData.Success Nothing)) [ "hc-A", "hc-B" ])) ))
                            |> Expect.equal (onBothPhotoPages [ "upload general", "idle" ])

                -- A visit that began while general records uploaded, then the
                -- nurse moves to the clinical page. The records, reports and
                -- downloads skipped on the page run in the next cycle, after
                -- the photos.
                , test "once the nurse leaves a photo page, the record upload, the WhatsApp reports and the downloads run in the next cycle, after the photos" <|
                    \() ->
                        photoPages
                            |> List.map
                                (\( name, page ) ->
                                    atStage (SyncUploadGeneral uploadDone) [ "hc-A" ]
                                        |> runSync page 30
                                        |> Tuple.second
                                        |> runSync (UserPage ClinicalPage) 9
                                        |> Tuple.first
                                        |> Tuple.pair name
                                )
                            |> Expect.equal
                                (onBothPhotoPages
                                    [ "upload photo"
                                    , "upload screenshot"
                                    , "upload general"
                                    , "upload authority hc-A"
                                    , "upload whatsapp"
                                    , "download general"
                                    , "download authority hc-A"
                                    , "download statistics hc-A"
                                    , "idle"
                                    ]
                                )
                ]
            , describe "Every other page's sync behaviour is unchanged"
                [ test "on every other page, a full cycle uploads photos, screenshots, general and health centre records, WhatsApp, then downloads" <|
                    \() ->
                        otherPages
                            |> List.filter (\( _, page ) -> Tuple.first (runSync page 12 (atStage SyncIdle [ "hc-A", "hc-B" ])) /= fullCycle)
                            |> List.map Tuple.first
                            |> Expect.equal []
                , test "on every other page, sync goes from general uploads to the record upload, then to the WhatsApp reports" <|
                    \() ->
                        otherPages
                            |> List.filter (\( _, page ) -> Tuple.first (runSync page 2 (atStage (SyncUploadGeneral uploadDone) [ "hc-A" ])) /= [ "upload authority hc-A", "upload whatsapp" ])
                            |> List.map Tuple.first
                            |> Expect.equal []
                ]
            ]

        -- The same two pages, opened while sync is part-way through a
        -- download or the photo upload. These tests run the sync loop through
        -- SyncManager.Update.update with a simulated backend (`World`), and
        -- count the requests each tick sends while the page stays open.
        , describe "Sync on the group session photo pages opened while a download or photo upload runs"
            [ describe "Opening one of those pages while a download is running lets the request already sent finish; no further download request is sent while the page stays open"
                [ test "on the photo pages, a health centre download running when the page opens finishes its request, and no further download request is sent while the page stays open" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                world (inFlight (SyncDownloadAuthority RemoteData.Loading))
                                    |> openWithRequestInFlight page
                                    |> (\visited -> ( cursors visited.model, visited.requests ))
                            )
                            |> Expect.equal (onBothPhotoPages ( [ ( "hc-A", 1 ), ( "hc-B", 0 ) ], [] ))

                -- The reply to the request in flight is applied there: its
                -- revisions are saved and the cursor moves past them.
                , test "on the photo pages, the reply to the download request already sent is saved" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                List.map (\( lane, model ) -> ( lane, downloaded (answer page (world model)).model )) downloadsInFlight
                            )
                            |> Expect.equal
                                (onBothPhotoPages
                                    [ ( "general download", ( 1, [ ( "hc-A", 0 ), ( "hc-B", 0 ) ], [ ( "hc-A", NotAvailable ), ( "hc-B", NotAvailable ) ] ) )
                                    , ( "health centre download", ( 0, [ ( "hc-A", 1 ), ( "hc-B", 0 ) ], [ ( "hc-A", NotAvailable ), ( "hc-B", NotAvailable ) ] ) )
                                    , ( "statistics download", ( 0, [ ( "hc-A", 0 ), ( "hc-B", 0 ) ], [ ( "hc-A", Success ), ( "hc-B", NotAvailable ) ] ) )
                                    ]
                                )

                -- Opened after one reply was saved and before the next request
                -- was sent, or as the lane has just started on a health centre:
                -- no request is in flight, and none is sent.
                , test "on the photo pages, a download opened between two of its requests sends no request while the page stays open" <|
                    \() ->
                        [ ( "general, between requests", atStage (SyncDownloadGeneral (RemoteData.Success { emptyGeneralResponse | entities = [ catchmentAreaAtRevision 1 ], revisionCount = 2 })) [ "hc-A", "hc-B" ] )
                        , ( "general, not started", atStage (SyncDownloadGeneral RemoteData.NotAsked) [ "hc-A", "hc-B" ] )
                        , ( "health centre, between requests", atStage (SyncDownloadAuthority (RemoteData.Success (authorityResponse [ personAtRevision 1 ]))) [ "hc-A", "hc-B" ] )
                        , ( "health centre, not started", atStage (SyncDownloadAuthority RemoteData.NotAsked) [ "hc-A", "hc-B" ] )
                        , ( "statistics, between health centres", atStage (SyncDownloadAuthorityDashboardStats (RemoteData.Success (authorityResponse []))) [ "hc-A", "hc-B" ] )
                        , ( "statistics, not started", atStage (SyncDownloadAuthorityDashboardStats RemoteData.NotAsked) [ "hc-A", "hc-B" ] )
                        ]
                            |> List.concatMap
                                (\( lane, model ) ->
                                    onEachPhotoPage (\page -> world model |> stayOn page 20 |> .requests)
                                        |> List.filter (Tuple.second >> List.isEmpty >> not)
                                        |> List.map (Tuple.pair lane)
                                )
                            |> Expect.equal []

                -- A download whose reply failed is not asked again there.
                , test "on the photo pages, a download whose reply failed is not requested again while the page stays open" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                [ world (inFlight (SyncDownloadGeneral RemoteData.Loading))
                                    |> deliver page (BackendGeneralFetchHandle 0 (Time.millisToPosix inFlightSince) (RemoteData.Failure Http.NetworkError))
                                , world (inFlight (SyncDownloadAuthority RemoteData.Loading))
                                    |> deliver page (BackendAuthorityFetchHandle (authorities "hc-A" [ "hc-B" ]) (Time.millisToPosix inFlightSince) (RemoteData.Failure Http.NetworkError))
                                , world (inFlight (SyncDownloadAuthorityDashboardStats RemoteData.Loading))
                                    |> deliver page (BackendAuthorityDashboardStatsFetchHandle (authorities "hc-A" [ "hc-B" ]) (RemoteData.Failure Http.Timeout))
                                ]
                                    |> List.concatMap (stayOn page 20 >> .requests)
                            )
                            |> Expect.equal (onBothPhotoPages [])

                -- A download request goes out again once 30 seconds pass
                -- without a reply. That is a further request too.
                , test "on the photo pages, a download request left unanswered past its timeout is not sent again while the page stays open" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                [ SyncDownloadGeneral RemoteData.Loading, SyncDownloadAuthority RemoteData.Loading ]
                                    |> List.concatMap
                                        (\status ->
                                            let
                                                initial =
                                                    world (inFlight status)
                                            in
                                            { initial | time = inFlightSince + downloadRequestTimeout }
                                                |> stayOn page 20
                                                |> .requests
                                        )
                            )
                            |> Expect.equal (onBothPhotoPages [])

                -- A second visit: the nurse leaves for one tick, which sends
                -- one request, then comes back to the same page.
                , test "on the photo pages, coming back to the page after leaving it pauses the download again" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                world (inFlight (SyncDownloadAuthority RemoteData.Loading))
                                    |> openWithRequestInFlight page
                                    |> stayOn (UserPage ClinicalPage) 1
                                    |> requestsDuring (stayOn page 20)
                            )
                            |> Expect.equal (onBothPhotoPages [])
                ]
            , describe "This holds for the general download, the health centre download and the dashboard statistics download"
                [ test "on the photo pages, no further request is sent by the general download, the health centre download or the dashboard statistics download" <|
                    \() ->
                        downloadsInFlight
                            |> List.concatMap
                                (\( lane, model ) ->
                                    onEachPhotoPage (\page -> world model |> openWithRequestInFlight page |> .requests)
                                        |> List.filter (Tuple.second >> List.isEmpty >> not)
                                        |> List.map (Tuple.pair lane)
                                )
                            |> Expect.equal []
                ]
            , describe "Opened while photos upload, the photo already being sent finishes; no further photo is sent while the page stays open"
                [ -- Four photos wait, one of them being sent as the page opens.
                  test "on the photo pages, the photo being sent when the page opens finishes, and no further photo is sent while the page stays open" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                photoInFlight 4
                                    |> openWithRequestInFlight page
                                    |> (\visited -> ( visited.photosWaiting, visited.requests ))
                            )
                            |> Expect.equal (onBothPhotoPages ( 3, [] ))

                -- Opened after one photo went up and before the next was
                -- sent, as the photo upload starts, or once the query found
                -- no photo left: no photo is sent.
                , test "on the photo pages, opened between two photos or as the photo upload starts, no photo is sent while the page stays open" <|
                    \() ->
                        [ ( "between two photos", SyncUploadPhoto 0 (RemoteData.Success (Just uploadedPhoto)) )
                        , ( "not started", SyncUploadPhoto 0 RemoteData.NotAsked )
                        , ( "no photo found", SyncUploadPhoto 0 (RemoteData.Success Nothing) )
                        ]
                            |> List.concatMap
                                (\( moment, status ) ->
                                    onEachPhotoPage
                                        (\page ->
                                            let
                                                initial =
                                                    world (atStage status [ "hc-A", "hc-B" ])
                                            in
                                            { initial | photosWaiting = 3 }
                                                |> stayOn page 20
                                                |> .requests
                                                |> List.filter ((==) "upload photo")
                                        )
                                        |> List.filter (Tuple.second >> List.isEmpty >> not)
                                        |> List.map (Tuple.pair moment)
                                )
                            |> Expect.equal []
                ]
            , describe "A photo upload that failed is not retried while the page stays open"
                [ test "on the photo pages, a photo upload that failed is not retried while the page stays open" <|
                    \() ->
                        onEachPhotoPage (\page -> failingPhoto (UploadError "Internal Server Error") |> openWithRequestInFlight page |> .requests)
                            |> Expect.equal (onBothPhotoPages [])

                -- Each shape of failure the photo upload reports.
                , test "on the photo pages, a photo upload that failed for want of a network or with a bad reply is not retried either" <|
                    \() ->
                        [ NetworkError "offline", BadJson "unexpected reply" ]
                            |> List.concatMap (\error -> onEachPhotoPage (\page -> failingPhoto error |> openWithRequestInFlight page |> .requests))
                            |> List.filter (Tuple.second >> List.isEmpty >> not)
                            |> Expect.equal []

                -- The upload failed, and was counted, before the page opened.
                , test "on the photo pages, a photo upload that failed before the page opened is not retried while the page stays open" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                let
                                    initial =
                                        failingPhoto (UploadError "Internal Server Error")
                                in
                                { initial | model = atStage (SyncUploadPhoto 3 (RemoteData.Failure (UploadError "Internal Server Error"))) [ "hc-A", "hc-B" ] }
                                    |> stayOn page 20
                                    |> .requests
                            )
                            |> Expect.equal (onBothPhotoPages [])
                ]
            , describe "After the nurse leaves the page, sync carries on from where it paused, and the download or photo upload completes"
                [ -- After the visit the nurse moves to the clinical page, and
                  -- sync runs until the cycle ends.
                  test "once the nurse leaves a photo page, a download paused there carries on and completes" <|
                    \() ->
                        downloadsInFlight
                            |> List.map
                                (\( lane, model ) ->
                                    ( lane
                                    , onEachPhotoPage
                                        (\page ->
                                            world model
                                                |> openWithRequestInFlight page
                                                |> runOnUntil (UserPage ClinicalPage) isIdle
                                                |> .model
                                                |> (\finished -> ( stageName finished, downloaded finished ))
                                        )
                                    )
                                )
                            |> Expect.equal
                                [ ( "general download", onBothPhotoPages ( "idle", ( 3, [ ( "hc-A", 4 ), ( "hc-B", 2 ) ], [ ( "hc-A", Success ), ( "hc-B", Success ) ] ) ) )
                                , ( "health centre download", onBothPhotoPages ( "idle", ( 0, [ ( "hc-A", 4 ), ( "hc-B", 2 ) ], [ ( "hc-A", Success ), ( "hc-B", Success ) ] ) ) )
                                , ( "statistics download", onBothPhotoPages ( "idle", ( 0, [ ( "hc-A", 0 ), ( "hc-B", 0 ) ], [ ( "hc-A", Success ), ( "hc-B", Success ) ] ) ) )
                                ]
                , test "once the nurse leaves a photo page, a photo upload paused there carries on and completes" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                photoInFlight 4
                                    |> openWithRequestInFlight page
                                    |> runOnUntil (UserPage ClinicalPage) (stageName >> (/=) "upload photo")
                                    |> (\finished -> ( finished.photosWaiting, stageName finished.model ))
                            )
                            |> Expect.equal (onBothPhotoPages ( 0, "upload screenshot" ))

                -- The first request after leaving asks for the revisions
                -- after the last ones saved: the download picks up where it paused.
                , test "once the nurse leaves a photo page, the first request downloads from the revision the paused download had reached" <|
                    \() ->
                        [ inFlight (SyncDownloadGeneral RemoteData.Loading), inFlight (SyncDownloadAuthority RemoteData.Loading) ]
                            |> List.map
                                (\model ->
                                    onEachPhotoPage
                                        (\page ->
                                            world model
                                                |> openWithRequestInFlight page
                                                |> untilFirstRequest (UserPage ClinicalPage)
                                                |> .requests
                                        )
                                )
                            |> Expect.equal
                                [ onBothPhotoPages [ "download general from 1" ]
                                , onBothPhotoPages [ "download authority hc-A from 1" ]
                                ]
                , test "once the nurse leaves a photo page, the first request sends the next photo waiting" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                photoInFlight 4
                                    |> openWithRequestInFlight page
                                    |> untilFirstRequest (UserPage ClinicalPage)
                                    |> (\left -> ( left.requests, left.photosWaiting ))
                            )
                            |> Expect.equal (onBothPhotoPages ( [ "upload photo" ], 2 ))

                -- A photo upload that failed on the page is retried once the
                -- nurse leaves, and one that keeps failing is reported as an
                -- incident, as on other pages.
                , test "once the nurse leaves a photo page, a photo upload that failed there is retried" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                failingPhoto (UploadError "Internal Server Error")
                                    |> openWithRequestInFlight page
                                    |> untilFirstRequest (UserPage ClinicalPage)
                                    |> .requests
                            )
                            |> Expect.equal (onBothPhotoPages [ "upload photo" ])
                , test "once the nurse leaves a photo page, a photo upload that keeps failing is reported as an incident" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                failingPhoto (UploadError "Internal Server Error")
                                    |> openWithRequestInFlight page
                                    |> runOnUntil (UserPage ClinicalPage) (stageName >> (==) "report incident")
                                    |> .model
                                    |> stageName
                            )
                            |> Expect.equal (onBothPhotoPages "report incident")
                ]
            , describe "Photos taken on those pages are saved as today, and go up in the next cycle"
                [ -- The page opens during the health centre download, and the
                  -- nurse takes two photos half-way through the visit. They
                  -- stay on the device during the visit and while the paused
                  -- cycle finishes after the nurse leaves, then go up first in
                  -- the next cycle.
                  test "photos taken on a photo page during a download go up in the next cycle, once the nurse leaves" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                let
                                    visited =
                                        world (inFlight (SyncDownloadAuthority RemoteData.Loading))
                                            |> answer page
                                            |> stayOn page 10
                                            |> (\halfway -> { halfway | photosWaiting = 2 })
                                            |> stayOn page 10

                                    cycleFinished =
                                        runOnUntil (UserPage ClinicalPage) isIdle visited

                                    photosUploaded =
                                        runOnUntil (UserPage ClinicalPage) (stageName >> (==) "upload screenshot") cycleFinished
                                in
                                ( visited.photosWaiting, cycleFinished.photosWaiting, photosUploaded.photosWaiting )
                            )
                            |> Expect.equal (onBothPhotoPages ( 2, 2, 0 ))
                ]
            , describe "Opened while sync is idle or while an upload after photos runs, those pages behave as today; every other page's sync is unchanged"
                [ test "on the photo pages, opened while sync is idle, nothing is sent for the whole visit" <|
                    \() ->
                        onEachPhotoPage
                            (\page ->
                                let
                                    initial =
                                        world (atStage SyncIdle [ "hc-A", "hc-B" ])
                                in
                                { initial | photosWaiting = 2 }
                                    |> stayOn page 20
                                    |> (\visited -> ( visited.requests, stageName visited.model ))
                            )
                            |> Expect.equal (onBothPhotoPages ( [], "idle" ))

                -- Each upload after photos sends what it has, the uploads
                -- after it up to the record upload follow, and sync rests.
                , test "on the photo pages, an upload after photos running when the page opens finishes, and sync rests as today" <|
                    \() ->
                        [ SyncUploadScreenshot 0 RemoteData.NotAsked
                        , SyncUploadGeneral emptyUploadRec
                        , SyncUploadAuthority emptyUploadRec
                        , SyncUploadWhatsApp emptyUploadRec
                        ]
                            |> List.map
                                (\status ->
                                    onEachPhotoPage
                                        (\page ->
                                            world (atStage status [ "hc-A", "hc-B" ])
                                                |> stayOn page 20
                                                |> (\visited -> ( visited.requests, stageName visited.model ))
                                        )
                                )
                            |> Expect.equal
                                [ onBothPhotoPages ( [ "upload screenshot", "upload general" ], "idle" )
                                , onBothPhotoPages ( [ "upload general" ], "idle" )
                                , onBothPhotoPages ( [ "upload authority hc-A", "upload authority hc-B" ], "idle" )
                                , onBothPhotoPages ( [ "upload whatsapp" ], "idle" )
                                ]

                -- A whole cycle from idle, with one photo waiting, on a device
                -- with two health centres. Each download request carries one
                -- revision, until a reply comes back empty.
                , test "on every other page, a full cycle sends each upload, then each download request after the reply to the one before" <|
                    \() ->
                        otherPages
                            |> List.filter
                                (\( _, page ) ->
                                    let
                                        initial =
                                            world (atStage SyncIdle [ "hc-A", "hc-B" ])
                                    in
                                    ({ initial | photosWaiting = 1 } |> runOnUntil page isIdle |> .requests)
                                        /= [ "upload photo"
                                           , "upload photo"
                                           , "upload screenshot"
                                           , "upload general"
                                           , "upload authority hc-A"
                                           , "upload authority hc-B"
                                           , "upload whatsapp"
                                           , "download general from 0"
                                           , "download general from 1"
                                           , "download general from 2"
                                           , "download general from 3"
                                           , "download authority hc-A from 0"
                                           , "download authority hc-A from 1"
                                           , "download authority hc-A from 2"
                                           , "download authority hc-A from 3"
                                           , "download authority hc-A from 4"
                                           , "download authority hc-B from 0"
                                           , "download authority hc-B from 1"
                                           , "download authority hc-B from 2"
                                           , "download statistics hc-A"
                                           , "download statistics hc-B"
                                           ]
                                )
                            |> List.map Tuple.first
                            |> Expect.equal []
                , test "on every other page, a download running sends its next request after each reply" <|
                    \() ->
                        otherPages
                            |> List.filter
                                (\( _, page ) ->
                                    (world (inFlight (SyncDownloadAuthority RemoteData.Loading)) |> answer page |> stayOn page 2 |> .requests)
                                        /= [ "download authority hc-A from 1", "download authority hc-A from 2" ]
                                )
                            |> List.map Tuple.first
                            |> Expect.equal []
                , test "on every other page, a failed photo upload is retried, and reported as an incident once it keeps failing" <|
                    \() ->
                        otherPages
                            |> List.filter
                                (\( _, page ) ->
                                    let
                                        failing =
                                            failingPhoto (UploadError "Internal Server Error") |> answer page
                                    in
                                    ( stayOn page 1 failing |> .requests
                                    , runOnUntil page (stageName >> (==) "report incident") failing |> .model |> stageName
                                    )
                                        /= ( [ "upload photo" ], "report incident" )
                                )
                            |> List.map Tuple.first
                            |> Expect.equal []

                -- The tick interval depends on the stage alone: quick while
                -- sync works, slow once a download fails, slower when idle.
                , test "the tick interval of each sync stage is unchanged" <|
                    \() ->
                        [ SyncIdle
                        , SyncUploadPhoto 0 RemoteData.Loading
                        , SyncUploadPhoto 1 (RemoteData.Failure (UploadError "Internal Server Error"))
                        , SyncDownloadGeneral RemoteData.Loading
                        , SyncDownloadAuthority (RemoteData.Success (authorityResponse [ personAtRevision 1 ]))
                        , SyncDownloadAuthority (RemoteData.Failure Http.NetworkError)
                        , SyncDownloadAuthorityDashboardStats RemoteData.Loading
                        ]
                            |> List.map (\status -> getSyncSpeedForSubscriptions (atStage status [ "hc-A" ]))
                            |> Expect.equal [ 3000, 50, 50, 50, 50, 10000, 50 ]
                ]
            ]
        , statisticsSaveTests
        ]



-- DASHBOARD STATISTICS SAVED ON THE DEVICE
--
-- Each sync asks the server for a health centre's statistics, sending the hash
-- of the statistics the device holds (the `statsCacheHash` of that health
-- centre's entry in `syncInfoAuthorities`). The server sends statistics only
-- when that hash differs from its own. The device then saves them in its
-- storage, and JS reports, per health centre (`shard`), whether the save
-- worked. `syncInfoAuthorities` is also what survives a reload, so the hash it
-- holds for a health centre must describe statistics that really are on the
-- device: otherwise the server never resends statistics the device lost.


{-| Statistics as the server sends them, carrying the server's hash of them.
-}
statsWithHash : String -> DashboardStatsRaw
statsWithHash hash =
    { caseManagement = { thisYear = Dict.empty, lastYear = Dict.empty }
    , childrenBeneficiaries = Dict.empty
    , completedPrograms = []
    , familyPlanning = []
    , missedSessions = []
    , totalEncounters = { global = Dict.empty, villages = Dict.empty }
    , acuteIllnessData = []
    , prenatalData = []
    , ncdData = []
    , pmtctData = []
    , spvData = []
    , childScoreboardData = []
    , nutritionIndividualData = []
    , nutritionGroupData = []
    , groupEducationData = Dict.empty
    , villagesWithResidents = Dict.empty
    , patientsDetails = Dict.empty
    , timestamp = "10-12-2026, 09:00"
    , statsGeneratedDate = Nothing
    , cacheHash = hash
    }


{-| The server's reply to a statistics request: new statistics hashed `hash`,
or, for `Nothing`, no statistics because the device already holds the latest.
-}
statsReply : Maybe String -> DownloadSyncResponse BackendAuthorityEntity
statsReply maybeHash =
    let
        reply =
            maybeHash
                |> Maybe.map (\hash -> [ BackendAuthorityDashboardStats { uuid = "stats-uuid", revision = 1, entity = statsWithHash hash } ])
                |> Maybe.withDefault []
                |> authorityResponse
    in
    { reply | revisionCount = 0 }


{-| A device holding these health centres, each with the hash of the
statistics it last recorded, with the sync on the first one and idle.
-}
withHealthCentres : List ( String, String ) -> Model
withHealthCentres healthCentres =
    { testSyncManagerModel
        | syncStatus = SyncIdle
        , syncInfoAuthorities =
            healthCentres
                |> List.map
                    (\( uuid, hash ) ->
                        let
                            authority =
                                emptySyncInfoAuthority uuid
                        in
                        { authority | statsCacheHash = hash }
                    )
                |> Zipper.fromList
    }


{-| The statistics request for the health centre the sync is on, answered
with `reply`.
-}
statsAnswered : DownloadSyncResponse BackendAuthorityEntity -> Model -> Model
statsAnswered reply model =
    case model.syncInfoAuthorities of
        Just zipper ->
            { model | syncStatus = SyncDownloadAuthorityDashboardStats RemoteData.Loading }
                |> runUpdate (BackendAuthorityDashboardStatsFetchHandle zipper (RemoteData.Success reply))

        Nothing ->
            model


{-| The server sends the health centre the sync is on new statistics, hashed
`serverHash`.
-}
statsDownloaded : String -> Model -> Model
statsDownloaded serverHash =
    statsAnswered (statsReply (Just serverHash))


{-| The server has nothing new for the health centre the sync is on.
-}
statsUnchanged : Model -> Model
statsUnchanged =
    statsAnswered (statsReply Nothing)


{-| JS reporting how saving a health centre's statistics went.
-}
statsSaveResult : String -> Maybe String -> String -> Msg
statsSaveResult status reason shard =
    Json.Encode.object
        [ ( "status", Json.Encode.string status )
        , ( "table", Json.Encode.string "AuthorityStats" )
        , ( "timestamp", Json.Encode.string "" )
        , ( "reason", reason |> Maybe.map Json.Encode.string |> Maybe.withDefault Json.Encode.null )
        , ( "shard", Json.Encode.string shard )
        ]
        |> SavedAtIndexDbHandle


statsSaved : String -> Model -> Model
statsSaved shard =
    runUpdate (statsSaveResult "Success" Nothing shard)


{-| The save failed because the device is full, the common case.
-}
statsSaveFailed : String -> Model -> Model
statsSaveFailed shard =
    runUpdate (statsSaveResult "Failure" (Just "QuotaExceededError") shard)


{-| The hash the device sends with its next statistics request for this
health centre.
-}
hashSentNext : String -> Model -> Maybe String
hashSentNext healthCentre model =
    model.syncInfoAuthorities
        |> Maybe.map Zipper.toList
        |> Maybe.withDefault []
        |> List.filter (\authority -> authority.uuid == healthCentre)
        |> List.head
        |> Maybe.map .statsCacheHash


{-| Each health centre's statistics hash, as the device reads it back after a
reload: what was handed to JS for keeping, read back in.
-}
hashesAfterReload : Model -> List ( String, String )
hashesAfterReload model =
    model.syncInfoAuthorities
        |> Maybe.map Zipper.toList
        |> Maybe.withDefault []
        |> List.map (syncInfoAuthorityForPort >> syncInfoAuthorityFromPort >> (\authority -> ( authority.uuid, authority.statsCacheHash )))


currentHealthCentre : Model -> Maybe String
currentHealthCentre =
    .syncInfoAuthorities >> Maybe.map (Zipper.current >> .uuid)


{-| The server resends statistics hashed `serverHash` on the next sync when the
device sends a different hash. Any different hash will do; the health centre
must still be on the device's list.
-}
expectDownloadedAgain : String -> String -> Model -> Expect.Expectation
expectDownloadedAgain serverHash healthCentre model =
    case hashSentNext healthCentre model of
        Just hash ->
            Expect.notEqual serverHash hash

        Nothing ->
            Expect.fail (healthCentre ++ " is no longer among the device's health centres")


statisticsSaveTests : Test
statisticsSaveTests =
    describe "Dashboard statistics saved on the device"
        [ describe "When the device fails to save downloaded statistics, the next sync downloads them again"
            [ test "when the device fails to save downloaded statistics, the next sync downloads them again" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> expectDownloadedAgain "new" "hc-A"

            -- The first statistics a health centre ever gets: the device sends
            -- an empty hash until it has some.
            , test "a failed save of a health centre's first statistics leaves them to be downloaded again" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> expectDownloadedAgain "new" "hc-A"

            -- An earlier version of the statistics is on the device; the newer
            -- one fails to save. The device still holds the earlier version,
            -- so the newer one must come again.
            , test "a failed save of newer statistics leaves them to be downloaded again, after an earlier version was saved" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "" ) ]
                        |> statsDownloaded "h1"
                        |> statsSaved "hc-A"
                        |> statsDownloaded "h2"
                        |> statsSaveFailed "hc-A"
                        |> expectDownloadedAgain "h2" "hc-A"

            -- The statistics reply moves the sync on to the next health
            -- centre at once; JS reports the save afterwards, naming the
            -- health centre whose statistics it was saving.
            , test "a failed save reported after the sync moved on to the next health centre still leaves its statistics to be downloaded again" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "b-saved" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> expectDownloadedAgain "new" "hc-A"
            , test "a failed save of one health centre's statistics does not change another health centre's hash" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "b-saved" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> hashSentNext "hc-B"
                        |> Expect.equal (Just "b-saved")
            , test "a failed save of the second health centre's statistics leaves the first one's saved statistics recorded" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "old" ) ]
                        |> statsDownloaded "a-new"
                        |> statsSaved "hc-A"
                        |> statsDownloaded "b-new"
                        |> statsSaveFailed "hc-B"
                        |> Expect.all
                            [ hashSentNext "hc-A" >> Expect.equal (Just "a-new")
                            , expectDownloadedAgain "b-new" "hc-B"
                            ]

            -- JS may report a failure without an error name.
            , test "a failed save that names no error leaves the statistics to be downloaded again" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> runUpdate (statsSaveResult "Failure" Nothing "hc-A")
                        |> expectDownloadedAgain "new" "hc-A"
            , test "a failed save for a reason other than a full device leaves the statistics to be downloaded again" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> runUpdate (statsSaveResult "Failure" (Just "UnknownError") "hc-A")
                        |> expectDownloadedAgain "new" "hc-A"

            -- Taken from the issue's description of the defect rather than
            -- from an Expected-behaviour line: the hash is recorded "before
            -- the save to the device's storage has finished". If the page
            -- reloads before JS reports the save, what was kept for after the
            -- reload must not claim statistics the device may not hold.
            , test "statistics whose save has not been reported yet are not kept as saved for after a reload" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> hashesAfterReload
                        |> List.filter (\( _, hash ) -> hash == "new")
                        |> Expect.equal []
            ]
        , describe "After a successful save, statistics are not downloaded again until the server's statistics change, as today"
            [ test "after a successful save, statistics are not downloaded again until the server's statistics change, as today" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaved "hc-A"
                        |> hashSentNext "hc-A"
                        |> Expect.equal (Just "new")
            , test "a health centre's first statistics, once saved, are not downloaded again" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "" ) ]
                        |> statsDownloaded "new"
                        |> statsSaved "hc-A"
                        |> hashSentNext "hc-A"
                        |> Expect.equal (Just "new")

            -- The server's statistics have not changed, so it sends none and
            -- nothing is saved.
            , test "a sync that brings no new statistics keeps the saved ones recorded" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaved "hc-A"
                        |> statsUnchanged
                        |> hashSentNext "hc-A"
                        |> Expect.equal (Just "new")
            , test "a successful save reported after the sync moved on records only that health centre's statistics" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "b-saved" ) ]
                        |> statsDownloaded "new"
                        |> statsSaved "hc-A"
                        |> hashesAfterReload
                        |> Expect.equal [ ( "hc-A", "new" ), ( "hc-B", "b-saved" ) ]
            , test "each health centre's saved statistics are recorded against that health centre" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "old" ) ]
                        |> statsDownloaded "a-new"
                        |> statsSaved "hc-A"
                        |> statsDownloaded "b-new"
                        |> statsSaved "hc-B"
                        |> hashesAfterReload
                        |> Expect.equal [ ( "hc-A", "a-new" ), ( "hc-B", "b-new" ) ]
            , test "a failed statistics download keeps the saved statistics recorded" <|
                \() ->
                    let
                        model =
                            withHealthCentres [ ( "hc-A", "saved" ) ]
                    in
                    case model.syncInfoAuthorities of
                        Just zipper ->
                            { model | syncStatus = SyncDownloadAuthorityDashboardStats RemoteData.Loading }
                                |> runUpdate (BackendAuthorityDashboardStatsFetchHandle zipper (RemoteData.Failure Http.Timeout))
                                |> hashSentNext "hc-A"
                                |> Expect.equal (Just "saved")

                        Nothing ->
                            Expect.fail "the device has no health centres"

            -- A health centre removed from the device while its statistics
            -- were being saved.
            , test "a save reported for a health centre the device no longer has changes no health centre's statistics" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "a-saved" ) ]
                        |> statsSaved "hc-Z"
                        |> hashesAfterReload
                        |> Expect.equal [ ( "hc-A", "a-saved" ) ]
            ]
        , describe "Once a later save succeeds, the dashboard shows the latest statistics after a reload"
            [ test "once a later save succeeds, the dashboard shows the latest statistics after a reload" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> statsDownloaded "new"
                        |> statsSaved "hc-A"
                        |> hashesAfterReload
                        |> Expect.equal [ ( "hc-A", "new" ) ]

            -- The server recalculated the statistics between the failed
            -- download and the later one.
            , test "statistics that changed on the server after a failed save are recorded once the later save succeeds" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "h1"
                        |> statsSaveFailed "hc-A"
                        |> statsDownloaded "h2"
                        |> statsSaved "hc-A"
                        |> hashesAfterReload
                        |> Expect.equal [ ( "hc-A", "h2" ) ]
            , test "statistics that failed to save twice are recorded once a third save succeeds" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> statsDownloaded "new"
                        |> statsSaved "hc-A"
                        |> hashesAfterReload
                        |> Expect.equal [ ( "hc-A", "new" ) ]
            ]
        , describe "A failed statistics save does not stop the rest of the sync"
            [ test "a failed statistics save does not stop the rest of the sync" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> (\model -> ( model.syncStatus, currentHealthCentre model ))
                        |> Expect.equal ( SyncDownloadAuthorityDashboardStats RemoteData.NotAsked, Just "hc-B" )
            , test "after a failed statistics save, the next health centre's statistics are still downloaded and recorded" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "old" ) ]
                        |> statsDownloaded "a-new"
                        |> statsSaveFailed "hc-A"
                        |> statsDownloaded "b-new"
                        |> statsSaved "hc-B"
                        |> (\model -> ( model.syncStatus, hashSentNext "hc-B" model ))
                        |> Expect.equal ( SyncIdle, Just "b-new" )
            , test "a failed statistics save reported while the next health centre's statistics are downloading leaves that download running" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ), ( "hc-B", "old" ) ]
                        |> statsDownloaded "new"
                        |> (\model -> { model | syncStatus = SyncDownloadAuthorityDashboardStats RemoteData.Loading })
                        |> statsSaveFailed "hc-A"
                        |> (\model -> ( model.syncStatus, currentHealthCentre model ))
                        |> Expect.equal ( SyncDownloadAuthorityDashboardStats RemoteData.Loading, Just "hc-B" )
            , test "a failed statistics save on the last health centre leaves the finished sync idle" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> .syncStatus
                        |> Expect.equal SyncIdle

            -- The save is reported late, when the next cycle is already
            -- downloading records.
            , test "a failed statistics save reported during the next cycle's health centre download leaves that download running" <|
                \() ->
                    downloadingAuthority (authorities "hc-A" []) 5000
                        |> statsSaveFailed "hc-A"
                        |> .syncStatus
                        |> Expect.equal (SyncDownloadAuthority RemoteData.Loading)
            , test "a failed statistics save reported during the next cycle's general download leaves that download running" <|
                \() ->
                    downloadingGeneral 0
                        |> statsSaveFailed "hc-A"
                        |> .syncStatus
                        |> Expect.equal (SyncDownloadGeneral RemoteData.Loading)

            -- A full device is shown to the user as a storage warning.
            , test "a statistics save that fails because the device is full is reported as storage full" <|
                \() ->
                    withHealthCentres [ ( "hc-A", "old" ) ]
                        |> statsDownloaded "new"
                        |> statsSaveFailed "hc-A"
                        |> .lastSaveError
                        |> Expect.equal (Just IndexDbSaveErrorStorageFull)
            ]
        ]
