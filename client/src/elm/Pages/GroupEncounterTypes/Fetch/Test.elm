module Pages.GroupEncounterTypes.Fetch.Test exposing (all)

{-| What the Group Assessment button of the group "Begin new encounter" page
does, after the page stayed open more than five minutes or the app reloaded
on it.

The button reads two things from memory: the list of groups (clinics), to
find the group of the CHW's village, and that group's sessions, to find the
one that started today. With today's session found it opens it; with the group
found but no session today it creates one; with no group found it does
nothing. `groupAssessment` below follows the page's view.

The scenario: the CHW's village has one group. It has a session that started
today and one from yesterday. Another village's group also has a session
today. The CHW reaches "Begin new encounter" from the Clinical page, which
loads the groups and the village group's sessions.

-}

import AssocList as Dict
import Backend.Clinic.Model exposing (Clinic, ClinicType(..))
import Backend.Entities exposing (..)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.Session.Model exposing (Session)
import Backend.Village.Model exposing (Village)
import Backend.Village.Utils exposing (getVillageClinicId)
import Date
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Pages.Clinical.Fetch
import Pages.GroupEncounterTypes.Fetch
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures exposing (afterFiveMinutesOn, afterReloadOn)
import Time


type GroupAssessment
    = CreatesSession
    | DoesNothing
    | OpensSession SessionId


today : NominalDate
today =
    Date.fromCalendarDate 2026 Time.Dec 1


healthCenterId : HealthCenterId
healthCenterId =
    toEntityUuid "health-center"


villageId : VillageId
villageId =
    toEntityUuid "village"


otherVillageId : VillageId
otherVillageId =
    toEntityUuid "other-village"


clinicId : ClinicId
clinicId =
    toEntityUuid "village-group"


otherClinicId : ClinicId
otherClinicId =
    toEntityUuid "other-village-group"


todaysSessionId : SessionId
todaysSessionId =
    toEntityUuid "session-today"


yesterdaysSessionId : SessionId
yesterdaysSessionId =
    toEntityUuid "session-yesterday"


otherGroupTodaysSessionId : SessionId
otherGroupTodaysSessionId =
    toEntityUuid "other-group-session-today"


village : String -> Village
village name =
    { healthCenterId = healthCenterId
    , name = name
    , province = "Province"
    , district = "District"
    , sector = "Sector"
    , cell = "Cell"
    , village = name
    }


clinic : VillageId -> Clinic
clinic forVillage =
    { name = "Group"
    , healthCenterId = healthCenterId
    , clinicType = Chw
    , villageId = Just forVillage
    }


session : ClinicId -> NominalDate -> Session
session forClinic startDate =
    { startDate = startDate
    , endDate = Nothing
    , clinicId = forClinic
    , clinicType = Chw
    , deleted = False
    }


yesterday : NominalDate
yesterday =
    Date.add Date.Days -1 today


{-| Everything on the device, given the sessions of the village's group.
-}
storeWith : List ( SessionId, Session ) -> ModelIndexedDb
storeWith villageGroupSessions =
    let
        sessionsOf =
            Dict.fromList

        otherGroupSessions =
            [ ( otherGroupTodaysSessionId, session otherClinicId today ) ]
    in
    { emptyModelIndexedDb
        | villages = Success (Dict.fromList [ ( villageId, village "Village" ), ( otherVillageId, village "Other village" ) ])
        , healthCenters = Success Dict.empty
        , clinics = Success (Dict.fromList [ ( clinicId, clinic villageId ), ( otherClinicId, clinic otherVillageId ) ])
        , sessionsByClinic =
            Dict.fromList
                [ ( clinicId, Success (sessionsOf villageGroupSessions) )
                , ( otherClinicId, Success (sessionsOf otherGroupSessions) )
                ]
        , sessions = Dict.fromList (List.map (Tuple.mapSecond Success) (villageGroupSessions ++ otherGroupSessions))
    }


{-| The village's group had a session today and one yesterday.
-}
store : ModelIndexedDb
store =
    storeWith
        [ ( todaysSessionId, session clinicId today )
        , ( yesterdaysSessionId, session clinicId yesterday )
        ]


{-| The village's group has only yesterday's session.
-}
storeWithoutSessionToday : ModelIndexedDb
storeWithoutSessionToday =
    storeWith [ ( yesterdaysSessionId, session clinicId yesterday ) ]


beginNewEncounterPage : Maybe VillageId -> ModelIndexedDb -> List MsgIndexedDb
beginNewEncounterPage =
    Pages.GroupEncounterTypes.Fetch.fetch


clinicalPageMsgs : ModelIndexedDb -> List MsgIndexedDb
clinicalPageMsgs =
    Pages.Clinical.Fetch.fetch (Just villageId)


{-| What tapping Group Assessment does, as the page's view decides it.
-}
groupAssessment : Maybe VillageId -> ModelIndexedDb -> GroupAssessment
groupAssessment mVillageId db =
    mVillageId
        |> Maybe.andThen (\id -> getVillageClinicId id db)
        |> Maybe.map
            (\id ->
                Dict.get id db.sessionsByClinic
                    |> Maybe.andThen RemoteData.toMaybe
                    |> Maybe.map Dict.toList
                    |> Maybe.withDefault []
                    |> List.filter (Tuple.second >> .startDate >> (==) today)
                    |> List.head
                    |> Maybe.map (Tuple.first >> OpensSession)
                    |> Maybe.withDefault CreatesSession
            )
        |> Maybe.withDefault DoesNothing


afterFiveMinutesOnPage : ModelIndexedDb -> ModelIndexedDb
afterFiveMinutesOnPage from =
    afterFiveMinutesOn (beginNewEncounterPage (Just villageId)) (clinicalPageMsgs from) from


afterReloadOnPage : ModelIndexedDb -> ModelIndexedDb
afterReloadOnPage =
    afterReloadOn (beginNewEncounterPage (Just villageId))



-- CRITERIA


reloadOpensTodaysSessionTest : Test
reloadOpensTodaysSessionTest =
    test "After a reload on the group \"Begin new encounter\" page, Group Assessment opens the group's session for today" <|
        \_ ->
            afterReloadOnPage store
                |> groupAssessment (Just villageId)
                |> Expect.equal (OpensSession todaysSessionId)


longAgoOpensTodaysSessionTest : Test
longAgoOpensTodaysSessionTest =
    -- The groups and their sessions were loaded by the Clinical page; the
    -- CHW then stayed on "Begin new encounter" for more than five minutes.
    test "Group Assessment opens today's existing session, without creating a second one, however long ago the group's sessions were last loaded" <|
        \_ ->
            afterFiveMinutesOnPage store
                |> groupAssessment (Just villageId)
                |> Expect.equal (OpensSession todaysSessionId)


sessionsForgottenGroupsKeptTest : Test
sessionsForgottenGroupsKeptTest =
    -- Another page asked for the list of groups more recently, so only the
    -- group's sessions went unasked for five minutes. With the group found
    -- and no sessions in memory, the button would create a second session.
    test "Group Assessment opens today's existing session, without creating a second one, however long ago the group's sessions were last loaded (the list of groups still in memory)" <|
        \_ ->
            afterFiveMinutesOn (beginNewEncounterPage (Just villageId)) [ FetchSessionsByClinic clinicId ] store
                |> groupAssessment (Just villageId)
                |> Expect.equal (OpensSession todaysSessionId)


sessionsReleasedTest : Test
sessionsReleasedTest =
    -- The CHW left the Clinical page and "Begin new encounter" more than
    -- five minutes ago, for a page that uses no group data.
    test "Data that no open page uses is still released after five minutes, as today (the group's sessions, once the page is left)" <|
        \_ ->
            afterFiveMinutesOn (always []) (clinicalPageMsgs store ++ beginNewEncounterPage (Just villageId) store) store
                |> .sessionsByClinic
                |> Dict.get clinicId
                |> Expect.equal Nothing



-- BOUNDARIES


reloadNoSessionTodayTest : Test
reloadNoSessionTodayTest =
    -- Only yesterday's session exists, and another village's group has one
    -- today: neither is opened, a session is created for this group.
    test "boundary: after a reload, with no session today for the group, Group Assessment creates one and opens neither yesterday's session nor another group's" <|
        \_ ->
            afterReloadOnPage storeWithoutSessionToday
                |> groupAssessment (Just villageId)
                |> Expect.equal CreatesSession


longAgoNoSessionTodayTest : Test
longAgoNoSessionTodayTest =
    test "boundary: more than five minutes on the page, with no session today for the group, Group Assessment creates one" <|
        \_ ->
            afterFiveMinutesOnPage storeWithoutSessionToday
                |> groupAssessment (Just villageId)
                |> Expect.equal CreatesSession


freshPageGuardTest : Test
freshPageGuardTest =
    test "guard: right after the Clinical page, Group Assessment opens today's session" <|
        \_ ->
            groupAssessment (Just villageId) store
                |> Expect.equal (OpensSession todaysSessionId)


noVillageGuardTest : Test
noVillageGuardTest =
    -- A nurse has no village, so the page has no group to open.
    test "guard: without a village, after a reload Group Assessment does nothing" <|
        \_ ->
            afterReloadOn (beginNewEncounterPage Nothing) store
                |> groupAssessment Nothing
                |> Expect.equal DoesNothing


otherGroupReleasedTest : Test
otherGroupReleasedTest =
    -- The other village's group sessions were loaded by a page left more
    -- than five minutes ago; the open page has no use for them.
    test "guard: another village's group sessions, left by every page, are released while the page is open" <|
        \_ ->
            afterFiveMinutesOn (beginNewEncounterPage (Just villageId)) [ FetchSessionsByClinic otherClinicId ] store
                |> .sessionsByClinic
                |> Dict.get otherClinicId
                |> Expect.equal Nothing


all : Test
all =
    describe "Pages.GroupEncounterTypes.Fetch: Group Assessment after five minutes or a reload"
        [ describe "criteria"
            [ reloadOpensTodaysSessionTest
            , longAgoOpensTodaysSessionTest
            , sessionsForgottenGroupsKeptTest
            , sessionsReleasedTest
            ]
        , describe "boundaries"
            [ reloadNoSessionTodayTest
            , longAgoNoSessionTodayTest
            , freshPageGuardTest
            , noVillageGuardTest
            , otherGroupReleasedTest
            ]
        ]
