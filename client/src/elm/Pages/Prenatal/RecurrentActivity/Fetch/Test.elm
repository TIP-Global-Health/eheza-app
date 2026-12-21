module Pages.Prenatal.RecurrentActivity.Fetch.Test exposing (all)

{-| What stays in memory while a nurse enters an earlier visit's pending
result from today's visit (Laboratory, the earlier test, Update).

A syphilis, hepatitis B, blood group or blood sugar result reports its
diagnosis to today's visit: the app sends the diagnosis to today's encounter,
which only happens when that encounter is in memory. Whether today's visit
already knows the diagnosis is decided from today's visit assembled in full
(encounter, measurements, pregnancy and mother).

The scenario: one pregnancy with three nurse visits, the first on 1 October
(its result is still pending), a second on 1 November and today's on
1 December. With a visit between them, today's visit is not simply the
pregnancy's other visit. The nurse opened today's visit and its Laboratory activity, then
the first visit's lab history. Everything is on the device.

-}

import AssocList as Dict
import Backend.Entities exposing (..)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..), emptyIndividualEncounterParticipant)
import Backend.Measurement.Model exposing (emptyPrenatalMeasurements)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb, emptyModelIndexedDb)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounter, PrenatalEncounterType(..), emptyPrenatalEncounter)
import Date
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Pages.Prenatal.Activity.Fetch
import Pages.Prenatal.Encounter.Fetch
import Pages.Prenatal.Encounter.Utils exposing (generateAssembledData)
import Pages.Prenatal.RecurrentActivity.Fetch exposing (fetchForLabsHistory)
import RemoteData exposing (RemoteData(..), WebData)
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures exposing (afterFiveMinutesOn, afterReloadOn, testPerson)
import Time


healthCenterId : HealthCenterId
healthCenterId =
    toEntityUuid "health-center"


motherId : PersonId
motherId =
    toEntityUuid "mother"


pregnancyId : IndividualEncounterParticipantId
pregnancyId =
    toEntityUuid "pregnancy"


earlierVisitId : PrenatalEncounterId
earlierVisitId =
    toEntityUuid "visit-october"


middleVisitId : PrenatalEncounterId
middleVisitId =
    toEntityUuid "visit-november"


todaysVisitId : PrenatalEncounterId
todaysVisitId =
    toEntityUuid "visit-today"


visit : Time.Month -> PrenatalEncounter
visit month =
    emptyPrenatalEncounter pregnancyId (Date.fromCalendarDate 2026 month 1) NurseEncounter (Just healthCenterId)


todaysVisit : PrenatalEncounter
todaysVisit =
    visit Time.Dec


visits : List ( PrenatalEncounterId, PrenatalEncounter )
visits =
    [ ( earlierVisitId, visit Time.Oct )
    , ( middleVisitId, visit Time.Nov )
    , ( todaysVisitId, todaysVisit )
    ]


pregnancyStart : NominalDate
pregnancyStart =
    Date.fromCalendarDate 2026 Time.Oct 1


{-| Everything on the device, and in memory before the five minutes.
-}
store : ModelIndexedDb
store =
    let
        pregnancy =
            emptyIndividualEncounterParticipant pregnancyStart motherId AntenatalEncounter healthCenterId
    in
    { emptyModelIndexedDb
        | people = Dict.singleton motherId (Success { testPerson | name = "Mother" })
        , individualParticipants = Dict.singleton pregnancyId (Success pregnancy)
        , individualParticipantsByPerson = Dict.singleton motherId (Success (Dict.singleton pregnancyId pregnancy))
        , prenatalEncounters = Dict.fromList (List.map (Tuple.mapSecond Success) visits)
        , prenatalEncountersByParticipant = Dict.singleton pregnancyId (Success (Dict.fromList visits))
        , prenatalMeasurements = Dict.fromList (List.map (\( id, _ ) -> ( id, Success emptyPrenatalMeasurements )) visits)
    }


{-| The messages of today's visit and of its Laboratory activity, the pages
the nurse left for the lab history.
-}
todaysVisitPagesMsgs : List MsgIndexedDb
todaysVisitPagesMsgs =
    Pages.Prenatal.Encounter.Fetch.fetch todaysVisitId store
        ++ Pages.Prenatal.Activity.Fetch.fetch todaysVisitId store


labsHistoryPage : ModelIndexedDb -> List MsgIndexedDb
labsHistoryPage =
    fetchForLabsHistory todaysVisitId earlierVisitId


afterFormOpenFiveMinutes : ModelIndexedDb
afterFormOpenFiveMinutes =
    afterFiveMinutesOn labsHistoryPage todaysVisitPagesMsgs store


afterReload : ModelIndexedDb
afterReload =
    afterReloadOn labsHistoryPage store


todaysVisitIn : ModelIndexedDb -> Maybe (WebData PrenatalEncounter)
todaysVisitIn db =
    Dict.get todaysVisitId db.prenatalEncounters


todaysVisitAssembled : ModelIndexedDb -> Bool
todaysVisitAssembled db =
    generateAssembledData todaysVisitId db
        |> RemoteData.isSuccess



-- CRITERIA


formOpenFiveMinutesTest : Test
formOpenFiveMinutesTest =
    test "A result entered for an earlier prenatal visit reports its diagnosis to today's visit when the result form stayed open more than five minutes" <|
        \_ ->
            todaysVisitIn afterFormOpenFiveMinutes
                |> Expect.equal (Just (Success todaysVisit))


reloadTest : Test
reloadTest =
    test "It does the same after the app reloads on the lab-history page" <|
        \_ ->
            todaysVisitIn afterReload
                |> Expect.equal (Just (Success todaysVisit))


releasedTest : Test
releasedTest =
    -- The nurse left the lab history and today's visit more than five
    -- minutes ago, for a page that uses no prenatal data.
    test "Data that no open page uses is still released after five minutes, as today (today's visit and the earlier one, once both pages are left)" <|
        \_ ->
            afterFiveMinutesOn (always []) (todaysVisitPagesMsgs ++ labsHistoryPage store) store
                |> (\db -> ( todaysVisitIn db, Dict.get earlierVisitId db.prenatalEncounters ))
                |> Expect.equal ( Nothing, Nothing )



-- BOUNDARIES


assembledAfterFiveMinutesTest : Test
assembledAfterFiveMinutesTest =
    -- Without today's visit assembled, a diabetes or Rhesus negative result
    -- already known to today's visit is reported again, and refers the
    -- patient to hospital a second time.
    test "boundary: after five minutes, today's visit is assembled in full, to tell whether it already knows the diagnosis" <|
        \_ ->
            todaysVisitAssembled afterFormOpenFiveMinutes
                |> Expect.equal True


assembledAfterReloadTest : Test
assembledAfterReloadTest =
    test "boundary: after a reload, today's visit is assembled in full, to tell whether it already knows the diagnosis" <|
        \_ ->
            todaysVisitAssembled afterReload
                |> Expect.equal True


earlierVisitKeptTest : Test
earlierVisitKeptTest =
    -- The result is saved to the earlier visit, so it stays loaded too.
    test "guard: the earlier visit whose result is entered stays loaded, with its measurements, after five minutes and after a reload" <|
        \_ ->
            [ afterFormOpenFiveMinutes, afterReload ]
                |> List.map
                    (\db ->
                        ( Dict.get earlierVisitId db.prenatalEncounters
                        , Dict.get earlierVisitId db.prenatalMeasurements
                        )
                    )
                |> Expect.equal
                    (List.repeat 2
                        ( Just (Success (visit Time.Oct))
                        , Just (Success emptyPrenatalMeasurements)
                        )
                    )


all : Test
all =
    describe "Pages.Prenatal.RecurrentActivity.Fetch: today's visit on the lab-history page"
        [ describe "criteria"
            [ formOpenFiveMinutesTest
            , reloadTest
            , releasedTest
            ]
        , describe "boundaries"
            [ assembledAfterFiveMinutesTest
            , assembledAfterReloadTest
            , earlierVisitKeptTest
            ]
        ]
