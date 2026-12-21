module Pages.PatientRecord.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (..)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..))
import Backend.Measurement.Model
    exposing
        ( FamilyPlanningSign(..)
        , Measurement
        , NCDMeasurements
        , emptyMotherMeasurementList
        , emptyPrenatalMeasurements
        )
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.NCDEncounter.Model exposing (emptyNCDEncounter)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounterType(..), emptyPrenatalEncounter)
import Date
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Pages.PatientRecord.Fetch
import Pages.PatientRecord.Utils exposing (familyPlanningEntries)
import RemoteData
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures
import Time


all : Test
all =
    describe "Pages.PatientRecord"
        [ fetchTests
        , familyPlanningTests
        ]


currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2026 Time.Jul 14


personId : PersonId
personId =
    toEntityUuid "person"


acuteIllnessParticipantId : IndividualEncounterParticipantId
acuteIllnessParticipantId =
    toEntityUuid "acute-illness-participant"


prenatalParticipantId : IndividualEncounterParticipantId
prenatalParticipantId =
    toEntityUuid "prenatal-participant"


ncdParticipantId : IndividualEncounterParticipantId
ncdParticipantId =
    toEntityUuid "ncd-participant"


{-| An adult's patient record opens on the Acute Illness pane, which lists one
entry per acute-illness participant and reads the encounters out of the cache.
Only the explicit fetch puts them there, so the pane renders empty unless the
page asks for them.

The Family Planning pane reads NCD family planning out of the cache too, so the
page must also ask for the woman's NCD encounters and, for each NCD encounter
already known, its measurements.

-}
fetchTests : Test
fetchTests =
    let
        ncdEncounterIds =
            [ toEntityUuid "ncd-encounter-1", toEntityUuid "ncd-encounter-2" ]

        db =
            { emptyModelIndexedDb
              -- The shared fixture is born 1985, so an adult at currentDate.
                | people = Dict.singleton personId (RemoteData.Success TestFixtures.testPerson)
                , individualParticipantsByPerson =
                    Dict.singleton personId
                        (RemoteData.Success <|
                            Dict.fromList
                                [ ( acuteIllnessParticipantId
                                  , TestFixtures.testParticipant currentDate AcuteIllnessEncounter
                                  )
                                , ( prenatalParticipantId
                                  , TestFixtures.testParticipant currentDate AntenatalEncounter
                                  )
                                , ( ncdParticipantId
                                  , TestFixtures.testParticipant currentDate NCDEncounter
                                  )
                                ]
                        )
                , ncdEncountersByParticipant =
                    Dict.singleton ncdParticipantId
                        (RemoteData.Success <|
                            Dict.fromList
                                (List.map
                                    (\encounterId ->
                                        ( encounterId, emptyNCDEncounter ncdParticipantId currentDate Nothing )
                                    )
                                    ncdEncounterIds
                                )
                        )
            }

        msgs =
            Pages.PatientRecord.Fetch.fetch currentDate personId db

        -- The page may ask for the encounters of all NCD participants at
        -- once, or one participant at a time; either loads what the pane needs.
        asksForNCDEncountersOf participantId msg =
            case msg of
                FetchNCDEncountersForParticipant id ->
                    id == participantId

                FetchNCDEncountersForParticipants ids ->
                    List.member participantId ids

                _ ->
                    False
    in
    describe "Pages.PatientRecord.Fetch"
        [ test "an adult's record asks for the acute-illness encounters" <|
            \_ ->
                List.member (FetchAcuteIllnessEncountersForParticipants [ acuteIllnessParticipantId ]) msgs
                    |> Expect.equal True
        , test "and still asks for the antenatal encounters it asked for before" <|
            \_ ->
                List.member (FetchPrenatalEncountersForParticipants [ prenatalParticipantId ]) msgs
                    |> Expect.equal True
        , test "Group session records are listed as today: the record still asks for the mother measurements" <|
            \_ ->
                List.member (FetchMotherMeasurements personId) msgs
                    |> Expect.equal True
        , test "The Family Planning pane lists each NCD encounter: the record asks for the woman's NCD encounters" <|
            \_ ->
                List.any (asksForNCDEncountersOf ncdParticipantId) msgs
                    |> Expect.equal True
        , test "The Family Planning pane lists each NCD encounter: the record asks for the measurements of every NCD encounter" <|
            \_ ->
                List.filter (\encounterId -> not <| List.member (FetchNCDMeasurements encounterId) msgs) ncdEncounterIds
                    |> Expect.equal []
        ]



-- FAMILY PLANNING PANE


{-| A family planning record saved by `personId` on the given date, in the
given encounter. The shared `wrapMeasurement` uses a dummy person and no
encounter; these carry the real ones, as stored records do.
-}
recordedOn : NominalDate -> Maybe encounter -> EverySet FamilyPlanningSign -> Measurement encounter (EverySet FamilyPlanningSign)
recordedOn date encounterId methods =
    { dateMeasured = date
    , nurse = Nothing
    , healthCenter = Nothing
    , participantId = personId
    , deleted = False
    , encounterId = encounterId
    , value = methods
    }


emptyNCDMeasurements : NCDMeasurements
emptyNCDMeasurements =
    { coMorbidities = Nothing
    , coreExam = Nothing
    , creatinineTest = Nothing
    , dangerSigns = Nothing
    , familyHistory = Nothing
    , familyPlanning = Nothing
    , hba1cTest = Nothing
    , healthEducation = Nothing
    , hivTest = Nothing
    , labsResults = Nothing
    , lipidPanelTest = Nothing
    , liverFunctionTest = Nothing
    , medicationDistribution = Nothing
    , medicationHistory = Nothing
    , outsideCare = Nothing
    , pregnancyTest = Nothing
    , randomBloodSugarTest = Nothing
    , referral = Nothing
    , socialHistory = Nothing
    , symptomReview = Nothing
    , urineDipstickTest = Nothing
    , vitals = Nothing
    }


{-| One NCD encounter, as the cache holds it: the encounter, started and ended
on `date`, and its measurements. `methods` is `Nothing` when the nurse saved
no family planning in that encounter.
-}
type alias NCDVisit =
    { encounterId : NCDEncounterId
    , date : NominalDate
    , methods : Maybe (EverySet FamilyPlanningSign)
    }


{-| Put NCD participants of `owner`, each with its encounters, into the cache.
The participants are registered under `owner`, next to whatever participants
`db` already holds for that person.
-}
withNCDParticipantsOf : PersonId -> List ( IndividualEncounterParticipantId, List NCDVisit ) -> ModelIndexedDb -> ModelIndexedDb
withNCDParticipantsOf owner participants db =
    let
        existingParticipants =
            Dict.get owner db.individualParticipantsByPerson
                |> Maybe.andThen RemoteData.toMaybe
                |> Maybe.withDefault Dict.empty

        ncdParticipants =
            List.map
                (\( participantId, _ ) ->
                    let
                        participant =
                            TestFixtures.testParticipant currentDate NCDEncounter
                    in
                    ( participantId, { participant | person = owner } )
                )
                participants
                |> Dict.fromList

        encountersByParticipant =
            List.map
                (\( participantId, visits ) ->
                    ( participantId
                    , List.map
                        (\visit ->
                            let
                                encounter =
                                    emptyNCDEncounter participantId visit.date Nothing
                            in
                            ( visit.encounterId, { encounter | endDate = Just visit.date } )
                        )
                        visits
                        |> Dict.fromList
                        |> RemoteData.Success
                    )
                )
                participants

        measurements =
            List.concatMap Tuple.second participants
                |> List.map
                    (\visit ->
                        ( visit.encounterId
                        , RemoteData.Success
                            { emptyNCDMeasurements
                                | familyPlanning =
                                    Maybe.map
                                        (\methods ->
                                            let
                                                record =
                                                    recordedOn visit.date (Just visit.encounterId) methods
                                            in
                                            ( toEntityUuid ("ncd-family-planning-" ++ Date.toIsoString visit.date)
                                            , { record | participantId = owner }
                                            )
                                        )
                                        visit.methods
                            }
                        )
                    )
    in
    { db
        | individualParticipantsByPerson =
            Dict.insert owner (RemoteData.Success <| Dict.union ncdParticipants existingParticipants) db.individualParticipantsByPerson
        , ncdEncountersByParticipant = Dict.union (Dict.fromList encountersByParticipant) db.ncdEncountersByParticipant
        , ncdMeasurements = Dict.union (Dict.fromList measurements) db.ncdMeasurements
    }


withNCDParticipants : List ( IndividualEncounterParticipantId, List NCDVisit ) -> ModelIndexedDb -> ModelIndexedDb
withNCDParticipants =
    withNCDParticipantsOf personId


groupDate : NominalDate
groupDate =
    Date.fromCalendarDate 2026 Time.Mar 1


ncdEarlierDate : NominalDate
ncdEarlierDate =
    Date.fromCalendarDate 2026 Time.Apr 5


prenatalDate : NominalDate
prenatalDate =
    Date.fromCalendarDate 2026 Time.May 10


ncdLaterDate : NominalDate
ncdLaterDate =
    Date.fromCalendarDate 2026 Time.Jun 20


groupMethods : EverySet FamilyPlanningSign
groupMethods =
    EverySet.fromList [ Condoms ]


prenatalMethods : EverySet FamilyPlanningSign
prenatalMethods =
    EverySet.fromList [ Injectables ]


ncdEarlierMethods : EverySet FamilyPlanningSign
ncdEarlierMethods =
    EverySet.fromList [ Implants, Condoms ]


ncdLaterMethods : EverySet FamilyPlanningSign
ncdLaterMethods =
    EverySet.fromList [ IUD ]


womanOnlyDb : ModelIndexedDb
womanOnlyDb =
    { emptyModelIndexedDb | people = Dict.singleton personId (RemoteData.Success TestFixtures.testPerson) }


{-| A woman with one group session record and one antenatal record, and no
NCD data: the pane as it is today.
-}
groupAndPrenatalDb : ModelIndexedDb
groupAndPrenatalDb =
    let
        prenatalEncounterId =
            toEntityUuid "prenatal-encounter"
    in
    { womanOnlyDb
        | individualParticipantsByPerson =
            Dict.singleton personId
                (RemoteData.Success <|
                    Dict.singleton prenatalParticipantId (TestFixtures.testParticipant prenatalDate AntenatalEncounter)
                )
        , motherMeasurements =
            Dict.singleton personId
                (RemoteData.Success
                    { emptyMotherMeasurementList
                        | familyPlannings =
                            Dict.singleton (toEntityUuid "group-family-planning")
                                (recordedOn groupDate (Just (toEntityUuid "session")) groupMethods)
                    }
                )
        , prenatalEncountersByParticipant =
            Dict.singleton prenatalParticipantId
                (RemoteData.Success <|
                    Dict.singleton prenatalEncounterId (emptyPrenatalEncounter prenatalParticipantId prenatalDate NurseEncounter Nothing)
                )
        , prenatalMeasurements =
            Dict.singleton prenatalEncounterId
                (RemoteData.Success
                    { emptyPrenatalMeasurements
                        | familyPlanning =
                            Just
                                ( toEntityUuid "prenatal-family-planning"
                                , recordedOn prenatalDate (Just prenatalEncounterId) prenatalMethods
                                )
                    }
                )
    }


{-| The woman's NCD participant with two encounters where family planning was
recorded (April and June), and one encounter in July where it was not.
-}
ncdVisits : List NCDVisit
ncdVisits =
    [ { encounterId = toEntityUuid "ncd-encounter-april", date = ncdEarlierDate, methods = Just ncdEarlierMethods }
    , { encounterId = toEntityUuid "ncd-encounter-june", date = ncdLaterDate, methods = Just ncdLaterMethods }
    , ncdVisitWithoutFamilyPlanning
    ]


ncdVisitWithoutFamilyPlanning : NCDVisit
ncdVisitWithoutFamilyPlanning =
    { encounterId = toEntityUuid "ncd-encounter-july", date = currentDate, methods = Nothing }


familyPlanningTests : Test
familyPlanningTests =
    let
        entriesOf db =
            familyPlanningEntries personId (resolvePrenatalParticipants db) db

        -- The view passes the woman's antenatal participants; resolve them
        -- from the cache the same way, so each scenario passes the right list.
        resolvePrenatalParticipants db =
            Dict.get personId db.individualParticipantsByPerson
                |> Maybe.andThen RemoteData.toMaybe
                |> Maybe.map
                    (Dict.toList
                        >> List.filter (Tuple.second >> .encounterType >> (==) AntenatalEncounter)
                        >> List.map Tuple.first
                    )
                |> Maybe.withDefault []

        groupAndPrenatalEntries =
            [ ( prenatalDate, prenatalMethods )
            , ( groupDate, groupMethods )
            ]

        ncdOnlyDb =
            withNCDParticipants [ ( ncdParticipantId, ncdVisits ) ] womanOnlyDb

        allSourcesDb =
            withNCDParticipants [ ( ncdParticipantId, ncdVisits ) ] groupAndPrenatalDb
    in
    describe "Pages.PatientRecord.Utils.familyPlanningEntries"
        [ test "The Family Planning pane lists each NCD encounter where a family planning method was recorded, with its date and the methods" <|
            \_ ->
                entriesOf ncdOnlyDb
                    |> Expect.equal
                        [ ( ncdLaterDate, ncdLaterMethods )
                        , ( ncdEarlierDate, ncdEarlierMethods )
                        ]
        , test "Group session and antenatal records are listed as today" <|
            \_ ->
                entriesOf groupAndPrenatalDb
                    |> Expect.equal groupAndPrenatalEntries
        , test "Records from all three sources appear in one list, newest first" <|
            \_ ->
                entriesOf allSourcesDb
                    |> Expect.equal
                        [ ( ncdLaterDate, ncdLaterMethods )
                        , ( prenatalDate, prenatalMethods )
                        , ( ncdEarlierDate, ncdEarlierMethods )
                        , ( groupDate, groupMethods )
                        ]
        , test "A woman with NCD family planning records only no longer sees \"No matches found\"" <|
            \_ ->
                -- The pane shows "No matches found" exactly when the list is
                -- empty. She has no group or antenatal records at all.
                entriesOf ncdOnlyDb
                    |> List.isEmpty
                    |> Expect.equal False
        , test "An NCD encounter with no family planning recorded adds no row" <|
            \_ ->
                -- Her only NCD encounter has measurements, but no family
                -- planning among them; the pane stays empty.
                womanOnlyDb
                    |> withNCDParticipants [ ( ncdParticipantId, [ ncdVisitWithoutFamilyPlanning ] ) ]
                    |> entriesOf
                    |> Expect.equal []
        , test "An NCD encounter with no family planning recorded adds no row, next to group and antenatal records" <|
            \_ ->
                groupAndPrenatalDb
                    |> withNCDParticipants [ ( ncdParticipantId, [ ncdVisitWithoutFamilyPlanning ] ) ]
                    |> entriesOf
                    |> Expect.equal groupAndPrenatalEntries
        , test "An NCD encounter whose measurements are not loaded yet adds no row" <|
            \_ ->
                -- The encounters are known, but their measurements have not
                -- arrived in the cache.
                let
                    db =
                        withNCDParticipants [ ( ncdParticipantId, ncdVisits ) ] groupAndPrenatalDb
                in
                { db | ncdMeasurements = Dict.empty }
                    |> entriesOf
                    |> Expect.equal groupAndPrenatalEntries
        , test "Each NCD encounter is listed, across more than one NCD participant of the woman" <|
            \_ ->
                -- Rare, but stored data can hold two NCD participants for one
                -- person; each encounter where a method was recorded is a row.
                womanOnlyDb
                    |> withNCDParticipants
                        [ ( ncdParticipantId
                          , [ { encounterId = toEntityUuid "ncd-encounter-april", date = ncdEarlierDate, methods = Just ncdEarlierMethods } ]
                          )
                        , ( toEntityUuid "second-ncd-participant"
                          , [ { encounterId = toEntityUuid "ncd-encounter-june", date = ncdLaterDate, methods = Just ncdLaterMethods } ]
                          )
                        ]
                    |> entriesOf
                    |> Expect.equal
                        [ ( ncdLaterDate, ncdLaterMethods )
                        , ( ncdEarlierDate, ncdEarlierMethods )
                        ]
        , test "An NCD record and an antenatal record on the same day are both listed" <|
            \_ ->
                -- Each record is a row of its own; sharing a date does not
                -- merge them.
                groupAndPrenatalDb
                    |> withNCDParticipants
                        [ ( ncdParticipantId
                          , [ { encounterId = toEntityUuid "ncd-encounter-may", date = prenatalDate, methods = Just ncdLaterMethods } ]
                          )
                        ]
                    |> entriesOf
                    |> List.length
                    |> Expect.equal 3
        , test "Another woman's NCD family planning is not listed" <|
            \_ ->
                -- Another woman's NCD encounters, with family planning, are in
                -- the cache under her own participant.
                groupAndPrenatalDb
                    |> withNCDParticipantsOf (toEntityUuid "another-woman") [ ( ncdParticipantId, ncdVisits ) ]
                    |> entriesOf
                    |> Expect.equal groupAndPrenatalEntries
        ]
