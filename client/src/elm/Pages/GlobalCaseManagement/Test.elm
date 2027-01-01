module Pages.GlobalCaseManagement.Test exposing (all)

import AssocList as Dict exposing (Dict)
import Backend.AcuteIllnessEncounter.Model exposing (emptyAcuteIllnessEncounter)
import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..), AcuteIllnessEncounterType(..))
import Backend.AcuteIllnessEncounter.Utils exposing (acuteIllnessDiagnosisToString)
import Backend.Entities exposing (HealthCenterId, PersonId, VillageId)
import Backend.HIVEncounter.Model exposing (HIVEncounter)
import Backend.IndividualEncounterParticipant.Model as IndividualEncounterParticipant exposing (emptyIndividualEncounterParticipant)
import Backend.IndividualEncounterParticipant.Utils exposing (concludeParticipant, resolveOpenParticipant)
import Backend.Measurement.Model exposing (FollowUpMeasurements, FollowUpOption(..), FollowUpValue, Gender(..), LaboratoryTest(..), PrenatalAssesment(..), emptyPrenatalMeasurements)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb, emptyModelIndexedDb)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounterType(..), emptyPrenatalEncounter)
import Backend.TuberculosisEncounter.Model exposing (TuberculosisEncounter)
import Backend.Village.Utils exposing (resolveVillageResidents)
import Backend.WellChildEncounter.Model exposing (WellChildEncounterType(..), emptyWellChildEncounter)
import Date
import EverySet
import Expect
import Pages.AcuteIllness.Encounter.Fetch
import Pages.AcuteIllness.Participant.Fetch
import Pages.AcuteIllness.ProgressReport.Fetch
import Pages.Dashboard.Fetch
import Pages.Dashboard.Model
import Pages.Dashboard.Utils exposing (getFollowUpsTotals)
import Pages.GlobalCaseManagement.Fetch
import Pages.GlobalCaseManagement.Model exposing (AcuteIllnessFollowUpItem, EncounterStartedToday(..), ImmunizationFollowUpItem)
import Pages.GlobalCaseManagement.Utils exposing (allLabsCompleted, fillPersonName, filterFollowUpsOfChasedChildren, filterFollowUpsOfResidents, filterResolvedFollowUps, generateAcuteIllnessFollowUps, generateHIVFollowUps, generateHIVParticipants, generateImmunizationFollowUps, generateNutritionFollowUps, generatePrenatalFollowUps, generateTuberculosisEncounters, generateTuberculosisFollowUps, generateTuberculosisParticipants, resolveEncounterStartedToday, splitAcuteIllnessFollowUps)
import Pages.GlobalCaseManagement.View exposing (generateAcuteIllnessFollowUpEntries, generateImmunizationFollowUpEntries, generateNutritionFollowUpEntries, generatePrenatalFollowUpEntries)
import Pages.HIV.Participant.Fetch
import Pages.Nutrition.Participant.Fetch
import Pages.Prenatal.Encounter.Fetch
import Pages.Prenatal.Participant.Fetch
import Pages.Prenatal.ProgressReport.Fetch
import Pages.Tuberculosis.Participant.Fetch
import Pages.WellChild.Participant.Fetch
import RemoteData
import Restful.Endpoint exposing (fromEntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures exposing (afterFiveMinutesOn, emptyAcuteIllnessMeasurements, testChild, testPerson)
import Time


all : Test
all =
    describe "Pages.GlobalCaseManagement"
        [ allLabsCompletedTest
        , concludedIllnessTuberculosisSuspectTests
        , filterFollowUpsOfChasedChildrenTests
        , filterFollowUpsOfResidentsTests
        , filterResolvedFollowUpsTests
        , forgottenPatientPagesTests
        , generateAcuteIllnessFollowUpEntriesTests
        , generateImmunizationFollowUpEntriesTests
        , generateTuberculosisFollowUpsTests
        , panesOfResolvedFollowUpsTests
        , resolveEncounterStartedTodayTests
        , resolveOpenParticipantTests
        , splitAcuteIllnessFollowUpsTests
        , tuberculosisSuspectEntryTests
        ]


allLabsCompletedTest : Test
allLabsCompletedTest =
    describe "allLabsCompleted"
        [ test "a completed test that is no longer performed does not stand in for a pending one" <|
            \_ ->
                allLabsCompleted (EverySet.fromList [ TestHIV, TestHemoglobin ]) (EverySet.fromList [ TestVitalsRecheck, TestHIV ])
                    |> Expect.equal False
        , test "every performed test completed" <|
            \_ ->
                allLabsCompleted (EverySet.fromList [ TestHIV ]) (EverySet.fromList [ TestHIV, TestVitalsRecheck ])
                    |> Expect.equal True
        ]


{-| filterResolvedFollowUps is the keep-predicate for pending follow-ups:
an item resolved ON or BEFORE the limit date is resolved as of that date
and must be dropped; an item resolved AFTER the limit date (or not at
all) was still open and must be kept. The server stamps resolution dates
at resolution time, so for the case-management view (limit = today)
every resolved item must be dropped.
-}
filterResolvedFollowUpsTests : Test
filterResolvedFollowUpsTests =
    let
        limitDate =
            Date.fromCalendarDate 2026 Time.Jun 15
    in
    describe "filterResolvedFollowUps"
        [ test "drops a follow up resolved before the limit date" <|
            \_ ->
                filterResolvedFollowUps limitDate (Just <| Date.fromCalendarDate 2026 Time.Jun 10)
                    |> Expect.equal False
        , test "drops a follow up resolved on the limit date" <|
            \_ ->
                filterResolvedFollowUps limitDate (Just <| Date.fromCalendarDate 2026 Time.Jun 15)
                    |> Expect.equal False
        , test "keeps a follow up resolved after the limit date" <|
            \_ ->
                filterResolvedFollowUps limitDate (Just <| Date.fromCalendarDate 2026 Time.Jun 20)
                    |> Expect.equal True
        , test "keeps a follow up with no resolution date" <|
            \_ ->
                filterResolvedFollowUps limitDate Nothing
                    |> Expect.equal True
        ]


{-| The Acute Illness pane lists the follow up of an open illness, and
drops an illness once the CHW records its outcome.
-}
generateAcuteIllnessFollowUpEntriesTests : Test
generateAcuteIllnessFollowUpEntriesTests =
    let
        personId =
            toEntityUuid "person"

        today =
            Date.fromCalendarDate 2026 Time.Jun 10

        participant =
            emptyIndividualEncounterParticipant today
                personId
                IndividualEncounterParticipant.AcuteIllnessEncounter
                (toEntityUuid "health-center")

        concluded =
            concludeParticipant today
                (IndividualEncounterParticipant.AcuteIllness IndividualEncounterParticipant.OutcomeIllnessResolved)
                participant

        illness name participant_ =
            let
                participantId =
                    toEntityUuid name

                encounterId =
                    toEntityUuid (name ++ "-encounter")

                encounter =
                    emptyAcuteIllnessEncounter participantId today 1 AcuteIllnessEncounterCHW Nothing
            in
            { participantId = participantId
            , participant = participant_
            , encounters = Dict.singleton encounterId { encounter | diagnosis = DiagnosisFeverOfUnknownOrigin }
            , item =
                AcuteIllnessFollowUpItem today
                    "Patient"
                    (Just encounterId)
                    1
                    { options = EverySet.singleton OneDay
                    , resolutionDate = Nothing
                    , diagnosis = Nothing
                    }
            }

        run illnesses =
            generateAcuteIllnessFollowUpEntries today
                (Date.add Date.Days 1 today)
                (List.map (\data -> ( ( data.participantId, personId ), data.item )) illnesses |> Dict.fromList)
                { emptyModelIndexedDb
                    | individualParticipants =
                        List.map (\data -> ( data.participantId, RemoteData.Success data.participant )) illnesses
                            |> Dict.fromList
                    , acuteIllnessEncountersByParticipant =
                        List.map (\data -> ( data.participantId, RemoteData.Success data.encounters )) illnesses
                            |> Dict.fromList
                }
                |> List.map .participantId
    in
    describe "generateAcuteIllnessFollowUpEntries"
        [ test "lists the follow up of an illness with no outcome" <|
            \_ ->
                run [ illness "open" participant ]
                    |> Expect.equal [ toEntityUuid "open" ]
        , test "drops an illness once its outcome is recorded" <|
            \_ ->
                run [ illness "closed" concluded ]
                    |> Expect.equal []
        , test "drops an illness closed by an older app version, with an outcome but no concluded date" <|
            \_ ->
                run [ illness "closed" { concluded | dateConcluded = Nothing } ]
                    |> Expect.equal []
        , test "drops an illness with a concluded date but no outcome" <|
            \_ ->
                run [ illness "concluded" { participant | dateConcluded = Just today } ]
                    |> Expect.equal []
        , test "keeps another illness of the same person that is still open" <|
            \_ ->
                run [ illness "closed" concluded, illness "open" participant ]
                    |> Expect.equal [ toEntityUuid "open" ]
        , test "closing sets the end date, the concluded date and the outcome" <|
            \_ ->
                ( concluded.endDate, concluded.dateConcluded, concluded.outcome )
                    |> Expect.equal
                        ( Just today
                        , Just today
                        , Just (IndividualEncounterParticipant.AcuteIllness IndividualEncounterParticipant.OutcomeIllnessResolved)
                        )
        ]


{-| The immunization pane lists a child whose Well Child encounter left
immunisations owed, until a later Well Child encounter takes place. The
encounter that scheduled the follow up starts on the day the follow up
was measured, so it is not the one that answers it.
-}
generateImmunizationFollowUpEntriesTests : Test
generateImmunizationFollowUpEntriesTests =
    let
        personId =
            toEntityUuid "person"

        participantId =
            toEntityUuid "well-child-participant"

        date year month day =
            Date.fromCalendarDate year month day

        scheduledOn =
            date 2026 Time.Jun 1

        item =
            ImmunizationFollowUpItem scheduledOn (date 2026 Time.Jun 8) "Patient"

        dbWithEncountersOn startDates =
            { emptyModelIndexedDb
                | individualParticipantsByPerson =
                    Dict.singleton personId
                        (RemoteData.Success <|
                            Dict.singleton participantId
                                (emptyIndividualEncounterParticipant scheduledOn
                                    personId
                                    IndividualEncounterParticipant.WellChildEncounter
                                    (toEntityUuid "health-center")
                                )
                        )
                , wellChildEncountersByParticipant =
                    Dict.singleton participantId
                        (RemoteData.Success <|
                            Dict.fromList <|
                                List.indexedMap
                                    (\index startDate ->
                                        ( toEntityUuid <| "well-child-encounter-" ++ String.fromInt index
                                        , emptyWellChildEncounter participantId startDate PediatricCare Nothing
                                        )
                                    )
                                    startDates
                        )
            }

        run currentDate startDates =
            generateImmunizationFollowUpEntries
                (Date.add Date.Days 1 currentDate)
                (Dict.singleton personId item)
                (dbWithEncountersOn startDates)
                |> List.length
    in
    describe "generateImmunizationFollowUpEntries"
        [ test "lists the child on the day the follow up was scheduled" <|
            \_ ->
                run scheduledOn [ scheduledOn ]
                    |> Expect.equal 1
        , test "still lists the child on later days, when no Well Child encounter has taken place since" <|
            \_ ->
                run (date 2026 Time.Jun 20) [ scheduledOn ]
                    |> Expect.equal 1
        , test "lists the child when the only Well Child encounter predates the follow up" <|
            \_ ->
                run (date 2026 Time.Jun 20) [ date 2026 Time.May 1 ]
                    |> Expect.equal 1
        , test "lists the child when there is no Well Child encounter at all" <|
            \_ ->
                run (date 2026 Time.Jun 20) []
                    |> Expect.equal 1
        , test "drops the child once a Well Child encounter takes place after the follow up" <|
            \_ ->
                run (date 2026 Time.Jun 20) [ scheduledOn, date 2026 Time.Jun 15 ]
                    |> Expect.equal 0
        ]


{-| The Immunization pane chases a child only while the schedule has a dose
ahead: under two for the infant doses, or a girl of twelve where HPV is given.
An older child, or one without a birth date, could not have the Well Child
visit that would close the entry.
-}
filterFollowUpsOfChasedChildrenTests : Test
filterFollowUpsOfChasedChildrenTests =
    let
        personId =
            toEntityUuid "person"

        currentDate =
            Date.fromCalendarDate 2026 Time.Jun 20

        -- Whether a follow up of a person with the given birth date and
        -- gender is kept on the given site.
        kept site birthDate gender =
            { emptyModelIndexedDb
                | people = Dict.singleton personId (RemoteData.Success { testPerson | birthDate = birthDate, gender = gender })
            }
                |> keptIn site

        keptIn site db =
            filterFollowUpsOfChasedChildren currentDate site db (Dict.singleton personId ())
                |> Dict.isEmpty
                |> not

        -- A child of the given age in years, a few months past the birthday.
        bornYearsAgo years =
            Just <| Date.fromCalendarDate (2026 - years) Time.Jan 1
    in
    describe "filterFollowUpsOfChasedChildren"
        [ test "keeps a child under two" <|
            \_ ->
                kept SiteRwanda (bornYearsAgo 1) Male
                    |> Expect.equal True
        , test "drops a child of two, who has only infant doses ahead" <|
            \_ ->
                kept SiteRwanda (bornYearsAgo 2) Male
                    |> Expect.equal False
        , test "drops a child on the second birthday" <|
            \_ ->
                kept SiteRwanda (Just <| Date.fromCalendarDate 2024 Time.Jun 20) Male
                    |> Expect.equal False
        , test "drops a child without a birth date, who cannot have a Well Child visit" <|
            \_ ->
                kept SiteRwanda Nothing Male
                    |> Expect.equal False
        , test "keeps a girl of twelve, who is due HPV" <|
            \_ ->
                kept SiteRwanda (bornYearsAgo 12) Female
                    |> Expect.equal True
        , test "drops a boy of twelve" <|
            \_ ->
                kept SiteRwanda (bornYearsAgo 12) Male
                    |> Expect.equal False
        , test "drops a girl of thirteen, who can no longer have a Well Child visit" <|
            \_ ->
                kept SiteRwanda (bornYearsAgo 13) Female
                    |> Expect.equal False
        , test "drops a girl of twelve on Burundi, where HPV is not given" <|
            \_ ->
                kept SiteBurundi (bornYearsAgo 12) Female
                    |> Expect.equal False
        , test "keeps a child whose record has not loaded yet" <|
            \_ ->
                keptIn SiteRwanda emptyModelIndexedDb
                    |> Expect.equal True
        ]


{-| A community health worker's Case Management shows the follow ups of the
selected village's residents only. This holds for every pane the health worker
has, the Tuberculosis and HIV panes included: a patient of another village of
the same health centre is not listed, also when that patient's record and
encounter are already on the device (after a search, for example).

The scenario: village residents are "resident" and "second-resident";
"outsider" lives in another village of the same health centre. All of them
have follow ups in the health centre's follow up measurements.

-}
filterFollowUpsOfResidentsTests : Test
filterFollowUpsOfResidentsTests =
    let
        resident =
            toEntityUuid "resident"

        secondResident =
            toEntityUuid "second-resident"

        outsider =
            toEntityUuid "outsider"

        residents =
            [ resident, secondResident ]

        date =
            Date.fromCalendarDate 2026 Time.Jun 10

        limitDate =
            Date.fromCalendarDate 2026 Time.Jun 15

        measurement personId encounterId value =
            { dateMeasured = date
            , nurse = Nothing
            , healthCenter = Nothing
            , participantId = personId
            , deleted = False
            , encounterId = encounterId
            , value = value
            }

        genericValue =
            FollowUpValue (EverySet.singleton OneMonth) Nothing

        nutritionValue =
            { options = EverySet.singleton OneMonth, resolutionDate = Nothing, assesment = EverySet.empty }

        acuteIllnessValue =
            { options = EverySet.singleton OneMonth, resolutionDate = Nothing, diagnosis = Nothing }

        prenatalValue =
            { options = EverySet.singleton OneMonth, resolutionDate = Nothing, assesment = AssesmentNormalPregnancy }

        nextVisitValue =
            { immunisationDate = Just date, asapImmunisationDate = Nothing, pediatricVisitDate = Nothing, resolutionDate = Nothing }

        -- One follow up per given patient. The measurement, the encounter
        -- and the participant are named after the patient.
        followUpsOf value patients =
            List.map
                (\patient ->
                    ( toEntityUuid <| "follow-up-" ++ patient
                    , measurement (toEntityUuid patient) (Just <| toEntityUuid <| "encounter-" ++ patient) value
                    )
                )
                patients
                |> Dict.fromList

        everyone =
            [ "resident", "second-resident", "outsider" ]

        tuberculosisOf patients =
            { noFollowUps | tuberculosis = followUpsOf genericValue patients }

        hivOf patients =
            { noFollowUps | hiv = followUpsOf genericValue patients }

        -- Every pane holds follow ups of both residents and of the outsider.
        allPanes =
            { noFollowUps
                | nutritionGroup = followUpsOf nutritionValue everyone
                , nutritionIndividual = followUpsOf nutritionValue everyone
                , acuteIllness = followUpsOf acuteIllnessValue everyone
                , prenatal = followUpsOf prenatalValue everyone
                , wellChild = followUpsOf nutritionValue everyone
                , tuberculosis = followUpsOf genericValue everyone
                , hiv = followUpsOf genericValue everyone
                , nextVisit = followUpsOf nextVisitValue everyone
            }

        -- The device has everything loaded: the three people, and the
        -- Tuberculosis and HIV encounters their follow ups were recorded at.
        loadedDb =
            { emptyModelIndexedDb
                | people =
                    List.map
                        (\patient -> ( toEntityUuid patient, RemoteData.Success { testPerson | name = patient } ))
                        everyone
                        |> Dict.fromList
                , tuberculosisEncounters =
                    List.map
                        (\patient ->
                            ( toEntityUuid <| "encounter-" ++ patient
                            , RemoteData.Success <|
                                TuberculosisEncounter (toEntityUuid <| "participant-" ++ patient) date Nothing False Nothing
                            )
                        )
                        everyone
                        |> Dict.fromList
                , hivEncounters =
                    List.map
                        (\patient ->
                            ( toEntityUuid <| "encounter-" ++ patient
                            , RemoteData.Success <|
                                HIVEncounter (toEntityUuid <| "participant-" ++ patient) date Nothing False Nothing
                            )
                        )
                        everyone
                        |> Dict.fromList
            }

        -- The names the health worker reads in the Tuberculosis pane, built
        -- the way the page builds it from the narrowed follow ups.
        tuberculosisPane db followUps =
            generateTuberculosisFollowUps limitDate db (filterFollowUpsOfResidents residents followUps) Dict.empty
                |> Tuple.first
                |> fillPersonName Tuple.second db
                |> Dict.values
                |> List.map .personName
                |> List.sort

        -- Same, for the HIV pane.
        hivPane db followUps =
            generateHIVFollowUps limitDate db (filterFollowUpsOfResidents residents followUps)
                |> fillPersonName Tuple.second db
                |> Dict.values
                |> List.map .personName
                |> List.sort

        filtered =
            filterFollowUpsOfResidents residents allPanes
    in
    describe "filterFollowUpsOfResidents"
        [ describe "Tuberculosis"
            [ test "A community health worker's Case Management lists TB follow-ups only for residents of the selected village" <|
                \_ ->
                    filterFollowUpsOfResidents residents (tuberculosisOf everyone)
                        |> .tuberculosis
                        |> patientsOf
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "A TB follow-up of a patient from another village is not listed, even when that patient is already loaded on the device" <|
                \_ ->
                    tuberculosisPane loadedDb (tuberculosisOf [ "outsider" ])
                        |> Expect.equal []
            , test "A resident's TB follow-up is still listed" <|
                \_ ->
                    tuberculosisPane loadedDb (tuberculosisOf [ "resident" ])
                        |> Expect.equal [ "resident" ]
            , test "the TB pane of a device with everyone loaded names the residents and not the outsider" <|
                \_ ->
                    tuberculosisPane loadedDb (tuberculosisOf everyone)
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "a TB follow-up of a patient from another village is dropped when it is the only one" <|
                \_ ->
                    filterFollowUpsOfResidents residents (tuberculosisOf [ "outsider" ])
                        |> .tuberculosis
                        |> Dict.isEmpty
                        |> Expect.equal True
            , test "no TB follow-up is kept for a village without residents" <|
                \_ ->
                    filterFollowUpsOfResidents [] (tuberculosisOf everyone)
                        |> .tuberculosis
                        |> Dict.isEmpty
                        |> Expect.equal True
            , test "every TB follow-up of a resident is kept when the resident has several" <|
                \_ ->
                    let
                        followUps =
                            { noFollowUps
                                | tuberculosis =
                                    Dict.fromList
                                        [ ( toEntityUuid "first", measurement resident (Just <| toEntityUuid "encounter-a") genericValue )
                                        , ( toEntityUuid "second", measurement resident (Just <| toEntityUuid "encounter-b") genericValue )
                                        , ( toEntityUuid "third", measurement outsider (Just <| toEntityUuid "encounter-c") genericValue )
                                        ]
                            }
                    in
                    filterFollowUpsOfResidents residents followUps
                        |> .tuberculosis
                        |> patientsOf
                        |> Expect.equal [ "resident", "resident" ]
            , test "a resident's TB follow-up recorded without an encounter is kept, and the outsider's is dropped" <|
                \_ ->
                    let
                        followUps =
                            { noFollowUps
                                | tuberculosis =
                                    Dict.fromList
                                        [ ( toEntityUuid "first", measurement resident Nothing genericValue )
                                        , ( toEntityUuid "second", measurement outsider Nothing genericValue )
                                        ]
                            }
                    in
                    filterFollowUpsOfResidents residents followUps
                        |> .tuberculosis
                        |> patientsOf
                        |> Expect.equal [ "resident" ]
            , test "the encounters and participants to load for the TB pane are those of residents only" <|
                \_ ->
                    let
                        encounters =
                            filterFollowUpsOfResidents residents (tuberculosisOf everyone)
                                |> generateTuberculosisEncounters
                    in
                    ( EverySet.toList encounters |> List.map fromEntityUuid |> List.sort
                    , generateTuberculosisParticipants encounters loadedDb
                        |> EverySet.toList
                        |> List.map fromEntityUuid
                        |> List.sort
                    )
                        |> Expect.equal
                            ( [ "encounter-resident", "encounter-second-resident" ]
                            , [ "participant-resident", "participant-second-resident" ]
                            )
            ]
        , describe "HIV"
            [ test "A community health worker's Case Management lists HIV follow-ups only for residents of the selected village" <|
                \_ ->
                    filterFollowUpsOfResidents residents (hivOf everyone)
                        |> .hiv
                        |> patientsOf
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "An HIV follow-up of a patient from another village is not listed, even when that patient is already loaded on the device" <|
                \_ ->
                    hivPane loadedDb (hivOf [ "outsider" ])
                        |> Expect.equal []
            , test "A resident's HIV follow-up is still listed" <|
                \_ ->
                    hivPane loadedDb (hivOf [ "resident" ])
                        |> Expect.equal [ "resident" ]
            , test "the HIV pane of a device with everyone loaded names the residents and not the outsider" <|
                \_ ->
                    hivPane loadedDb (hivOf everyone)
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "an HIV follow-up of a patient from another village is dropped when it is the only one" <|
                \_ ->
                    filterFollowUpsOfResidents residents (hivOf [ "outsider" ])
                        |> .hiv
                        |> Dict.isEmpty
                        |> Expect.equal True
            , test "no HIV follow-up is kept for a village without residents" <|
                \_ ->
                    filterFollowUpsOfResidents [] (hivOf everyone)
                        |> .hiv
                        |> Dict.isEmpty
                        |> Expect.equal True

            -- A follow up that asks for a first HIV encounter is stored
            -- against a placeholder encounter named "dummy", and is listed
            -- without an encounter being loaded. It is the shape that would
            -- show an outsider even on a device that never loaded them.
            , test "an HIV follow-up asking for a first encounter is listed for a resident and not for a patient from another village" <|
                \_ ->
                    let
                        followUps =
                            { noFollowUps
                                | hiv =
                                    Dict.fromList
                                        [ ( toEntityUuid "first", measurement resident (Just <| toEntityUuid "dummy") genericValue )
                                        , ( toEntityUuid "second", measurement outsider (Just <| toEntityUuid "dummy") genericValue )
                                        ]
                            }
                    in
                    hivPane loadedDb followUps
                        |> Expect.equal [ "resident" ]
            , test "the participants to load for the HIV pane are those of residents only" <|
                \_ ->
                    let
                        encounters =
                            filterFollowUpsOfResidents residents (hivOf everyone)
                                |> .hiv
                                |> Dict.values
                                |> List.filterMap .encounterId
                                |> EverySet.fromList
                    in
                    generateHIVParticipants encounters loadedDb
                        |> EverySet.toList
                        |> List.map fromEntityUuid
                        |> List.sort
                        |> Expect.equal [ "participant-resident", "participant-second-resident" ]
            ]
        , describe "The Acute Illness, Antenatal, Nutrition and Immunization panes list residents only"
            [ test "Acute Illness" <|
                \_ ->
                    patientsOf filtered.acuteIllness
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "Antenatal" <|
                \_ ->
                    patientsOf filtered.prenatal
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "Nutrition, from group sessions" <|
                \_ ->
                    patientsOf filtered.nutritionGroup
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "Nutrition, from Nutrition encounters" <|
                \_ ->
                    patientsOf filtered.nutritionIndividual
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "Nutrition, from Well Child encounters" <|
                \_ ->
                    patientsOf filtered.wellChild
                        |> Expect.equal [ "resident", "second-resident" ]
            , test "Immunization" <|
                \_ ->
                    patientsOf filtered.nextVisit
                        |> Expect.equal [ "resident", "second-resident" ]
            ]
        , test "all eight panes together hold residents only" <|
            \_ ->
                [ patientsOf filtered.acuteIllness
                , patientsOf filtered.hiv
                , patientsOf filtered.nextVisit
                , patientsOf filtered.nutritionGroup
                , patientsOf filtered.nutritionIndividual
                , patientsOf filtered.prenatal
                , patientsOf filtered.tuberculosis
                , patientsOf filtered.wellChild
                ]
                    |> List.concat
                    |> List.member "outsider"
                    |> Expect.equal False
        , test "nothing is listed when the health centre has no follow ups" <|
            \_ ->
                filterFollowUpsOfResidents residents noFollowUps
                    |> Expect.equal noFollowUps
        , test "follow ups of residents only come through unchanged" <|
            \_ ->
                let
                    followUps =
                        { noFollowUps
                            | acuteIllness = followUpsOf acuteIllnessValue [ "resident" ]
                            , hiv = followUpsOf genericValue [ "resident", "second-resident" ]
                            , tuberculosis = followUpsOf genericValue [ "second-resident" ]
                        }
                in
                filterFollowUpsOfResidents residents followUps
                    |> Expect.equal followUps
        ]


{-| The patients the given follow ups are of, one entry per follow up, sorted.
-}
patientsOf : Dict id { a | participantId : PersonId } -> List String
patientsOf =
    Dict.values >> List.map (.participantId >> fromEntityUuid) >> List.sort


noFollowUps : FollowUpMeasurements
noFollowUps =
    { nutritionGroup = Dict.empty
    , nutritionIndividual = Dict.empty
    , acuteIllness = Dict.empty
    , prenatal = Dict.empty
    , wellChild = Dict.empty
    , tuberculosis = Dict.empty
    , hiv = Dict.empty
    , traceContacts = Dict.empty
    , prenatalLabs = Dict.empty
    , ncdLabs = Dict.empty
    , nextVisit = Dict.empty
    }


{-| The Tuberculosis pane merges follow ups recorded at a Tuberculosis
encounter with follow ups recorded at an Acute Illness encounter where
Tuberculosis was suspected. When a patient has both, the more recent one
is shown, and the patient must appear either way.
-}
generateTuberculosisFollowUpsTests : Test
generateTuberculosisFollowUpsTests =
    let
        limitDate =
            Date.fromCalendarDate 2026 Time.Jun 15

        personId =
            toEntityUuid "person"

        participantId =
            toEntityUuid "tuberculosis-participant"

        encounterId =
            toEntityUuid "tuberculosis-encounter"

        db =
            { emptyModelIndexedDb
                | tuberculosisEncounters =
                    Dict.singleton encounterId
                        (RemoteData.Success
                            (TuberculosisEncounter participantId
                                (Date.fromCalendarDate 2026 Time.Jun 1)
                                Nothing
                                False
                                Nothing
                            )
                        )
            }

        followUpsWithTuberculosisAt date =
            { nutritionGroup = Dict.empty
            , nutritionIndividual = Dict.empty
            , acuteIllness = Dict.empty
            , prenatal = Dict.empty
            , wellChild = Dict.empty
            , tuberculosis =
                Dict.singleton (toEntityUuid "tuberculosis-follow-up")
                    { dateMeasured = date
                    , nurse = Nothing
                    , healthCenter = Nothing
                    , participantId = personId
                    , deleted = False
                    , encounterId = Just encounterId
                    , value = FollowUpValue (EverySet.singleton OneMonth) Nothing
                    }
            , hiv = Dict.empty
            , traceContacts = Dict.empty
            , prenatalLabs = Dict.empty
            , ncdLabs = Dict.empty
            , nextVisit = Dict.empty
            }

        acuteIllnessFollowUpAt date =
            Dict.singleton ( toEntityUuid "acute-illness-participant", personId )
                (AcuteIllnessFollowUpItem date
                    "Patient"
                    (Just <| toEntityUuid "acute-illness-encounter")
                    1
                    { options = EverySet.singleton OneMonth
                    , resolutionDate = Nothing
                    , diagnosis = Nothing
                    }
                )

        run tuberculosisDate acuteIllnessDate =
            generateTuberculosisFollowUps limitDate
                db
                (followUpsWithTuberculosisAt tuberculosisDate)
                (acuteIllnessFollowUpAt acuteIllnessDate)
    in
    describe "generateTuberculosisFollowUps"
        [ test "keeps the Tuberculosis follow up when it is the more recent of the two" <|
            \_ ->
                run (Date.fromCalendarDate 2026 Time.Jun 10) (Date.fromCalendarDate 2026 Time.Jun 1)
                    |> Tuple.first
                    |> Dict.keys
                    |> Expect.equal [ ( participantId, personId ) ]
        , test "keeps the Tuberculosis follow up when both were recorded on the same day" <|
            \_ ->
                run (Date.fromCalendarDate 2026 Time.Jun 10) (Date.fromCalendarDate 2026 Time.Jun 10)
                    |> Tuple.first
                    |> Dict.keys
                    |> Expect.equal [ ( participantId, personId ) ]
        , test "takes the Acute Illness date when that follow up is the more recent, keeping the Tuberculosis encounter" <|
            \_ ->
                run (Date.fromCalendarDate 2026 Time.Jun 1) (Date.fromCalendarDate 2026 Time.Jun 10)
                    |> Tuple.first
                    |> Dict.values
                    |> List.map (\item -> ( item.dateMeasured, item.encounterId ))
                    |> Expect.equal [ ( Date.fromCalendarDate 2026 Time.Jun 10, Just encounterId ) ]
        ]


{-| The Case Management page builds its panes from the follow ups that are
open today. One resolved today, or before, has left every pane.
-}
panesOfResolvedFollowUpsTests : Test
panesOfResolvedFollowUpsTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Jun 15

        yesterday =
            Date.fromCalendarDate 2026 Time.Jun 14

        writtenOn =
            Date.fromCalendarDate 2026 Time.Jun 1

        participantId =
            toEntityUuid "participant"

        followUp value =
            Dict.singleton (toEntityUuid "follow-up")
                { dateMeasured = writtenOn
                , nurse = Nothing
                , healthCenter = Nothing
                , participantId = toEntityUuid "person"
                , deleted = False
                , encounterId = Just <| toEntityUuid "encounter"
                , value = value
                }

        loadedEncounter encounter =
            Dict.singleton (toEntityUuid "encounter") (RemoteData.Success encounter)

        db =
            { emptyModelIndexedDb
                | acuteIllnessEncounters = loadedEncounter (emptyAcuteIllnessEncounter participantId writtenOn 1 AcuteIllnessEncounterCHW Nothing)
                , hivEncounters = loadedEncounter (HIVEncounter participantId writtenOn Nothing False Nothing)
                , prenatalEncounters = loadedEncounter (emptyPrenatalEncounter participantId writtenOn ChwFirstEncounter Nothing)
                , tuberculosisEncounters = loadedEncounter (TuberculosisEncounter participantId writtenOn Nothing False Nothing)
            }

        options =
            EverySet.singleton OneWeek

        -- How many follow ups each pane holds today, when one was written for
        -- each, and all were resolved on given date.
        panes resolutionDate =
            let
                nutritionFollowUp =
                    followUp { options = options, resolutionDate = resolutionDate, assesment = EverySet.empty }

                nutritionPane followUps =
                    generateNutritionFollowUps today followUps |> Dict.size
            in
            [ ( "Nutrition, from group sessions"
              , nutritionPane { noFollowUps | nutritionGroup = nutritionFollowUp }
              )
            , ( "Nutrition, from Nutrition encounters"
              , nutritionPane { noFollowUps | nutritionIndividual = nutritionFollowUp }
              )
            , ( "Nutrition, from Well Child encounters"
              , nutritionPane { noFollowUps | wellChild = nutritionFollowUp }
              )
            , ( "Acute Illness"
              , generateAcuteIllnessFollowUps today
                    db
                    { noFollowUps
                        | acuteIllness =
                            followUp { options = options, resolutionDate = resolutionDate, diagnosis = Nothing }
                    }
                    |> Dict.size
              )
            , ( "Antenatal"
              , generatePrenatalFollowUps today
                    db
                    { noFollowUps
                        | prenatal =
                            followUp { options = options, resolutionDate = resolutionDate, assesment = AssesmentNormalPregnancy }
                    }
                    |> Dict.size
              )
            , ( "Immunization"
              , generateImmunizationFollowUps today
                    { noFollowUps
                        | nextVisit =
                            followUp
                                { immunisationDate = Nothing
                                , asapImmunisationDate = Just (Date.fromCalendarDate 2026 Time.Jun 8)
                                , pediatricVisitDate = Nothing
                                , resolutionDate = resolutionDate
                                }
                    }
                    |> Dict.size
              )
            , ( "Tuberculosis"
              , generateTuberculosisFollowUps today
                    db
                    { noFollowUps | tuberculosis = followUp (FollowUpValue options resolutionDate) }
                    Dict.empty
                    |> Tuple.first
                    |> Dict.size
              )
            , ( "HIV"
              , generateHIVFollowUps today db { noFollowUps | hiv = followUp (FollowUpValue options resolutionDate) }
                    |> Dict.size
              )
            ]

        expectOnEveryPane count resolutionDate =
            panes resolutionDate
                |> Expect.equal (List.map (\( pane, _ ) -> ( pane, count )) (panes Nothing))
    in
    describe "The Case Management page does not change"
        [ test "a follow-up resolved today is on no pane" <|
            \_ ->
                expectOnEveryPane 0 (Just today)
        , test "a follow-up resolved yesterday is on no pane" <|
            \_ ->
                expectOnEveryPane 0 (Just yesterday)
        , test "a follow-up still open is on its pane" <|
            \_ ->
                expectOnEveryPane 1 Nothing
        ]


{-| Tapping a Case Management follow up entry must not open a second encounter
on a day the patient already had one. Today's open encounter is offered
instead, and a completed one leaves nothing to do.
-}
resolveEncounterStartedTodayTests : Test
resolveEncounterStartedTodayTests =
    let
        currentDate =
            Date.fromCalendarDate 2026 Time.Jun 15

        encounter id startDate endDate =
            ( toEntityUuid id
            , { startDate = startDate, endDate = endDate }
            )

        today =
            currentDate

        yesterday =
            Date.fromCalendarDate 2026 Time.Jun 14
    in
    describe "resolveEncounterStartedToday"
        [ test "reports no encounter when the patient has none at all" <|
            \_ ->
                resolveEncounterStartedToday currentDate []
                    |> Expect.equal NoEncounterStartedToday
        , test "reports no encounter when every encounter predates today" <|
            \_ ->
                resolveEncounterStartedToday currentDate
                    [ encounter "a" yesterday (Just yesterday) ]
                    |> Expect.equal NoEncounterStartedToday
        , test "offers today's encounter while it is still open" <|
            \_ ->
                resolveEncounterStartedToday currentDate
                    [ encounter "a" yesterday (Just yesterday), encounter "b" today Nothing ]
                    |> Expect.equal (EncounterActiveToday <| toEntityUuid "b")
        , test "reports a completed encounter when today's was already closed" <|
            \_ ->
                resolveEncounterStartedToday currentDate
                    [ encounter "a" today (Just today) ]
                    |> Expect.equal EncounterCompletedToday
        , test "offers the open one when today holds both a closed and an open encounter" <|
            \_ ->
                resolveEncounterStartedToday currentDate
                    [ encounter "a" today (Just today), encounter "b" today Nothing ]
                    |> Expect.equal (EncounterActiveToday <| toEntityUuid "b")
        , test "ignores an encounter left open on an earlier day" <|
            \_ ->
                resolveEncounterStartedToday currentDate
                    [ encounter "a" yesterday Nothing ]
                    |> Expect.equal NoEncounterStartedToday
        , test "does not offer an encounter left open on an earlier day when today's was completed" <|
            \_ ->
                resolveEncounterStartedToday currentDate
                    [ encounter "a" yesterday Nothing, encounter "b" today (Just today) ]
                    |> Expect.equal EncounterCompletedToday
        ]


{-| A follow up from an Acute Illness Tuberculosis suspicion starts a
Tuberculosis encounter. Once one started on or after the follow up date, the
entry is answered and must not be offered again.
-}
tuberculosisSuspectEntryTests : Test
tuberculosisSuspectEntryTests =
    let
        limitDate =
            Date.fromCalendarDate 2026 Time.Jun 15

        followUpDate =
            Date.fromCalendarDate 2026 Time.Jun 10

        personId =
            toEntityUuid "person"

        participantId =
            toEntityUuid "tuberculosis-participant"

        followUps =
            { nutritionGroup = Dict.empty
            , nutritionIndividual = Dict.empty
            , acuteIllness = Dict.empty
            , prenatal = Dict.empty
            , wellChild = Dict.empty
            , tuberculosis = Dict.empty
            , hiv = Dict.empty
            , traceContacts = Dict.empty
            , prenatalLabs = Dict.empty
            , ncdLabs = Dict.empty
            , nextVisit = Dict.empty
            }

        acuteIllnessFollowUp =
            Dict.singleton ( toEntityUuid "acute-illness-participant", personId )
                (AcuteIllnessFollowUpItem followUpDate
                    "Patient"
                    (Just <| toEntityUuid "acute-illness-encounter")
                    1
                    { options = EverySet.singleton OneMonth
                    , resolutionDate = Nothing
                    , diagnosis = Nothing
                    }
                )

        dbWithEncounterAt startDate =
            { emptyModelIndexedDb
                | individualParticipantsByPerson =
                    Dict.singleton personId
                        (RemoteData.Success <|
                            Dict.singleton participantId
                                (emptyIndividualEncounterParticipant (Date.fromCalendarDate 2026 Time.Jan 1)
                                    personId
                                    IndividualEncounterParticipant.TuberculosisEncounter
                                    (toEntityUuid "health-center")
                                )
                        )
                , tuberculosisEncountersByParticipant =
                    Dict.singleton participantId
                        (RemoteData.Success <|
                            Dict.singleton (toEntityUuid "tuberculosis-encounter")
                                (TuberculosisEncounter participantId startDate Nothing False Nothing)
                        )
            }

        entriesFor db =
            generateTuberculosisFollowUps limitDate db followUps acuteIllnessFollowUp
                |> Tuple.second
                |> Dict.keys
    in
    describe "Acute Illness Tuberculosis suspect entry"
        [ test "is offered when patient has no Tuberculosis participant" <|
            \_ ->
                entriesFor emptyModelIndexedDb
                    |> Expect.equal [ personId ]
        , test "is offered when the last Tuberculosis encounter predates the follow up" <|
            \_ ->
                entriesFor (dbWithEncounterAt (Date.fromCalendarDate 2026 Time.Jun 9))
                    |> Expect.equal [ personId ]
        , test "is dropped once a Tuberculosis encounter started on the follow up date" <|
            \_ ->
                entriesFor (dbWithEncounterAt followUpDate)
                    |> Expect.equal []
        , test "is dropped once a Tuberculosis encounter started after the follow up date" <|
            \_ ->
                entriesFor (dbWithEncounterAt limitDate)
                    |> Expect.equal []
        ]


{-| Starting a Tuberculosis encounter from Case Management reuses the open
participant, the one the Tuberculosis participant page opens.
-}
resolveOpenParticipantTests : Test
resolveOpenParticipantTests =
    let
        participant encounterType endDate =
            { encounterType = encounterType, endDate = endDate }

        ended =
            Just (Date.fromCalendarDate 2026 Time.Jun 1)
    in
    describe "resolveOpenParticipant"
        [ test "takes the open participant of given type" <|
            \_ ->
                Dict.fromList
                    [ ( "ended", participant IndividualEncounterParticipant.TuberculosisEncounter ended )
                    , ( "other-type", participant IndividualEncounterParticipant.HIVEncounter Nothing )
                    , ( "open", participant IndividualEncounterParticipant.TuberculosisEncounter Nothing )
                    ]
                    |> resolveOpenParticipant IndividualEncounterParticipant.TuberculosisEncounter
                    |> Expect.equal (Just "open")
        , test "finds none when every participant of given type has ended" <|
            \_ ->
                Dict.fromList
                    [ ( "ended", participant IndividualEncounterParticipant.TuberculosisEncounter ended )
                    , ( "other-type", participant IndividualEncounterParticipant.HIVEncounter Nothing )
                    ]
                    |> resolveOpenParticipant IndividualEncounterParticipant.TuberculosisEncounter
                    |> Expect.equal Nothing
        ]


{-| Where a patient with suspected Tuberculosis is listed, as the health worker
sees it: the Tuberculosis pane, and the Acute Illness pane.

The scenario: one patient, with one or more illnesses. Each visit for an
illness may record a follow up. All of them are open on the device, unless a
resolution date says otherwise, and the server no longer closes the suspected
Tuberculosis one when the illness has another visit. The patient has to stay in
the Tuberculosis pane until a Tuberculosis visit.

-}
splitAcuteIllnessFollowUpsTests : Test
splitAcuteIllnessFollowUpsTests =
    let
        june =
            Date.fromCalendarDate 2026 Time.Jun

        today =
            june 20

        personId =
            toEntityUuid "person"

        tuberculosisParticipantId =
            toEntityUuid "tuberculosis-participant"

        ordinaryDiagnoses =
            [ Just DiagnosisCovid19Suspect
            , Just DiagnosisFeverOfUnknownOrigin
            , Just DiagnosisGastrointestinalInfectionComplicated
            , Just DiagnosisGastrointestinalInfectionUncomplicated
            , Just DiagnosisLowRiskCovid19
            , Just DiagnosisMalariaComplicated
            , Just DiagnosisMalariaUncomplicated
            , Just DiagnosisMalariaUncomplicatedAndPregnant
            , Just DiagnosisPneuminialCovid19
            , Just DiagnosisRespiratoryInfectionComplicated
            , Just DiagnosisRespiratoryInfectionUncomplicated
            , Just DiagnosisSevereCovid19
            , Just DiagnosisSimpleColdAndCough
            , Just DiagnosisUndeterminedMoreEvaluationNeeded
            , Just NoAcuteIllnessDiagnosis
            , Nothing
            ]

        followUpWith diagnosis =
            { options = EverySet.singleton ThreeDays
            , resolutionDate = Nothing
            , diagnosis = diagnosis
            }

        suspect =
            followUpWith (Just DiagnosisTuberculosisSuspect)

        ordinary =
            followUpWith (Just DiagnosisRespiratoryInfectionUncomplicated)

        notNeeded followUp =
            { followUp | options = EverySet.singleton FollowUpNotNeeded }

        closedOn date followUp =
            { followUp | resolutionDate = Just date }

        -- A visit for an illness. Sequence number orders visits of one day.
        visitOf illness name date sequenceNumber followUp =
            { illnessId = toEntityUuid illness
            , encounterId = toEntityUuid name
            , date = date
            , sequenceNumber = sequenceNumber
            , followUp = followUp
            }

        visit =
            visitOf "illness"

        measurement encounterId date value =
            { dateMeasured = date
            , nurse = Nothing
            , healthCenter = Nothing
            , participantId = personId
            , deleted = False
            , encounterId = Just encounterId
            , value = value
            }

        encounterOf data =
            let
                encounter =
                    emptyAcuteIllnessEncounter data.illnessId data.date data.sequenceNumber AcuteIllnessEncounterCHW Nothing
            in
            -- The panes fall back to it when the follow up has no diagnosis.
            { encounter | diagnosis = DiagnosisFeverOfUnknownOrigin }

        -- Tuberculosis visits are given as a date, and whether the visit
        -- recorded a follow up of its own.
        tuberculosisEncounters visits =
            List.map
                (\( date, _ ) ->
                    ( toEntityUuid ("tuberculosis-" ++ Date.toIsoString date)
                    , TuberculosisEncounter tuberculosisParticipantId date Nothing False Nothing
                    )
                )
                visits

        tuberculosisFollowUps visits =
            List.filter Tuple.second visits
                |> List.map
                    (\( date, _ ) ->
                        ( toEntityUuid ("tuberculosis-follow-up-" ++ Date.toIsoString date)
                        , measurement (toEntityUuid ("tuberculosis-" ++ Date.toIsoString date))
                            date
                            (FollowUpValue (EverySet.singleton OneMonth) Nothing)
                        )
                    )
                |> Dict.fromList

        participant type_ =
            emptyIndividualEncounterParticipant (june 1) personId type_ (toEntityUuid "health-center")

        dbWith tuberculosisVisits visits =
            let
                illnessIds =
                    List.map .illnessId visits
                        |> EverySet.fromList
                        |> EverySet.toList

                participants =
                    List.map (\id -> ( id, participant IndividualEncounterParticipant.AcuteIllnessEncounter )) illnessIds
                        ++ (if List.isEmpty tuberculosisVisits then
                                []

                            else
                                [ ( tuberculosisParticipantId, participant IndividualEncounterParticipant.TuberculosisEncounter ) ]
                           )
            in
            { emptyModelIndexedDb
                | individualParticipants =
                    List.map (Tuple.mapSecond RemoteData.Success) participants
                        |> Dict.fromList
                , individualParticipantsByPerson =
                    Dict.singleton personId (RemoteData.Success <| Dict.fromList participants)
                , acuteIllnessEncounters =
                    List.map (\data -> ( data.encounterId, RemoteData.Success (encounterOf data) )) visits
                        |> Dict.fromList
                , acuteIllnessEncountersByParticipant =
                    List.map
                        (\id ->
                            ( id
                            , List.filter (.illnessId >> (==) id) visits
                                |> List.map (\data -> ( data.encounterId, encounterOf data ))
                                |> Dict.fromList
                                |> RemoteData.Success
                            )
                        )
                        illnessIds
                        |> Dict.fromList
                , tuberculosisEncounters =
                    tuberculosisEncounters tuberculosisVisits
                        |> List.map (Tuple.mapSecond RemoteData.Success)
                        |> Dict.fromList
                , tuberculosisEncountersByParticipant =
                    tuberculosisEncounters tuberculosisVisits
                        |> Dict.fromList
                        |> RemoteData.Success
                        |> Dict.singleton tuberculosisParticipantId
            }

        -- The entries of both panes: those of the Tuberculosis pane, and the
        -- visits whose follow ups the Acute Illness pane lists.
        panes tuberculosisVisits visits =
            let
                db =
                    dbWith tuberculosisVisits visits

                followUps =
                    { noFollowUps
                        | acuteIllness =
                            List.filterMap
                                (\data ->
                                    Maybe.map
                                        (\value ->
                                            ( toEntityUuid ("follow-up-" ++ fromEntityUuid data.encounterId)
                                            , measurement data.encounterId data.date value
                                            )
                                        )
                                        data.followUp
                                )
                                visits
                                |> Dict.fromList
                        , tuberculosis = tuberculosisFollowUps tuberculosisVisits
                    }

                ( forTuberculosis, forAcuteIllness ) =
                    splitAcuteIllnessFollowUps today db followUps

                ( existing, new ) =
                    generateTuberculosisFollowUps today db followUps forTuberculosis
            in
            { tuberculosis = Dict.values existing ++ Dict.values new
            , acuteIllness =
                generateAcuteIllnessFollowUpEntries today (Date.add Date.Days 1 today) forAcuteIllness db
                    |> List.filterMap (.item >> .encounterId >> Maybe.map fromEntityUuid)
            }

        tuberculosisPane tuberculosisVisits visits =
            panes tuberculosisVisits visits
                |> .tuberculosis
                |> List.map .dateMeasured

        acuteIllnessPane visits =
            panes [] visits
                |> .acuteIllness

        suspectedAtFirst =
            visit "first" (june 5) 1 (Just suspect)

        diagnosisLabel diagnosis =
            Maybe.map acuteIllnessDiagnosisToString diagnosis
                |> Maybe.withDefault "no diagnosis stored"
    in
    describe "Suspected Tuberculosis in the Tuberculosis and Acute Illness panes"
        [ describe "A second visit for the same illness leaves the suspected Tuberculosis entry open"
            [ test "a first visit alone lists it" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst ]
                        |> Expect.equal [ june 5 ]
            , test "a second visit without a follow up, on a later day" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 10) 1 Nothing ]
                        |> Expect.equal [ june 5 ]
            , test "a second visit without a follow up, on the same day" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 5) 2 Nothing ]
                        |> Expect.equal [ june 5 ]
            ]
        , describe "An ordinary Acute Illness follow-up recorded for the same illness leaves it open too"
            ([ test "recorded on the same day, at a later visit" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 5) 2 (Just ordinary) ]
                        |> Expect.equal [ june 5 ]
             , test "recorded later, and stored on the device before the suspected one" <|
                \_ ->
                    tuberculosisPane [] [ visit "second" (june 10) 1 (Just ordinary), suspectedAtFirst ]
                        |> Expect.equal [ june 5 ]
             , test "recorded before Tuberculosis was suspected" <|
                \_ ->
                    tuberculosisPane [] [ visit "first" (june 1) 1 (Just ordinary), visit "second" (june 5) 1 (Just suspect) ]
                        |> Expect.equal [ june 5 ]
             , test "recorded at a second and at a third visit" <|
                \_ ->
                    tuberculosisPane []
                        [ suspectedAtFirst
                        , visit "second" (june 10) 1 (Just ordinary)
                        , visit "third" (june 15) 1 (Just ordinary)
                        ]
                        |> Expect.equal [ june 5 ]
             , test "recorded as not needing a follow up" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 10) 1 (Just <| notNeeded ordinary) ]
                        |> Expect.equal [ june 5 ]
             , test "already closed" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 10) 1 (Just <| closedOn (june 15) ordinary) ]
                        |> Expect.equal [ june 5 ]
             , test "recorded for another illness" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visitOf "other-illness" "other" (june 10) 1 (Just ordinary) ]
                        |> Expect.equal [ june 5 ]
             , test "for a patient whose earlier Tuberculosis visit has an open follow up: the entry takes the date of the suspicion" <|
                \_ ->
                    tuberculosisPane [ ( june 2, True ) ] [ suspectedAtFirst, visit "second" (june 10) 1 (Just ordinary) ]
                        |> Expect.equal [ june 5 ]
             ]
                ++ List.map
                    (\diagnosis ->
                        test ("recorded later, with " ++ diagnosisLabel diagnosis) <|
                            \_ ->
                                tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 10) 1 (Just <| followUpWith diagnosis) ]
                                    |> Expect.equal [ june 5 ]
                    )
                    ordinaryDiagnoses
            )
        , describe "A Tuberculosis visit on or after the follow-up date removes it"
            (List.concatMap
                (\( label, visits ) ->
                    [ test ("on the follow-up date, " ++ label) <|
                        \_ ->
                            tuberculosisPane [ ( june 5, False ) ] visits
                                |> Expect.equal []
                    , test ("after the follow-up date, " ++ label) <|
                        \_ ->
                            tuberculosisPane [ ( june 7, False ) ] visits
                                |> Expect.equal []
                    , test ("before the follow-up date it does not, " ++ label) <|
                        \_ ->
                            tuberculosisPane [ ( june 4, False ) ] visits
                                |> Expect.equal [ june 5 ]
                    , test ("leaving the follow up of the Tuberculosis visit itself, " ++ label) <|
                        \_ ->
                            tuberculosisPane [ ( june 7, True ) ] visits
                                |> Expect.equal [ june 7 ]
                    ]
                )
                [ ( "with a single visit for the illness", [ suspectedAtFirst ] )
                , ( "with a newer ordinary follow-up", [ suspectedAtFirst, visit "second" (june 10) 1 (Just ordinary) ] )
                ]
            )
        , describe "A newer suspected Tuberculosis follow-up replaces the older one"
            [ test "at the same illness" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 10) 1 (Just suspect) ]
                        |> Expect.equal [ june 10 ]
            , test "at the same illness, stored on the device before the older one" <|
                \_ ->
                    tuberculosisPane [] [ visit "second" (june 10) 1 (Just suspect), suspectedAtFirst ]
                        |> Expect.equal [ june 10 ]
            , test "at the same illness, on the same day" <|
                \_ ->
                    panes []
                        [ suspectedAtFirst
                        , visit "second" (june 5) 2 (Just { suspect | options = EverySet.singleton OneWeek })
                        ]
                        |> .tuberculosis
                        |> List.map (.value >> .options >> EverySet.toList)
                        |> Expect.equal [ [ OneWeek ] ]
            , test "at another illness" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visitOf "other-illness" "other" (june 10) 1 (Just suspect) ]
                        |> Expect.equal [ june 10 ]
            , test "at another illness, stored on the device before the older one" <|
                \_ ->
                    tuberculosisPane [] [ visitOf "other-illness" "other" (june 10) 1 (Just suspect), suspectedAtFirst ]
                        |> Expect.equal [ june 10 ]
            , test "with an ordinary follow-up recorded between the two" <|
                \_ ->
                    tuberculosisPane []
                        [ suspectedAtFirst
                        , visit "second" (june 10) 1 (Just ordinary)
                        , visit "third" (june 15) 1 (Just suspect)
                        ]
                        |> Expect.equal [ june 15 ]
            , test "with an ordinary follow-up recorded after the two" <|
                \_ ->
                    tuberculosisPane []
                        [ suspectedAtFirst
                        , visit "second" (june 10) 1 (Just suspect)
                        , visit "third" (june 15) 1 (Just ordinary)
                        ]
                        |> Expect.equal [ june 10 ]
            , test "and takes the patient off the pane when it needs no follow up" <|
                \_ ->
                    tuberculosisPane [] [ suspectedAtFirst, visit "second" (june 10) 1 (Just <| notNeeded suspect) ]
                        |> Expect.equal []
            ]
        , describe "Closed entries are not listed"
            [ test "a suspected Tuberculosis entry closed on an earlier day" <|
                \_ ->
                    panes [] [ visit "first" (june 5) 1 (Just <| closedOn (june 7) suspect) ]
                        |> Expect.equal { tuberculosis = [], acuteIllness = [] }
            , test "a suspected Tuberculosis entry closed today" <|
                \_ ->
                    panes [] [ visit "first" (june 5) 1 (Just <| closedOn today suspect) ]
                        |> Expect.equal { tuberculosis = [], acuteIllness = [] }
            , test "a closed suspected Tuberculosis entry, with a newer ordinary follow-up that is open" <|
                \_ ->
                    panes []
                        [ visit "first" (june 5) 1 (Just <| closedOn (june 10) suspect)
                        , visit "second" (june 10) 1 (Just ordinary)
                        ]
                        |> Expect.equal { tuberculosis = [], acuteIllness = [ "second" ] }
            , test "a closed ordinary follow-up" <|
                \_ ->
                    panes [] [ visit "first" (june 5) 1 (Just <| closedOn (june 7) ordinary) ]
                        |> Expect.equal { tuberculosis = [], acuteIllness = [] }
            ]
        , describe "What the Acute Illness pane lists does not change"
            ([ test "a suspected Tuberculosis follow-up is not on it" <|
                \_ ->
                    acuteIllnessPane [ suspectedAtFirst ]
                        |> Expect.equal []
             , test "the newer ordinary follow-up is listed, next to an older suspected Tuberculosis one" <|
                \_ ->
                    acuteIllnessPane [ suspectedAtFirst, visit "second" (june 10) 1 (Just ordinary) ]
                        |> Expect.equal [ "second" ]
             , test "the newer ordinary follow-up is listed, next to a suspected Tuberculosis one of the same day" <|
                \_ ->
                    acuteIllnessPane [ suspectedAtFirst, visit "second" (june 5) 2 (Just ordinary) ]
                        |> Expect.equal [ "second" ]
             , test "an ordinary follow-up is not listed once Tuberculosis is suspected at a later visit" <|
                \_ ->
                    acuteIllnessPane [ visit "first" (june 1) 1 (Just ordinary), visit "second" (june 5) 1 (Just suspect) ]
                        |> Expect.equal []
             , test "an ordinary follow-up is not listed once Tuberculosis is suspected at a later visit of the same day" <|
                \_ ->
                    acuteIllnessPane [ visit "first" (june 5) 1 (Just ordinary), visit "second" (june 5) 2 (Just suspect) ]
                        |> Expect.equal []
             , test "only the newer of two ordinary follow-ups is listed" <|
                \_ ->
                    acuteIllnessPane [ visit "first" (june 5) 1 (Just ordinary), visit "second" (june 10) 1 (Just ordinary) ]
                        |> Expect.equal [ "second" ]
             , test "an ordinary follow-up is not listed after a later visit without a follow up" <|
                \_ ->
                    acuteIllnessPane [ visit "first" (june 5) 1 (Just ordinary), visit "second" (june 10) 1 Nothing ]
                        |> Expect.equal []
             , test "a newer ordinary follow-up that is not needed leaves nothing on it" <|
                \_ ->
                    acuteIllnessPane [ visit "first" (june 5) 1 (Just ordinary), visit "second" (june 10) 1 (Just <| notNeeded ordinary) ]
                        |> Expect.equal []
             , test "an ordinary follow-up of another illness is listed, next to a suspected Tuberculosis one" <|
                \_ ->
                    acuteIllnessPane [ suspectedAtFirst, visitOf "other-illness" "other" (june 10) 1 (Just ordinary) ]
                        |> Expect.equal [ "other" ]
             ]
                ++ List.map
                    (\diagnosis ->
                        test ("a follow-up is on it, and not on the Tuberculosis pane, with " ++ diagnosisLabel diagnosis) <|
                            \_ ->
                                panes [] [ visit "first" (june 5) 1 (Just <| followUpWith diagnosis) ]
                                    |> Expect.equal { tuberculosis = [], acuteIllness = [ "first" ] }
                    )
                    ordinaryDiagnoses
            )
        ]


{-| An outcome recorded on the device takes a suspected Tuberculosis follow up
off the pane before the server closes it.
-}
concludedIllnessTuberculosisSuspectTests : Test
concludedIllnessTuberculosisSuspectTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Jun 11

        personId =
            toEntityUuid "person"

        illnessId =
            toEntityUuid "illness"

        encounterId =
            toEntityUuid "encounter"

        followUps =
            { noFollowUps
                | acuteIllness =
                    Dict.singleton (toEntityUuid "follow-up")
                        { dateMeasured = Date.fromCalendarDate 2026 Time.Jun 5
                        , nurse = Nothing
                        , healthCenter = Nothing
                        , participantId = personId
                        , deleted = False
                        , encounterId = Just encounterId
                        , value =
                            { options = EverySet.singleton ThreeDays
                            , resolutionDate = Nothing
                            , diagnosis = Just DiagnosisTuberculosisSuspect
                            }
                        }
            }

        suspectedWith updateIllness =
            splitAcuteIllnessFollowUps today
                { emptyModelIndexedDb
                    | individualParticipants =
                        emptyIndividualEncounterParticipant (Date.fromCalendarDate 2026 Time.Jun 5)
                            personId
                            IndividualEncounterParticipant.AcuteIllnessEncounter
                            (toEntityUuid "health-center")
                            |> updateIllness
                            |> RemoteData.Success
                            |> Dict.singleton illnessId
                    , acuteIllnessEncounters =
                        emptyAcuteIllnessEncounter illnessId (Date.fromCalendarDate 2026 Time.Jun 5) 1 AcuteIllnessEncounterCHW Nothing
                            |> RemoteData.Success
                            |> Dict.singleton encounterId
                }
                followUps
                |> Tuple.first
                |> Dict.keys
    in
    describe "Suspected Tuberculosis of a concluded illness"
        [ test "is listed while the illness has no outcome" <|
            \_ ->
                suspectedWith identity
                    |> Expect.equal [ ( illnessId, personId ) ]
        , test "is not listed once an outcome is recorded, with the follow up still open" <|
            \_ ->
                suspectedWith (concludeParticipant today (IndividualEncounterParticipant.AcuteIllness IndividualEncounterParticipant.OutcomeMovedOutsideCA))
                    |> Expect.equal []
        ]


{-| A community health worker's Case Management, and the Case Management
cards of the CHW Dashboard, list a patient only while the patient's record is
in memory.

The scenario: the CHW's village has six residents, each with an open follow
up in one pane: Acute Illness, Antenatal, Nutrition, Immunization,
Tuberculosis and HIV. An outsider, from another village, was found by a
search. Everything is on the device, as Case Management loads it. The CHW
opened each patient's own page (participant page, encounter, progress
report) and the outsider's, then went back to Case Management (or to the
Dashboard) and stayed there more than five minutes.

-}
forgottenPatientPagesTests : Test
forgottenPatientPagesTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Dec 1

        measuredOn =
            Date.fromCalendarDate 2026 Time.Nov 25

        healthCenterId : HealthCenterId
        healthCenterId =
            toEntityUuid "health-center"

        villageId : VillageId
        villageId =
            toEntityUuid "village"

        aiPatient =
            toEntityUuid "ai-patient"

        ancPatient =
            toEntityUuid "anc-patient"

        nutritionChild =
            toEntityUuid "nutrition-child"

        immunizationChild =
            toEntityUuid "immunization-child"

        tbPatient =
            toEntityUuid "tb-patient"

        hivPatient =
            toEntityUuid "hiv-patient"

        outsider =
            toEntityUuid "outsider"

        residents =
            [ aiPatient, ancPatient, nutritionChild, immunizationChild, tbPatient, hivPatient ]

        adult name =
            { testPerson | name = name, firstName = name }

        -- Under two, so the Immunization pane still chases the child.
        child name =
            let
                base =
                    testChild (Date.fromCalendarDate 2026 Time.Jan 10)
            in
            { base | name = name, firstName = name }

        people =
            [ ( aiPatient, adult "AI patient" )
            , ( ancPatient, adult "ANC patient" )
            , ( nutritionChild, child "Nutrition child" )
            , ( immunizationChild, child "Immunization child" )
            , ( tbPatient, adult "TB patient" )
            , ( hivPatient, adult "HIV patient" )
            , ( outsider, adult "Outsider" )
            ]

        aiParticipant =
            toEntityUuid "ai-participant"

        ancParticipant =
            toEntityUuid "anc-participant"

        tbParticipant =
            toEntityUuid "tb-participant"

        hivParticipant =
            toEntityUuid "hiv-participant"

        participant personId encounterType =
            emptyIndividualEncounterParticipant measuredOn personId encounterType healthCenterId

        participants =
            [ ( aiParticipant, participant aiPatient IndividualEncounterParticipant.AcuteIllnessEncounter )
            , ( ancParticipant, participant ancPatient IndividualEncounterParticipant.AntenatalEncounter )
            , ( tbParticipant, participant tbPatient IndividualEncounterParticipant.TuberculosisEncounter )
            , ( hivParticipant, participant hivPatient IndividualEncounterParticipant.HIVEncounter )
            ]

        aiEncounterId =
            toEntityUuid "ai-encounter"

        aiEncounter =
            let
                base =
                    emptyAcuteIllnessEncounter aiParticipant measuredOn 1 AcuteIllnessEncounterCHW Nothing
            in
            { base | diagnosis = DiagnosisFeverOfUnknownOrigin }

        ancEncounterId =
            toEntityUuid "anc-encounter"

        ancEncounter =
            emptyPrenatalEncounter ancParticipant measuredOn ChwFirstEncounter Nothing

        tbEncounterId =
            toEntityUuid "tb-encounter"

        tbEncounter =
            TuberculosisEncounter tbParticipant measuredOn Nothing False Nothing

        hivEncounterId =
            toEntityUuid "hiv-encounter"

        hivEncounter =
            HIVEncounter hivParticipant measuredOn Nothing False Nothing

        measurement personId encounterId value =
            { dateMeasured = measuredOn
            , nurse = Nothing
            , healthCenter = Nothing
            , participantId = personId
            , deleted = False
            , encounterId = Just encounterId
            , value = value
            }

        options =
            EverySet.singleton OneDay

        followUps =
            { noFollowUps
                | acuteIllness =
                    Dict.singleton (toEntityUuid "ai-follow-up")
                        (measurement aiPatient aiEncounterId { options = options, resolutionDate = Nothing, diagnosis = Nothing })
                , prenatal =
                    Dict.singleton (toEntityUuid "anc-follow-up")
                        (measurement ancPatient ancEncounterId { options = options, resolutionDate = Nothing, assesment = AssesmentNormalPregnancy })
                , nutritionIndividual =
                    Dict.singleton (toEntityUuid "nutrition-follow-up")
                        (measurement nutritionChild (toEntityUuid "nutrition-encounter") { options = options, resolutionDate = Nothing, assesment = EverySet.empty })
                , nextVisit =
                    Dict.singleton (toEntityUuid "next-visit")
                        (measurement immunizationChild
                            (toEntityUuid "well-child-encounter")
                            { immunisationDate = Nothing, asapImmunisationDate = Just measuredOn, pediatricVisitDate = Nothing, resolutionDate = Nothing }
                        )
                , tuberculosis =
                    Dict.singleton (toEntityUuid "tb-follow-up") (measurement tbPatient tbEncounterId (FollowUpValue options Nothing))
                , hiv =
                    Dict.singleton (toEntityUuid "hiv-follow-up") (measurement hivPatient hivEncounterId (FollowUpValue options Nothing))
            }

        participantsOf personId =
            List.filter (\( _, data ) -> data.person == personId) participants
                |> Dict.fromList
                |> RemoteData.Success

        -- Everything on the device, and in memory before the five minutes.
        store : ModelIndexedDb
        store =
            { emptyModelIndexedDb
                | people = Dict.fromList (List.map (Tuple.mapSecond RemoteData.Success) people)
                , peopleInVillage =
                    List.filter (\( id, _ ) -> List.member id residents) people
                        |> Dict.fromList
                        |> RemoteData.Success
                        |> Dict.singleton villageId
                , followUpMeasurements = Dict.singleton healthCenterId (RemoteData.Success followUps)
                , villages = RemoteData.Success Dict.empty
                , healthCenters = RemoteData.Success Dict.empty
                , individualParticipants = Dict.fromList (List.map (Tuple.mapSecond RemoteData.Success) participants)
                , individualParticipantsByPerson = Dict.fromList (List.map (\( id, _ ) -> ( id, participantsOf id )) people)
                , acuteIllnessEncounters = Dict.singleton aiEncounterId (RemoteData.Success aiEncounter)
                , acuteIllnessEncountersByParticipant = Dict.singleton aiParticipant (RemoteData.Success (Dict.singleton aiEncounterId aiEncounter))
                , acuteIllnessMeasurements = Dict.singleton aiEncounterId (RemoteData.Success emptyAcuteIllnessMeasurements)
                , prenatalEncounters = Dict.singleton ancEncounterId (RemoteData.Success ancEncounter)
                , prenatalEncountersByParticipant = Dict.singleton ancParticipant (RemoteData.Success (Dict.singleton ancEncounterId ancEncounter))
                , prenatalMeasurements = Dict.singleton ancEncounterId (RemoteData.Success emptyPrenatalMeasurements)
                , tuberculosisEncounters = Dict.singleton tbEncounterId (RemoteData.Success tbEncounter)
                , tuberculosisEncountersByParticipant = Dict.singleton tbParticipant (RemoteData.Success (Dict.singleton tbEncounterId tbEncounter))
                , hivEncounters = Dict.singleton hivEncounterId (RemoteData.Success hivEncounter)
                , hivEncountersByParticipant = Dict.singleton hivParticipant (RemoteData.Success (Dict.singleton hivEncounterId hivEncounter))
            }

        patientPagesMsgs : List MsgIndexedDb
        patientPagesMsgs =
            Pages.AcuteIllness.Participant.Fetch.fetch aiPatient store
                ++ Pages.AcuteIllness.Encounter.Fetch.fetch aiEncounterId store
                ++ Pages.AcuteIllness.ProgressReport.Fetch.fetch aiEncounterId store
                ++ Pages.Prenatal.Participant.Fetch.fetch ancPatient store
                ++ Pages.Prenatal.Encounter.Fetch.fetch ancEncounterId store
                ++ Pages.Prenatal.ProgressReport.Fetch.fetch ancEncounterId store
                ++ Pages.Nutrition.Participant.Fetch.fetch nutritionChild store
                ++ Pages.WellChild.Participant.Fetch.fetch immunizationChild store
                ++ Pages.Tuberculosis.Participant.Fetch.fetch tbPatient store
                ++ Pages.HIV.Participant.Fetch.fetch hivPatient store

        outsiderPageMsgs =
            Pages.AcuteIllness.Participant.Fetch.fetch outsider store

        caseManagementPage =
            Pages.GlobalCaseManagement.Fetch.fetch today healthCenterId (Just villageId)

        -- The CHW's Dashboard, with the CHW's village selected.
        dashboardPage db =
            Pages.Dashboard.Model.emptyModel (Just villageId)
                |> Pages.Dashboard.Fetch.fetch today healthCenterId db

        afterCaseManagement =
            afterFiveMinutesOn caseManagementPage (patientPagesMsgs ++ outsiderPageMsgs) store

        afterDashboard =
            afterFiveMinutesOn dashboardPage patientPagesMsgs store

        -- The patients each pane lists, built the way the CHW's Case
        -- Management page builds them.
        panes db =
            let
                limitDate =
                    Date.add Date.Days 1 today

                residentsFollowUps =
                    Dict.get healthCenterId db.followUpMeasurements
                        |> Maybe.andThen RemoteData.toMaybe
                        |> Maybe.withDefault noFollowUps
                        |> filterFollowUpsOfResidents (resolveVillageResidents villageId db)

                ( tbSuspectItems, acuteIllnessItems ) =
                    splitAcuteIllnessFollowUps today db residentsFollowUps
                        |> Tuple.mapBoth (fillPersonName Tuple.second db) (fillPersonName Tuple.second db)

                prenatalItems =
                    generatePrenatalFollowUps today db residentsFollowUps
                        |> fillPersonName Tuple.second db

                nutritionItems =
                    generateNutritionFollowUps today residentsFollowUps
                        |> fillPersonName identity db

                immunizationItems =
                    generateImmunizationFollowUps today residentsFollowUps
                        |> filterFollowUpsOfChasedChildren today SiteRwanda db
                        |> fillPersonName identity db

                ( tbExisting, tbNew ) =
                    generateTuberculosisFollowUps today db residentsFollowUps tbSuspectItems
            in
            { acuteIllness = generateAcuteIllnessFollowUpEntries today limitDate acuteIllnessItems db |> List.map .personId
            , antenatal = generatePrenatalFollowUpEntries limitDate prenatalItems db |> List.map .personId
            , nutrition = generateNutritionFollowUpEntries limitDate nutritionItems db |> List.map .personId
            , immunization = generateImmunizationFollowUpEntries limitDate immunizationItems db |> List.map .personId
            , tuberculosis =
                (fillPersonName Tuple.second db tbExisting |> Dict.keys |> List.map Tuple.second)
                    ++ (fillPersonName identity db tbNew |> Dict.keys)
            , hiv = generateHIVFollowUps today db residentsFollowUps |> fillPersonName Tuple.second db |> Dict.keys |> List.map Tuple.second
            }

        everyPaneListed =
            { acuteIllness = [ aiPatient ]
            , antenatal = [ ancPatient ]
            , nutrition = [ nutritionChild ]
            , immunization = [ immunizationChild ]
            , tuberculosis = [ tbPatient ]
            , hiv = [ hivPatient ]
            }

        dashboardCards db =
            Dict.get healthCenterId db.followUpMeasurements
                |> Maybe.andThen RemoteData.toMaybe
                |> Maybe.map (getFollowUpsTotals today today db villageId)

        staysListed paneName pane expected =
            test ("In Case Management (CHW), a patient with an open follow-up stays listed in every pane however long ago their own page was opened: " ++ paneName) <|
                \_ ->
                    pane (panes afterCaseManagement)
                        |> Expect.equal expected

        residentsInMemory db =
            List.filter (\id -> Dict.member id db.people) residents

        -- Case Management and every patient page were left more than five
        -- minutes ago, for a page that uses none of their data.
        afterLeavingAll leftMsgs =
            afterFiveMinutesOn (always []) leftMsgs store
                |> residentsInMemory
    in
    describe "after a patient's own page was left more than five minutes ago"
        [ describe "criteria"
            [ staysListed "Acute Illness" .acuteIllness [ aiPatient ]
            , staysListed "Antenatal" .antenatal [ ancPatient ]
            , staysListed "Nutrition" .nutrition [ nutritionChild ]
            , staysListed "Immunization" .immunization [ immunizationChild ]
            , staysListed "Tuberculosis" .tuberculosis [ tbPatient ]
            , staysListed "HIV" .hiv [ hivPatient ]
            , test "The CHW Dashboard's Case Management cards keep counting that patient as well" <|
                \_ ->
                    dashboardCards afterDashboard
                        |> Expect.equal (Just ( 1, 1, 1 ))
            , test "Data that no open page uses is still released after five minutes, as today: the outsider's record, while Case Management is open" <|
                \_ ->
                    Dict.get outsider afterCaseManagement.people
                        |> Expect.equal Nothing
            , test "Data that no open page uses is still released after five minutes, as today: the patients' records, once Case Management is left too" <|
                \_ ->
                    afterLeavingAll (patientPagesMsgs ++ caseManagementPage store)
                        |> Expect.equal []
            ]
        , describe "boundaries"
            [ test "guard: with every page just shown, each pane lists its patient" <|
                \_ ->
                    panes store
                        |> Expect.equal everyPaneListed
            , test "guard: with every page just shown, the Dashboard cards count each patient" <|
                \_ ->
                    dashboardCards store
                        |> Expect.equal (Just ( 1, 1, 1 ))
            , test "boundary: every pane at once keeps its patient after five minutes" <|
                \_ ->
                    panes afterCaseManagement
                        |> Expect.equal everyPaneListed
            , test "boundary: a resident no longer chased for immunization stays out of the Immunization pane after five minutes" <|
                \_ ->
                    let
                        -- Over two, so the Immunization pane does not chase the child.
                        olderChild =
                            let
                                base =
                                    testChild (Date.fromCalendarDate 2023 Time.Jan 10)
                            in
                            { base | name = "Immunization child", firstName = "Immunization child" }

                        olderStore =
                            { store
                                | people = Dict.insert immunizationChild (RemoteData.Success olderChild) store.people
                                , peopleInVillage = Dict.map (\_ -> RemoteData.map (Dict.insert immunizationChild olderChild)) store.peopleInVillage
                            }
                    in
                    [ (panes olderStore).immunization
                    , (panes (afterFiveMinutesOn caseManagementPage patientPagesMsgs olderStore)).immunization
                    ]
                        |> Expect.equal [ [], [] ]
            , test "boundary: the patients' records are released once Case Management is left, whichever page the app forgets first" <|
                \_ ->
                    afterLeavingAll (caseManagementPage store ++ patientPagesMsgs)
                        |> Expect.equal []
            , test "boundary: the outsider's participants are released too, while Case Management is open" <|
                \_ ->
                    Dict.get outsider afterCaseManagement.individualParticipantsByPerson
                        |> Expect.equal Nothing
            ]
        ]
