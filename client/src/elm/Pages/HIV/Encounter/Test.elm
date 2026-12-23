module Pages.HIV.Encounter.Test exposing (all)

import App.Model
import AssocList as Dict
import Backend.HIVActivity.Model exposing (HIVActivity(..))
import Backend.HIVEncounter.Model exposing (emptyHIVEncounter)
import Backend.IndividualEncounterParticipant.Model exposing (HIVOutcome(..), IndividualEncounterType(..))
import Backend.Measurement.Model exposing (HIVDiagnosisSign(..), HIVDiagnosticsValue, HIVMeasurements, HIVPrescribedMedication(..), HIVSymptom(..))
import Backend.Measurement.Utils exposing (getMeasurementValueFunc)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Date
import EverySet
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (div)
import Pages.HIV.Activity.Model exposing (Msg(..), emptyModel)
import Pages.HIV.Activity.Update exposing (update)
import Pages.HIV.Activity.Utils exposing (expectActivity, prescribedMedicationFormWithDefault, prescribedMedicationsInputsAndTasks, setResultPositive, toPrescribedMedicationValueWithDefault)
import Pages.HIV.Encounter.Model exposing (AssembledData)
import Pages.HIV.Encounter.Utils exposing (generateAssembledData)
import Pages.Page exposing (Page(..))
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (text)
import TestFixtures exposing (emptyHIVMeasurements, testParticipant, testPerson, wrapMeasurement)
import Time
import Translate exposing (translate)
import Translate.Model exposing (Language(..))


all : Test
all =
    describe "Pages.HIV.Encounter"
        [ firstVisitTests
        , medicationQuestionTests
        , followUpVisitTests
        , closeRecordTests
        ]


{-| Each test builds a patient's whole record, and opens the visit named
"current". Diagnostics, and not Symptom Review, is offered as long as no other
visit has Diagnostics saved.
-}
firstVisitTests : Test
firstVisitTests =
    let
        isFirstVisit visits =
            onCurrentVisit visits (offeredActivities >> Expect.equal { diagnostics = True, symptomReview = False })
    in
    describe "a visit is a first visit when no other visit in the record has Diagnostics saved"
        [ test "the only visit offers Diagnostics and not Symptom Review" <|
            \_ ->
                isFirstVisit [ current emptyHIVMeasurements ]
        , test "an earlier visit that is empty: Diagnostics is offered and Symptom Review is not" <|
            \_ ->
                isFirstVisit [ earlier emptyHIVMeasurements, current emptyHIVMeasurements ]
        , test "several earlier visits that are empty: Diagnostics is offered and Symptom Review is not" <|
            \_ ->
                isFirstVisit [ earliest emptyHIVMeasurements, earlier emptyHIVMeasurements, current emptyHIVMeasurements ]
        , test "an earlier visit that holds only Medication: Diagnostics is offered and Symptom Review is not" <|
            \_ ->
                isFirstVisit [ earlier withMedication, current emptyHIVMeasurements ]
        , test "an earlier visit that holds only Symptom Review: Diagnostics is offered and Symptom Review is not" <|
            \_ ->
                isFirstVisit [ earlier withSymptomReview, current emptyHIVMeasurements ]
        , test "a visit that already has Medication saved, after an empty one, still offers Diagnostics" <|
            \_ ->
                isFirstVisit [ earlier emptyHIVMeasurements, current withMedication ]
        , test "the record's only saved Diagnostics stays at a first visit when an empty visit exists on the same day" <|
            \_ ->
                isFirstVisit [ current withDiagnostics, sameDay emptyHIVMeasurements ]
        , test "the record's only saved Diagnostics stays at a first visit when an earlier visit is empty" <|
            \_ ->
                isFirstVisit [ earlier emptyHIVMeasurements, current withDiagnostics ]
        , test "the record's only saved Diagnostics stays at a first visit when a later visit is empty" <|
            \_ ->
                isFirstVisit [ current withDiagnostics, later emptyHIVMeasurements ]
        ]


{-| The patient's medicines are asked for directly at a first visit. The
question whether they changed belongs to follow-up visits.
-}
medicationQuestionTests : Test
medicationQuestionTests =
    let
        takenQuestion =
            translate English Translate.PrescribedMedicationsTakenQuestion

        changedQuestion =
            translate English Translate.PrescribedMedicationsChangedQuestion

        emptyForm =
            emptyModel.medicationData.prescribedMedicationForm

        questionsAndTasks form asked notAsked tasks visits =
            onCurrentVisit visits
                (\assembled ->
                    prescribedMedicationsInputsAndTasks English assembled form
                        |> Expect.all
                            [ Tuple.first >> div [] >> Query.fromHtml >> Query.has [ text asked ]
                            , Tuple.first >> div [] >> Query.fromHtml >> Query.hasNot [ text notAsked ]
                            , Tuple.second >> Expect.equal tasks
                            ]
                )

        asksWhichAreTaken form =
            questionsAndTasks form takenQuestion changedQuestion ( 0, 1 )
    in
    describe "Medication question"
        [ test "a first visit after one that holds only Medication asks which medicines the patient takes" <|
            \_ ->
                asksWhichAreTaken emptyForm [ earlier withMedication, current emptyHIVMeasurements ]
        , test "a first visit after an empty one asks which medicines the patient takes" <|
            \_ ->
                asksWhichAreTaken emptyForm [ earlier emptyHIVMeasurements, current emptyHIVMeasurements ]
        , test "a first visit with its own Medication saved, after an empty one, asks which medicines the patient takes" <|
            \_ ->
                asksWhichAreTaken emptyForm [ earlier emptyHIVMeasurements, current withMedication ]
        , -- "Not changed" names no medicine, so the question is still unanswered.
          test "a first visit where Medication was saved as not changed asks which medicines the patient takes" <|
            \_ ->
                asksWhichAreTaken
                    (prescribedMedicationFormWithDefault emptyForm (Just (EverySet.singleton HIVMedicationsNotChanged)))
                    [ earlier withMedication, current withMedicationNotChanged ]
        , test "a medicine picked at a first visit where Medication was saved as not changed is the one saved" <|
            \_ ->
                let
                    visits =
                        [ earlier withMedication, current withMedicationNotChanged ]
                in
                onCurrentVisit visits
                    (\assembled ->
                        let
                            ( picked, _, _ ) =
                                update currentDate assembled.id (dbWith visits) (SetPrescribedMedication HIVMedicationDolutegravir) emptyModel
                        in
                        picked.medicationData.prescribedMedicationForm
                            |> toPrescribedMedicationValueWithDefault (getMeasurementValueFunc assembled.measurements.medication)
                            |> Expect.equal (Just (EverySet.singleton HIVMedicationDolutegravir))
                    )
        , test "a follow-up visit asks whether the medicines changed" <|
            \_ ->
                questionsAndTasks emptyForm
                    changedQuestion
                    takenQuestion
                    ( 0, 1 )
                    [ earlier withDiagnosticsAndMedication, current emptyHIVMeasurements ]
        ]


followUpVisitTests : Test
followUpVisitTests =
    let
        isFollowUp visits =
            onCurrentVisit visits (offeredActivities >> Expect.equal { diagnostics = False, symptomReview = True })
    in
    describe "a visit is a follow-up when another visit in the record has Diagnostics saved"
        [ test "an earlier visit has Diagnostics: Symptom Review is offered and Diagnostics is not" <|
            \_ ->
                isFollowUp [ earlier withDiagnostics, current emptyHIVMeasurements ]
        , test "the oldest visit has Diagnostics and the one before this is empty: Symptom Review is offered" <|
            \_ ->
                isFollowUp [ earliest withDiagnostics, earlier emptyHIVMeasurements, current emptyHIVMeasurements ]
        , test "the oldest visit is empty and the one before this has Diagnostics: Symptom Review is offered" <|
            \_ ->
                isFollowUp [ earliest emptyHIVMeasurements, earlier withDiagnostics, current emptyHIVMeasurements ]
        , test "another visit on the same day has Diagnostics: Symptom Review is offered and Diagnostics is not" <|
            \_ ->
                isFollowUp [ current emptyHIVMeasurements, sameDay withDiagnostics ]
        , test "a later visit has Diagnostics: Symptom Review is offered and Diagnostics is not" <|
            \_ ->
                isFollowUp [ current emptyHIVMeasurements, later withDiagnostics ]
        , test "this visit and an earlier one both have Diagnostics: Symptom Review is offered and Diagnostics is not" <|
            \_ ->
                isFollowUp [ earlier withDiagnostics, current withDiagnostics ]
        , -- "Does not have the disease" is an answer, so Diagnostics is saved.
          test "an earlier visit's Diagnostics says the patient does not have the disease: this visit is a follow-up" <|
            \_ ->
                isFollowUp [ earlier withNotDiagnosed, current emptyHIVMeasurements ]
        ]


{-| The CHW must be offered Diagnostics at the visit to be able to answer it,
so each case checks that first, and then what saving the answer sends.
-}
closeRecordTests : Test
closeRecordTests =
    let
        savedAnswerClosesRecord visits =
            onCurrentVisit visits
                (\assembled ->
                    let
                        ( answered, _, _ ) =
                            update currentDate assembled.id (dbWith visits) answerNotDiagnosed emptyModel

                        ( _, _, appMsgs ) =
                            update currentDate assembled.id (dbWith visits) save answered

                        save =
                            SaveDiagnostics assembled.participant.person
                                assembled.encounter.participant
                                False
                                assembled.measurements.diagnostics
                    in
                    { diagnosticsOffered = expectActivity currentDate assembled Diagnostics
                    , appMsgs = appMsgs
                    }
                        |> Expect.equal
                            { diagnosticsOffered = True
                            , appMsgs =
                                [ Backend.HIVEncounter.Model.SaveDiagnostics assembled.participant.person Nothing notDiagnosedValue
                                    |> Backend.Model.MsgHIVEncounter assembled.id
                                    |> App.Model.MsgIndexedDb
                                , Backend.IndividualEncounterParticipant.Model.CloseHIVSession HIVOutcomeNotDiagnosed
                                    |> Backend.Model.MsgIndividualEncounterParticipant assembled.encounter.participant
                                    |> App.Model.MsgIndexedDb
                                , App.Model.SetActivePage PinCodePage
                                ]
                            }
                )
    in
    describe "recording that the patient does not have the disease closes the record"
        [ test "at the only visit" <|
            \_ ->
                savedAnswerClosesRecord [ current emptyHIVMeasurements ]
        , test "at a first visit after an empty one" <|
            \_ ->
                savedAnswerClosesRecord [ earlier emptyHIVMeasurements, current emptyHIVMeasurements ]
        , test "at a first visit after one that holds only Medication" <|
            \_ ->
                savedAnswerClosesRecord [ earlier withMedication, current emptyHIVMeasurements ]
        ]



-- FIXTURES


type alias Visit =
    { id : String
    , startDate : NominalDate
    , measurements : HIVMeasurements
    }


currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2026 Time.Oct 20


current : HIVMeasurements -> Visit
current =
    Visit "current" currentDate


sameDay : HIVMeasurements -> Visit
sameDay =
    Visit "same-day" currentDate


earlier : HIVMeasurements -> Visit
earlier =
    Visit "earlier" (Date.fromCalendarDate 2026 Time.Oct 6)


earliest : HIVMeasurements -> Visit
earliest =
    Visit "earliest" (Date.fromCalendarDate 2026 Time.Sep 22)


later : HIVMeasurements -> Visit
later =
    Visit "later" (Date.fromCalendarDate 2026 Time.Nov 3)


dbWith : List Visit -> ModelIndexedDb
dbWith visits =
    let
        participantId =
            toEntityUuid "participant"

        participant =
            testParticipant currentDate HIVEncounter

        encounters =
            List.map
                (\visit ->
                    ( toEntityUuid visit.id
                    , emptyHIVEncounter participantId visit.startDate Nothing
                    )
                )
                visits
    in
    { emptyModelIndexedDb
        | hivEncounters = Dict.fromList (List.map (Tuple.mapSecond Success) encounters)
        , hivEncountersByParticipant = Dict.singleton participantId (Success (Dict.fromList encounters))
        , hivMeasurements =
            visits
                |> List.map (\visit -> ( toEntityUuid visit.id, Success visit.measurements ))
                |> Dict.fromList
        , individualParticipants = Dict.singleton participantId (Success participant)
        , people = Dict.singleton participant.person (Success testPerson)
    }


onCurrentVisit : List Visit -> (AssembledData -> Expectation) -> Expectation
onCurrentVisit visits expectation =
    generateAssembledData (toEntityUuid "current") (dbWith visits)
        |> RemoteData.toMaybe
        |> Maybe.map expectation
        |> Maybe.withDefault (Expect.fail "The visit's data was not assembled")


offeredActivities : AssembledData -> { diagnostics : Bool, symptomReview : Bool }
offeredActivities assembled =
    { diagnostics = expectActivity currentDate assembled Diagnostics
    , symptomReview = expectActivity currentDate assembled SymptomReview
    }


withDiagnostics : HIVMeasurements
withDiagnostics =
    { emptyHIVMeasurements | diagnostics = wrapMeasurement currentDate { signs = EverySet.singleton HIVResultPositiveReported, positiveResultDate = Just currentDate, testResult = Nothing } }


withNotDiagnosed : HIVMeasurements
withNotDiagnosed =
    { emptyHIVMeasurements | diagnostics = wrapMeasurement currentDate notDiagnosedValue }


withMedication : HIVMeasurements
withMedication =
    { emptyHIVMeasurements | medication = wrapMeasurement currentDate (EverySet.singleton HIVMedicationDolutegravir) }


withMedicationNotChanged : HIVMeasurements
withMedicationNotChanged =
    { emptyHIVMeasurements | medication = wrapMeasurement currentDate (EverySet.singleton HIVMedicationsNotChanged) }


withDiagnosticsAndMedication : HIVMeasurements
withDiagnosticsAndMedication =
    { withMedication | diagnostics = withDiagnostics.diagnostics }


withSymptomReview : HIVMeasurements
withSymptomReview =
    { emptyHIVMeasurements | symptomReview = wrapMeasurement currentDate (EverySet.singleton NoHIVSymptoms) }


notDiagnosedValue : HIVDiagnosticsValue
notDiagnosedValue =
    { signs = EverySet.empty, positiveResultDate = Nothing, testResult = Nothing }


answerNotDiagnosed : Msg
answerNotDiagnosed =
    SetDiagnosticsBoolInput setResultPositive False
