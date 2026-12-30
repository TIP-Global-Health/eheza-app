module Pages.Prenatal.ProgressReport.Test exposing (all)

import AssocList
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterParticipantOutcome(..), IndividualEncounterType(..), PregnancyOutcome(..), allPregnancyOutcome)
import Backend.Measurement.Model
    exposing
        ( AdministrationNote(..)
        , CSectionScar(..)
        , DangerSign(..)
        , FetalPresentation(..)
        , HeightInCm(..)
        , MedicationDistributionSign(..)
        , MedicationNonAdministrationSign(..)
        , MedicationSign(..)
        , MuacInCm(..)
        , OutsideCareMedication(..)
        , OutsideCareSign(..)
        , OutsideCareValue
        , PostpartumChildDangerSign(..)
        , PostpartumMotherDangerSign(..)
        , PrenatalMeasurements
        , ReinforceTreatmentSign(..)
        , WeightInKg(..)
        , emptyPrenatalMeasurements
        )
import Backend.PatientRecord.Model
import Backend.PrenatalActivity.Model
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounterType(..), PrenatalProgressReportInitiator(..), emptyPrenatalEncounter)
import Backend.PrenatalEncounter.Types exposing (PrenatalDiagnosis(..))
import Date
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Html
import Html.Attributes
import Measurement.Utils exposing (reinforceAdherenceQuestion)
import Pages.Page exposing (Page(..), UserPage(..))
import Pages.Prenatal.Activity.Types exposing (PrePregnancyClassification(..))
import Pages.Prenatal.Activity.Utils exposing (weightGainStandardsByPrePregnancyClassificationHealthyStart)
import Pages.Prenatal.Model exposing (AssembledData, PreviousEncounterData)
import Pages.Prenatal.ProgressReport.Model exposing (CHWAction(..), Msg(..), WeightGainChartData, emptyModel)
import Pages.Prenatal.ProgressReport.Utils exposing (generateAllNurseEncountersData, gestationalAgeCountedTo, outsideCareMedicationsForReport, resolveBackMsg, resolveMedicationHistoryDate, weightGainChartClassification, weightGainChartData)
import Pages.Prenatal.ProgressReport.View exposing (matchCHWActivityAtEncounter, viewHeaderPane, viewPatientProgressPane, viewTreatmentForDiagnosis, viewTreatmentForOutsideCareDiagnosis)
import Pages.Report.Model exposing (LabResultsCurrentMode(..), LabResultsHistoryMode(..), LabResultsMode(..))
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute, class, exactText, text)
import TestFixtures
import Time exposing (Month(..))
import Translate exposing (translate)
import Translate.Model exposing (Language(..))
import ZScore.Model



-- The outside-care diagnosis line on the progress report. Each diagnosis
-- lists only the medicines of its own question, as the form stores it.
-- Medicines of another illness are recorded alongside to catch a wrong list.


render : PrenatalDiagnosis -> List OutsideCareMedication -> Query.Single msg
render diagnosis =
    EverySet.fromList >> Just >> renderStored diagnosis


renderStored : PrenatalDiagnosis -> Maybe (EverySet OutsideCareMedication) -> Query.Single msg
renderStored diagnosis medications =
    viewTreatmentForOutsideCareDiagnosis English
        (Date.fromCalendarDate 2026 Oct 1)
        medications
        diagnosis
        |> Html.div []
        |> Query.fromHtml


label : OutsideCareMedication -> String
label =
    Translate.OutsideCareMedicationLabel >> translate English


treatedWith : OutsideCareMedication -> String
treatedWith medication =
    ", treated with " ++ label medication ++ ", added"


noTreatment : String
noTreatment =
    ", no treatment administered, added"


withoutTreatmentPhrase : String
withoutTreatmentPhrase =
    " - "
        ++ String.toLower (translate English Translate.DiagnosedByOutsideCare)
        ++ ", "
        ++ String.toLower (translate English Translate.AddedToPatientRecordOn)


all : Test
all =
    describe "Pages.Prenatal.ProgressReport"
        [ outsideCareDiagnosisTest
        , moderateAnemiaTreatmentTest
        , chwDangerSignsActionTest
        , medicationHistoryTest
        , outsideCareGivenNoMedicineTest
        , weightGainChartTest
        , weightGainChartDataTest
        , finishedPregnancyTest
        , backArrowTest
        ]


chwDangerSignsActionTest : Test
chwDangerSignsActionTest =
    let
        dangerSignsPresent encounterType signs mother child =
            { emptyPrenatalMeasurements
                | dangerSigns =
                    TestFixtures.wrapMeasurement (Date.fromCalendarDate 2026 Oct 1)
                        { signs = EverySet.fromList signs
                        , postpartumMother = EverySet.fromList mother
                        , postpartumChild = EverySet.fromList child
                        }
            }
                |> (\measurements -> matchCHWActivityAtEncounter encounterType measurements ActionDangerSignsPresent)
    in
    describe "CHW Activity pane: Danger Signs Present"
        [ test "an antenatal danger sign" <|
            \_ ->
                dangerSignsPresent ChwFirstEncounter [ Fever ] [] []
                    |> Expect.equal True
        , test "no antenatal danger sign" <|
            \_ ->
                dangerSignsPresent ChwFirstEncounter [ NoDangerSign ] [] []
                    |> Expect.equal False
        , test "a mother's danger sign at a postpartum visit" <|
            \_ ->
                dangerSignsPresent ChwPostpartumEncounter [ NoDangerSign ] [ PostpartumMotherFever ] [ NoPostpartumChildDangerSigns ]
                    |> Expect.equal True
        , test "a child's danger sign at a postpartum visit" <|
            \_ ->
                dangerSignsPresent ChwPostpartumEncounter [ NoDangerSign ] [ NoPostpartumMotherDangerSigns ] [ PostpartumChildAbnormalTemperature ]
                    |> Expect.equal True
        , test "no danger sign at a postpartum visit" <|
            \_ ->
                dangerSignsPresent ChwPostpartumEncounter [ NoDangerSign ] [ NoPostpartumMotherDangerSigns ] [ NoPostpartumChildDangerSigns ]
                    |> Expect.equal False
        ]


outsideCareDiagnosisTest : Test
outsideCareDiagnosisTest =
    describe "viewTreatmentForOutsideCareDiagnosis"
        [ test "syphilis lists its own medicine only" <|
            \_ ->
                render DiagnosisSyphilisRecurrentPhase [ OutsideCareMedicationPenecilin1, OutsideCareMedicationIron1 ]
                    |> Expect.all
                        [ Query.has [ text (treatedWith OutsideCareMedicationPenecilin1) ]
                        , Query.hasNot [ text (label OutsideCareMedicationIron1) ]
                        ]
        , test "syphilis with None of these reads no treatment" <|
            \_ ->
                render DiagnosisSyphilisRecurrentPhase [ NoOutsideCareMedicationForSyphilis, OutsideCareMedicationIron1 ]
                    |> Query.has [ text noTreatment ]
        , test "moderate anemia lists its own medicine only" <|
            \_ ->
                render DiagnosisModerateAnemiaRecurrentPhase [ OutsideCareMedicationIron1, OutsideCareMedicationPenecilin1 ]
                    |> Expect.all
                        [ Query.has [ text (treatedWith OutsideCareMedicationIron1) ]
                        , Query.hasNot [ text (label OutsideCareMedicationPenecilin1) ]
                        ]
        , test "moderate anemia with None of these reads no treatment" <|
            \_ ->
                render DiagnosisModerateAnemiaRecurrentPhase [ NoOutsideCareMedicationForAnemia, OutsideCareMedicationPenecilin1 ]
                    |> Query.has [ text noTreatment ]
        , test "HIV with None of these reads no treatment" <|
            \_ ->
                render DiagnosisHIVInitialPhase [ NoOutsideCareMedicationForHIV ]
                    |> Expect.all
                        [ Query.has [ text noTreatment ]
                        , Query.hasNot [ text "treated with" ]
                        ]
        , test "HIV lists its medicine" <|
            \_ ->
                render DiagnosisHIVInitialPhase [ OutsideCareMedicationTDF3TC ]
                    |> Query.has [ text (treatedWith OutsideCareMedicationTDF3TC) ]
        , test "hypertension lists its medicine" <|
            \_ ->
                render DiagnosisChronicHypertensionImmediate [ OutsideCareMedicationMethyldopa2, OutsideCareMedicationIron1 ]
                    |> Query.has [ text (treatedWith OutsideCareMedicationMethyldopa2) ]
        , test "gestational hypertension and moderate preeclampsia list the hypertension medicine" <|
            \_ ->
                Expect.all
                    (List.map
                        (\diagnosis ->
                            \_ ->
                                render diagnosis [ OutsideCareMedicationMethyldopa2 ]
                                    |> Query.has [ text (treatedWith OutsideCareMedicationMethyldopa2) ]
                        )
                        [ DiagnosisGestationalHypertensionImmediate, DiagnosisModeratePreeclampsiaInitialPhase ]
                    )
                    ()
        , test "malaria lists its own medicine only" <|
            \_ ->
                render DiagnosisMalariaInitialPhase [ OutsideCareMedicationCoartem, OutsideCareMedicationIron1 ]
                    |> Expect.all
                        [ Query.has [ text (treatedWith OutsideCareMedicationCoartem) ]
                        , Query.hasNot [ text (label OutsideCareMedicationIron1) ]
                        ]
        , test "a diagnosis with no medicine question has no treatment phrase" <|
            \_ ->
                render DiagnosisTuberculosis [ OutsideCareMedicationCoartem ]
                    |> Expect.all
                        [ Query.has [ text withoutTreatmentPhrase ]
                        , Query.hasNot [ text (label OutsideCareMedicationCoartem) ]
                        ]
        , test "no medicine answer stored reads no treatment" <|
            \_ ->
                renderStored DiagnosisSyphilisRecurrentPhase Nothing
                    |> Query.has [ text noTreatment ]
        , test "a diagnosis outside care cannot record shows nothing" <|
            \_ ->
                viewTreatmentForOutsideCareDiagnosis English
                    (Date.fromCalendarDate 2026 Oct 1)
                    (Just (EverySet.fromList [ OutsideCareMedicationPenecilin1 ]))
                    DiagnosisSyphilisInitialPhase
                    |> List.length
                    |> Expect.equal 0
        ]



-- The moderate-anemia line of the Medical Diagnosis pane. It lists the
-- reinforce adherence answers when the record holds them, and Iron and Folic
-- acid otherwise.


renderAnemia : PrenatalDiagnosis -> List MedicationDistributionSign -> Maybe (List ReinforceTreatmentSign) -> Query.Single msg
renderAnemia diagnosis distributionSigns reinforceSigns =
    let
        measurements =
            { emptyPrenatalMeasurements
                | medicationDistribution =
                    TestFixtures.wrapMeasurement (Date.fromCalendarDate 2026 Oct 1)
                        { distributionSigns = EverySet.fromList distributionSigns
                        , nonAdministrationSigns = EverySet.empty
                        , recommendedTreatmentSigns = Nothing
                        , avoidingGuidanceReason = Nothing
                        , reinforceTreatmentSigns = Maybe.map EverySet.fromList reinforceSigns
                        }
            }
    in
    viewTreatmentForDiagnosis English
        (Date.fromCalendarDate 2026 Oct 1)
        measurements
        (EverySet.singleton diagnosis)
        diagnosis
        |> Html.div []
        |> Query.fromHtml


adherenceAnswer : MedicationDistributionSign -> String -> String
adherenceAnswer medication answer =
    reinforceAdherenceQuestion English (Translate.MedicationDistributionSign medication) ++ ": " ++ answer


repeatTestAnswer : String -> String
repeatTestAnswer answer =
    translate English Translate.RepeatHemoglobinTestQuestion ++ ": " ++ answer


noTreatmentRecorded : String
noTreatmentRecorded =
    String.toLower (translate English Translate.NoTreatmentRecorded)


moderateAnemiaTreatmentTest : Test
moderateAnemiaTreatmentTest =
    describe "moderate anemia treatment"
        [ test "all reinforce answers Yes are listed" <|
            \_ ->
                renderAnemia DiagnosisModerateAnemiaInitialPhase
                    []
                    (Just [ ReinforceSignFefol, ReinforceSignMMS, ReinforceSignRepeatHemoglobinTest ])
                    |> Expect.all
                        [ Query.has [ text (adherenceAnswer Fefol "Yes") ]
                        , Query.has [ text (adherenceAnswer MMS "Yes") ]
                        , Query.has [ text (repeatTestAnswer "Yes") ]
                        , Query.hasNot [ text noTreatmentRecorded ]
                        ]
        , test "a question left out of the set reads No" <|
            \_ ->
                renderAnemia DiagnosisModerateAnemiaInitialPhase [] (Just [ ReinforceSignMMS ])
                    |> Expect.all
                        [ Query.has [ text (adherenceAnswer Fefol "No") ]
                        , Query.has [ text (adherenceAnswer MMS "Yes") ]
                        , Query.has [ text (repeatTestAnswer "No") ]
                        ]
        , test "all answers No are listed, not no treatment recorded" <|
            \_ ->
                renderAnemia DiagnosisModerateAnemiaInitialPhase [] (Just [ NoReinforceTreatmentSigns ])
                    |> Expect.all
                        [ Query.has [ text (adherenceAnswer Fefol "No") ]
                        , Query.has [ text (adherenceAnswer MMS "No") ]
                        , Query.has [ text (repeatTestAnswer "No") ]
                        , Query.hasNot [ text noTreatmentRecorded ]
                        ]
        , test "the recurrent phase lists the same answers" <|
            \_ ->
                renderAnemia DiagnosisModerateAnemiaRecurrentPhase [] (Just [ ReinforceSignFefol, ReinforceSignRepeatHemoglobinTest ])
                    |> Expect.all
                        [ Query.has [ text (adherenceAnswer Fefol "Yes") ]
                        , Query.has [ text (adherenceAnswer MMS "No") ]
                        , Query.has [ text (repeatTestAnswer "Yes") ]
                        ]
        , test "an older record lists Iron and Folic acid" <|
            \_ ->
                renderAnemia DiagnosisModerateAnemiaInitialPhase [ Iron, FolicAcid ] Nothing
                    |> Expect.all
                        [ Query.has [ text (translate English Translate.TreatedWith ++ " " ++ translate English (Translate.MedicationDistributionSign Iron)) ]
                        , Query.has [ text (translate English Translate.TreatedWith ++ " " ++ translate English (Translate.MedicationDistributionSign FolicAcid)) ]
                        , Query.hasNot [ text (translate English Translate.ReinforceAdherenceQuestion) ]
                        ]
        ]



-- The Medication History pane: the date each medicine was received in this
-- pregnancy, "--" (Nothing) when there is none. The report is opened at
-- today's nurse visit on `reportDate`, unless a test says it is a CHW visit.
-- Mebendazole can be handed over in two places, the Medication activity or
-- Next Steps medication distribution, and either counts as given. The woman
-- saying in Treatment Review that she received it elsewhere gives no date.
-- Earlier visits are a number of weeks before `reportDate`, and everything
-- recorded at a visit is recorded on the day it started unless a test says
-- otherwise.


reportDate : NominalDate
reportDate =
    Date.fromCalendarDate 2026 Oct 1


weeksBefore : Int -> NominalDate
weeksBefore weeks =
    Date.add Date.Weeks -weeks reportDate


{-| Something recorded on the given day at a visit.
-}
type alias Record =
    NominalDate -> PrenatalMeasurements -> PrenatalMeasurements


recordAll : NominalDate -> List Record -> PrenatalMeasurements
recordAll date =
    List.foldl (\record -> record date) emptyPrenatalMeasurements


{-| Today's visit, at 30 weeks of pregnancy, after the given earlier nurse
visits, with the given records made today.
-}
todaysVisit : List PreviousEncounterData -> List Record -> AssembledData
todaysVisit earlierVisits records =
    let
        lmpDate =
            Date.add Date.Weeks -30 reportDate
    in
    { id = toEntityUuid "visit"
    , encounter = emptyPrenatalEncounter (toEntityUuid "pregnancy") reportDate NurseEncounter Nothing
    , participant = TestFixtures.testParticipant lmpDate AntenatalEncounter
    , person = TestFixtures.testPerson
    , measurements = recordAll reportDate records
    , nursePreviousEncountersData = earlierVisits
    , chwPreviousMeasurementsWithDates = []
    , globalLmpDate = Just lmpDate
    , globalObstetricHistory = Nothing
    , vaccinationHistory = AssocList.empty
    , vaccinationProgress = AssocList.empty
    }


{-| An earlier nurse visit, started `weeksAgo` weeks before `reportDate`,
with the given records made on that day.
-}
earlierVisit : Int -> List Record -> PreviousEncounterData
earlierVisit weeksAgo =
    visitOn (weeksBefore weeksAgo)


{-| An earlier nurse visit started on `date`, with the given records made on
that day.
-}
visitOn : NominalDate -> List Record -> PreviousEncounterData
visitOn date records =
    { startDate = date
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , measurements = recordAll date records
    }


{-| The Medication activity task of the given row, answered with `note`:
`AdministeredToday` when it was handed over, a reason when it was not.
-}
inMedicationActivity : MedicationDistributionSign -> AdministrationNote -> Record
inMedicationActivity row note date measurements =
    let
        measurement =
            TestFixtures.wrapMeasurement date note
    in
    case row of
        Calcium ->
            { measurements | calcium = measurement }

        Fefol ->
            { measurements | fefol = measurement }

        FolicAcid ->
            { measurements | folate = measurement }

        Iron ->
            { measurements | iron = measurement }

        Mebendezole ->
            { measurements | mebendazole = measurement }

        MMS ->
            { measurements | mms = measurement }

        _ ->
            measurements


{-| Next Steps medication distribution, with the given medicines and the
reasons recorded for those not handed over.
-}
nextStepsDistribution : List MedicationDistributionSign -> List MedicationNonAdministrationSign -> Record
nextStepsDistribution distributed notDistributed date measurements =
    { measurements
        | medicationDistribution =
            TestFixtures.wrapMeasurement date
                { distributionSigns = EverySet.fromList distributed
                , nonAdministrationSigns = EverySet.fromList notDistributed
                , recommendedTreatmentSigns = Nothing
                , avoidingGuidanceReason = Nothing
                , reinforceTreatmentSigns = Nothing
                }
    }


{-| Next Steps medication distribution handed over the given medicines.
-}
handedOverInNextSteps : List MedicationDistributionSign -> Record
handedOverInNextSteps distributed =
    nextStepsDistribution distributed []


{-| Treatment Review: what the woman says she received before this visit.
-}
reportedInTreatmentReview : List MedicationSign -> Record
reportedInTreatmentReview signs date measurements =
    { measurements
        | medication =
            TestFixtures.wrapMeasurement date
                { signs = Just (EverySet.fromList signs)
                , hivTreatment = Nothing
                , hypertensionTreatment = Nothing
                , malariaTreatment = Nothing
                , anemiaTreatment = Nothing
                , syphilisTreatment = Nothing
                }
    }


{-| The date the Mebendazole row of a nurse's report shows.
-}
mebendazoleDate : AssembledData -> Maybe NominalDate
mebendazoleDate assembled =
    resolveMedicationHistoryDate False assembled Mebendezole


otherRows : List ( String, MedicationDistributionSign )
otherRows =
    [ ( "Calcium", Calcium )
    , ( "Fefol", Fefol )
    , ( "Folic acid", FolicAcid )
    , ( "Iron", Iron )
    , ( "MMS", MMS )
    ]


medicationHistoryTest : Test
medicationHistoryTest =
    describe "Medication History"
        [ describe "Mebendazole given in the Medication activity of a nurse visit shows that visit's date, as today"
            [ test "given at an earlier visit" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ inMedicationActivity Mebendezole AdministeredToday ] ] []
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            , test "given at today's visit" <|
                \_ ->
                    todaysVisit [] [ inMedicationActivity Mebendezole AdministeredToday ]
                        |> mebendazoleDate
                        |> Expect.equal (Just reportDate)
            ]
        , describe "Mebendazole handed over in Next Steps medication distribution shows the date it was handed over"
            [ -- The defect as reported: given from Next Steps at the visit
              -- the report is opened from.
              test "handed over at today's visit" <|
                \_ ->
                    todaysVisit [] [ handedOverInNextSteps [ Mebendezole ] ]
                        |> mebendazoleDate
                        |> Expect.equal (Just reportDate)
            , test "handed over at an earlier visit" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ] ] []
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            , test "handed over together with other medicines" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Iron, FolicAcid, Mebendezole ] ] ] []
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            , -- The report opened at a CHW visit looks at the earlier nurse
              -- visits only; a Next Steps hand-over at one of them counts.
              test "handed over at an earlier nurse visit, report opened at a CHW visit" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ] ] []
                        |> (\assembled -> resolveMedicationHistoryDate True assembled Mebendezole)
                        |> Expect.equal (Just (weeksBefore 4))
            , -- The hand-over was recorded on the day after the visit
              -- started. The criterion names the hand-over date.
              test "the hand-over date when it differs from the day the visit started" <|
                \_ ->
                    let
                        visit =
                            earlierVisit 4 []

                        handedOverOn =
                            Date.add Date.Days 1 visit.startDate
                    in
                    todaysVisit
                        [ { visit | measurements = handedOverInNextSteps [ Mebendezole ] handedOverOn visit.measurements } ]
                        []
                        |> mebendazoleDate
                        |> Expect.equal (Just handedOverOn)
            ]
        , describe "When Mebendazole was given at more than one visit, by either route, the most recent date is shown"
            [ test "Medication activity first, Next Steps later" <|
                \_ ->
                    todaysVisit
                        [ earlierVisit 8 [ inMedicationActivity Mebendezole AdministeredToday ]
                        , earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ]
                        ]
                        []
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            , test "Next Steps first, Medication activity later" <|
                \_ ->
                    todaysVisit
                        [ earlierVisit 8 [ handedOverInNextSteps [ Mebendezole ] ]
                        , earlierVisit 4 [ inMedicationActivity Mebendezole AdministeredToday ]
                        ]
                        []
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            , test "Next Steps at an earlier visit and again today" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ] ]
                        [ handedOverInNextSteps [ Mebendezole ] ]
                        |> mebendazoleDate
                        |> Expect.equal (Just reportDate)
            , test "Medication activity at an earlier visit, Next Steps today" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ inMedicationActivity Mebendezole AdministeredToday ] ]
                        [ handedOverInNextSteps [ Mebendezole ] ]
                        |> mebendazoleDate
                        |> Expect.equal (Just reportDate)
            , -- The earlier visits are not listed in date order.
              test "earlier visits listed newest first" <|
                \_ ->
                    todaysVisit
                        [ earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ]
                        , earlierVisit 8 [ inMedicationActivity Mebendezole AdministeredToday ]
                        ]
                        []
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            ]
        , describe "Mebendazole the woman only reported in Treatment Review, as received elsewhere, shows --"
            [ test "reported at today's visit" <|
                \_ ->
                    todaysVisit [] [ reportedInTreatmentReview [ Mebendazole ] ]
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            , test "reported at an earlier visit" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ reportedInTreatmentReview [ Mebendazole ] ] ] []
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            , -- The other Treatment Review answer that stops Mebendazole
              -- being offered.
              test "a deworming pill reported" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ reportedInTreatmentReview [ DewormingPill ] ] ] []
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            , -- A later report does not replace the date of an earlier
              -- hand-over.
              test "reported today after a Next Steps hand-over at an earlier visit" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ] ]
                        [ reportedInTreatmentReview [ Mebendazole ] ]
                        |> mebendazoleDate
                        |> Expect.equal (Just (weeksBefore 4))
            ]
        , describe "When Mebendazole was never given, the row shows --"
            [ test "nothing recorded in the pregnancy" <|
                \_ ->
                    todaysVisit [] []
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            , test "the Medication activity recorded it was not given" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ inMedicationActivity Mebendezole NonAdministrationPatientDeclined ] ] []
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            , test "Next Steps recorded it was not handed over, out of stock" <|
                \_ ->
                    todaysVisit
                        [ earlierVisit 4
                            [ nextStepsDistribution [ NoMedicationDistributionSigns ]
                                [ MedicationMebendezole NonAdministrationLackOfStock ]
                            ]
                        ]
                        []
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            , test "Next Steps handed over other medicines only" <|
                \_ ->
                    todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Iron, FolicAcid ] ] ] []
                        |> mebendazoleDate
                        |> Expect.equal Nothing
            ]
        , describe "The other medication rows are unchanged" <|
            List.concatMap
                (\( name, row ) ->
                    let
                        rowDate assembled =
                            resolveMedicationHistoryDate False assembled row
                    in
                    [ test (name ++ ": given in the Medication activity at two visits shows the later one") <|
                        \_ ->
                            todaysVisit
                                [ earlierVisit 8 [ inMedicationActivity row AdministeredToday ]
                                , earlierVisit 4 [ inMedicationActivity row AdministeredToday ]
                                ]
                                []
                                |> rowDate
                                |> Expect.equal (Just (weeksBefore 4))
                    , test (name ++ ": given in the Medication activity today shows today") <|
                        \_ ->
                            todaysVisit [] [ inMedicationActivity row AdministeredToday ]
                                |> rowDate
                                |> Expect.equal (Just reportDate)
                    , test (name ++ ": not given in the Medication activity shows --") <|
                        \_ ->
                            todaysVisit [ earlierVisit 4 [ inMedicationActivity row NonAdministrationLackOfStock ] ] []
                                |> rowDate
                                |> Expect.equal Nothing
                    , test (name ++ ": Mebendazole handed over in Next Steps does not date it") <|
                        \_ ->
                            todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ Mebendezole ] ] ]
                                [ handedOverInNextSteps [ Mebendezole ] ]
                                |> rowDate
                                |> Expect.equal Nothing
                    , -- Taken literally, "unchanged": a Next Steps hand-over
                      -- of this medicine still does not date its row.
                      test (name ++ ": handed over in Next Steps only shows --, as today") <|
                        \_ ->
                            todaysVisit [ earlierVisit 4 [ handedOverInNextSteps [ row ] ] ]
                                [ handedOverInNextSteps [ row ] ]
                                |> rowDate
                                |> Expect.equal Nothing
                    ]
                )
                otherRows
        ]



-- The antenatal progress report lists, for each diagnosis made at another
-- facility, the medicines the Outside Care record gives for it. A record whose
-- "given medicine" answer is No has no treatment to show, even when it still
-- lists medicines: an earlier release kept the medicines of a Yes changed to
-- No. Each scenario renders the diagnosis line the report draws from what
-- outsideCareMedicationsForReport gives for the stored record.


{-| A stored Outside Care record: seen at another facility, with the given
diagnoses, "given medicine" answered by the flag, and the medicines listed.
-}
outsideCareRecord : Bool -> List PrenatalDiagnosis -> Maybe (List OutsideCareMedication) -> OutsideCareValue PrenatalDiagnosis
outsideCareRecord givenMedicine diagnoses medications =
    { signs =
        EverySet.fromList
            ([ SeenAtAnotherFacility, GivenNewDiagnoses ]
                ++ (if givenMedicine then
                        [ GivenMedicine ]

                    else
                        []
                   )
            )
    , diagnoses = Just (EverySet.fromList diagnoses)
    , medications = Maybe.map EverySet.fromList medications
    }


{-| The report's line for the diagnosis, drawn from the stored record.
-}
reportLine : PrenatalDiagnosis -> OutsideCareValue PrenatalDiagnosis -> Query.Single msg
reportLine diagnosis value =
    renderStored diagnosis (outsideCareMedicationsForReport value)


{-| Each illness with a medicine question, with one of its medicines.
-}
illnessesWithMedicine : List ( PrenatalDiagnosis, OutsideCareMedication )
illnessesWithMedicine =
    [ ( DiagnosisMalariaInitialPhase, OutsideCareMedicationCoartem )
    , ( DiagnosisChronicHypertensionImmediate, OutsideCareMedicationMethyldopa2 )
    , ( DiagnosisSyphilisRecurrentPhase, OutsideCareMedicationPenecilin1 )
    , ( DiagnosisModerateAnemiaRecurrentPhase, OutsideCareMedicationIron1 )
    , ( DiagnosisHIVInitialPhase, OutsideCareMedicationTDF3TC )
    ]


outsideCareGivenNoMedicineTest : Test
outsideCareGivenNoMedicineTest =
    describe "The antenatal progress report shows no outside-care treatment for a record whose \"given medicine\" answer is \"No\", including records already saved that way with medicines." <|
        List.map
            (\( diagnosis, medication ) ->
                test (diagnosisForTest diagnosis ++ ": record says given no medicine but still lists a medicine for it: the line names no treatment") <|
                    \_ ->
                        outsideCareRecord False (List.map Tuple.first illnessesWithMedicine) (Just (List.map Tuple.second illnessesWithMedicine))
                            |> reportLine diagnosis
                            |> Expect.all
                                [ Query.hasNot [ text "treated with" ]
                                , Query.hasNot [ text (label medication) ]
                                ]
            )
            illnessesWithMedicine
            ++ [ test "malaria: record says given no medicine, as saved now with no medicine: no treatment" <|
                    \_ ->
                        outsideCareRecord False [ DiagnosisMalariaInitialPhase ] (Just [ NoOutsideCareMedications ])
                            |> reportLine DiagnosisMalariaInitialPhase
                            |> Query.hasNot [ text "treated with" ]
               , test "malaria: record says given no medicine, with no medicines set at all: no treatment" <|
                    \_ ->
                        outsideCareRecord False [ DiagnosisMalariaInitialPhase ] Nothing
                            |> reportLine DiagnosisMalariaInitialPhase
                            |> Query.hasNot [ text "treated with" ]
               , test "guard: malaria, record says given medicine, with Coartem: the line reads treated with Coartem" <|
                    \_ ->
                        outsideCareRecord True [ DiagnosisMalariaInitialPhase ] (Just [ OutsideCareMedicationCoartem ])
                            |> reportLine DiagnosisMalariaInitialPhase
                            |> Query.has [ text (treatedWith OutsideCareMedicationCoartem) ]
               , test "guard: HIV, record says given medicine, with None of these for HIV: the line reads no treatment administered" <|
                    \_ ->
                        outsideCareRecord True [ DiagnosisHIVInitialPhase ] (Just [ NoOutsideCareMedicationForHIV ])
                            |> reportLine DiagnosisHIVInitialPhase
                            |> Query.has [ text noTreatment ]
               ]


diagnosisForTest : PrenatalDiagnosis -> String
diagnosisForTest diagnosis =
    case diagnosis of
        DiagnosisChronicHypertensionImmediate ->
            "chronic hypertension"

        DiagnosisHIVInitialPhase ->
            "HIV"

        DiagnosisMalariaInitialPhase ->
            "malaria"

        DiagnosisModerateAnemiaRecurrentPhase ->
            "moderate anemia"

        DiagnosisSyphilisRecurrentPhase ->
            "syphilis"

        _ ->
            "another diagnosis"



-- The weight gain chart of the antenatal progress report draws the expected
-- gain line of the woman's nutrition group. With Healthy Start the groups are
-- severely undernourished (PrePregnancyUnderWeight) and not severely
-- undernourished (PrePregnancyNormal). The woman is 150 cm tall unless a test
-- says otherwise, so her BMI is her weight divided by 2.25: 36 kg is BMI 16,
-- 39.3 kg is 17.47, 39.375 kg is exactly 17.5, 45 kg is 20, 63 kg is 28 and
-- 72 kg is 32. Her booking is her first ANC visit: a nurse visit 20 weeks
-- before the report, where she reports her pre-pregnancy weight on the LMP form
-- and has her Nutrition Assessment. She is weighed again at a visit 10 weeks
-- before the report and at today's visit, the one the report is opened from.
-- In the "booked today" scenarios today's visit is her booking.


{-| The Nutrition Assessment: height in cm, weight in kg, MUAC in cm.
-}
measured : Float -> Float -> Float -> Record
measured height weight muac date measurements =
    { measurements
        | nutrition =
            TestFixtures.wrapMeasurement date
                { height = HeightInCm height
                , weight = WeightInKg weight
                , muac = MuacInCm muac
                }
    }


{-| The Nutrition Assessment of a 150 cm tall woman: weight in kg, MUAC in cm.
-}
weighed : ( Float, Float ) -> Record
weighed ( weight, muac ) =
    measured 150 weight muac


{-| The LMP form, with the pre-pregnancy weight the woman reported; `Nothing`
is the stored shape for "she does not know it".
-}
reportedPrePregnancyWeight : Maybe Float -> Record
reportedPrePregnancyWeight weight date measurements =
    { measurements
        | lastMenstrualPeriod =
            TestFixtures.wrapMeasurement date
                { date = Date.add Date.Weeks -30 reportDate
                , prePregnancyWeight = Maybe.map WeightInKg weight
                , confident = True
                , notConfidentReason = Nothing
                , lateFirstVisitReason = Nothing
                , confirmation = True
                }
    }


{-| Booked 20 weeks ago with the reported pre-pregnancy weight and the booking
weight and MUAC, then weighed 10 weeks ago and today with the later ones.
-}
bookedEarlier : Maybe Float -> ( Float, Float ) -> ( Float, Float ) -> AssembledData
bookedEarlier prePregnancyWeight booking later =
    todaysVisit
        [ earlierVisit 20 [ reportedPrePregnancyWeight prePregnancyWeight, weighed booking ]
        , earlierVisit 10 [ weighed later ]
        ]
        [ weighed later ]


{-| Booked at today's visit, the one the report is opened from.
-}
bookedToday : Maybe Float -> ( Float, Float ) -> AssembledData
bookedToday prePregnancyWeight booking =
    todaysVisit [] [ reportedPrePregnancyWeight prePregnancyWeight, weighed booking ]


healthyStartLine : AssembledData -> Maybe PrePregnancyClassification
healthyStartLine =
    weightGainChartClassification ZScore.Model.emptyModel True


lineWithoutHealthyStart : AssembledData -> Maybe PrePregnancyClassification
lineWithoutHealthyStart =
    weightGainChartClassification ZScore.Model.emptyModel False


weightGainChartTest : Test
weightGainChartTest =
    describe "Progress report weight gain chart"
        [ describe "With Healthy Start on, the progress report's weight gain chart uses the woman's nutrition status at booking: the BMI from the weight and height measured at her first ANC visit, and her MUAC there."
            [ test "booking BMI under 17.5, the reported weight and the later weighings over it: severely undernourished" <|
                \_ ->
                    bookedEarlier (Just 45) ( 36, 23 ) ( 45, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "booking BMI 17.5 or more, the reported weight and the later weighings under it: not severely undernourished" <|
                \_ ->
                    bookedEarlier (Just 36) ( 45, 23 ) ( 36, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyNormal)
            , -- The booking weight is the only weight she has; the reported
              -- one is not known.
              test "pre-pregnancy weight not known, booking BMI under 17.5, later weighings over it: severely undernourished" <|
                \_ ->
                    bookedEarlier Nothing ( 36, 23 ) ( 45, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "booking MUAC 21 cm or more, a later MUAC under 21 cm: not severely undernourished" <|
                \_ ->
                    bookedEarlier (Just 45) ( 45, 23 ) ( 45, 20 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyNormal)
            , -- Measured 150 cm and 40 kg at booking (BMI 17.78), and 155 cm
              -- at the later visits (40 kg would be BMI 16.65 there). The
              -- criterion names the height measured at her first ANC visit.
              test "the height measured at booking sets the BMI, not a later height" <|
                \_ ->
                    todaysVisit
                        [ earlierVisit 20 [ reportedPrePregnancyWeight (Just 40), measured 150 40 23 ]
                        , earlierVisit 10 [ measured 155 41 23 ]
                        ]
                        [ measured 155 42 23 ]
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyNormal)
            , -- No Nutrition Assessment yet: there is no booking status to
              -- set the line.
              test "nothing measured yet, only the pre-pregnancy weight reported: no line" <|
                \_ ->
                    todaysVisit [] [ reportedPrePregnancyWeight (Just 45) ]
                        |> healthyStartLine
                        |> Expect.equal Nothing
            ]
        , describe "A woman whose reported pre-pregnancy weight gives a BMI of 17.5 or more, but whose booking weight gives a BMI under 17.5, is shown the severely undernourished expected-gain line."
            [ test "reported BMI 20, booking BMI 16, booking MUAC 23 cm" <|
                \_ ->
                    bookedEarlier (Just 45) ( 36, 23 ) ( 36, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "reported BMI exactly 17.5, booking BMI 17.47, booking MUAC 23 cm" <|
                \_ ->
                    bookedEarlier (Just 39.375) ( 39.3, 23 ) ( 39.3, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "booked today: reported BMI 20, booking BMI 16, booking MUAC 23 cm" <|
                \_ ->
                    bookedToday (Just 45) ( 36, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            ]
        , describe "A woman whose reported pre-pregnancy weight gives a BMI under 17.5, but whose booking BMI is 17.5 or more and booking MUAC 21 cm or more, is shown the not severely undernourished line."
            [ test "reported BMI 16, booking BMI 20, booking MUAC 23 cm" <|
                \_ ->
                    bookedEarlier (Just 36) ( 45, 23 ) ( 45, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyNormal)
            , test "reported BMI 16, booking BMI exactly 17.5, booking MUAC exactly 21 cm" <|
                \_ ->
                    bookedEarlier (Just 36) ( 39.375, 21 ) ( 39.375, 21 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyNormal)
            , test "booked today: reported BMI 16, booking BMI 20, booking MUAC 23 cm" <|
                \_ ->
                    bookedToday (Just 36) ( 45, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyNormal)
            ]
        , describe "A booking MUAC under 21 cm gives the severely undernourished line, whatever her weights."
            [ test "reported BMI 20, booking BMI 20, booking MUAC 20 cm" <|
                \_ ->
                    bookedEarlier (Just 45) ( 45, 20 ) ( 45, 20 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "reported BMI 16, booking BMI 20, booking MUAC 20.9 cm" <|
                \_ ->
                    bookedEarlier (Just 36) ( 45, 20.9 ) ( 45, 20.9 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "pre-pregnancy weight not known, booking BMI 28, booking MUAC 20 cm" <|
                \_ ->
                    bookedEarlier Nothing ( 63, 20 ) ( 63, 20 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "booking MUAC 20 cm, later MUAC 23 cm, every BMI 20" <|
                \_ ->
                    bookedEarlier (Just 45) ( 45, 20 ) ( 45, 23 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "booked today: reported BMI 20, booking BMI 20, booking MUAC 20 cm" <|
                \_ ->
                    bookedToday (Just 45) ( 45, 20 )
                        |> healthyStartLine
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            ]
        , describe "Without Healthy Start, the chart does not change: its status and line still come from the reported pre-pregnancy weight."
            [ test "reported BMI 20, booking BMI 16: normal" <|
                \_ ->
                    bookedEarlier (Just 45) ( 36, 23 ) ( 36, 23 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyNormal)
            , test "reported BMI 16, booking BMI 20: underweight" <|
                \_ ->
                    bookedEarlier (Just 36) ( 45, 23 ) ( 45, 23 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            , test "reported BMI 28, booking BMI 20: overweight" <|
                \_ ->
                    bookedEarlier (Just 63) ( 45, 23 ) ( 45, 23 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyOverweight)
            , test "reported BMI 32, booking BMI 20: obesity" <|
                \_ ->
                    bookedEarlier (Just 72) ( 45, 23 ) ( 45, 23 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyObesity)
            , test "booking MUAC 19 cm has no say: reported BMI 20, normal" <|
                \_ ->
                    bookedEarlier (Just 45) ( 45, 19 ) ( 45, 19 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyNormal)
            , test "booked today: reported BMI 20, booking BMI 16: normal" <|
                \_ ->
                    bookedToday (Just 45) ( 36, 23 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyNormal)
            , -- With no reported weight the first Nutrition Assessment weight
              -- stands in for it, as it does today.
              test "pre-pregnancy weight not known: the first weighing stands in, BMI 16: underweight" <|
                \_ ->
                    bookedEarlier Nothing ( 36, 23 ) ( 45, 23 )
                        |> lineWithoutHealthyStart
                        |> Expect.equal (Just PrePregnancyUnderWeight)
            ]
        ]



-- What the weight gain chart plots, and the gains the table under it shows.
-- The scenarios reuse the ones above: LMP 30 weeks before the report, so the
-- booking visit 20 weeks before the report is day 70 of the pregnancy, the
-- visit 10 weeks before is day 140 and today's visit is day 210. The chart is
-- given the nurse visits the way the progress report builds them, oldest
-- first, today's visit last. Each point is (days since LMP, gain in kg); the
-- table's gain at a visit is that visit's weight minus `baselineWeight`.
-- `lineStartDays` is the day since LMP where the expected-gain line is 0 kg.
-- The rates the line rises by and the red/green colouring of the points are
-- drawn outside these functions.


chartVisits : AssembledData -> List ( NominalDate, PrenatalMeasurements )
chartVisits assembled =
    generateAllNurseEncountersData False assembled
        |> List.map (\data -> ( data.startDate, data.measurements ))


healthyStartChart : AssembledData -> Maybe WeightGainChartData
healthyStartChart assembled =
    weightGainChartData True assembled (chartVisits assembled)


chartWithoutHealthyStart : AssembledData -> Maybe WeightGainChartData
chartWithoutHealthyStart assembled =
    weightGainChartData False assembled (chartVisits assembled)


{-| Reported 36 kg, booked 20 weeks ago at 45 kg, then weighed 48 kg 10 weeks
ago and 50.5 kg today.
-}
reportedUnderBookingWeight : AssembledData
reportedUnderBookingWeight =
    todaysVisit
        [ earlierVisit 20 [ reportedPrePregnancyWeight (Just 36), weighed ( 45, 23 ) ]
        , earlierVisit 10 [ weighed ( 48, 23 ) ]
        ]
        [ weighed ( 50.5, 23 ) ]


weightGainChartDataTest : Test
weightGainChartDataTest =
    describe "Progress report weight gain chart: points, table gains and line start"
        [ describe "With Healthy Start on, each visit's gain, on the chart and in the table, is her weight at that visit minus her booking weight. The booking visit shows 0 kg."
            [ test "reported 36 kg, booking 45 kg, then 48 kg and 50.5 kg: the chart's gains are 0, 3 and 5.5 kg" <|
                \_ ->
                    healthyStartChart reportedUnderBookingWeight
                        |> Maybe.map .points
                        |> Expect.equal (Just [ ( 70, 0 ), ( 140, 3 ), ( 210, 5.5 ) ])
            , test "reported 36 kg, booking 45 kg: the table's gains are measured from 45 kg" <|
                \_ ->
                    healthyStartChart reportedUnderBookingWeight
                        |> Maybe.map .baselineWeight
                        |> Expect.equal (Just 45)
            , -- The reported weight is over the booking weight, which put the
              -- booking point below 0 kg, off the chart.
              test "reported 45 kg, booking 36 kg, then 40.5 kg: the booking visit is at 0 kg, not below it" <|
                \_ ->
                    bookedEarlier (Just 45) ( 36, 23 ) ( 40.5, 23 )
                        |> healthyStartChart
                        |> Maybe.map (\data -> ( data.baselineWeight, data.points ))
                        |> Expect.equal (Just ( 36, [ ( 70, 0 ), ( 140, 4.5 ), ( 210, 4.5 ) ] ))
            , test "booked today, reported 36 kg, booking 45 kg: today's visit is the only point, at 0 kg" <|
                \_ ->
                    bookedToday (Just 36) ( 45, 23 )
                        |> healthyStartChart
                        |> Maybe.map (\data -> ( data.baselineWeight, data.points ))
                        |> Expect.equal (Just ( 45, [ ( 210, 0 ) ] ))
            , -- The visit 10 weeks ago had no Nutrition Assessment: no weight,
              -- so no gain to plot for it.
              test "a visit with no Nutrition Assessment has no point; the others are measured from the booking weight" <|
                \_ ->
                    todaysVisit
                        [ earlierVisit 20 [ reportedPrePregnancyWeight (Just 36), weighed ( 45, 23 ) ]
                        , earlierVisit 10 []
                        ]
                        [ weighed ( 48, 23 ) ]
                        |> healthyStartChart
                        |> Maybe.map .points
                        |> Expect.equal (Just [ ( 70, 0 ), ( 210, 3 ) ])
            ]
        , describe "With Healthy Start on, the expected-gain line starts at 0 kg in the week of her booking visit."
            [ test "booked at 10 weeks: the line starts on day 70" <|
                \_ ->
                    healthyStartChart reportedUnderBookingWeight
                        |> Maybe.map .lineStartDays
                        |> Expect.equal (Just 70)
            , test "pre-pregnancy weight not known, booked at 10 weeks: the line starts on day 70" <|
                \_ ->
                    bookedEarlier Nothing ( 45, 23 ) ( 48, 23 )
                        |> healthyStartChart
                        |> Maybe.map .lineStartDays
                        |> Expect.equal (Just 70)
            , test "booked today, at 30 weeks: the line starts on day 210" <|
                \_ ->
                    bookedToday (Just 36) ( 45, 23 )
                        |> healthyStartChart
                        |> Maybe.map .lineStartDays
                        |> Expect.equal (Just 210)
            , -- Booked on day 73, in week 10 (days 70 to 76). Either the
              -- booking day or the first day of its week is within the
              -- criterion; a later day, or LMP, is not.
              test "booked at 10 weeks and 3 days: the line starts in that week, on day 70 to 73" <|
                \_ ->
                    todaysVisit
                        [ visitOn (Date.add Date.Days 3 (weeksBefore 20)) [ reportedPrePregnancyWeight (Just 36), weighed ( 45, 23 ) ]
                        , earlierVisit 10 [ weighed ( 48, 23 ) ]
                        ]
                        [ weighed ( 50.5, 23 ) ]
                        |> healthyStartChart
                        |> Maybe.map .lineStartDays
                        |> Maybe.withDefault -1
                        |> Expect.all [ Expect.atLeast 70, Expect.atMost 73 ]
            , -- The rates are drawn outside the chart data; this pins the
              -- values the drawing is given, in kg a day.
              test "from there it rises 23.5 g a day for any part before 13 weeks, then 73 g a day (severely undernourished at booking) or 60 g a day" <|
                \_ ->
                    [ PrePregnancyUnderWeight, PrePregnancyNormal ]
                        |> List.map weightGainStandardsByPrePregnancyClassificationHealthyStart
                        |> Expect.equal [ ( 0.0235, 0.073 ), ( 0.0235, 0.06 ) ]
            ]
        , describe "With Healthy Start on, the reported pre-pregnancy weight plays no part: the chart shows when none was reported, and its points do not change with it."
            [ test "no pre-pregnancy weight reported: the chart shows, measured from the booking weight" <|
                \_ ->
                    bookedEarlier Nothing ( 45, 23 ) ( 48, 23 )
                        |> healthyStartChart
                        |> Maybe.map (\data -> ( data.baselineWeight, data.points ))
                        |> Expect.equal (Just ( 45, [ ( 70, 0 ), ( 140, 3 ), ( 210, 3 ) ] ))
            , test "the chart is the same whether she reported 36 kg, 45 kg, 60 kg or nothing" <|
                \_ ->
                    [ Just 36, Just 45, Just 60, Nothing ]
                        |> List.map (\reported -> bookedEarlier reported ( 45, 23 ) ( 48, 23 ) |> healthyStartChart |> Maybe.map (\data -> ( data.baselineWeight, data.points )))
                        |> Expect.equal (List.repeat 4 (Just ( 45, [ ( 70, 0 ), ( 140, 3 ), ( 210, 3 ) ] )))
            , test "booked today: the chart is the same whether she reported 36 kg or nothing" <|
                \_ ->
                    [ Just 36, Nothing ]
                        |> List.map (\reported -> bookedToday reported ( 45, 23 ) |> healthyStartChart |> Maybe.map (\data -> ( data.baselineWeight, data.points )))
                        |> Expect.equal (List.repeat 2 (Just ( 45, [ ( 210, 0 ) ] )))
            ]
        , describe "Without Healthy Start, the chart and the table do not change: the gains still come from the reported pre-pregnancy weight, with the line starting at LMP."
            [ test "reported 45 kg, booking 36 kg: gains from 45 kg, the booking point at -9 kg, the line from day 0" <|
                \_ ->
                    bookedEarlier (Just 45) ( 36, 23 ) ( 45, 23 )
                        |> chartWithoutHealthyStart
                        |> Expect.equal
                            (Just
                                { baselineWeight = 45
                                , lineStartDays = 0
                                , points = [ ( 70, -9 ), ( 140, 0 ), ( 210, 0 ) ]
                                }
                            )
            , test "reported 36 kg, booking 45 kg: gains from 36 kg, the line from day 0" <|
                \_ ->
                    chartWithoutHealthyStart reportedUnderBookingWeight
                        |> Expect.equal
                            (Just
                                { baselineWeight = 36
                                , lineStartDays = 0
                                , points = [ ( 70, 9 ), ( 140, 12 ), ( 210, 14.5 ) ]
                                }
                            )
            , test "booked today, reported 45 kg, booking 36 kg: gains from 45 kg, the line from day 0" <|
                \_ ->
                    bookedToday (Just 45) ( 36, 23 )
                        |> chartWithoutHealthyStart
                        |> Expect.equal
                            (Just
                                { baselineWeight = 45
                                , lineStartDays = 0
                                , points = [ ( 210, -9 ) ]
                                }
                            )
            , -- With no reported weight the first Nutrition Assessment weight
              -- stands in for it, as it does today.
              test "pre-pregnancy weight not known: gains from the first weighing, the line from day 0" <|
                \_ ->
                    bookedEarlier Nothing ( 36, 23 ) ( 45, 23 )
                        |> chartWithoutHealthyStart
                        |> Expect.equal
                            (Just
                                { baselineWeight = 36
                                , lineStartDays = 0
                                , points = [ ( 70, 0 ), ( 140, 9 ), ( 210, 9 ) ]
                                }
                            )
            , test "pre-pregnancy weight not known and nothing weighed: no chart" <|
                \_ ->
                    todaysVisit [] [ reportedPrePregnancyWeight Nothing ]
                        |> chartWithoutHealthyStart
                        |> Expect.equal Nothing
            ]
        ]



-- The gestational age and the baby icon on the report of a pregnancy that may
-- be over. One pregnancy throughout: LMP on 1 January 2025, so due on 8 October
-- 2025 (day 280). Days are counted from the LMP, and the report is opened on a
-- given day. The day the outcome was entered (`endDate`) is always later than
-- the day the pregnancy ended (`dateConcluded`) unless a test says otherwise.


pregnancyDay : Int -> NominalDate
pregnancyDay days =
    Date.add Date.Days days (Date.fromCalendarDate 2025 Jan 1)


{-| No outcome recorded, registered at 10 weeks, with the due date recorded.
-}
pregnancyWithoutOutcome : IndividualEncounterParticipant
pregnancyWithoutOutcome =
    let
        participant =
            TestFixtures.testParticipant (pregnancyDay 70) AntenatalEncounter
    in
    { participant | eddDate = Just (pregnancyDay 280) }


pregnancyWithOutcome : PregnancyOutcome -> { ended : Int, entered : Int } -> IndividualEncounterParticipant
pregnancyWithOutcome outcome { ended, entered } =
    { pregnancyWithoutOutcome
        | dateConcluded = Just (pregnancyDay ended)
        , endDate = Just (pregnancyDay entered)
        , outcome = Just (Pregnancy outcome)
    }


{-| The report of the given pregnancy. Its last nurse visit was at 32 weeks (day
224), and the visit before it at 30 weeks found the baby lying as given.
-}
reportOf : FetalPresentation -> IndividualEncounterParticipant -> AssembledData
reportOf presentation participant =
    let
        base =
            todaysVisit [ visitOn (pregnancyDay 210) [ babyLying presentation ] ] []
    in
    { base
        | encounter = emptyPrenatalEncounter (toEntityUuid "pregnancy") (pregnancyDay 224) NurseEncounter Nothing
        , participant = participant
        , globalLmpDate = Just (pregnancyDay 0)
    }


babyLying : FetalPresentation -> Record
babyLying presentation date measurements =
    { measurements
        | obstetricalExam =
            TestFixtures.wrapMeasurement date
                { fundalPalpable = True
                , fundalHeight = Nothing
                , fetalPresentation = presentation
                , fetalMovement = True
                , fetalHeartRate = 140
                , cSectionScar = NoScar
                }
    }


headerOn : Int -> AssembledData -> Query.Single Pages.Prenatal.ProgressReport.Model.Msg
headerOn openedOn =
    viewHeaderPane English (pregnancyDay openedOn) Nothing >> Query.fromHtml


headerShows : String -> String -> Query.Single msg -> Expect.Expectation
headerShows line value =
    Query.find [ class line ]
        >> Query.find [ class "value" ]
        >> Query.has [ exactText value ]


progressPaneOn : Int -> Bool -> AssembledData -> Query.Single Pages.Prenatal.ProgressReport.Model.Msg
progressPaneOn openedOn isChw =
    viewPatientProgressPane English (pregnancyDay openedOn) ZScore.Model.emptyModel EverySet.empty isChw Nothing
        >> Query.fromHtml


babyIcon : Query.Single msg -> Query.Single msg
babyIcon =
    Query.find [ attribute (Html.Attributes.src "assets/images/icon-baby-due-date.png") ]


headDown : Query.Single msg -> Expect.Expectation
headDown =
    babyIcon >> Query.has [ class "rotate" ]


headUp : Query.Single msg -> Expect.Expectation
headUp =
    babyIcon >> Query.hasNot [ class "rotate" ]


finishedPregnancyTest : Test
finishedPregnancyTest =
    let
        -- Ended at 39 weeks and 2 days, entered 10 days later.
        endedAtTerm =
            pregnancyWithOutcome OutcomeLiveAtTerm { ended = 275, entered = 285 }

        -- Ended at 30 weeks and 3 days, entered at 40 weeks.
        endedEarly =
            pregnancyWithOutcome OutcomeLivePreTerm { ended = 213, entered = 280 }

        shownPregnancies =
            [ ( "ongoing", 250, pregnancyWithoutOutcome )
            , ( "ended at term", 700, endedAtTerm )
            , ( "ended before term", 700, endedEarly )
            , ( "expired with no recorded outcome", 700, pregnancyWithoutOutcome )
            ]
    in
    describe "Progress report of a pregnancy that may be over"
        [ describe "For a pregnancy with a recorded outcome, the header shows the gestational age on the day the pregnancy ended."
            [ test "ended at 39 weeks and 2 days, opened over a year later: the header shows 39 Weeks, 2 Days" <|
                \_ ->
                    reportOf Cephalic endedAtTerm
                        |> headerOn 700
                        |> headerShows "ega" "39 Weeks, 2 Days"
            , test "opened on the day the outcome was entered, 10 days after the pregnancy ended: the header shows the day it ended" <|
                \_ ->
                    reportOf Cephalic endedAtTerm
                        |> headerOn 285
                        |> headerShows "ega" "39 Weeks, 2 Days"
            , test "opened on the day the pregnancy ended, the outcome entered that day: the header shows that day" <|
                \_ ->
                    pregnancyWithOutcome OutcomeLiveAtTerm { ended = 275, entered = 275 }
                        |> reportOf Cephalic
                        |> headerOn 275
                        |> headerShows "ega" "39 Weeks, 2 Days"
            , -- Ended at 41 weeks and 3 days.
              test "ended after the due date: the header shows the weeks past 40" <|
                \_ ->
                    pregnancyWithOutcome OutcomeLiveAtTerm { ended = 290, entered = 295 }
                        |> reportOf Cephalic
                        |> headerOn 700
                        |> headerShows "ega" "41 Weeks, 3 Days"
            , test "the day counted to is the day the pregnancy ended, whichever day the report is opened" <|
                \_ ->
                    List.map (\openedOn -> gestationalAgeCountedTo (pregnancyDay openedOn) endedAtTerm) [ 285, 371, 373, 700, 2000 ]
                        |> Expect.equal (List.repeat 5 (Just (pregnancyDay 275)))
            , test "the same for every pregnancy outcome" <|
                \_ ->
                    allPregnancyOutcome
                        |> List.map
                            (\outcome ->
                                pregnancyWithOutcome outcome { ended = 100, entered = 120 }
                                    |> gestationalAgeCountedTo (pregnancyDay 700)
                            )
                        |> Expect.equal (List.map (always (Just (pregnancyDay 100))) allPregnancyOutcome)
            , -- The outcome was learnt about long after the pregnancy had
              -- already passed three months over its due date.
              test "outcome entered more than three months past the due date: still the day the pregnancy ended" <|
                \_ ->
                    pregnancyWithOutcome OutcomeLiveAtTerm { ended = 275, entered = 600 }
                        |> gestationalAgeCountedTo (pregnancyDay 700)
                        |> Expect.equal (Just (pregnancyDay 275))
            , test "due date never recorded on the pregnancy: still the day the pregnancy ended" <|
                \_ ->
                    gestationalAgeCountedTo (pregnancyDay 700) { endedAtTerm | eddDate = Nothing }
                        |> Expect.equal (Just (pregnancyDay 275))
            , -- What to show instead is not stated, so this only rules out
              -- that the count goes on after the outcome was entered.
              test "outcome recorded without the day the pregnancy ended: it does not count up to today" <|
                \_ ->
                    gestationalAgeCountedTo (pregnancyDay 700) { endedAtTerm | dateConcluded = Nothing }
                        |> Expect.notEqual (Just (pregnancyDay 700))
            , test "LMP not known: the header shows ----" <|
                \_ ->
                    reportOf Cephalic endedAtTerm
                        |> (\assembled -> { assembled | globalLmpDate = Nothing })
                        |> headerOn 700
                        |> headerShows "ega" "----"
            ]
        , describe "The baby icon is drawn as it was on that day."
            -- The head is drawn down from 36 weeks (day 252) on, unless the
            -- last obstetrical exam found the baby cephalic.
            [ test "breech, ended at 30 weeks and 3 days: head up" <|
                \_ ->
                    reportOf FetalBreech endedEarly
                        |> progressPaneOn 700 False
                        |> headUp
            , test "breech, ended at 30 weeks and 3 days, opened by a CHW: head up" <|
                \_ ->
                    reportOf FetalBreech endedEarly
                        |> progressPaneOn 700 True
                        |> headUp
            , test "breech, ended at 30 weeks and 3 days, opened on the day the outcome was entered, at 40 weeks: head up" <|
                \_ ->
                    reportOf FetalBreech endedEarly
                        |> progressPaneOn 280 False
                        |> headUp
            , test "breech, ended on the last day before 36 weeks: head up" <|
                \_ ->
                    pregnancyWithOutcome OutcomeLivePreTerm { ended = 251, entered = 260 }
                        |> reportOf FetalBreech
                        |> progressPaneOn 700 False
                        |> headUp
            , test "breech, ended at 36 weeks: head down" <|
                \_ ->
                    pregnancyWithOutcome OutcomeLivePreTerm { ended = 252, entered = 260 }
                        |> reportOf FetalBreech
                        |> progressPaneOn 700 False
                        |> headDown
            , test "cephalic, ended at 39 weeks and 2 days: head up" <|
                \_ ->
                    reportOf Cephalic endedAtTerm
                        |> progressPaneOn 700 False
                        |> headUp
            , test "no obstetrical exam, ended at 30 weeks and 3 days: head up" <|
                \_ ->
                    reportOf FetalBreech endedEarly
                        |> (\assembled -> { assembled | nursePreviousEncountersData = [] })
                        |> progressPaneOn 700 False
                        |> headUp
            ]
        , describe "For a pregnancy that expired with no recorded outcome (more than three months past the due date), the header shows \"----\" for gestational age."
            -- Three months past the due date is 8 January 2026, day 372.
            [ test "opened over a year past the due date: the header shows ----" <|
                \_ ->
                    reportOf Cephalic pregnancyWithoutOutcome
                        |> headerOn 700
                        |> headerShows "ega" "----"
            , test "opened three months and a day past the due date: the header shows ----" <|
                \_ ->
                    reportOf Cephalic pregnancyWithoutOutcome
                        |> headerOn 373
                        |> headerShows "ega" "----"
            , test "an end date but no outcome: the header shows ----" <|
                \_ ->
                    reportOf Cephalic { pregnancyWithoutOutcome | endDate = Just (pregnancyDay 275) }
                        |> headerOn 700
                        |> headerShows "ega" "----"
            , test "due date never recorded, registered five years ago: the day counted to is not known" <|
                \_ ->
                    gestationalAgeCountedTo (pregnancyDay 1895) { pregnancyWithoutOutcome | eddDate = Nothing }
                        |> Expect.equal Nothing
            ]
        , describe "The due date shown on the report decides whether the pregnancy expired."
            -- The report shows a due date on day 280. The one stored on the
            -- pregnancy differs, as Pregnancy Dating was saved after an ultrasound.
            [ test "shown due date four weeks past, stored one over three months past: the header shows 44 Weeks, 0 Days" <|
                \_ ->
                    reportOf Cephalic { pregnancyWithoutOutcome | eddDate = Just (pregnancyDay 210) }
                        |> headerOn 308
                        |> headerShows "ega" "44 Weeks, 0 Days"
            , test "shown due date over three months past, stored one three weeks past: the header shows ----" <|
                \_ ->
                    reportOf Cephalic { pregnancyWithoutOutcome | eddDate = Just (pregnancyDay 350) }
                        |> headerOn 373
                        |> headerShows "ega" "----"
            ]
        , describe "An ongoing pregnancy still counts up to today."
            [ test "opened at 35 weeks and 5 days: the header shows 35 Weeks, 5 Days" <|
                \_ ->
                    reportOf Cephalic pregnancyWithoutOutcome
                        |> headerOn 250
                        |> headerShows "ega" "35 Weeks, 5 Days"
            , test "overdue by a day less than three months: the header shows 53 Weeks, 0 Days" <|
                \_ ->
                    reportOf Cephalic pregnancyWithoutOutcome
                        |> headerOn 371
                        |> headerShows "ega" "53 Weeks, 0 Days"
            , test "due date never recorded: it counts up to today" <|
                \_ ->
                    gestationalAgeCountedTo (pregnancyDay 250) { pregnancyWithoutOutcome | eddDate = Nothing }
                        |> Expect.equal (Just (pregnancyDay 250))
            , test "breech, on the last day before 36 weeks: the baby icon is head up" <|
                \_ ->
                    reportOf FetalBreech pregnancyWithoutOutcome
                        |> progressPaneOn 251 False
                        |> headUp
            , test "breech, at 36 weeks: the baby icon is head down" <|
                \_ ->
                    reportOf FetalBreech pregnancyWithoutOutcome
                        |> progressPaneOn 252 False
                        |> headDown
            , test "cephalic, at 36 weeks: the baby icon is head up" <|
                \_ ->
                    reportOf Cephalic pregnancyWithoutOutcome
                        |> progressPaneOn 252 False
                        |> headUp
            ]
        , describe "The due date is shown as before in all cases."
            (List.concatMap
                (\( name, openedOn, participant ) ->
                    [ test (name ++ ": the header shows 08/10/2025") <|
                        \_ ->
                            reportOf Cephalic participant
                                |> headerOn openedOn
                                |> headerShows "edd" "08/10/2025"
                    , test (name ++ ": Patient Progress shows 8 October by the baby icon") <|
                        \_ ->
                            reportOf Cephalic participant
                                |> progressPaneOn openedOn False
                                |> Query.find [ class "due-date-label" ]
                                |> Query.has [ exactText "8 October" ]
                    ]
                )
                shownPregnancies
            )
        ]



-- The back arrow at the top of the report. Each case states who looks at the
-- report, where it was opened from, and what is shown when the arrow is tapped.


backArrowTest : Test
backArrowTest =
    let
        encounterId =
            toEntityUuid "visit"

        patientId =
            toEntityUuid "patient"

        showing mode =
            { emptyModel | labResultsMode = mode }

        fullList =
            Just (LabResultsCurrent LabResultsCurrentMain)

        dipstickShort =
            Just (LabResultsCurrent LabResultsCurrentDipstickShort)

        dipstickLong =
            Just (LabResultsCurrent LabResultsCurrentDipstickLong)

        -- History of a single test, opened from the given place.
        historyOpenedFrom origin =
            { emptyModel
                | labResultsMode = Just (LabResultsHistory (LabResultsHistoryHemoglobin []))
                , labResultsHistoryOrigin = origin
            }

        opens page =
            Expect.equal (Just (SetActivePage (UserPage page)))

        shows mode =
            Expect.equal (Just (SetLabResultsMode mode))

        labTechBack =
            resolveBackMsg True False (InitiatorRecurrentEncounterPage encounterId)

        reviewerBack =
            resolveBackMsg False True (InitiatorCaseManagement encounterId)

        -- The report as opened by a nurse who is not reviewing lab results.
        reportOpenedFrom ( name, initiator, originPage ) =
            let
                back =
                    resolveBackMsg False False initiator
            in
            describe ("The back arrow works as before for the report opened from " ++ name)
                [ test "nothing opened: goes back to where the report was opened from" <|
                    \_ -> back (showing Nothing) |> opens originPage
                , test "full list of results: returns to the report" <|
                    \_ -> back (showing fullList) |> shows Nothing
                , test "short dipstick details: returns to the full list" <|
                    \_ -> back (showing dipstickShort) |> shows fullList
                , test "long dipstick details: returns to the full list" <|
                    \_ -> back (showing dipstickLong) |> shows fullList
                , test "history opened from the full list: returns to the full list" <|
                    \_ -> back (historyOpenedFrom fullList) |> shows fullList
                , test "history opened from the report: returns to the report" <|
                    \_ -> back (historyOpenedFrom Nothing) |> shows Nothing
                ]
    in
    describe "The back arrow of the report"
        [ describe "For a nurse reviewing lab results from Case Management"
            [ test "the back arrow on the short urine dipstick details returns to the full list of results" <|
                \_ -> reviewerBack (showing dipstickShort) |> shows fullList
            , test "the back arrow on the long urine dipstick details returns to the full list of results" <|
                \_ -> reviewerBack (showing dipstickLong) |> shows fullList
            , test "from the full list of results, the back arrow opens Case Management" <|
                \_ -> reviewerBack (showing fullList) |> opens GlobalCaseManagementPage
            , test "when no details were opened, the back arrow opens Case Management" <|
                \_ -> reviewerBack (showing Nothing) |> opens GlobalCaseManagementPage
            , test "after returning from the details, a second tap on the back arrow opens Case Management" <|
                \_ ->
                    -- The mode set by the first tap is what the second tap sees.
                    case reviewerBack (showing dipstickShort) of
                        Just (SetLabResultsMode mode) ->
                            reviewerBack (showing mode) |> opens GlobalCaseManagementPage

                        _ ->
                            Expect.fail "The first tap does not stay on the lab results"
            ]
        , test "From Case Management, for a nurse who is not reviewing, with nothing opened, the back arrow opens Case Management" <|
            \_ ->
                resolveBackMsg False False (InitiatorCaseManagement encounterId) (showing Nothing)
                    |> opens GlobalCaseManagementPage
        , describe "The back arrow works as before for a lab technician"
            [ test "nothing opened: opens the lab results activity" <|
                \_ ->
                    labTechBack (showing Nothing)
                        |> opens (PrenatalRecurrentActivityPage encounterId Backend.PrenatalActivity.Model.LabResults)
            , test "full list of results: opens the lab results activity" <|
                \_ ->
                    labTechBack (showing fullList)
                        |> opens (PrenatalRecurrentActivityPage encounterId Backend.PrenatalActivity.Model.LabResults)
            , test "short dipstick details: returns to the full list" <|
                \_ -> labTechBack (showing dipstickShort) |> shows fullList
            , test "long dipstick details: returns to the full list" <|
                \_ -> labTechBack (showing dipstickLong) |> shows fullList
            ]
        , describe "The back arrow works as before for the report opened elsewhere"
            (List.map reportOpenedFrom
                [ ( "an encounter", InitiatorEncounterPage encounterId, PrenatalEncounterPage encounterId )
                , ( "a recurrent encounter", InitiatorRecurrentEncounterPage encounterId, PrenatalRecurrentEncounterPage encounterId )
                , ( "the Patient Record"
                  , InitiatorPatientRecord patientId
                  , PatientRecordPage Backend.PatientRecord.Model.InitiatorParticipantDirectory patientId
                  )
                ]
            )
        , test "The report shown when a new encounter is created has no back arrow, as before" <|
            \_ ->
                resolveBackMsg False False (InitiatorNewEncounter encounterId) (showing Nothing)
                    |> Expect.equal Nothing
        ]
