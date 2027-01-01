module Pages.AcuteIllness.Activity.Test exposing (all)

import App.Model
import AssocList as Dict exposing (Dict)
import Backend.AcuteIllnessActivity.Model exposing (AcuteIllnessActivity(..))
import Backend.AcuteIllnessEncounter.Model as AcuteIllnessEncounterModel
import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..), AcuteIllnessEncounterType(..))
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterType(..))
import Backend.Measurement.Decoder exposing (decodeMedicationDistribution)
import Backend.Measurement.Encoder exposing (encodeMedicationDistribution, malariaRapidTestResultAsString)
import Backend.Measurement.Model
    exposing
        ( AcuteFindingsGeneralSign(..)
        , AcuteFindingsRespiratorySign(..)
        , AcuteFindingsValue
        , AcuteIllnessDangerSign(..)
        , AcuteIllnessMeasurements
        , AdministrationNote(..)
        , AdverseEvent(..)
        , ChildNutritionSign(..)
        , CovidTestingValue
        , FollowUpOption(..)
        , Gender(..)
        , HealthEducationSign(..)
        , HeartCPESign
        , LungsCPESign
        , Measurement
        , MedicationDistributionSign(..)
        , MedicationDistributionValue
        , MuacInCm(..)
        , RapidTestResult(..)
        , ReasonForNonReferral(..)
        , ReasonForNotProvidingHealthEducation(..)
        , ReasonForNotTaking(..)
        , SendToHCSign(..)
        , SymptomsGIDerivedSign(..)
        , SymptomsGISign(..)
        , SymptomsGIValue
        , SymptomsGeneralSign(..)
        , SymptomsRespiratorySign(..)
        , TreatmentOngoingSign(..)
        , TreatmentReviewSign(..)
        , VitalsValue
        )
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.Person.Model exposing (Person)
import Date
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (Html, div)
import Json.Decode
import Json.Encode
import Measurement.Model exposing (RangedMeasurement(..), emptyMuacForm)
import Measurement.Utils exposing (ongoingTreatmentReviewFormWithDefault, toHealthEducationValueWithDefault, toOngoingTreatmentReviewValueWithDefault, toSendToHCValueWithDefault, treatmentReviewInputsAndTasks)
import Pages.AcuteIllness.Activity.Model exposing (Msg(..), emptyCovidTestingForm, emptyModel)
import Pages.AcuteIllness.Activity.Types exposing (AILaboratoryTask(..), NextStepsTask(..), OngoingTreatmentTask(..), PriorTreatmentTask(..), SymptomsTask(..))
import Pages.AcuteIllness.Activity.Update exposing (update)
import Pages.AcuteIllness.Activity.Utils
    exposing
        ( activityCompleted
        , covidTestingFormInputsAndTasks
        , covidTestingFormWithDefault
        , expectActivity
        , laboratoryTasksCompletedFromTotal
        , malariaDangerSignsPresent
        , malariaTestingFormWithDefault
        , medicationDistributionFormInputsAndTasks
        , medicationDistributionFormWithDefault
        , mildGastrointestinalInfectionSymptomsPresent
        , nextStepsTaskCompleted
        , nextStepsTasksCompletedFromTotal
        , nonBloodyDiarrheaAtSymptoms
        , ongoingTreatmentTasksCompletedFromTotal
        , resolveAcuteIllnessDiagnosis
        , resolveAcuteIllnessDiagnosisByMalariaRDT
        , resolveAmoxicillinDosage
        , resolveCoartemDosage
        , resolveNextStepsTasks
        , resolveORSDosage
        , resolveZincDosage
        , respiratoryInfectionDangerSignsPresent
        , respiratoryRateElevatedByAge
        , respiratoryRateElevatedByAgeForCovid19
        , setCovidTestPositive
        , subsequentEncounterDiagnosisUpdate
        , symptomMaxDuration
        , symptomsTasksCompletedFromTotal
        , toCovidTestingValueWithDefault
        , toMedicationDistributionValueWithDefault
        , toSymptomsGIValueWithDefault
        , toTreatmentReviewValueWithDefault
        , treatmentReviewFormInputsAndTasks
        , treatmentReviewFormWithDefault
        , treatmentTasksCompletedFromTotal
        )
import Pages.AcuteIllness.Encounter.Model exposing (AcuteIllnessEncounterData, AssembledData)
import Pages.AcuteIllness.Encounter.Utils exposing (generateAllEncountersData, generateAssembledData, splitByInitialNurseEncounter)
import Pages.AcuteIllness.Encounter.View as EncounterView
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (EntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..), SiteFeature(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, tag, text)
import TestFixtures exposing (emptyAcuteIllnessMeasurements, testPerson)
import Time
import Translate exposing (translate)
import Translate.Model exposing (Language(..))



-- FIXTURES


{-| A dummy date, used as `dateMeasured` for all measurement wrappers.
-}
dummyDate : NominalDate
dummyDate =
    Date.fromCalendarDate 2020 Time.Jan 1


{-| Wrap a measurement `value` into the shape the `AcuteIllnessMeasurements`
fields require, with `dummyDate` as `dateMeasured`.
-}
wrapMeasurement : value -> Maybe ( EntityUuid id, Measurement encounter value )
wrapMeasurement value =
    TestFixtures.wrapMeasurement dummyDate value



-- VALUE BUILDERS


symptomsGeneralWith : SymptomsGeneralSign -> Dict SymptomsGeneralSign Int
symptomsGeneralWith sign =
    Dict.fromList [ ( sign, 1 ) ]


symptomsGIValueWith : SymptomsGISign -> EverySet SymptomsGIDerivedSign -> SymptomsGIValue
symptomsGIValueWith sign derivedSigns =
    { signs = Dict.fromList [ ( sign, 1 ) ]
    , derivedSigns = derivedSigns
    }


symptomsRespiratoryWith : SymptomsRespiratorySign -> Dict SymptomsRespiratorySign Int
symptomsRespiratoryWith sign =
    Dict.fromList [ ( sign, 1 ) ]


acuteFindingsValueWith : EverySet AcuteFindingsGeneralSign -> EverySet AcuteFindingsRespiratorySign -> AcuteFindingsValue
acuteFindingsValueWith signsGeneral signsRespiratory =
    { signsGeneral = signsGeneral
    , signsRespiratory = signsRespiratory
    }



-- MEASUREMENT SETTERS


withSymptomsGeneral : SymptomsGeneralSign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withSymptomsGeneral sign measurements =
    { measurements | symptomsGeneral = wrapMeasurement (symptomsGeneralWith sign) }


withSymptomsGI : SymptomsGISign -> EverySet SymptomsGIDerivedSign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withSymptomsGI sign derivedSigns measurements =
    { measurements | symptomsGI = wrapMeasurement (symptomsGIValueWith sign derivedSigns) }


withSymptomsRespiratory : SymptomsRespiratorySign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withSymptomsRespiratory sign measurements =
    { measurements | symptomsRespiratory = wrapMeasurement (symptomsRespiratoryWith sign) }


withAcuteFindings : EverySet AcuteFindingsGeneralSign -> EverySet AcuteFindingsRespiratorySign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withAcuteFindings signsGeneral signsRespiratory measurements =
    { measurements | acuteFindings = wrapMeasurement (acuteFindingsValueWith signsGeneral signsRespiratory) }


withMalariaTesting : RapidTestResult -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withMalariaTesting result measurements =
    { measurements | malariaTesting = wrapMeasurement result }



-- ASSEMBLED DATA FIXTURES (for end-to-end resolveAcuteIllnessDiagnosis)


{-| The reference "current date" used for all end-to-end diagnosis tests.
With `testPerson` born 1985-01-01, age is ~425 months (>= 60), so MUAC and
Nutrition physical-exam tasks are NOT expected for this (adult) person.
-}
currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2020 Time.Jun 1


dummyEncounter : AcuteIllnessEncounterModel.AcuteIllnessEncounter
dummyEncounter =
    { participant = toEntityUuid "dummy-participant"
    , startDate = currentDate
    , endDate = Nothing
    , sequenceNumber = 1
    , encounterType = AcuteIllnessEncounterCHW
    , diagnosis = NoAcuteIllnessDiagnosis
    , deleted = False
    , shard = Nothing
    }


testEncounterData : String -> AcuteIllnessEncounterType -> AcuteIllnessEncounterData
testEncounterData id encounterType =
    { id = toEntityUuid id
    , encounterType = encounterType
    , startDate = currentDate
    , sequenceNumber = 1
    , diagnosis = NoAcuteIllnessDiagnosis
    , measurements = emptyAcuteIllnessMeasurements
    }


dummyParticipant : IndividualEncounterParticipant
dummyParticipant =
    TestFixtures.testParticipant currentDate AcuteIllnessEncounter


{-| Build an `AssembledData` wrapping `testPerson` and the given measurements.
The `Bool` sets `initialEncounter`. All 8 fields not read by
`resolveAcuteIllnessDiagnosis` are filled with dummies.
-}
testAssembled : Bool -> AcuteIllnessMeasurements -> AssembledData
testAssembled initialEncounter measurements =
    { id = toEntityUuid "dummy-encounter"
    , encounter = dummyEncounter
    , participant = dummyParticipant
    , person = testPerson
    , measurements = measurements
    , previousEncountersData = []
    , previousFirstInitialWithSubsequent = []
    , previousSecondInitialWithSubsequent = []
    , initialEncounter = initialEncounter
    , diagnosis = Nothing
    }



-- ADDITIONAL VALUE BUILDERS / SETTERS


emptyVitalsValue : VitalsValue
emptyVitalsValue =
    { sys = Nothing
    , dia = Nothing
    , heartRate = Nothing
    , respiratoryRate = Nothing
    , bodyTemperature = Nothing
    , sysRepeated = Nothing
    , diaRepeated = Nothing
    }


{-| Set vitals to a value built from the given (Maybe) bodyTemperature,
respiratoryRate, sys and dia, leaving the rest as Nothing.
-}
withVitals : Maybe Float -> Maybe Int -> Maybe Float -> Maybe Float -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withVitals bodyTemperature respiratoryRate sys dia measurements =
    { measurements
        | vitals =
            wrapMeasurement
                { emptyVitalsValue
                    | bodyTemperature = bodyTemperature
                    , respiratoryRate = respiratoryRate
                    , sys = sys
                    , dia = dia
                }
    }


{-| Set symptomsRespiratory to a dict mapping the given sign to the given
duration value (e.g. `symptomMaxDuration` to denote "more than 2 weeks").
-}
withSymptomsRespiratoryDuration : SymptomsRespiratorySign -> Int -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withSymptomsRespiratoryDuration sign duration measurements =
    { measurements | symptomsRespiratory = wrapMeasurement (Dict.fromList [ ( sign, duration ) ]) }


{-| Set symptomsGeneral to a dict mapping the given two signs to value 1 each.
-}
withSymptomsGeneralPair : SymptomsGeneralSign -> SymptomsGeneralSign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withSymptomsGeneralPair sign1 sign2 measurements =
    { measurements | symptomsGeneral = wrapMeasurement (Dict.fromList [ ( sign1, 1 ), ( sign2, 1 ) ]) }


withCoreExam : EverySet HeartCPESign -> EverySet LungsCPESign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withCoreExam heart lungs measurements =
    { measurements | coreExam = wrapMeasurement { heart = heart, lungs = lungs } }


withCovidTesting : RapidTestResult -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withCovidTesting result measurements =
    { measurements | covidTesting = wrapMeasurement (CovidTestingValue result Nothing) }



-- MANDATORY-ACTIVITIES GATE BASES


{-| Base measurements satisfying `mandatoryActivitiesCompletedFirstEncounter`
for a CHW: symptoms (general/respiratory/GI) present-but-empty, plus empty
vitals and empty acuteFindings.
-}
gateBaseChw : AcuteIllnessMeasurements
gateBaseChw =
    emptyAcuteIllnessMeasurements
        |> withSymptomsGeneral NoSymptomsGeneral
        |> withSymptomsRespiratory NoSymptomsRespiratory
        |> withSymptomsGI NoSymptomsGI EverySet.empty
        |> withVitals Nothing Nothing Nothing Nothing
        |> withAcuteFindings EverySet.empty EverySet.empty


{-| Like `gateBaseChw`, but also adds an empty coreExam, as required for a
nurse (`isChw = False`).
-}
gateBaseNurse : AcuteIllnessMeasurements
gateBaseNurse =
    gateBaseChw
        |> withCoreExam EverySet.empty EverySet.empty



-- TESTS


respiratoryRateElevatedByAgeTest : Test
respiratoryRateElevatedByAgeTest =
    describe "respiratoryRateElevatedByAge"
        [ test "2-12mo, rate 50 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 6) 50
                    |> Expect.equal True
        , test "2-12mo, rate 49 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 6) 49
                    |> Expect.equal False
        , test "just under 12mo, rate 50 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 11) 50
                    |> Expect.equal True
        , test "exactly 12mo, rate 45 -> elevated (code uses <60 branch, threshold 40; sheet ambiguous)" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 12) 45
                    |> Expect.equal True
        , test "exactly 12mo, rate 39 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 12) 39
                    |> Expect.equal False
        , test "24mo, rate 40 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 24) 40
                    |> Expect.equal True
        , test "24mo, rate 39 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 24) 39
                    |> Expect.equal False
        , test "just under 5y, rate 40 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 59) 40
                    |> Expect.equal True
        , test ">5y, rate 31 -> elevated (code flags >30; CHW sheet says no action - sheet stale)" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 72) 31
                    |> Expect.equal True
        , test ">5y, rate 30 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAge (Just 72) 30
                    |> Expect.equal False
        , test "unknown age -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAge Nothing 100
                    |> Expect.equal False
        ]


respiratoryRateElevatedByAgeForCovid19Test : Test
respiratoryRateElevatedByAgeForCovid19Test =
    describe "respiratoryRateElevatedByAgeForCovid19"
        [ test "<2mo, rate 60 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 1) 60
                    |> Expect.equal True
        , test "<2mo, rate 59 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 1) 59
                    |> Expect.equal False
        , test "2-12mo, rate 50 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 6) 50
                    |> Expect.equal True
        , test "2-12mo, rate 49 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 6) 49
                    |> Expect.equal False
        , test "24mo, rate 40 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 24) 40
                    |> Expect.equal True
        , test ">5y, rate 31 -> elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 72) 31
                    |> Expect.equal True
        , test ">5y, rate 30 -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 (Just 72) 30
                    |> Expect.equal False
        , test "unknown age -> not elevated" <|
            \_ ->
                respiratoryRateElevatedByAgeForCovid19 Nothing 100
                    |> Expect.equal False
        ]


malariaDangerSignsPresentTest : Test
malariaDangerSignsPresentTest =
    describe "malariaDangerSignsPresent"
        [ test "empty measurements -> False" <|
            \_ ->
                malariaDangerSignsPresent emptyAcuteIllnessMeasurements
                    |> Expect.equal False
        , test "symptomsGI Vomiting -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsGeneral NoSymptomsGeneral
                    |> withSymptomsGI Vomiting EverySet.empty
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> malariaDangerSignsPresent
                    |> Expect.equal True
        , test "symptomsGeneral Convulsions -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsGeneral SymptomsGeneralConvulsions
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> malariaDangerSignsPresent
                    |> Expect.equal True
        , test "acuteFindings signsGeneral Jaundice -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsGeneral NoSymptomsGeneral
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings (EverySet.singleton Jaundice) EverySet.empty
                    |> malariaDangerSignsPresent
                    |> Expect.equal True
        , test "acuteFindings signsRespiratory Stridor -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsGeneral NoSymptomsGeneral
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty (EverySet.singleton Stridor)
                    |> malariaDangerSignsPresent
                    |> Expect.equal True
        ]


respiratoryInfectionDangerSignsPresentTest : Test
respiratoryInfectionDangerSignsPresentTest =
    describe "respiratoryInfectionDangerSignsPresent"
        [ test "empty measurements -> False" <|
            \_ ->
                respiratoryInfectionDangerSignsPresent emptyAcuteIllnessMeasurements
                    |> Expect.equal False
        , test "symptomsRespiratory ShortnessOfBreath -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsRespiratory ShortnessOfBreath
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> respiratoryInfectionDangerSignsPresent
                    |> Expect.equal True
        , test "symptomsRespiratory StabbingChestPain -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsRespiratory StabbingChestPain
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> respiratoryInfectionDangerSignsPresent
                    |> Expect.equal True
        , test "acuteFindings signsRespiratory Stridor -> True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsRespiratory NoSymptomsRespiratory
                    |> withAcuteFindings EverySet.empty (EverySet.singleton Stridor)
                    |> respiratoryInfectionDangerSignsPresent
                    |> Expect.equal True
        ]


resolveAcuteIllnessDiagnosisByMalariaRDTTest : Test
resolveAcuteIllnessDiagnosisByMalariaRDTTest =
    describe "resolveAcuteIllnessDiagnosisByMalariaRDT"
        [ test "positive RDT, no danger signs -> MalariaUncomplicated" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withMalariaTesting RapidTestPositive
                    |> withSymptomsGeneral NoSymptomsGeneral
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> resolveAcuteIllnessDiagnosisByMalariaRDT
                    |> Expect.equal (Just DiagnosisMalariaUncomplicated)
        , test "positive RDT + malaria danger sign (Convulsions) -> MalariaComplicated" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withMalariaTesting RapidTestPositive
                    |> withSymptomsGeneral SymptomsGeneralConvulsions
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> resolveAcuteIllnessDiagnosisByMalariaRDT
                    |> Expect.equal (Just DiagnosisMalariaComplicated)
        , test "positive-and-pregnant RDT, no danger signs -> MalariaUncomplicatedAndPregnant" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withMalariaTesting RapidTestPositiveAndPregnant
                    |> withSymptomsGeneral NoSymptomsGeneral
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> resolveAcuteIllnessDiagnosisByMalariaRDT
                    |> Expect.equal (Just DiagnosisMalariaUncomplicatedAndPregnant)
        , test "negative RDT, no other signs -> FeverOfUnknownOrigin" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withMalariaTesting RapidTestNegative
                    |> withSymptomsRespiratory NoSymptomsRespiratory
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty EverySet.empty
                    |> resolveAcuteIllnessDiagnosisByMalariaRDT
                    |> Expect.equal (Just DiagnosisFeverOfUnknownOrigin)
        , test "negative RDT + respiratory danger sign (Stridor) -> RespiratoryInfectionComplicated" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withMalariaTesting RapidTestNegative
                    |> withSymptomsRespiratory NoSymptomsRespiratory
                    |> withSymptomsGI NoSymptomsGI EverySet.empty
                    |> withAcuteFindings EverySet.empty (EverySet.singleton Stridor)
                    |> resolveAcuteIllnessDiagnosisByMalariaRDT
                    |> Expect.equal (Just DiagnosisRespiratoryInfectionComplicated)
        , test "no malaria testing -> Nothing" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> resolveAcuteIllnessDiagnosisByMalariaRDT
                    |> Expect.equal Nothing
        ]


gastrointestinalSymptomsTest : Test
gastrointestinalSymptomsTest =
    describe "mild GI / non-bloody diarrhea symptoms"
        [ test "empty -> mildGI False" <|
            \_ ->
                mildGastrointestinalInfectionSymptomsPresent emptyAcuteIllnessMeasurements
                    |> Expect.equal False
        , test "empty -> nonBloodyDiarrhea False" <|
            \_ ->
                nonBloodyDiarrheaAtSymptoms emptyAcuteIllnessMeasurements
                    |> Expect.equal False
        , test "symptomsGI Nausea -> mildGI True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsGI Nausea EverySet.empty
                    |> mildGastrointestinalInfectionSymptomsPresent
                    |> Expect.equal True
        , test "symptomsGI NonBloodyDiarrhea -> nonBloodyDiarrhea True" <|
            \_ ->
                emptyAcuteIllnessMeasurements
                    |> withSymptomsGI NonBloodyDiarrhea EverySet.empty
                    |> nonBloodyDiarrheaAtSymptoms
                    |> Expect.equal True
        ]


{-| Run `resolveAcuteIllnessDiagnosis` end-to-end on an initial CHW encounter
with no site features.
-}
resolveChw : AcuteIllnessMeasurements -> Maybe AcuteIllnessDiagnosis
resolveChw measurements =
    resolveAcuteIllnessDiagnosis currentDate EverySet.empty True (testAssembled True measurements)


resolveAcuteIllnessDiagnosisNonCovidTest : Test
resolveAcuteIllnessDiagnosisNonCovidTest =
    describe "resolveAcuteIllnessDiagnosis - non-COVID (CHW, initial encounter)"
        [ test "fever + positive malaria RDT -> MalariaUncomplicated" <|
            \_ ->
                gateBaseChw
                    |> withVitals (Just 38) Nothing Nothing Nothing
                    |> withMalariaTesting RapidTestPositive
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisMalariaUncomplicated)
        , test "fever + positive malaria RDT + malaria danger sign (Convulsions) -> MalariaComplicated" <|
            \_ ->
                gateBaseChw
                    |> withVitals (Just 38) Nothing Nothing Nothing
                    |> withMalariaTesting RapidTestPositive
                    |> withSymptomsGeneral SymptomsGeneralConvulsions
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisMalariaComplicated)
        , test "fever + positive-and-pregnant malaria RDT -> MalariaUncomplicatedAndPregnant" <|
            \_ ->
                gateBaseChw
                    |> withVitals (Just 38) Nothing Nothing Nothing
                    |> withMalariaTesting RapidTestPositiveAndPregnant
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisMalariaUncomplicatedAndPregnant)
        , test "fever + negative malaria RDT, no other signs -> FeverOfUnknownOrigin" <|
            \_ ->
                gateBaseChw
                    |> withVitals (Just 38) Nothing Nothing Nothing
                    |> withMalariaTesting RapidTestNegative
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisFeverOfUnknownOrigin)
        , test "respiratory ShortnessOfBreath, no fever -> RespiratoryInfectionComplicated" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsRespiratory ShortnessOfBreath
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisRespiratoryInfectionComplicated)
        , test "GI BloodyDiarrhea, no fever -> GastrointestinalInfectionComplicated" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsGI BloodyDiarrhea EverySet.empty
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisGastrointestinalInfectionComplicated)
        , test "respiratory Cough + elevated respiratory rate (35), no fever -> RespiratoryInfectionUncomplicated" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsRespiratory Cough
                    |> withVitals Nothing (Just 35) Nothing Nothing
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisRespiratoryInfectionUncomplicated)
        , test "respiratory Cough + normal respiratory rate (25), no fever -> SimpleColdAndCough" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsRespiratory Cough
                    |> withVitals Nothing (Just 25) Nothing Nothing
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisSimpleColdAndCough)
        , test "GI NonBloodyDiarrhea, no fever, nothing else -> GastrointestinalInfectionUncomplicated" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsGI NonBloodyDiarrhea EverySet.empty
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisGastrointestinalInfectionUncomplicated)
        , test "GI Nausea, no fever, no diarrhea -> UndeterminedMoreEvaluationNeeded" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsGI Nausea EverySet.empty
                    |> resolveChw
                    |> Expect.equal (Just DiagnosisUndeterminedMoreEvaluationNeeded)
        , test "gate satisfied but no fever / no symptoms -> Nothing" <|
            \_ ->
                gateBaseChw
                    |> resolveChw
                    |> Expect.equal Nothing
        ]


resolveAcuteIllnessDiagnosisTuberculosisTest : Test
resolveAcuteIllnessDiagnosisTuberculosisTest =
    describe "resolveAcuteIllnessDiagnosis - tuberculosis (CHW, initial encounter, TB feature enabled)"
        [ test "respiratory Cough for more than 2 weeks -> TuberculosisSuspect" <|
            \_ ->
                gateBaseChw
                    |> withSymptomsRespiratoryDuration Cough symptomMaxDuration
                    |> (\measurements ->
                            resolveAcuteIllnessDiagnosis currentDate
                                (EverySet.singleton FeatureTuberculosisManagement)
                                True
                                (testAssembled True measurements)
                       )
                    |> Expect.equal (Just DiagnosisTuberculosisSuspect)
        ]


resolveAcuteIllnessDiagnosisCovidTest : Test
resolveAcuteIllnessDiagnosisCovidTest =
    let
        resolveNurse measurements =
            resolveAcuteIllnessDiagnosis currentDate EverySet.empty False (testAssembled True measurements)
    in
    describe "resolveAcuteIllnessDiagnosis - COVID (nurse, initial encounter)"
        [ test "negative malaria + fever + low BP (sys 80) + respiratory Cough + positive COVID test -> SevereCovid19" <|
            \_ ->
                gateBaseNurse
                    |> withMalariaTesting RapidTestNegative
                    |> withVitals (Just 38) Nothing (Just 80) (Just 70)
                    |> withSymptomsRespiratory Cough
                    |> withCovidTesting RapidTestPositive
                    |> resolveNurse
                    |> Expect.equal (Just DiagnosisSevereCovid19)
        , test "negative malaria + fever + normal BP (sys 110) + respiratory Cough + positive COVID test -> PneuminialCovid19" <|
            \_ ->
                gateBaseNurse
                    |> withMalariaTesting RapidTestNegative
                    |> withVitals (Just 38) Nothing (Just 110) (Just 70)
                    |> withSymptomsRespiratory Cough
                    |> withCovidTesting RapidTestPositive
                    |> resolveNurse
                    |> Expect.equal (Just DiagnosisPneuminialCovid19)
        , test "negative malaria + fever + normal BP + two general non-danger signs + no respiratory + no crackles + positive COVID test -> LowRiskCovid19" <|
            \_ ->
                gateBaseNurse
                    |> withMalariaTesting RapidTestNegative
                    |> withVitals (Just 38) Nothing (Just 110) (Just 70)
                    |> withSymptomsGeneralPair Chills NightSweats
                    |> withCovidTesting RapidTestPositive
                    |> resolveNurse
                    |> Expect.equal (Just DiagnosisLowRiskCovid19)
        , test "TB feature off + respiratory Cough for more than 2 weeks + positive COVID test -> PneuminialCovid19" <|
            \_ ->
                gateBaseNurse
                    |> withMalariaTesting RapidTestNegative
                    |> withVitals (Just 38) Nothing (Just 110) (Just 70)
                    |> withSymptomsRespiratoryDuration Cough symptomMaxDuration
                    |> withCovidTesting RapidTestPositive
                    |> resolveNurse
                    |> Expect.equal (Just DiagnosisPneuminialCovid19)
        , test "TB feature on + respiratory Cough for more than 2 weeks + positive COVID test -> TuberculosisSuspect" <|
            \_ ->
                gateBaseNurse
                    |> withMalariaTesting RapidTestNegative
                    |> withVitals (Just 38) Nothing (Just 110) (Just 70)
                    |> withSymptomsRespiratoryDuration Cough symptomMaxDuration
                    |> withCovidTesting RapidTestPositive
                    |> (\measurements ->
                            resolveAcuteIllnessDiagnosis currentDate
                                (EverySet.singleton FeatureTuberculosisManagement)
                                False
                                (testAssembled True measurements)
                       )
                    |> Expect.equal (Just DiagnosisTuberculosisSuspect)
        ]



-- AGE FIXTURES (for the dosing tests, which key off the patient's age)


personAgedYears : Int -> Person
personAgedYears years =
    { testPerson | birthDate = Just (Date.add Date.Years -years currentDate) }


personAgedMonths : Int -> Person
personAgedMonths months =
    { testPerson | birthDate = Just (Date.add Date.Months -months currentDate) }



-- DOSING TESTS
--
-- Expected values are taken from the CHW acute-illness reference sheet's
-- treatment columns (the independent oracle), NOT from the implementation.
-- Cases beyond what the sheet covers are marked [CODE] and pin current
-- behavior (the sheet is treated as stale where it disagrees).


coartemDosageTest : Test
coartemDosageTest =
    -- Sheet (Coartem, 1 tablet = "1"): 6-36mo:1, 36mo-8y:2, 8-14y:3, >14y:4.
    describe "resolveCoartemDosage"
        [ test "1y (6-36mo band) -> 1 tablet" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 1) |> Expect.equal (Just "1")
        , test "5y (36mo-8y band) -> 2 tablets" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 5) |> Expect.equal (Just "2")
        , test "10y (8-14y band) -> 3 tablets" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 10) |> Expect.equal (Just "3")
        , test "20y (>14y band) -> 4 tablets" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 20) |> Expect.equal (Just "4")
        , test "exactly 3y -> 2 tablets (band edge)" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 3) |> Expect.equal (Just "2")
        , test "exactly 8y -> 3 tablets (band edge)" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 8) |> Expect.equal (Just "3")
        , test "exactly 14y -> 4 tablets (band edge; sheet ambiguous at 14, code picks 4)" <|
            \_ -> resolveCoartemDosage currentDate (personAgedYears 14) |> Expect.equal (Just "4")
        ]


orsDosageTest : Test
orsDosageTest =
    -- Sheet (ORS): <2y: ½ glass, >2y: 1 glass.
    describe "resolveORSDosage"
        [ test "1y -> ½ glass" <|
            \_ -> resolveORSDosage currentDate (personAgedYears 1) |> Expect.equal (Just "½")
        , test "3y -> 1 glass" <|
            \_ -> resolveORSDosage currentDate (personAgedYears 3) |> Expect.equal (Just "1")
        , test "exactly 2y -> 1 glass (band edge; sheet ambiguous at 2, code picks 1)" <|
            \_ -> resolveORSDosage currentDate (personAgedYears 2) |> Expect.equal (Just "1")
        ]


zincDosageTest : Test
zincDosageTest =
    -- Sheet (Zinc): <6mo: 1 tablet, >6mo: 2 tablets.
    describe "resolveZincDosage"
        [ test "3mo -> 1 tablet" <|
            \_ -> resolveZincDosage currentDate (personAgedMonths 3) |> Expect.equal (Just "1")
        , test "12mo -> 2 tablets" <|
            \_ -> resolveZincDosage currentDate (personAgedMonths 12) |> Expect.equal (Just "2")
        , test "exactly 6mo -> 2 tablets (band edge; sheet ambiguous at 6, code picks 2)" <|
            \_ -> resolveZincDosage currentDate (personAgedMonths 6) |> Expect.equal (Just "2")
        ]


{-| Drop the instruction TranslationId; assert only the (tablets, mg) the sheet
specifies.
-}
amoxicillinDose : Person -> Maybe ( String, String )
amoxicillinDose person =
    resolveAmoxicillinDosage currentDate person
        |> Maybe.map (\( dose, concentration, _ ) -> ( dose, concentration ))


amoxicillinDosageTest : Test
amoxicillinDosageTest =
    -- Sheet (Amoxicillin 125mg): 2-4mo:1, 5-12mo:2, 12-30mo:3, 30-60mo:4.
    describe "resolveAmoxicillinDosage (tablets, mg)"
        [ test "3mo (2-4mo band) -> 1 tablet, 125mg" <|
            \_ -> amoxicillinDose (personAgedMonths 3) |> Expect.equal (Just ( "1", "125" ))
        , test "8mo (5-12mo band) -> 2 tablets, 125mg" <|
            \_ -> amoxicillinDose (personAgedMonths 8) |> Expect.equal (Just ( "2", "125" ))
        , test "18mo (12-30mo band) -> 3 tablets, 125mg" <|
            \_ -> amoxicillinDose (personAgedMonths 18) |> Expect.equal (Just ( "3", "125" ))
        , test "48mo (30-60mo band) -> 4 tablets, 125mg" <|
            \_ -> amoxicillinDose (personAgedMonths 48) |> Expect.equal (Just ( "4", "125" ))
        , test "exactly 5mo -> 2 tablets (band edge)" <|
            \_ -> amoxicillinDose (personAgedMonths 5) |> Expect.equal (Just ( "2", "125" ))
        , test "exactly 12mo -> 3 tablets (band edge)" <|
            \_ -> amoxicillinDose (personAgedMonths 12) |> Expect.equal (Just ( "3", "125" ))
        , test "exactly 30mo -> 4 tablets (band edge)" <|
            \_ -> amoxicillinDose (personAgedMonths 30) |> Expect.equal (Just ( "4", "125" ))
        , test "8y/96mo -> 4 tablets, 125mg [CODE: sheet stops at 60mo; pediatric dose extends to <15y]" <|
            \_ -> amoxicillinDose (personAgedMonths 96) |> Expect.equal (Just ( "4", "125" ))
        , test ">15y/240mo -> 1 tablet, 500mg [CODE: adult dose; not in the sheet]" <|
            \_ -> amoxicillinDose (personAgedMonths 240) |> Expect.equal (Just ( "1", "500" ))
        , test "<2mo/1mo -> 0.5 tablet, 125mg [CODE: by-weight note; sheet says send to HC]" <|
            \_ -> amoxicillinDose (personAgedMonths 1) |> Expect.equal (Just ( "0.5", "125" ))

        -- Exact band-edge transitions for the two highest-risk thresholds.
        , test "exactly 2mo (0.5->1 tablet edge) -> 1 tablet, 125mg" <|
            \_ -> amoxicillinDose (personAgedMonths 2) |> Expect.equal (Just ( "1", "125" ))
        , test "179mo (just under 15y) -> 4 tablets, 125mg [CODE]" <|
            \_ -> amoxicillinDose (personAgedMonths 179) |> Expect.equal (Just ( "4", "125" ))
        , test "exactly 180mo/15y (4x125->1x500 edge) -> 1 tablet, 500mg [CODE]" <|
            \_ -> amoxicillinDose (personAgedMonths 180) |> Expect.equal (Just ( "1", "500" ))
        ]


subsequentEncounterDiagnosisUpdateTest : Test
subsequentEncounterDiagnosisUpdateTest =
    let
        diagnosisUpdate storedDiagnosis rdtResult dangerSigns =
            let
                assembled =
                    testAssembled False
                        { emptyAcuteIllnessMeasurements
                            | dangerSigns = wrapMeasurement dangerSigns
                            , malariaTesting = wrapMeasurement rdtResult
                        }

                encounter =
                    assembled.encounter
            in
            subsequentEncounterDiagnosisUpdate currentDate
                EverySet.empty
                True
                { assembled | encounter = { encounter | diagnosis = storedDiagnosis } }

        noDangerSigns =
            EverySet.singleton NoAcuteIllnessDangerSign
    in
    describe "subsequentEncounterDiagnosisUpdate"
        [ test "a diagnosis is written once the measurements produce one" <|
            \_ ->
                diagnosisUpdate NoAcuteIllnessDiagnosis RapidTestPositive noDangerSigns
                    |> Expect.equal (Just DiagnosisMalariaUncomplicated)
        , test "a corrected danger-sign set replaces the stored diagnosis" <|
            \_ ->
                diagnosisUpdate DiagnosisMalariaComplicated RapidTestPositive noDangerSigns
                    |> Expect.equal (Just DiagnosisMalariaUncomplicated)
        , test "a corrected negative RDT clears the stored diagnosis" <|
            \_ ->
                diagnosisUpdate DiagnosisMalariaUncomplicated RapidTestNegative noDangerSigns
                    |> Expect.equal (Just NoAcuteIllnessDiagnosis)
        , test "a diagnosis matching the measurements is not rewritten" <|
            \_ ->
                diagnosisUpdate DiagnosisMalariaUncomplicated RapidTestPositive noDangerSigns
                    |> Expect.equal Nothing
        , test "danger signs beside a positive RDT make the diagnosis complicated" <|
            \_ ->
                diagnosisUpdate DiagnosisMalariaUncomplicated RapidTestPositive (EverySet.singleton DangerSignConvulsions)
                    |> Expect.equal (Just DiagnosisMalariaComplicated)
        ]


all : Test
all =
    describe "Acute Illness diagnosis and dosing tests"
        [ respiratoryRateElevatedByAgeTest
        , respiratoryRateElevatedByAgeForCovid19Test
        , malariaDangerSignsPresentTest
        , respiratoryInfectionDangerSignsPresentTest
        , resolveAcuteIllnessDiagnosisByMalariaRDTTest
        , subsequentEncounterDiagnosisUpdateTest
        , gastrointestinalSymptomsTest
        , resolveAcuteIllnessDiagnosisNonCovidTest
        , resolveAcuteIllnessDiagnosisTuberculosisTest
        , resolveAcuteIllnessDiagnosisCovidTest
        , coartemDosageTest
        , orsDosageTest
        , zincDosageTest
        , amoxicillinDosageTest
        , preSaveMuacTest
        , covidTestingRoundTripTest
        , editedRecordDerivedQuestionsTest
        , generateAllEncountersDataTest
        , splitByInitialNurseEncounterTest
        , generateAssembledDataTest
        , followUpMalariaTestTest
        , priorTreatmentDidItHelpTest
        , covidTestNotPerformedReasonTest
        , ongoingTreatmentReviewFollowUpTest
        , nextStepsWhyNotTest
        , medicationAfterDiagnosisChangeTest
        , sendToHCByMedicineOfDiagnosisTest
        ]


{-| Re-opening a saved COVID rapid test used to reconstruct some results wrong:
"unable to run while pregnant" came back as "performed / not pregnant" (and
re-saved as no value), and a plain positive came back flagged pregnant (and
re-saved as positive-and-pregnant). Saving from the edited form therefore
corrupted the record. Every result must survive a form round-trip unchanged.
-}
covidTestingRoundTripTest : Test
covidTestingRoundTripTest =
    let
        roundTrip result =
            toCovidTestingValueWithDefault
                (Just (CovidTestingValue result Nothing))
                emptyCovidTestingForm
                |> Expect.equal (Just (CovidTestingValue result Nothing))
    in
    describe "COVID rapid test result round-trips through the form unchanged"
        [ test "unable to run while pregnant (was lost on re-save)" <|
            \_ -> roundTrip RapidTestUnableToRunAndPregnant
        , test "positive (was silently turned into positive-and-pregnant)" <|
            \_ -> roundTrip RapidTestPositive
        , test "positive and pregnant" <|
            \_ -> roundTrip RapidTestPositiveAndPregnant
        , test "negative" <|
            \_ -> roundTrip RapidTestNegative
        , test "unable to run" <|
            \_ -> roundTrip RapidTestUnableToRun
        ]


{-| Editing a saved record can reveal a question the saved record never asked:
"Intractable vomiting?" once Vomiting is added, "Currently pregnant?" once a test
turns positive, "Did it help?" once a medication is marked as taken. Such a
question comes up unanswered; an answer the record holds is filled in.
-}
editedRecordDerivedQuestionsTest : Test
editedRecordDerivedQuestionsTest =
    let
        encounterId =
            toEntityUuid "encounter"

        -- Runs one message on a fresh page whose encounter holds `measurements`.
        updateWith measurements msg =
            let
                db =
                    { emptyModelIndexedDb
                        | acuteIllnessMeasurements = Dict.singleton encounterId (Success measurements)
                    }

                ( updatedModel, _, _ ) =
                    update SiteRwanda Nothing encounterId db msg emptyModel
            in
            updatedModel

        savedGI signs derivedSigns =
            { signs = Dict.fromList (List.map (\sign -> ( sign, 1 )) signs)
            , derivedSigns = EverySet.singleton derivedSigns
            }

        -- What the GI tab shows after `sign` is ticked: the task count, and the derived signs Save would store.
        tickGISign sign saved =
            let
                measurements =
                    { emptyAcuteIllnessMeasurements | symptomsGI = wrapMeasurement saved }

                data =
                    (updateWith measurements (ToggleSymptomsGISign sign)).symptomsData
            in
            ( symptomsTasksCompletedFromTotal measurements data SymptomsGI
            , (toSymptomsGIValueWithDefault (Just saved) data.symptomsGIForm).derivedSigns
            )

        -- The pregnancy answer shown after a saved malaria result is changed to Positive.
        malariaChangedToPositive saved =
            let
                measurements =
                    { emptyAcuteIllnessMeasurements | malariaTesting = wrapMeasurement saved }

                form =
                    (updateWith measurements (SetRapidTestResult (malariaRapidTestResultAsString RapidTestPositive))).laboratoryData.malariaTestingForm
            in
            (malariaTestingFormWithDefault form (Just saved)).isPregnant

        -- The pregnancy answer shown after a saved COVID result is changed to Positive.
        covidChangedToPositive result =
            let
                saved =
                    CovidTestingValue result Nothing

                measurements =
                    { emptyAcuteIllnessMeasurements | covidTesting = wrapMeasurement saved }

                form =
                    (updateWith measurements
                        (SetCovidTestingBoolInput setCovidTestPositive True)
                    ).laboratoryData.covidTestingForm
            in
            (covidTestingFormWithDefault form (Just saved)).isPregnant

        -- The fever "Did it help?" answer shown once fever medication is marked as taken.
        feverMedicationMarkedTaken saved =
            let
                form =
                    emptyModel.priorTreatmentData.treatmentReviewForm
            in
            (treatmentReviewFormWithDefault { form | feverPast6Hours = Just True } (Just (EverySet.fromList saved))).feverPast6HoursHelped
    in
    describe "a question the edited record reveals"
        [ test "GI saved without vomiting: ticking Vomiting leaves intractable vomiting to be answered" <|
            \_ ->
                savedGI [ NonBloodyDiarrhea ] NoSymptomsGIDerived
                    |> tickGISign Vomiting
                    |> Tuple.first
                    |> Expect.equal ( 1, 2 )
        , test "GI saved with intractable vomiting: ticking another sign keeps the saved Yes" <|
            \_ ->
                savedGI [ NonBloodyDiarrhea, Vomiting ] IntractableVomiting
                    |> tickGISign BloodyDiarrhea
                    |> Expect.equal ( ( 2, 2 ), EverySet.singleton IntractableVomiting )
        , test "GI saved with vomiting, not intractable: ticking another sign keeps the saved No" <|
            \_ ->
                savedGI [ NonBloodyDiarrhea, Vomiting ] NoSymptomsGIDerived
                    |> tickGISign BloodyDiarrhea
                    |> Expect.equal ( ( 2, 2 ), EverySet.singleton NoSymptomsGIDerived )
        , test "malaria saved Negative: changed to Positive, pregnancy is unanswered" <|
            \_ ->
                malariaChangedToPositive RapidTestNegative
                    |> Expect.equal Nothing
        , test "malaria saved Positive, not pregnant: the saved No is kept" <|
            \_ ->
                malariaChangedToPositive RapidTestPositive
                    |> Expect.equal (Just False)
        , test "COVID saved Negative: changed to Positive, pregnancy is unanswered" <|
            \_ ->
                covidChangedToPositive RapidTestNegative
                    |> Expect.equal Nothing
        , test "COVID saved Positive, not pregnant: the saved No is kept" <|
            \_ ->
                covidChangedToPositive RapidTestPositive
                    |> Expect.equal (Just False)
        , test "treatment review saved without fever medication: marked taken, did it help is unanswered" <|
            \_ ->
                feverMedicationMarkedTaken [ NoTreatmentReviewSigns ]
                    |> Expect.equal Nothing
        , test "treatment review saved with fever medication that did not help: the saved No is kept" <|
            \_ ->
                feverMedicationMarkedTaken [ FeverPast6Hours ]
                    |> Expect.equal (Just False)
        ]


{-| A mistyped MUAC used to deaden the Save button with nothing on screen to
say why. The measurement is named on a warning instead, and nothing is saved
until it is entered again.
-}
preSaveMuacTest : Test
preSaveMuacTest =
    let
        preSave site muac =
            let
                data =
                    emptyModel.physicalExamData

                model =
                    { emptyModel
                        | physicalExamData = { data | muacForm = { emptyMuacForm | muac = muac } }
                    }

                ( updatedModel, _, appMsgs ) =
                    update site
                        Nothing
                        (toEntityUuid "encounter")
                        emptyModelIndexedDb
                        (PreSaveMuac (toEntityUuid "person") Nothing Nothing)
                        model
            in
            -- What the warning names, and whether anything was saved.
            ( updatedModel.measurementOutOfRangePopupState, not <| List.isEmpty appMsgs )
    in
    describe "the MUAC save gate"
        [ test "Rwanda: a plausible 12.5 cm names nothing and saves" <|
            \_ ->
                preSave SiteRwanda (Just 12.5)
                    |> Expect.equal ( [], True )
        , test "Rwanda: 125, a mm value typed into a cm field, is named and saves nothing" <|
            \_ ->
                preSave SiteRwanda (Just 125)
                    |> Expect.equal ( [ MeasurementMuac ], False )
        , test "Burundi: a form holding 12.5 cm is 125 mm there, so it names nothing and saves" <|
            \_ ->
                preSave SiteBurundi (Just 12.5)
                    |> Expect.equal ( [], True )
        , test "Burundi: a form holding 1.25 cm is 12.5 mm there, below the range" <|
            \_ ->
                preSave SiteBurundi (Just 1.25)
                    |> Expect.equal ( [ MeasurementMuac ], False )
        ]


{-| Progress report covers the whole illness, so the encounter that is being
viewed must be part of the data it is generated from. When it is not, an
illness that has got a single encounter produces no data at all, and every
pane of the report comes out empty.
-}
generateAllEncountersDataTest : Test
generateAllEncountersDataTest =
    let
        assembled =
            testAssembled True emptyAcuteIllnessMeasurements
    in
    describe "generateAllEncountersData"
        [ test "includes the encounter being viewed when there are no previous encounters" <|
            \_ ->
                generateAllEncountersData assembled
                    |> List.map .id
                    |> Expect.equal [ assembled.id ]
        , test "places the encounter being viewed after the previous ones" <|
            \_ ->
                generateAllEncountersData
                    { assembled
                        | previousEncountersData =
                            [ testEncounterData "first" AcuteIllnessEncounterCHW
                            , testEncounterData "second" AcuteIllnessEncounterCHW
                            ]
                    }
                    |> List.map .id
                    |> Expect.equal [ toEntityUuid "first", toEntityUuid "second", assembled.id ]
        ]


splitByInitialNurseEncounterTest : Test
splitByInitialNurseEncounterTest =
    let
        expectSplit encountersData ( expectedFirst, expectedSecond ) =
            splitByInitialNurseEncounter encountersData
                |> Tuple.mapBoth (List.map .id) (List.map .id)
                |> Expect.equal ( List.map toEntityUuid expectedFirst, List.map toEntityUuid expectedSecond )
    in
    describe "splitByInitialNurseEncounter"
        [ test "keeps CHW encounters in a single sequence" <|
            \_ ->
                expectSplit
                    [ testEncounterData "chw1" AcuteIllnessEncounterCHW
                    , testEncounterData "chw2" AcuteIllnessEncounterCHW
                    ]
                    ( [ "chw1", "chw2" ], [] )
        , test "keeps encounters in a single sequence when nurse ran the first one" <|
            \_ ->
                expectSplit
                    [ testEncounterData "nurse" AcuteIllnessEncounterNurse
                    , testEncounterData "nurseSubsequent" AcuteIllnessEncounterNurseSubsequent
                    ]
                    ( [ "nurse", "nurseSubsequent" ], [] )
        , test "starts second sequence at the encounter where nurse took over" <|
            \_ ->
                expectSplit
                    [ testEncounterData "chw1" AcuteIllnessEncounterCHW
                    , testEncounterData "chw2" AcuteIllnessEncounterCHW
                    , testEncounterData "nurse" AcuteIllnessEncounterNurse
                    , testEncounterData "nurseSubsequent" AcuteIllnessEncounterNurseSubsequent
                    ]
                    ( [ "chw1", "chw2" ], [ "nurse", "nurseSubsequent" ] )
        , test "returns empty sequences for no encounters" <|
            \_ ->
                expectSplit [] ( [], [] )
        ]


{-| A CHW encounter is the initial one when no encounter of the illness came
before it. Encounters that come after it, by date and then sequence number,
are not its history, and their diagnosis is not its diagnosis.
-}
generateAssembledDataTest : Test
generateAssembledDataTest =
    let
        nextDay =
            Date.add Date.Days 1 currentDate

        chwEncounter startDate sequenceNumber diagnosis =
            { dummyEncounter
                | startDate = startDate
                , sequenceNumber = sequenceNumber
                , diagnosis = diagnosis
            }

        -- Assembles the encounter with the given id, out of an illness
        -- holding the given encounters, all with no measurements.
        assemble id encounters =
            assembleWithLoading [] id encounters

        -- As assemble, with measurements of the listed encounters still loading.
        assembleWithLoading loadingIds id encounters =
            let
                encountersDict =
                    List.map (Tuple.mapFirst toEntityUuid) encounters
                        |> Dict.fromList

                loadingUuids =
                    List.map toEntityUuid loadingIds

                measurementsFor encounterId =
                    if List.member encounterId loadingUuids then
                        Loading

                    else
                        Success emptyAcuteIllnessMeasurements

                db =
                    { emptyModelIndexedDb
                        | acuteIllnessEncounters = Dict.map (\_ encounter -> Success encounter) encountersDict
                        , acuteIllnessMeasurements = Dict.map (\encounterId _ -> measurementsFor encounterId) encountersDict
                        , acuteIllnessEncountersByParticipant = Dict.singleton dummyEncounter.participant (Success encountersDict)
                        , individualParticipants = Dict.singleton dummyEncounter.participant (Success dummyParticipant)
                        , people = Dict.singleton dummyParticipant.person (Success testPerson)
                    }
            in
            generateAssembledData currentDate EverySet.empty (toEntityUuid id) True db
                |> RemoteData.toMaybe

        first =
            ( "first", chwEncounter currentDate 1 NoAcuteIllnessDiagnosis )
    in
    describe "generateAssembledData"
        [ test "a CHW encounter with no other encounters is initial" <|
            \_ ->
                assemble "first" [ first ]
                    |> Maybe.map .initialEncounter
                    |> Expect.equal (Just True)
        , test "a CHW encounter stays initial when a later day's encounter exists" <|
            \_ ->
                assemble "first" [ first, ( "later", chwEncounter nextDay 1 NoAcuteIllnessDiagnosis ) ]
                    |> Maybe.map .initialEncounter
                    |> Expect.equal (Just True)
        , test "a CHW encounter stays initial when a later encounter of the same day exists" <|
            \_ ->
                assemble "first" [ first, ( "later", chwEncounter currentDate 2 NoAcuteIllnessDiagnosis ) ]
                    |> Maybe.map .initialEncounter
                    |> Expect.equal (Just True)
        , test "a later encounter's diagnosis is not taken by an earlier encounter" <|
            \_ ->
                assemble "first" [ first, ( "later", chwEncounter nextDay 1 DiagnosisMalariaUncomplicated ) ]
                    |> Maybe.map .diagnosis
                    |> Expect.equal (Just Nothing)
        , test "a later CHW encounter is subsequent, and takes the earlier encounter's diagnosis" <|
            \_ ->
                assemble "later"
                    [ ( "first", chwEncounter currentDate 1 DiagnosisMalariaUncomplicated )
                    , ( "later", chwEncounter nextDay 1 NoAcuteIllnessDiagnosis )
                    ]
                    |> Maybe.map (\assembled -> ( assembled.initialEncounter, assembled.diagnosis ))
                    |> Expect.equal (Just ( False, Just ( currentDate, DiagnosisMalariaUncomplicated ) ))
        , test "a follow-up takes the diagnosis of the most recent earlier encounter that has one" <|
            \_ ->
                let
                    twoDaysAgo =
                        Date.add Date.Days -2 currentDate

                    yesterday =
                        Date.add Date.Days -1 currentDate
                in
                assemble "today"
                    [ ( "twoDaysAgo", chwEncounter twoDaysAgo 1 DiagnosisFeverOfUnknownOrigin )
                    , ( "yesterday", chwEncounter yesterday 1 DiagnosisMalariaUncomplicated )
                    , ( "today", chwEncounter currentDate 1 NoAcuteIllnessDiagnosis )
                    ]
                    |> Maybe.map .diagnosis
                    |> Expect.equal (Just (Just ( yesterday, DiagnosisMalariaUncomplicated )))
        , test "a follow-up stays a follow-up, with the earlier diagnosis, while earlier measurements load" <|
            \_ ->
                assembleWithLoading [ "first" ]
                    "later"
                    [ ( "first", chwEncounter currentDate 1 DiagnosisMalariaUncomplicated )
                    , ( "later", chwEncounter nextDay 1 NoAcuteIllnessDiagnosis )
                    ]
                    |> Maybe.map (\assembled -> ( assembled.initialEncounter, assembled.diagnosis ))
                    |> Expect.equal (Just ( False, Just ( currentDate, DiagnosisMalariaUncomplicated ) ))
        , test "two CHW encounters with the same date and sequence number are both initial" <|
            \_ ->
                let
                    tied =
                        [ first, ( "twin", chwEncounter currentDate 1 NoAcuteIllnessDiagnosis ) ]
                in
                [ assemble "first" tied, assemble "twin" tied ]
                    |> List.map (Maybe.map .initialEncounter)
                    |> Expect.equal [ Just True, Just True ]
        , test "previous encounters hold only those that came before" <|
            \_ ->
                assemble "middle"
                    [ first
                    , ( "middle", chwEncounter currentDate 2 NoAcuteIllnessDiagnosis )
                    , ( "last", chwEncounter nextDay 1 NoAcuteIllnessDiagnosis )
                    ]
                    |> Maybe.map (.previousEncountersData >> List.map .id)
                    |> Expect.equal (Just [ toEntityUuid "first" ])
        ]



-- FOLLOW-UP VISIT FIXTURES
--
-- These tests run a visit through generateAssembledData, as the screens do,
-- so that a test covers what a health worker sees rather than one helper.
-- An illness is a first visit dayBefore, stored as Simple Cold and Cough
-- unless a test says otherwise, and a follow-up visit today, whose stored
-- diagnosis is empty until the malaria test has been written to it.


dayBefore : NominalDate
dayBefore =
    Date.add Date.Days -1 currentDate


type alias IllnessVisit =
    ( String, AcuteIllnessEncounterModel.AcuteIllnessEncounter, AcuteIllnessMeasurements )


illnessEncounter :
    AcuteIllnessEncounterType
    -> NominalDate
    -> AcuteIllnessDiagnosis
    -> AcuteIllnessEncounterModel.AcuteIllnessEncounter
illnessEncounter encounterType startDate diagnosis =
    { dummyEncounter | encounterType = encounterType, startDate = startDate, diagnosis = diagnosis }


{-| The illness holds exactly the given visits, each with its measurements
loaded.
-}
illnessDb : Person -> List IllnessVisit -> ModelIndexedDb
illnessDb person visits =
    let
        encounters =
            List.map (\( id, encounter, _ ) -> ( toEntityUuid id, encounter )) visits
                |> Dict.fromList
    in
    { emptyModelIndexedDb
        | acuteIllnessEncounters = Dict.map (\_ encounter -> Success encounter) encounters
        , acuteIllnessMeasurements =
            List.map (\( id, _, measurements ) -> ( toEntityUuid id, Success measurements )) visits
                |> Dict.fromList
        , acuteIllnessEncountersByParticipant = Dict.singleton dummyEncounter.participant (Success encounters)
        , individualParticipants = Dict.singleton dummyEncounter.participant (Success dummyParticipant)
        , people = Dict.singleton dummyParticipant.person (Success person)
    }


assembleVisit : Bool -> EverySet SiteFeature -> Person -> String -> List IllnessVisit -> Maybe AssembledData
assembleVisit isChw features person visitId visits =
    generateAssembledData currentDate features (toEntityUuid visitId) isChw (illnessDb person visits)
        |> RemoteData.toMaybe


firstVisit : AcuteIllnessDiagnosis -> IllnessVisit
firstVisit diagnosis =
    ( "first", illnessEncounter AcuteIllnessEncounterCHW dayBefore diagnosis, emptyAcuteIllnessMeasurements )


{-| A visit between the first one and the follow-up, later in the same day as
the first one.
-}
secondVisit : AcuteIllnessDiagnosis -> IllnessVisit
secondVisit diagnosis =
    let
        encounter =
            illnessEncounter AcuteIllnessEncounterCHW dayBefore diagnosis
    in
    ( "second", { encounter | sequenceNumber = 2 }, emptyAcuteIllnessMeasurements )


followUpVisit : AcuteIllnessDiagnosis -> AcuteIllnessMeasurements -> IllnessVisit
followUpVisit storedDiagnosis measurements =
    ( "followUp", illnessEncounter AcuteIllnessEncounterCHW currentDate storedDiagnosis, measurements )


{-| A CHW follow-up of an illness whose first visit found the given diagnosis.
-}
followUpOfIllness : Person -> AcuteIllnessDiagnosis -> AcuteIllnessDiagnosis -> AcuteIllnessMeasurements -> Maybe AssembledData
followUpOfIllness person earlierDiagnosis storedDiagnosis measurements =
    assembleVisit True
        EverySet.empty
        person
        "followUp"
        [ firstVisit earlierDiagnosis, followUpVisit storedDiagnosis measurements ]


coldFollowUp : Person -> AcuteIllnessMeasurements -> Maybe AssembledData
coldFollowUp person measurements =
    followUpOfIllness person DiagnosisSimpleColdAndCough NoAcuteIllnessDiagnosis measurements


firstVisitOnly : Person -> AcuteIllnessMeasurements -> Maybe AssembledData
firstVisitOnly person measurements =
    assembleVisit True
        EverySet.empty
        person
        "first"
        [ ( "first", illnessEncounter AcuteIllnessEncounterCHW currentDate NoAcuteIllnessDiagnosis, measurements ) ]


{-| Everything that makes a follow-up visit complete, apart from Laboratory:
no danger sign, a temperature that asks for the malaria test, and the
child-only and nurse-only exams, which are simply not read for other patients.
-}
followUpMeasurements : AcuteIllnessMeasurements
followUpMeasurements =
    { emptyAcuteIllnessMeasurements
        | dangerSigns = wrapMeasurement (EverySet.singleton NoAcuteIllnessDangerSign)
        , muac = wrapMeasurement (MuacInCm 14)
        , nutrition = wrapMeasurement (EverySet.singleton NormalChildNutrition)
    }
        |> withVitals (Just 38) Nothing Nothing Nothing
        |> withCoreExam EverySet.empty EverySet.empty


withDangerSigns : List AcuteIllnessDangerSign -> AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withDangerSigns signs measurements =
    { measurements | dangerSigns = wrapMeasurement (EverySet.fromList signs) }


withoutFever : AcuteIllnessMeasurements -> AcuteIllnessMeasurements
withoutFever =
    withVitals Nothing Nothing Nothing Nothing


positiveFollowUp : AcuteIllnessMeasurements
positiveFollowUp =
    followUpMeasurements
        |> withMalariaTesting RapidTestPositive


diagnosisOf : Maybe AssembledData -> Maybe (Maybe AcuteIllnessDiagnosis)
diagnosisOf =
    Maybe.map (.diagnosis >> Maybe.map Tuple.second)


chwNextSteps : Maybe AssembledData -> Maybe (List NextStepsTask)
chwNextSteps =
    Maybe.map (resolveNextStepsTasks currentDate True)


{-| The inputs of the Medication Distribution form the visit shows, opened
empty, as it is the first time a health worker reaches it.
-}
medicationFormOf : AssembledData -> List (Html Pages.AcuteIllness.Activity.Model.Msg)
medicationFormOf assembled =
    medicationDistributionFormInputsAndTasks English
        currentDate
        assembled.person
        (Maybe.map Tuple.second assembled.diagnosis)
        emptyModel.nextStepsData.medicationDistributionForm
        |> Tuple.first


expectVisit : (AssembledData -> Expect.Expectation) -> Maybe AssembledData -> Expect.Expectation
expectVisit expectation assembled =
    Maybe.map expectation assembled
        |> Maybe.withDefault (Expect.fail "The visit did not assemble")


{-| What the health worker's Save on the Follow Up form writes: the same
message the Next Steps screen sends, carrying the visit's diagnosis and any
Follow Up already saved on the visit.
-}
savedFollowUpDiagnoses : AssembledData -> List (Maybe AcuteIllnessDiagnosis)
savedFollowUpDiagnoses assembled =
    let
        data =
            emptyModel.nextStepsData

        form =
            data.followUpForm

        model =
            { emptyModel | nextStepsData = { data | followUpForm = { form | option = Just OneDay } } }

        ( _, _, appMsgs ) =
            update SiteRwanda
                Nothing
                assembled.id
                emptyModelIndexedDb
                (SaveFollowUp assembled.participant.person
                    (Maybe.map Tuple.second assembled.diagnosis)
                    assembled.measurements.followUp
                    Nothing
                )
                model
    in
    List.filterMap
        (\msg ->
            case msg of
                App.Model.MsgIndexedDb (Backend.Model.MsgAcuteIllnessEncounter _ (AcuteIllnessEncounterModel.SaveFollowUp _ _ value)) ->
                    Just value.diagnosis

                _ ->
                    Nothing
        )
        appMsgs


{-| The label the screens print for a diagnosis.
-}
diagnosisLabel : AcuteIllnessDiagnosis -> String
diagnosisLabel diagnosis =
    translate English (Translate.AcuteIllnessDiagnosis diagnosis)


{-| The heading of the encounter page, as rendered for the visit.
-}
encounterHeaderOf : Person -> List IllnessVisit -> String -> Query.Single Pages.AcuteIllness.Encounter.Model.Msg
encounterHeaderOf person visits visitId =
    EncounterView.view English
        currentDate
        EverySet.empty
        (toEntityUuid visitId)
        True
        (illnessDb person visits)
        Pages.AcuteIllness.Encounter.Model.emptyModel
        |> Query.fromHtml
        |> Query.find [ class "head" ]


{-| The popup the Next Steps page opens, which is told to show the diagnosis
held by the visit.
-}
expectPopupNames : String -> AssembledData -> Expect.Expectation
expectPopupNames expectedText assembled =
    EncounterView.warningPopup English
        currentDate
        (Maybe.map Tuple.second assembled.diagnosis)
        identity
        assembled
        |> Maybe.map (\popup -> Query.fromHtml popup |> Query.has [ text expectedText ])
        |> Maybe.withDefault (Expect.fail "The diagnosis popup is not shown")



-- FOLLOW-UP VISIT TESTS


followUpMalariaTestTest : Test
followUpMalariaTestTest =
    describe "Acute Illness follow-up visit and its malaria test"
        [ followUpPositiveNoDangerSignTest
        , followUpPositiveDangerSignTest
        , followUpPositiveUnderSixMonthsTest
        , followUpSavedFollowUpTest
        , followUpHeaderAndPopupTest
        , followUpNegativeOrNoTestTest
        , followUpCorrectedTestTest
        , firstVisitUnchangedTest
        , followUpPositiveAndPregnantTest
        , followUpOtherShapesTest
        ]


followUpPositiveNoDangerSignTest : Test
followUpPositiveNoDangerSignTest =
    describe "follow-up, positive test, no danger sign, six months or older"
        [ test "the visit's diagnosis is uncomplicated malaria" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "the visit's diagnosis is dated this visit, not the earlier illness" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> Maybe.map .diagnosis
                    |> Expect.equal (Just (Just ( currentDate, DiagnosisMalariaUncomplicated )))
        , test "the visit's diagnosis is uncomplicated malaria at exactly six months" <|
            \_ ->
                coldFollowUp (personAgedMonths 6) positiveFollowUp
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "Next Steps asks for Medication Distribution and Follow Up" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsMedicationDistribution, NextStepsFollowUp ])
        , test "Next Steps asks for Medication Distribution and Follow Up at exactly six months" <|
            \_ ->
                coldFollowUp (personAgedMonths 6) positiveFollowUp
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsMedicationDistribution, NextStepsFollowUp ])
        , test "the medication form offers Coartem" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> expectVisit
                        (\assembled ->
                            Query.fromHtml (div [] (medicationFormOf assembled))
                                |> Query.findAll [ class "coartem-medication" ]
                                |> Query.count (Expect.equal 1)
                        )
        , test "the medication form offers Coartem at exactly six months" <|
            \_ ->
                coldFollowUp (personAgedMonths 6) positiveFollowUp
                    |> expectVisit
                        (\assembled ->
                            Query.fromHtml (div [] (medicationFormOf assembled))
                                |> Query.findAll [ class "coartem-medication" ]
                                |> Query.count (Expect.equal 1)
                        )
        , test "the diagnosis does not depend on what the earlier illness was" <|
            \_ ->
                List.map
                    (\earlierDiagnosis ->
                        followUpOfIllness testPerson earlierDiagnosis NoAcuteIllnessDiagnosis positiveFollowUp
                            |> diagnosisOf
                    )
                    [ NoAcuteIllnessDiagnosis
                    , DiagnosisFeverOfUnknownOrigin
                    , DiagnosisGastrointestinalInfectionUncomplicated
                    , DiagnosisRespiratoryInfectionComplicated
                    ]
                    |> Expect.equal
                        (List.repeat 4 (Just (Just DiagnosisMalariaUncomplicated)))
        , test "with the condition not improving, the visit's diagnosis is the one the app stores" <|
            \_ ->
                -- Asserts the visit agrees with the diagnosis the app stores for these same
                -- measurements, rather than naming the sign's meaning here.
                coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [ DangerSignConditionNotImproving ])
                    |> expectVisit
                        (\assembled ->
                            Maybe.map Tuple.second assembled.diagnosis
                                |> Expect.equal
                                    (subsequentEncounterDiagnosisUpdate currentDate EverySet.empty True assembled)
                        )
        , test "a nurse's subsequent visit gets uncomplicated malaria too" <|
            \_ ->
                assembleVisit False
                    EverySet.empty
                    testPerson
                    "nurseSubsequent"
                    [ ( "first", illnessEncounter AcuteIllnessEncounterNurse dayBefore DiagnosisSimpleColdAndCough, emptyAcuteIllnessMeasurements )
                    , ( "nurseSubsequent", illnessEncounter AcuteIllnessEncounterNurseSubsequent currentDate NoAcuteIllnessDiagnosis, positiveFollowUp )
                    ]
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "a site with Tuberculosis Management gets uncomplicated malaria too" <|
            \_ ->
                assembleVisit True
                    (EverySet.singleton FeatureTuberculosisManagement)
                    testPerson
                    "followUp"
                    [ firstVisit DiagnosisSimpleColdAndCough, followUpVisit NoAcuteIllnessDiagnosis positiveFollowUp ]
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "a third visit with a positive test is malaria, whichever visit came before" <|
            \_ ->
                assembleVisit True
                    EverySet.empty
                    testPerson
                    "third"
                    [ firstVisit DiagnosisSimpleColdAndCough
                    , secondVisit NoAcuteIllnessDiagnosis
                    , ( "third", illnessEncounter AcuteIllnessEncounterCHW currentDate NoAcuteIllnessDiagnosis, positiveFollowUp )
                    ]
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        ]


followUpPositiveDangerSignTest : Test
followUpPositiveDangerSignTest =
    describe "follow-up, positive test, a danger sign"
        [ test "the visit's diagnosis is complicated malaria" <|
            \_ ->
                coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ])
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaComplicated))
        , test "any danger sign makes it complicated malaria" <|
            \_ ->
                List.map
                    (\sign ->
                        coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [ sign ])
                            |> diagnosisOf
                    )
                    [ DangerSignUnableDrinkSuck
                    , DangerSignVomiting
                    , DangerSignLethargyUnconsciousness
                    , DangerSignRespiratoryDistress
                    , DangerSignSpontaneousBleeding
                    , DangerSignBloodyDiarrhea
                    , DangerSignNewSkinRash
                    ]
                    |> Expect.equal (List.repeat 7 (Just (Just DiagnosisMalariaComplicated)))
        , test "Next Steps asks for Send to Health Centre and Follow Up, not Medication Distribution" <|
            \_ ->
                coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ])
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        , test "Next Steps is the same for a child with a danger sign" <|
            \_ ->
                coldFollowUp (personAgedMonths 24) (positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ])
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        , test "the medication form does not offer Coartem" <|
            \_ ->
                coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ])
                    |> expectVisit
                        (\assembled ->
                            Query.fromHtml (div [] (medicationFormOf assembled))
                                |> Query.findAll [ class "coartem-medication" ]
                                |> Query.count (Expect.equal 0)
                        )
        , test "a nurse's subsequent visit asks for Send to Health Centre and Follow Up" <|
            \_ ->
                assembleVisit False
                    EverySet.empty
                    testPerson
                    "nurseSubsequent"
                    [ ( "first", illnessEncounter AcuteIllnessEncounterNurse dayBefore DiagnosisSimpleColdAndCough, emptyAcuteIllnessMeasurements )
                    , ( "nurseSubsequent", illnessEncounter AcuteIllnessEncounterNurseSubsequent currentDate NoAcuteIllnessDiagnosis, positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ] )
                    ]
                    |> Maybe.map (resolveNextStepsTasks currentDate False)
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        ]


followUpPositiveUnderSixMonthsTest : Test
followUpPositiveUnderSixMonthsTest =
    describe "follow-up, positive test, no danger sign, under six months"
        [ test "Next Steps asks for Send to Health Centre and Follow Up, not Medication Distribution" <|
            \_ ->
                coldFollowUp (personAgedMonths 3) positiveFollowUp
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        , test "the same at five months, the last month under six" <|
            \_ ->
                coldFollowUp (personAgedMonths 5) positiveFollowUp
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        ]


followUpSavedFollowUpTest : Test
followUpSavedFollowUpTest =
    describe "the Follow Up saved on a follow-up visit with a positive test"
        [ test "carries the malaria diagnosis" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> expectVisit
                        (savedFollowUpDiagnoses
                            >> Expect.equal [ Just DiagnosisMalariaUncomplicated ]
                        )
        , test "carries the complicated malaria diagnosis" <|
            \_ ->
                coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ])
                    |> expectVisit
                        (savedFollowUpDiagnoses
                            >> Expect.equal [ Just DiagnosisMalariaComplicated ]
                        )
        , test "carries the malaria diagnosis for a child under six months" <|
            \_ ->
                coldFollowUp (personAgedMonths 3) positiveFollowUp
                    |> expectVisit
                        (savedFollowUpDiagnoses
                            >> Expect.equal [ Just DiagnosisMalariaUncomplicated ]
                        )
        , test "replaces a Follow Up already saved on the visit with the earlier illness" <|
            \_ ->
                let
                    alreadySaved =
                        { positiveFollowUp
                            | followUp =
                                wrapMeasurement
                                    { options = EverySet.singleton OneDay
                                    , resolutionDate = Nothing
                                    , diagnosis = Just DiagnosisSimpleColdAndCough
                                    }
                        }
                in
                coldFollowUp testPerson alreadySaved
                    |> expectVisit
                        (savedFollowUpDiagnoses
                            >> Expect.equal [ Just DiagnosisMalariaUncomplicated ]
                        )
        , test "a follow-up with no positive test still saves the earlier illness" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withMalariaTesting RapidTestNegative)
                    |> expectVisit
                        (savedFollowUpDiagnoses
                            >> Expect.equal [ Just DiagnosisSimpleColdAndCough ]
                        )
        ]


followUpHeaderAndPopupTest : Test
followUpHeaderAndPopupTest =
    let
        visits measurements =
            [ firstVisit DiagnosisSimpleColdAndCough, followUpVisit NoAcuteIllnessDiagnosis measurements ]

        complicated =
            positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ]
    in
    describe "the visit's header and the diagnosis popup"
        [ test "the header names the malaria diagnosis" <|
            \_ ->
                encounterHeaderOf testPerson (visits positiveFollowUp) "followUp"
                    |> Query.has [ text (diagnosisLabel DiagnosisMalariaUncomplicated) ]
        , test "the header no longer names the earlier illness" <|
            \_ ->
                encounterHeaderOf testPerson (visits positiveFollowUp) "followUp"
                    |> Query.hasNot [ text (diagnosisLabel DiagnosisSimpleColdAndCough) ]
        , test "the header names complicated malaria when there is a danger sign" <|
            \_ ->
                encounterHeaderOf testPerson (visits complicated) "followUp"
                    |> Query.has [ text (diagnosisLabel DiagnosisMalariaComplicated) ]
        , test "the diagnosis popup names the malaria diagnosis" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> expectVisit
                        (expectPopupNames (translate English (Translate.AcuteIllnessDiagnosisWarning DiagnosisMalariaUncomplicated)))
        , test "the diagnosis popup names complicated malaria when there is a danger sign" <|
            \_ ->
                coldFollowUp testPerson complicated
                    |> expectVisit
                        (expectPopupNames (translate English (Translate.AcuteIllnessDiagnosisWarning DiagnosisMalariaComplicated)))
        , test "the header keeps the earlier illness with a negative test" <|
            \_ ->
                encounterHeaderOf testPerson (visits (followUpMeasurements |> withMalariaTesting RapidTestNegative)) "followUp"
                    |> Query.has [ text (diagnosisLabel DiagnosisSimpleColdAndCough) ]
        ]


followUpNegativeOrNoTestTest : Test
followUpNegativeOrNoTestTest =
    describe "a follow-up visit with a negative malaria test, or none"
        [ test "a negative test keeps the earlier illness's diagnosis" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withMalariaTesting RapidTestNegative)
                    |> Maybe.map .diagnosis
                    |> Expect.equal (Just (Just ( dayBefore, DiagnosisSimpleColdAndCough )))
        , test "no test keeps the earlier illness's diagnosis" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withoutFever)
                    |> Maybe.map .diagnosis
                    |> Expect.equal (Just (Just ( dayBefore, DiagnosisSimpleColdAndCough )))
        , test "a test with no result keeps the earlier illness's diagnosis" <|
            \_ ->
                List.map
                    (\result ->
                        coldFollowUp testPerson (followUpMeasurements |> withMalariaTesting result)
                            |> diagnosisOf
                    )
                    [ RapidTestIndeterminate, RapidTestUnableToRun, RapidTestUnableToRunAndPregnant ]
                    |> Expect.equal (List.repeat 3 (Just (Just DiagnosisSimpleColdAndCough)))
        , test "a negative test with fever: the same Next Steps as today" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withMalariaTesting RapidTestNegative)
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsHealthEducation, NextStepsFollowUp ])
        , test "a negative test without fever: the same Next Steps as today" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withoutFever |> withMalariaTesting RapidTestNegative)
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsHealthEducation ])
        , test "no test and no fever: the same Next Steps as today" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withoutFever)
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsHealthEducation ])
        , test "no test and a danger sign: the same Next Steps as today" <|
            \_ ->
                coldFollowUp testPerson (followUpMeasurements |> withoutFever |> withDangerSigns [ DangerSignConvulsions ])
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsHealthEducation, NextStepsFollowUp ])
        , test "fever and the test not recorded yet: Next Steps stay closed" <|
            \_ ->
                coldFollowUp testPerson followUpMeasurements
                    |> chwNextSteps
                    |> Expect.equal (Just [])
        , test "a negative test on an illness with no diagnosis yet leaves none" <|
            \_ ->
                followUpOfIllness testPerson NoAcuteIllnessDiagnosis NoAcuteIllnessDiagnosis (followUpMeasurements |> withMalariaTesting RapidTestNegative)
                    |> diagnosisOf
                    |> Expect.equal (Just Nothing)
        , test "no test on an illness already diagnosed as malaria keeps malaria" <|
            \_ ->
                followUpOfIllness testPerson DiagnosisMalariaUncomplicated NoAcuteIllnessDiagnosis (followUpMeasurements |> withoutFever)
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "a visit after a follow-up that found malaria keeps the malaria found there" <|
            \_ ->
                assembleVisit True
                    EverySet.empty
                    testPerson
                    "third"
                    [ firstVisit DiagnosisSimpleColdAndCough
                    , secondVisit DiagnosisMalariaUncomplicated
                    , ( "third", illnessEncounter AcuteIllnessEncounterCHW currentDate NoAcuteIllnessDiagnosis, followUpMeasurements |> withoutFever )
                    ]
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "a positive test on a later visit does not reach back to this one" <|
            \_ ->
                assembleVisit True
                    EverySet.empty
                    testPerson
                    "followUp"
                    [ firstVisit DiagnosisSimpleColdAndCough
                    , followUpVisit NoAcuteIllnessDiagnosis (followUpMeasurements |> withoutFever)
                    , ( "later", illnessEncounter AcuteIllnessEncounterCHW (Date.add Date.Days 1 currentDate) DiagnosisMalariaUncomplicated, positiveFollowUp )
                    ]
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisSimpleColdAndCough))
        ]


followUpCorrectedTestTest : Test
followUpCorrectedTestTest =
    let
        correctedToNegative =
            followUpMeasurements |> withMalariaTesting RapidTestNegative
    in
    describe "a malaria test corrected on the same follow-up visit"
        [ test "corrected from positive to negative brings back the earlier illness's diagnosis" <|
            \_ ->
                -- The encounter still holds the malaria diagnosis the positive test wrote.
                followUpOfIllness testPerson DiagnosisSimpleColdAndCough DiagnosisMalariaUncomplicated correctedToNegative
                    |> Maybe.map .diagnosis
                    |> Expect.equal (Just (Just ( dayBefore, DiagnosisSimpleColdAndCough )))
        , test "corrected from positive to negative with complicated malaria still stored" <|
            \_ ->
                followUpOfIllness testPerson DiagnosisSimpleColdAndCough DiagnosisMalariaComplicated correctedToNegative
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisSimpleColdAndCough))
        , test "corrected to negative on an illness that had no diagnosis leaves none" <|
            \_ ->
                followUpOfIllness testPerson NoAcuteIllnessDiagnosis DiagnosisMalariaUncomplicated correctedToNegative
                    |> diagnosisOf
                    |> Expect.equal (Just Nothing)
        , test "corrected to negative brings back the same Next Steps as a negative test" <|
            \_ ->
                followUpOfIllness testPerson DiagnosisSimpleColdAndCough DiagnosisMalariaUncomplicated correctedToNegative
                    |> chwNextSteps
                    |> Expect.equal
                        (coldFollowUp testPerson correctedToNegative
                            |> chwNextSteps
                        )
        , test "a danger sign removed with the test still positive makes it uncomplicated malaria" <|
            \_ ->
                followUpOfIllness testPerson DiagnosisSimpleColdAndCough DiagnosisMalariaComplicated positiveFollowUp
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        ]


firstVisitUnchangedTest : Test
firstVisitUnchangedTest =
    let
        firstVisitComplete =
            gateBaseChw
                |> withVitals (Just 38) Nothing Nothing Nothing

        childFirstVisit =
            { firstVisitComplete
                | muac = wrapMeasurement (MuacInCm 14)
                , nutrition = wrapMeasurement (EverySet.singleton NormalChildNutrition)
            }

        coldFirstVisit =
            gateBaseChw
                |> withSymptomsRespiratory Cough
                |> withVitals Nothing (Just 25) Nothing Nothing
    in
    describe "a first visit gets the same diagnosis and Next Steps as today"
        [ test "positive test, no danger sign: uncomplicated malaria" <|
            \_ ->
                firstVisitOnly testPerson (firstVisitComplete |> withMalariaTesting RapidTestPositive)
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "positive test, no danger sign: Next Steps" <|
            \_ ->
                firstVisitOnly testPerson (firstVisitComplete |> withMalariaTesting RapidTestPositive)
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsMedicationDistribution, NextStepsFollowUp ])
        , test "positive test, a danger sign at symptoms: complicated malaria" <|
            \_ ->
                firstVisitOnly testPerson (firstVisitComplete |> withSymptomsGeneral SymptomsGeneralConvulsions |> withMalariaTesting RapidTestPositive)
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaComplicated))
        , test "positive test, a danger sign at symptoms: Next Steps" <|
            \_ ->
                firstVisitOnly testPerson (firstVisitComplete |> withSymptomsGeneral SymptomsGeneralConvulsions |> withMalariaTesting RapidTestPositive)
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        , test "positive test, child under six months: Next Steps" <|
            \_ ->
                firstVisitOnly (personAgedMonths 3) (childFirstVisit |> withMalariaTesting RapidTestPositive)
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsSendToHC, NextStepsFollowUp ])
        , test "negative test: fever of unknown origin and Send to Health Centre" <|
            \_ ->
                firstVisitOnly testPerson (firstVisitComplete |> withMalariaTesting RapidTestNegative)
                    |> Maybe.map (\assembled -> ( assembled.diagnosis, resolveNextStepsTasks currentDate True assembled ))
                    |> Expect.equal (Just ( Just ( currentDate, DiagnosisFeverOfUnknownOrigin ), [ NextStepsSendToHC ] ))
        , test "no fever, a cough: simple cold and cough, with no Next Steps for an adult" <|
            \_ ->
                firstVisitOnly testPerson coldFirstVisit
                    |> Maybe.map (\assembled -> ( assembled.diagnosis, resolveNextStepsTasks currentDate True assembled ))
                    |> Expect.equal (Just ( Just ( currentDate, DiagnosisSimpleColdAndCough ), [] ))
        , test "no fever, a cough, a child of two: Medication Distribution and Follow Up" <|
            \_ ->
                firstVisitOnly (personAgedMonths 24)
                    { coldFirstVisit
                        | muac = wrapMeasurement (MuacInCm 14)
                        , nutrition = wrapMeasurement (EverySet.singleton NormalChildNutrition)
                    }
                    |> chwNextSteps
                    |> Expect.equal (Just [ NextStepsMedicationDistribution, NextStepsFollowUp ])
        , test "symptoms not recorded yet: no diagnosis, though the test is positive" <|
            \_ ->
                firstVisitOnly testPerson (emptyAcuteIllnessMeasurements |> withMalariaTesting RapidTestPositive)
                    |> diagnosisOf
                    |> Expect.equal (Just Nothing)
        , test "a nurse's first encounter after a CHW visit is judged as a first visit" <|
            \_ ->
                assembleVisit False
                    EverySet.empty
                    testPerson
                    "nurse"
                    [ firstVisit DiagnosisSimpleColdAndCough
                    , ( "nurse"
                      , illnessEncounter AcuteIllnessEncounterNurse currentDate NoAcuteIllnessDiagnosis
                      , gateBaseNurse |> withVitals (Just 38) Nothing Nothing Nothing |> withMalariaTesting RapidTestPositive
                      )
                    ]
                    |> Maybe.map (\assembled -> ( assembled.initialEncounter, Maybe.map Tuple.second assembled.diagnosis ))
                    |> Expect.equal (Just ( True, Just DiagnosisMalariaUncomplicated ))
        , test "a nurse's first encounter does not fall back on the CHW visit's diagnosis" <|
            \_ ->
                assembleVisit False
                    EverySet.empty
                    testPerson
                    "nurse"
                    [ firstVisit DiagnosisSimpleColdAndCough
                    , ( "nurse", illnessEncounter AcuteIllnessEncounterNurse currentDate NoAcuteIllnessDiagnosis, emptyAcuteIllnessMeasurements )
                    ]
                    |> diagnosisOf
                    |> Expect.equal (Just Nothing)
        , test "a site with Tuberculosis Management: a long cough is a Tuberculosis suspect, even with malaria" <|
            \_ ->
                assembleVisit True
                    (EverySet.singleton FeatureTuberculosisManagement)
                    testPerson
                    "first"
                    [ ( "first"
                      , illnessEncounter AcuteIllnessEncounterCHW currentDate NoAcuteIllnessDiagnosis
                      , gateBaseChw
                            |> withVitals (Just 38) Nothing Nothing Nothing
                            |> withSymptomsRespiratoryDuration Cough symptomMaxDuration
                            |> withMalariaTesting RapidTestPositive
                      )
                    ]
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisTuberculosisSuspect))
        ]


followUpPositiveAndPregnantTest : Test
followUpPositiveAndPregnantTest =
    let
        positiveAndPregnant =
            followUpMeasurements |> withMalariaTesting RapidTestPositiveAndPregnant
    in
    describe "a follow-up visit with a positive-and-pregnant test"
        [ test "the visit's diagnosis is malaria in pregnancy" <|
            \_ ->
                coldFollowUp testPerson positiveAndPregnant
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicatedAndPregnant))
        , test "the visit's diagnosis is the one the app stores for the same test" <|
            \_ ->
                coldFollowUp testPerson positiveAndPregnant
                    |> expectVisit
                        (\assembled ->
                            Maybe.map Tuple.second assembled.diagnosis
                                |> Expect.equal
                                    (subsequentEncounterDiagnosisUpdate currentDate EverySet.empty True assembled)
                        )
        ]


followUpOtherShapesTest : Test
followUpOtherShapesTest =
    describe "other shapes of a follow-up visit's record"
        [ test "the visit's diagnosis is the one the app stores, for each positive combination" <|
            \_ ->
                List.map
                    (\measurements ->
                        coldFollowUp testPerson measurements
                            |> Maybe.map
                                (\assembled ->
                                    Maybe.map Tuple.second assembled.diagnosis
                                        == subsequentEncounterDiagnosisUpdate currentDate EverySet.empty True assembled
                                )
                    )
                    [ positiveFollowUp
                    , positiveFollowUp |> withDangerSigns [ DangerSignConvulsions ]
                    , positiveFollowUp |> withDangerSigns [ DangerSignConditionNotImproving, DangerSignConvulsions ]
                    ]
                    |> Expect.equal (List.repeat 3 (Just True))
        , test "a positive test recorded before the danger signs: Next Steps stay closed" <|
            \_ ->
                coldFollowUp testPerson { positiveFollowUp | dangerSigns = Nothing }
                    |> chwNextSteps
                    |> Expect.equal (Just [])
        , test "a positive test with an empty set of danger signs counts as no danger sign" <|
            \_ ->
                coldFollowUp testPerson (positiveFollowUp |> withDangerSigns [])
                    |> diagnosisOf
                    |> Expect.equal (Just (Just DiagnosisMalariaUncomplicated))
        , test "a follow-up is not treated as a first visit by the assembled record" <|
            \_ ->
                coldFollowUp testPerson positiveFollowUp
                    |> Maybe.map .initialEncounter
                    |> Expect.equal (Just False)
        ]



-- YES/NO QUESTIONS WITH A FOLLOW-UP


{-| The message the page sends when the label `answer` of the Yes/No input
`inputClass` is tapped, read off the rendered inputs.
-}
tapYesNo : String -> String -> List (Html Msg) -> Result String Msg
tapYesNo inputClass answer inputs =
    div [] inputs
        |> Query.fromHtml
        |> Query.find [ class inputClass ]
        |> Query.find [ tag "label", containing [ text answer ] ]
        |> Event.simulate Event.click
        |> Event.toResult


{-| The page after `msgs` ran, in order, on a freshly opened activity whose
encounter holds `measurements` as its saved records.
-}
reopenAndRun : AcuteIllnessMeasurements -> List Msg -> Pages.AcuteIllness.Activity.Model.Model
reopenAndRun measurements msgs =
    let
        encounterId =
            toEntityUuid "encounter"

        db =
            { emptyModelIndexedDb
                | acuteIllnessMeasurements = Dict.singleton encounterId (Success measurements)
            }
    in
    List.foldl
        (\msg model ->
            let
                ( updatedModel, _, _ ) =
                    update SiteRwanda Nothing encounterId db msg model
            in
            updatedModel
        )
        emptyModel
        msgs


{-| A task counts as complete when every one of its questions is answered.
-}
expectTaskComplete : Bool -> ( Int, Int ) -> Expect.Expectation
expectTaskComplete complete ( completed, total ) =
    if complete then
        Expect.equal ( total, total ) ( completed, total )

    else
        completed |> Expect.lessThan total


{-| Prior treatment asks "Did it help?" only after "took the medication: Yes".
Each test reopens a saved record, taps the real Yes/No label, lets the page
handle the message, and then reads what Save would store.
-}
priorTreatmentDidItHelpTest : Test
priorTreatmentDidItHelpTest =
    let
        -- Reopens `saved`, taps `answer` on `inputClass`, and returns what Save would store and the task count.
        change saved ( inputClass, answer ) expectation =
            let
                savedSet =
                    EverySet.fromList saved

                ( inputs, _ ) =
                    treatmentReviewFormWithDefault emptyModel.priorTreatmentData.treatmentReviewForm (Just savedSet)
                        |> treatmentReviewFormInputsAndTasks English
            in
            case tapYesNo inputClass answer inputs of
                Ok msg ->
                    let
                        measurements =
                            { emptyAcuteIllnessMeasurements | treatmentReview = wrapMeasurement savedSet }

                        data =
                            (reopenAndRun measurements [ msg ]).priorTreatmentData
                    in
                    expectation
                        { stored =
                            toTreatmentReviewValueWithDefault (Just savedSet) data.treatmentReviewForm
                                |> Maybe.map (\value -> List.filter (\sign -> EverySet.member sign value) allSigns)
                        , tasks = treatmentTasksCompletedFromTotal measurements data TreatmentReview
                        }

                Err error ->
                    Expect.fail error

        allSigns =
            [ FeverPast6Hours
            , FeverPast6HoursHelped
            , MalariaToday
            , MalariaTodayHelped
            , MalariaWithinPastMonth
            , MalariaWithinPastMonthHelped
            , NoTreatmentReviewSigns
            ]

        storedIs expected result =
            Expect.equal (Just expected) result.stored
    in
    describe "Acute Illness prior treatment: \"Did it help?\" when a saved answer is changed"
        [ describe "Acute Illness prior treatment saved with \"took the medication: Yes, it helped: Yes\", changed to \"took the medication: No\" and saved: the record does not say it helped"
            [ test "fever medication in the past 6 hours" <|
                \_ ->
                    change [ FeverPast6Hours, FeverPast6HoursHelped ] ( "fever-past-6-hours", "No" ) <|
                        storedIs [ NoTreatmentReviewSigns ]
            , test "malaria medication today" <|
                \_ ->
                    change [ MalariaToday, MalariaTodayHelped ] ( "malaria-today", "No" ) <|
                        storedIs [ NoTreatmentReviewSigns ]
            , test "malaria medication within the past month" <|
                \_ ->
                    change [ MalariaWithinPastMonth, MalariaWithinPastMonthHelped ] ( "malaria-within-past-month", "No" ) <|
                        storedIs [ NoTreatmentReviewSigns ]
            , test "the other medications' answers are saved as they were" <|
                \_ ->
                    change
                        [ FeverPast6Hours
                        , FeverPast6HoursHelped
                        , MalariaToday
                        , MalariaTodayHelped
                        , MalariaWithinPastMonth
                        ]
                        ( "fever-past-6-hours", "No" )
                    <|
                        storedIs [ MalariaToday, MalariaTodayHelped, MalariaWithinPastMonth ]
            , test "\"Did it help?\" is no longer asked, so the task is complete" <|
                \_ ->
                    change [ FeverPast6Hours, FeverPast6HoursHelped ]
                        ( "fever-past-6-hours", "No" )
                        (.tasks >> Expect.equal ( 3, 3 ))
            ]
        , describe "Prior treatment records the defect does not touch stay as they are"
            [ test "saved \"took the medication: Yes, it helped: No\", changed to \"No\": the record does not say it helped" <|
                \_ ->
                    change [ FeverPast6Hours ] ( "fever-past-6-hours", "No" ) <|
                        storedIs [ NoTreatmentReviewSigns ]
            , test "saved \"took the medication: Yes, it helped: Yes\", another medication changed to \"No\": the record still says it helped" <|
                \_ ->
                    change [ FeverPast6Hours, FeverPast6HoursHelped, MalariaToday ] ( "malaria-today", "No" ) <|
                        storedIs [ FeverPast6Hours, FeverPast6HoursHelped ]
            , test "saved \"took the medication: Yes, it helped: Yes\", reopened without changes: the same record is saved" <|
                \_ ->
                    toTreatmentReviewValueWithDefault
                        (Just (EverySet.fromList [ FeverPast6Hours, FeverPast6HoursHelped ]))
                        emptyModel.priorTreatmentData.treatmentReviewForm
                        |> Maybe.map (\value -> List.filter (\sign -> EverySet.member sign value) allSigns)
                        |> Expect.equal (Just [ FeverPast6Hours, FeverPast6HoursHelped ])
            ]
        ]


{-| COVID testing asks why the test was not performed after "test performed:
No". Each test reopens a saved record, taps the real Yes/No label, lets the
page handle the messages, and reads the task count and what Save would store.

The patient is a man, so that the pregnancy question never joins the task list.

-}
covidTestNotPerformedReasonTest : Test
covidTestNotPerformedReasonTest =
    let
        person =
            { testPerson | gender = Male }

        measurementsWith saved =
            { emptyAcuteIllnessMeasurements | covidTesting = wrapMeasurement saved }

        result saved msgs =
            let
                data =
                    (reopenAndRun (measurementsWith saved) msgs).laboratoryData
            in
            { stored = toCovidTestingValueWithDefault (Just saved) data.covidTestingForm
            , tasks = laboratoryTasksCompletedFromTotal dummyDate person (measurementsWith saved) data LaboratoryCovidTesting
            }

        -- Reopens `saved`, taps `answer` on "Test performed?", then runs `msgs`.
        change saved answer msgs expectation =
            let
                ( inputs, _ ) =
                    covidTestingFormWithDefault emptyCovidTestingForm (Just saved)
                        |> covidTestingFormInputsAndTasks English dummyDate person
            in
            case tapYesNo "test-performed" answer inputs of
                Ok msg ->
                    expectation (result saved (msg :: msgs))

                Err error ->
                    Expect.fail error

        notPerformed note =
            CovidTestingValue RapidTestUnableToRun note
    in
    describe "Acute Illness COVID test: the reason for not testing when a saved answer is changed"
        [ describe "A COVID test saved as not performed with a reason, changed to performed and saved: the record holds no reason for not testing"
            (List.map
                (\( label, note ) ->
                    test ("saved reason: " ++ label ++ ", result Negative") <|
                        \_ ->
                            change (notPerformed (Just note))
                                "Yes"
                                [ SetCovidTestingBoolInput setCovidTestPositive False ]
                                (.stored >> Expect.equal (Just (CovidTestingValue RapidTestNegative Nothing)))
                )
                [ ( "administered previously", AdministeredPreviously )
                , ( "lack of stock", NonAdministrationLackOfStock )
                , ( "other", NonAdministrationOther )
                , ( "patient declined", NonAdministrationPatientDeclined )
                , ( "patient unable to afford", NonAdministrationPatientUnableToAfford )
                ]
                ++ [ test "result Positive" <|
                        \_ ->
                            change (notPerformed (Just NonAdministrationLackOfStock))
                                "Yes"
                                [ SetCovidTestingBoolInput setCovidTestPositive True ]
                                (.stored >> Maybe.map .administrationNote >> Expect.equal (Just Nothing))
                   , test "saved as not performed while pregnant, result Negative" <|
                        \_ ->
                            change (CovidTestingValue RapidTestUnableToRunAndPregnant (Just NonAdministrationPatientDeclined))
                                "Yes"
                                [ SetCovidTestingBoolInput setCovidTestPositive False ]
                                (.stored >> Maybe.map .administrationNote >> Expect.equal (Just Nothing))
                   , test "the task is complete once the result is answered" <|
                        \_ ->
                            change (notPerformed (Just NonAdministrationLackOfStock))
                                "Yes"
                                [ SetCovidTestingBoolInput setCovidTestPositive False ]
                                (.tasks >> expectTaskComplete True)
                   , test "the task is not complete before the result is answered" <|
                        \_ ->
                            change (notPerformed (Just NonAdministrationLackOfStock))
                                "Yes"
                                []
                                (.tasks >> expectTaskComplete False)
                   ]
            )
        , describe "A COVID test saved as performed, changed to not performed: the reason is unanswered and the task is not complete until a reason is chosen"
            [ test "saved Negative: the task is not complete" <|
                \_ ->
                    change (CovidTestingValue RapidTestNegative Nothing)
                        "No"
                        []
                        (.tasks >> expectTaskComplete False)
            , test "saved Positive: the task is not complete" <|
                \_ ->
                    change (CovidTestingValue RapidTestPositive Nothing)
                        "No"
                        []
                        (.tasks >> expectTaskComplete False)
            , test "once a reason is chosen the task is complete" <|
                \_ ->
                    change (CovidTestingValue RapidTestNegative Nothing)
                        "No"
                        [ SetCovidTestingAdministrationNote NonAdministrationLackOfStock ]
                        (.tasks >> expectTaskComplete True)
            , test "the chosen reason is what gets saved" <|
                \_ ->
                    change (CovidTestingValue RapidTestNegative Nothing)
                        "No"
                        [ SetCovidTestingAdministrationNote NonAdministrationLackOfStock ]
                        (.stored >> Expect.equal (Just (notPerformed (Just NonAdministrationLackOfStock))))
            ]
        , describe "A COVID test saved as not performed with a reason, reopened without changes: the reason is shown selected and the task is complete"
            [ test "the task is complete" <|
                \_ ->
                    (result (notPerformed (Just NonAdministrationPatientDeclined)) []).tasks
                        |> expectTaskComplete True
            , test "the saved reason is ticked" <|
                \_ ->
                    covidTestingFormWithDefault emptyCovidTestingForm (Just (notPerformed (Just NonAdministrationPatientDeclined)))
                        |> covidTestingFormInputsAndTasks English dummyDate person
                        |> Tuple.first
                        |> div []
                        |> Query.fromHtml
                        |> Query.find [ class "why-not" ]
                        |> Query.findAll [ tag "input", class "checked" ]
                        |> Query.count (Expect.equal 1)
            , test "saving it again stores the same record" <|
                \_ ->
                    (result (notPerformed (Just NonAdministrationPatientDeclined)) []).stored
                        |> Expect.equal (Just (notPerformed (Just NonAdministrationPatientDeclined)))
            , test "a different reason chosen replaces the saved one" <|
                \_ ->
                    (result (notPerformed (Just NonAdministrationPatientDeclined)) [ SetCovidTestingAdministrationNote NonAdministrationOther ]).stored
                        |> Expect.equal (Just (notPerformed (Just NonAdministrationOther)))
            ]
        , describe "An older COVID test saved as not performed with no reason, reopened: the reason is unanswered and the task is not complete"
            [ test "the task is not complete" <|
                \_ ->
                    (result (notPerformed Nothing) []).tasks
                        |> expectTaskComplete False
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    result (notPerformed Nothing) [ SetCovidTestingAdministrationNote AdministeredPreviously ]
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just (notPerformed (Just AdministeredPreviously)))
                            ]
            ]
        ]


{-| The subsequent-visit treatment review, driven through the page: each test
reopens a saved record, taps the real Yes/No label, lets the page handle the
messages, and reads the task count and what Save would store.

A stored "no reason" is `NoReasonForNotTakingSign`; stored "no number" is 0
missed doses.

-}
ongoingTreatmentReviewFollowUpTest : Test
ongoingTreatmentReviewFollowUpTest =
    let
        savedWith signs reason doses =
            { signs = EverySet.fromList signs
            , reasonForNotTaking = reason
            , missedDoses = doses
            , adverseEvents = EverySet.singleton NoAdverseEvent
            }

        -- Taken as prescribed, feeling better, no missed doses, no side effects.
        savedAllGood =
            savedWith [ FeelingBetter, TakenAsPrescribed ] NoReasonForNotTakingSign 0

        savedNotTaken reason =
            savedWith [ FeelingBetter ] reason 0

        savedMissed doses =
            savedWith [ FeelingBetter, MissedDoses, TakenAsPrescribed ] NoReasonForNotTakingSign doses

        measurementsWith saved =
            { emptyAcuteIllnessMeasurements | treatmentOngoing = wrapMeasurement saved }

        result saved msgs =
            let
                data =
                    (reopenAndRun (measurementsWith saved) msgs).ongoingTreatmentData
            in
            { stored =
                toOngoingTreatmentReviewValueWithDefault (Just saved) data.treatmentReviewForm
                    |> Maybe.map (\value -> ( value.reasonForNotTaking, value.missedDoses ))
            , tasks = ongoingTreatmentTasksCompletedFromTotal (measurementsWith saved) data OngoingTreatmentReview
            }

        -- Reopens `saved`, taps `answer` on `inputClass`, then runs `msgs`.
        change saved ( inputClass, answer ) msgs expectation =
            let
                ( inputs, _ ) =
                    ongoingTreatmentReviewFormWithDefault emptyModel.ongoingTreatmentData.treatmentReviewForm (Just saved)
                        |> treatmentReviewInputsAndTasks English
                            SetOngoingTreatmentReviewBoolInput
                            SetReasonForNotTaking
                            SetTotalMissedDoses
                            SetAdverseEvent
            in
            case tapYesNo inputClass answer inputs of
                Ok msg ->
                    expectation (result saved (msg :: msgs))

                Err error ->
                    Expect.fail error
    in
    describe "Acute Illness subsequent visit treatment review: follow-ups when a saved answer is changed"
        [ describe "A treatment review saved with \"taken as prescribed: Yes\", changed to \"No\": \"Why not?\" is unanswered and the task is not complete until a reason is chosen"
            [ test "the task is not complete" <|
                \_ ->
                    change savedAllGood
                        ( "taken-as-prescribed", "No" )
                        []
                        (.tasks >> expectTaskComplete False)
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    change savedAllGood ( "taken-as-prescribed", "No" ) [ SetReasonForNotTaking NotTakingNoMoney ] <|
                        Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( NotTakingNoMoney, 0 ))
                            ]
            ]
        , describe "A treatment review saved with \"missed doses: No\", changed to \"Yes\": \"How many doses?\" is empty and the task is not complete until a number is chosen"
            [ test "the task is not complete" <|
                \_ ->
                    change savedAllGood
                        ( "missed-doses", "Yes" )
                        []
                        (.tasks >> expectTaskComplete False)
            , test "once a number is chosen the task is complete and the number is saved" <|
                \_ ->
                    change savedAllGood ( "missed-doses", "Yes" ) [ SetTotalMissedDoses "4" ] <|
                        Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( NoReasonForNotTakingSign, 4 ))
                            ]
            ]
        , describe "A treatment review whose follow-up is no longer asked saves no earlier answer"
            [ test "saved \"taken as prescribed: No\" with a reason, changed to \"Yes\" and saved: the record holds no reason" <|
                \_ ->
                    change (savedNotTaken NotTakingNoMoney) ( "taken-as-prescribed", "Yes" ) [] <|
                        Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( NoReasonForNotTakingSign, 0 ))
                            ]
            , test "saved \"missed doses: Yes\" with 5 doses, changed to \"No\" and saved: the record holds zero doses" <|
                \_ ->
                    change (savedMissed 5) ( "missed-doses", "No" ) [] <|
                        Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( NoReasonForNotTakingSign, 0 ))
                            ]
            ]
        , describe "A treatment review saved with \"No\" and a reason, reopened without changes: the reason is shown selected and the task is complete"
            [ test "saved reason: the task is complete and the same reason is saved" <|
                \_ ->
                    result (savedNotTaken NotTakingAdverseEvent) []
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( NotTakingAdverseEvent, 0 ))
                            ]
            , test "saved 5 missed doses: the task is complete and the same number is saved" <|
                \_ ->
                    result (savedMissed 5) []
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( NoReasonForNotTakingSign, 5 ))
                            ]
            ]
        , describe "An older treatment review saved with \"No\" and no reason, reopened: \"Why not?\" is unanswered and the task is not complete"
            [ test "saved \"taken as prescribed: No\" with no reason: the task is not complete" <|
                \_ ->
                    (result (savedNotTaken NoReasonForNotTakingSign) []).tasks
                        |> expectTaskComplete False
            , test "saved \"missed doses: Yes\" with zero doses: the task is not complete" <|
                \_ ->
                    (result (savedMissed 0) []).tasks
                        |> expectTaskComplete False
            ]
        ]


{-| Referral and health education in Next Steps, driven through the page: each
test reopens a saved record, sends the page the Yes/No message its inputs
send, and reads the task count and what Save would store.

A stored "no reason" is `NoReasonForNonReferral` for a referral and
`NoReasonForNotProvidingHealthEducation` for health education.

-}
nextStepsWhyNotTest : Test
nextStepsWhyNotTest =
    let
        diagnosis =
            Just DiagnosisMalariaUncomplicated

        savedReferred =
            { signs = EverySet.fromList [ HandReferrerForm, ReferToHealthCenter ]
            , reasonForNotSendingToHC = NoReasonForNonReferral
            }

        savedNotReferred reason =
            { signs = EverySet.singleton NoSendToHCSigns
            , reasonForNotSendingToHC = reason
            }

        -- The referral task as a CHW (health centre) or a nurse (hospital) sees it, after `msgs`.
        referral isChw saved msgs =
            let
                measurements =
                    { emptyAcuteIllnessMeasurements | sendToHC = wrapMeasurement saved }

                data =
                    (reopenAndRun measurements msgs).nextStepsData
            in
            { stored =
                toSendToHCValueWithDefault (Just saved) data.sendToHCForm
                    |> Maybe.map (\value -> ( EverySet.member ReferToHealthCenter value.signs, value.reasonForNotSendingToHC ))
            , tasks = nextStepsTasksCompletedFromTotal dummyDate isChw testPerson diagnosis measurements data NextStepsSendToHC
            }

        savedEducated =
            { signs = EverySet.singleton MalariaPrevention
            , reasonForNotProvidingHealthEducation = NoReasonForNotProvidingHealthEducation
            }

        savedNotEducated reason =
            { signs = EverySet.singleton NoHealthEducationSigns
            , reasonForNotProvidingHealthEducation = reason
            }

        education saved msgs =
            let
                measurements =
                    { emptyAcuteIllnessMeasurements | healthEducation = wrapMeasurement saved }

                data =
                    (reopenAndRun measurements msgs).nextStepsData
            in
            { stored =
                toHealthEducationValueWithDefault (Just saved) data.healthEducationForm
                    |> Maybe.map (\value -> ( EverySet.member MalariaPrevention value.signs, value.reasonForNotProvidingHealthEducation ))
            , tasks = nextStepsTasksCompletedFromTotal dummyDate True testPerson diagnosis measurements data NextStepsHealthEducation
            }
    in
    describe "Acute Illness Next Steps: the \"Why not?\" follow-up when a saved answer is changed"
        [ describe "A referral saved with \"Yes\", reopened and changed to \"No\": \"Why not?\" is unanswered and the task is not complete until a reason is chosen"
            [ test "CHW, referral to the health centre: the task is not complete" <|
                \_ ->
                    (referral True savedReferred [ SetReferToHealthCenter False ]).tasks
                        |> expectTaskComplete False
            , test "nurse, referral to the hospital: the task is not complete" <|
                \_ ->
                    (referral False savedReferred [ SetReferToHealthCenter False ]).tasks
                        |> expectTaskComplete False
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    referral True savedReferred [ SetReferToHealthCenter False, SetReasonForNonReferral ClientRefused ]
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( False, ClientRefused ))
                            ]
            ]
        , describe "Health education saved with \"Yes\", reopened and changed to \"No\": \"Why not?\" is unanswered and the task is not complete until a reason is chosen"
            [ test "the task is not complete" <|
                \_ ->
                    (education savedEducated [ SetProvidedEducationForDiagnosis False ]).tasks
                        |> expectTaskComplete False
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    education savedEducated [ SetProvidedEducationForDiagnosis False, SetReasonForNotProvidingHealthEducation PatientRefused ]
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( False, PatientRefused ))
                            ]
            ]
        , describe "A referral or health education saved with \"No\" and a reason, changed to \"Yes\" and saved: the record holds no reason"
            [ test "referral" <|
                \_ ->
                    referral True (savedNotReferred ClientRefused) [ SetReferToHealthCenter True ]
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( True, NoReasonForNonReferral ))
                            ]
            , test "health education" <|
                \_ ->
                    education (savedNotEducated PatientRefused) [ SetProvidedEducationForDiagnosis True ]
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( True, NoReasonForNotProvidingHealthEducation ))
                            ]
            ]
        , describe "A form saved with \"No\" and a reason, reopened without changes: the reason is shown selected and the task is complete"
            [ test "referral: the task is complete and the same reason is saved" <|
                \_ ->
                    referral True (savedNotReferred ClientRefused) []
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( False, ClientRefused ))
                            ]
            , test "health education: the task is complete and the same reason is saved" <|
                \_ ->
                    education (savedNotEducated PatientRefused) []
                        |> Expect.all
                            [ .tasks >> expectTaskComplete True
                            , .stored >> Expect.equal (Just ( False, PatientRefused ))
                            ]
            ]
        , describe "An older record saved with \"No\" and no reason, reopened: \"Why not?\" is unanswered and the task is not complete"
            [ test "referral: the task is not complete" <|
                \_ ->
                    (referral True (savedNotReferred NoReasonForNonReferral) []).tasks
                        |> expectTaskComplete False
            , test "health education: the task is not complete" <|
                \_ ->
                    (education (savedNotEducated NoReasonForNotProvidingHealthEducation) []).tasks
                        |> expectTaskComplete False
            ]
        ]



-- MEDICATION DISTRIBUTION AFTER A CHANGED DIAGNOSIS


{-| An answer to one medicine question. The `String` is the class of the
question's Yes/No input, for example "amoxicillin-medication".
-}
type MedicineAnswer
    = Given String
    | NotGiven String
    | NotGivenBecause String AdministrationNote


{-| The records of a visit, or what went wrong while a health worker was
filling them in.
-}
type alias VisitRecords =
    Result String AcuteIllnessMeasurements


childOfTwo : Person
childOfTwo =
    personAgedMonths 24


{-| A visit with nothing recorded yet, at which Next Steps other than
Medication Distribution are already saved, so that Medication Distribution
alone decides whether the visit can be ended.
-}
otherNextStepsSaved : AcuteIllnessMeasurements
otherNextStepsSaved =
    { emptyAcuteIllnessMeasurements
        | contactsTracing = wrapMeasurement []
        , followUp = wrapMeasurement { options = EverySet.singleton OneDay, resolutionDate = Nothing, diagnosis = Nothing }
        , sendToHC =
            wrapMeasurement
                { signs = EverySet.fromList [ HandReferrerForm, ReferToHealthCenter ]
                , reasonForNotSendingToHC = NoReasonForNonReferral
                }
    }


savedMedication : AcuteIllnessMeasurements -> Maybe MedicationDistributionValue
savedMedication measurements =
    Maybe.map (Tuple.second >> .value) measurements.medicationDistribution


{-| The inputs and tasks of the form, for the given diagnosis, over the visit's
records and whatever is typed into the page.
-}
medicationForm :
    Person
    -> AcuteIllnessDiagnosis
    -> AcuteIllnessMeasurements
    -> Pages.AcuteIllness.Activity.Model.Model
    -> ( List (Html Msg), List (Maybe Bool) )
medicationForm person diagnosis measurements model =
    savedMedication measurements
        |> medicationDistributionFormWithDefault model.nextStepsData.medicationDistributionForm
        |> medicationDistributionFormInputsAndTasks English currentDate person (Just diagnosis)


{-| The "Why not?" options of the given question. Only the ORS and Zinc
questions are ever shown together, ORS first.
-}
reasonOptions : String -> List (Html Msg) -> Query.Single Msg
reasonOptions inputClass inputs =
    div [] inputs
        |> Query.fromHtml
        |> Query.findAll [ class "checkbox-select-input" ]
        |> Query.index
            (if inputClass == "ors-medication" then
                0

             else
                -1
            )


reasonLabel : AdministrationNote -> String
reasonLabel =
    Translate.AdministrationNote >> translate English


{-| Taps the answer on the rendered form, and lets the page handle the message.
-}
giveAnswer :
    Person
    -> AcuteIllnessDiagnosis
    -> AcuteIllnessMeasurements
    -> MedicineAnswer
    -> Pages.AcuteIllness.Activity.Model.Model
    -> Result String Pages.AcuteIllness.Activity.Model.Model
giveAnswer person diagnosis measurements answer model =
    let
        encounterId =
            toEntityUuid "encounter"

        db =
            { emptyModelIndexedDb
                | acuteIllnessMeasurements = Dict.singleton encounterId (Success measurements)
            }

        inputs =
            medicationForm person diagnosis measurements model
                |> Tuple.first

        run msg =
            let
                ( updatedModel, _, _ ) =
                    update SiteRwanda Nothing encounterId db msg model
            in
            updatedModel
    in
    case answer of
        Given inputClass ->
            tapYesNo inputClass "Yes" inputs
                |> Result.map run

        NotGiven inputClass ->
            tapYesNo inputClass "No" inputs
                |> Result.map run

        NotGivenBecause inputClass reason ->
            giveAnswer person diagnosis measurements (NotGiven inputClass) model
                |> Result.andThen
                    (\answeredNo ->
                        medicationForm person diagnosis measurements answeredNo
                            |> Tuple.first
                            |> reasonOptions inputClass
                            |> Query.find [ class "activity", containing [ text (reasonLabel reason) ] ]
                            |> Event.simulate Event.click
                            |> Event.toResult
                            |> Result.map
                                (\msg ->
                                    let
                                        ( updatedModel, _, _ ) =
                                            update SiteRwanda Nothing encounterId db msg answeredNo
                                    in
                                    updatedModel
                                )
                    )


{-| Saves the page's form. The record is written out and read back, as it is on
the device, so an answer that cannot be stored does not count as saved.
-}
saveMedication : AcuteIllnessMeasurements -> Pages.AcuteIllness.Activity.Model.Model -> VisitRecords
saveMedication measurements model =
    toMedicationDistributionValueWithDefault (savedMedication measurements) model.nextStepsData.medicationDistributionForm
        |> Maybe.andThen wrapMeasurement
        |> Result.fromMaybe "Save wrote nothing"
        |> Result.andThen
            (\( id, record ) ->
                encodeMedicationDistribution record
                    |> Json.Encode.object
                    |> Json.Decode.decodeValue decodeMedicationDistribution
                    |> Result.mapError Json.Decode.errorToString
                    |> Result.map (\stored -> { measurements | medicationDistribution = Just ( id, stored ) })
            )


{-| Opens Medication Distribution afresh with the given diagnosis, answers and
saves. Chained, it makes saves one after the other as the diagnosis changes.
-}
saveUnderFor : Person -> AcuteIllnessDiagnosis -> List MedicineAnswer -> VisitRecords -> VisitRecords
saveUnderFor person diagnosis answers =
    Result.andThen
        (\measurements ->
            List.foldl
                (\answer -> Result.andThen (giveAnswer person diagnosis measurements answer))
                (Ok emptyModel)
                answers
                |> Result.andThen (saveMedication measurements)
        )


saveUnder : AcuteIllnessDiagnosis -> List MedicineAnswer -> VisitRecords -> VisitRecords
saveUnder =
    saveUnderFor childOfTwo


withDiagnosis : Person -> AcuteIllnessDiagnosis -> AcuteIllnessMeasurements -> AssembledData
withDiagnosis person diagnosis measurements =
    let
        assembled =
            testAssembled True measurements
    in
    { assembled | person = person, diagnosis = Just ( currentDate, diagnosis ) }


medicationTaskCompleted : AssembledData -> Bool
medicationTaskCompleted assembled =
    nextStepsTaskCompleted currentDate True assembled NextStepsMedicationDistribution


{-| Whether Medication Distribution counts as completed with the diagnosis.
-}
expectCompletedFor : Person -> Bool -> AcuteIllnessDiagnosis -> VisitRecords -> Expect.Expectation
expectCompletedFor person completed diagnosis =
    Result.map (withDiagnosis person diagnosis >> medicationTaskCompleted)
        >> Expect.equal (Ok completed)


expectCompleted : Bool -> AcuteIllnessDiagnosis -> VisitRecords -> Expect.Expectation
expectCompleted =
    expectCompletedFor childOfTwo


{-| The answers selected when the form is reopened with the diagnosis, one for
each question: `Nothing` is a question with no answer. A "No" is followed by
its "Why not?", which is `Just True` once a reason is selected.
-}
expectAnswers : List (Maybe Bool) -> AcuteIllnessDiagnosis -> VisitRecords -> Expect.Expectation
expectAnswers answers diagnosis =
    Result.map (\measurements -> medicationForm childOfTwo diagnosis measurements emptyModel |> Tuple.second)
        >> Expect.equal (Ok answers)


expectReason : String -> AdministrationNote -> AcuteIllnessDiagnosis -> VisitRecords -> Expect.Expectation
expectReason inputClass reason diagnosis records =
    case records of
        Err error ->
            Expect.fail error

        Ok measurements ->
            medicationForm childOfTwo diagnosis measurements emptyModel
                |> Tuple.first
                |> reasonOptions inputClass
                |> Query.find [ class "activity", containing [ class "checked" ] ]
                |> Query.has [ text (reasonLabel reason) ]


expectVisitCanBeEnded : Bool -> AcuteIllnessDiagnosis -> VisitRecords -> Expect.Expectation
expectVisitCanBeEnded canBeEnded diagnosis =
    Result.map
        (\measurements ->
            activityCompleted currentDate True (withDiagnosis childOfTwo diagnosis measurements) AcuteIllnessNextSteps
        )
        >> Expect.equal (Ok canBeEnded)


expectGiven : List MedicationDistributionSign -> VisitRecords -> Expect.Expectation
expectGiven medicines records =
    case records of
        Err error ->
            Expect.fail error

        Ok measurements ->
            savedMedication measurements
                |> Maybe.map (.distributionSigns >> (\signs -> List.filter (\medicine -> EverySet.member medicine signs) medicines))
                |> Expect.equal (Just medicines)


{-| A medicine that is out of stock sends the patient to the health center only
while it is the medicine of the visit's diagnosis.
-}
sendToHCByMedicineOfDiagnosisTest : Test
sendToHCByMedicineOfDiagnosisTest =
    let
        amoxicillinOutOfStock =
            Ok otherNextStepsSaved
                |> saveUnder DiagnosisRespiratoryInfectionUncomplicated
                    [ NotGivenBecause "amoxicillin-medication" NonAdministrationLackOfStock ]

        expectSendToHC expected diagnosis records =
            case records of
                Ok measurements ->
                    withDiagnosis childOfTwo diagnosis measurements
                        |> resolveNextStepsTasks currentDate False
                        |> List.member NextStepsSendToHC
                        |> Expect.equal expected

                Err error ->
                    Expect.fail error
    in
    describe "Send to health center when a medicine is out of stock"
        [ test "Amoxicillin, under pneumonia: sent" <|
            \_ ->
                expectSendToHC True DiagnosisRespiratoryInfectionUncomplicated amoxicillinOutOfStock
        , test "Amoxicillin, the diagnosis then changed to malaria and Coartem given: not sent" <|
            \_ ->
                amoxicillinOutOfStock
                    |> saveUnder DiagnosisMalariaUncomplicated [ Given "coartem-medication" ]
                    |> expectSendToHC False DiagnosisMalariaUncomplicated
        , test "Amoxicillin, the diagnosis then changed to malaria and Coartem declined: not sent" <|
            \_ ->
                amoxicillinOutOfStock
                    |> saveUnder DiagnosisMalariaUncomplicated [ NotGivenBecause "coartem-medication" NonAdministrationPatientDeclined ]
                    |> expectSendToHC False DiagnosisMalariaUncomplicated
        , test "Amoxicillin, the diagnosis then changed to malaria and Coartem out of stock too: sent" <|
            \_ ->
                amoxicillinOutOfStock
                    |> saveUnder DiagnosisMalariaUncomplicated [ NotGivenBecause "coartem-medication" NonAdministrationLackOfStock ]
                    |> expectSendToHC True DiagnosisMalariaUncomplicated
        , test "Zinc known allergy, under gastrointestinal infection: sent" <|
            \_ ->
                Ok otherNextStepsSaved
                    |> saveUnder DiagnosisGastrointestinalInfectionUncomplicated
                        [ Given "ors-medication", NotGivenBecause "zinc-medication" NonAdministrationKnownAllergy ]
                    |> expectSendToHC True DiagnosisGastrointestinalInfectionUncomplicated
        ]


{-| At a first visit a corrected measurement can change the diagnosis after
Medication Distribution was saved. Each medicine question belongs to certain
diagnoses:

  - Simple Cold and Cough: lemon juice or honey (a "No" asks for no reason).
  - Uncomplicated Pneumonia, and Covid-19 with pneumonia: Amoxicillin.
  - Uncomplicated Malaria: Coartem.
  - Uncomplicated Gastrointestinal Infection: ORS and Zinc.

The tests save through the form itself, over a child of two unless they say
otherwise, and then look at the visit under the diagnosis of interest.

-}
medicationAfterDiagnosisChangeTest : Test
medicationAfterDiagnosisChangeTest =
    let
        visit =
            Ok otherNextStepsSaved

        amoxicillin =
            "amoxicillin-medication"

        coartem =
            "coartem-medication"

        lemonJuice =
            "lemon-juice-or-honey-medication"

        ors =
            "ors-medication"

        zinc =
            "zinc-medication"

        cold =
            DiagnosisSimpleColdAndCough

        covidPneumonia =
            DiagnosisPneuminialCovid19

        gastro =
            DiagnosisGastrointestinalInfectionUncomplicated

        malaria =
            DiagnosisMalariaUncomplicated

        pneumonia =
            DiagnosisRespiratoryInfectionUncomplicated

        coldSaved =
            visit |> saveUnder cold [ Given lemonJuice ]

        pneumoniaRefused =
            visit |> saveUnder pneumonia [ NotGivenBecause amoxicillin NonAdministrationPatientDeclined ]

        -- Every change between diagnoses treated with different medicines: name, records
        -- saved under the earlier diagnosis, the later diagnosis, number of its questions.
        changes =
            [ ( "cold (Yes) to pneumonia", coldSaved, ( pneumonia, 1 ) )
            , ( "cold (No) to pneumonia", visit |> saveUnder cold [ NotGiven lemonJuice ], ( pneumonia, 1 ) )
            , ( "cold to malaria", coldSaved, ( malaria, 1 ) )
            , ( "cold to gastrointestinal infection", coldSaved, ( gastro, 2 ) )
            , ( "cold to Covid-19 with pneumonia", coldSaved, ( covidPneumonia, 1 ) )
            , ( "pneumonia (Yes) to cold", visit |> saveUnder pneumonia [ Given amoxicillin ], ( cold, 1 ) )
            , ( "pneumonia (No, with a reason) to cold", pneumoniaRefused, ( cold, 1 ) )
            , ( "pneumonia (Yes) to malaria", visit |> saveUnder pneumonia [ Given amoxicillin ], ( malaria, 1 ) )
            , ( "pneumonia (No, with a reason) to malaria", pneumoniaRefused, ( malaria, 1 ) )
            , ( "malaria (Yes) to pneumonia", visit |> saveUnder malaria [ Given coartem ], ( pneumonia, 1 ) )
            , ( "malaria (No, with a reason) to gastrointestinal infection"
              , visit |> saveUnder malaria [ NotGivenBecause coartem NonAdministrationKnownAllergy ]
              , ( gastro, 2 )
              )
            , ( "malaria (Yes) to cold", visit |> saveUnder malaria [ Given coartem ], ( cold, 1 ) )
            , ( "gastrointestinal infection to malaria", visit |> saveUnder gastro [ Given ors, Given zinc ], ( malaria, 1 ) )
            , ( "gastrointestinal infection to cold", visit |> saveUnder gastro [ Given ors, Given zinc ], ( cold, 1 ) )
            ]

        -- Records that are complete for a diagnosis: name, records, diagnosis, answers shown.
        answered =
            [ ( "lemon juice or honey, Yes", coldSaved, ( cold, [ Just True ] ) )
            , ( "Amoxicillin, Yes", visit |> saveUnder pneumonia [ Given amoxicillin ], ( pneumonia, [ Just True ] ) )
            , ( "Coartem, Yes", visit |> saveUnder malaria [ Given coartem ], ( malaria, [ Just True ] ) )
            , ( "ORS and Zinc, Yes", visit |> saveUnder gastro [ Given ors, Given zinc ], ( gastro, [ Just True, Just True ] ) )
            , ( "Amoxicillin, No with a reason", pneumoniaRefused, ( pneumonia, [ Just False, Just True ] ) )
            , ( "Coartem, No with a reason"
              , visit |> saveUnder malaria [ NotGivenBecause coartem NonAdministrationOther ]
              , ( malaria, [ Just False, Just True ] )
              )
            , ( "ORS, Yes and Zinc, No with a reason"
              , visit |> saveUnder gastro [ Given ors, NotGivenBecause zinc NonAdministrationPatientUnableToAfford ]
              , ( gastro, [ Just True, Just False, Just True ] )
              )
            , ( "ORS and Zinc, No with a reason each"
              , visit
                    |> saveUnder gastro
                        [ NotGivenBecause ors NonAdministrationLackOfStock
                        , NotGivenBecause zinc NonAdministrationKnownAllergy
                        ]
              , ( gastro, [ Just False, Just True, Just False, Just True ] )
              )
            ]

        lemonJuiceRefused =
            visit |> saveUnder cold [ NotGiven lemonJuice ]
    in
    describe "Medication Distribution at a first visit, after the diagnosis changed"
        [ describe "When the diagnosis changes to one treated with another medicine, Medication Distribution is not completed until the questions about that medicine are answered and saved" <|
            List.map
                (\( name, records, ( diagnosis, _ ) ) ->
                    test (name ++ ": not completed") <|
                        \_ -> records |> expectCompleted False diagnosis
                )
                changes
                ++ [ test "nothing saved at all: not completed" <|
                        \_ -> visit |> expectCompleted False pneumonia
                   , test "cold to pneumonia, Amoxicillin then saved as Yes: completed" <|
                        \_ ->
                            coldSaved
                                |> saveUnder pneumonia [ Given amoxicillin ]
                                |> expectCompleted True pneumonia
                   , test "cold to pneumonia, Amoxicillin then saved as No with a reason: completed" <|
                        \_ ->
                            coldSaved
                                |> saveUnder pneumonia [ NotGivenBecause amoxicillin NonAdministrationLackOfStock ]
                                |> expectCompleted True pneumonia
                   , test "pneumonia to cold, lemon juice or honey then saved as No: completed" <|
                        \_ ->
                            pneumoniaRefused
                                |> saveUnder cold [ NotGiven lemonJuice ]
                                |> expectCompleted True cold
                   , test "cold to pneumonia, No saved with no reason: not completed" <|
                        \_ ->
                            coldSaved
                                |> saveUnder pneumonia [ NotGiven amoxicillin ]
                                |> expectCompleted False pneumonia
                   , test "cold to gastrointestinal infection, only ORS answered: not completed" <|
                        \_ ->
                            coldSaved
                                |> saveUnder gastro [ Given ors ]
                                |> expectCompleted False gastro
                   , test "cold to gastrointestinal infection, ORS and Zinc answered: completed" <|
                        \_ ->
                            coldSaved
                                |> saveUnder gastro [ Given ors, NotGivenBecause zinc NonAdministrationKnownAllergy ]
                                |> expectCompleted True gastro
                   , test "cold to pneumonia, saved, to gastrointestinal infection: the third diagnosis is asked about too" <|
                        \_ ->
                            coldSaved
                                |> saveUnder pneumonia [ Given amoxicillin ]
                                |> expectCompleted False gastro
                   , test "pneumonia to Covid-19 with pneumonia, the same medicine: stays completed" <|
                        \_ -> pneumoniaRefused |> expectCompleted True covidPneumonia
                   , test "Covid-19 with pneumonia to pneumonia, the same medicine: stays completed" <|
                        \_ ->
                            visit
                                |> saveUnder covidPneumonia [ Given amoxicillin ]
                                |> expectCompleted True pneumonia
                   , test "changed to a diagnosis with no medicine: Medication Distribution does not hold the visit" <|
                        \_ -> coldSaved |> expectCompleted True DiagnosisFeverOfUnknownOrigin
                   , test "a patient with no birth date, for whom the form has no question: completed once saved" <|
                        \_ ->
                            visit
                                |> saveUnderFor { testPerson | birthDate = Nothing } covidPneumonia []
                                |> expectCompletedFor { testPerson | birthDate = Nothing } True covidPneumonia
                   , test "a follow-up visit that finds malaria: not completed until Coartem is saved" <|
                        \_ ->
                            [ Ok positiveFollowUp
                            , Ok positiveFollowUp |> saveUnderFor testPerson malaria [ Given coartem ]
                            , Ok positiveFollowUp |> saveUnderFor testPerson malaria [ NotGivenBecause coartem NonAdministrationLackOfStock ]
                            ]
                                |> List.map (Result.map (coldFollowUp testPerson >> Maybe.map medicationTaskCompleted))
                                |> Expect.equal [ Ok (Just False), Ok (Just True), Ok (Just True) ]
                   , test "an adult, malaria to Covid-19 with pneumonia: not completed" <|
                        \_ ->
                            visit
                                |> saveUnderFor testPerson malaria [ Given coartem ]
                                |> expectCompletedFor testPerson False covidPneumonia
                   ]
        , describe "The question about the new medicine opens with no answer selected" <|
            List.map
                (\( name, records, ( diagnosis, questions ) ) ->
                    test name <|
                        \_ -> records |> expectAnswers (List.repeat questions Nothing) diagnosis
                )
                changes
                ++ [ test "the page still holds the answers typed under the earlier diagnosis" <|
                        \_ ->
                            giveAnswer childOfTwo cold otherNextStepsSaved (Given lemonJuice) emptyModel
                                |> Result.andThen
                                    (\model ->
                                        saveMedication otherNextStepsSaved model
                                            |> Result.map
                                                (\measurements ->
                                                    medicationForm childOfTwo pneumonia measurements model
                                                        |> Tuple.second
                                                )
                                    )
                                |> Expect.equal (Ok [ Nothing ])
                   , test "the form's task count shows the question as not answered" <|
                        \_ ->
                            coldSaved
                                |> Result.map
                                    (\measurements ->
                                        nextStepsTasksCompletedFromTotal currentDate
                                            True
                                            childOfTwo
                                            (Just pneumonia)
                                            measurements
                                            emptyModel.nextStepsData
                                            NextStepsMedicationDistribution
                                    )
                                |> Expect.equal (Ok ( 0, 1 ))
                   ]
        , describe "The visit cannot be ended while that task is open" <|
            List.map
                (\( name, records, ( diagnosis, _ ) ) ->
                    test name <|
                        \_ -> records |> expectVisitCanBeEnded False diagnosis
                )
                changes
                ++ [ test "cold to pneumonia, Amoxicillin then answered and saved: the visit can be ended" <|
                        \_ ->
                            coldSaved
                                |> saveUnder pneumonia [ Given amoxicillin ]
                                |> expectVisitCanBeEnded True pneumonia
                   , test "the respiratory rate of a coughing child is corrected from 25 to 60: the visit cannot be ended until Amoxicillin is answered" <|
                        \_ ->
                            let
                                withRespiratoryRate rate measurements =
                                    { measurements
                                        | muac = wrapMeasurement (MuacInCm 14)
                                        , nutrition = wrapMeasurement (EverySet.singleton NormalChildNutrition)
                                    }
                                        |> withSymptomsGeneral NoSymptomsGeneral
                                        |> withSymptomsRespiratory Cough
                                        |> withSymptomsGI NoSymptomsGI EverySet.empty
                                        |> withAcuteFindings EverySet.empty EverySet.empty
                                        |> withVitals Nothing (Just rate) Nothing Nothing

                                -- The diagnosis the visit has, and whether Next Steps are completed.
                                look =
                                    Result.map
                                        (firstVisitOnly childOfTwo
                                            >> Maybe.map
                                                (\assembled ->
                                                    ( Maybe.map Tuple.second assembled.diagnosis
                                                    , activityCompleted currentDate True assembled AcuteIllnessNextSteps
                                                    )
                                                )
                                        )

                                before =
                                    Result.map (withRespiratoryRate 25) coldSaved

                                corrected =
                                    Result.map (withRespiratoryRate 60) before
                            in
                            [ look before
                            , look corrected
                            , look (saveUnder pneumonia [ Given amoxicillin ] corrected)
                            ]
                                |> Expect.equal
                                    [ Ok (Just ( Just cold, True ))
                                    , Ok (Just ( Just pneumonia, False ))
                                    , Ok (Just ( Just pneumonia, True ))
                                    ]
                   ]
        , describe "A saved Yes, and a saved No with its reason, are shown again as saved when the task is reopened with the same diagnosis, and the task stays completed" <|
            List.concatMap
                (\( name, records, ( diagnosis, answers ) ) ->
                    [ test (name ++ ": shown as saved") <|
                        \_ -> records |> expectAnswers answers diagnosis
                    , test (name ++ ": completed, also after it is saved again unchanged") <|
                        \_ ->
                            [ records, records |> saveUnder diagnosis [] ]
                                |> List.map (Result.map (withDiagnosis childOfTwo diagnosis >> medicationTaskCompleted))
                                |> Expect.equal [ Ok True, Ok True ]
                    ]
                )
                answered
                ++ [ test "the reason for not giving Amoxicillin is shown" <|
                        \_ -> pneumoniaRefused |> expectReason amoxicillin NonAdministrationPatientDeclined pneumonia
                   , test "a reason for ORS and another one for Zinc are each shown" <|
                        \_ ->
                            visit
                                |> saveUnder gastro
                                    [ NotGivenBecause ors NonAdministrationLackOfStock
                                    , NotGivenBecause zinc NonAdministrationKnownAllergy
                                    ]
                                |> Expect.all
                                    [ expectReason ors NonAdministrationLackOfStock gastro
                                    , expectReason zinc NonAdministrationKnownAllergy gastro
                                    ]
                   , test "a reason changed and saved again: the new reason is shown" <|
                        \_ ->
                            pneumoniaRefused
                                |> saveUnder pneumonia [ NotGivenBecause amoxicillin NonAdministrationKnownAllergy ]
                                |> Expect.all
                                    [ expectReason amoxicillin NonAdministrationKnownAllergy pneumonia
                                    , expectCompleted True pneumonia
                                    ]
                   , test "No with a reason changed to Yes and saved: Yes is shown" <|
                        \_ ->
                            pneumoniaRefused
                                |> saveUnder pneumonia [ Given amoxicillin ]
                                |> Expect.all
                                    [ expectAnswers [ Just True ] pneumonia
                                    , expectCompleted True pneumonia
                                    ]
                   , test "Yes changed to No with a reason and saved: No is shown" <|
                        \_ ->
                            visit
                                |> saveUnder pneumonia [ Given amoxicillin ]
                                |> saveUnder pneumonia [ NotGivenBecause amoxicillin NonAdministrationOther ]
                                |> Expect.all
                                    [ expectAnswers [ Just False, Just True ] pneumonia
                                    , expectCompleted True pneumonia
                                    ]
                   , test "saved Yes, another medicine answered under another diagnosis, and back: Yes is shown" <|
                        \_ ->
                            visit
                                |> saveUnder pneumonia [ Given amoxicillin ]
                                |> saveUnder malaria [ NotGivenBecause coartem NonAdministrationKnownAllergy ]
                                |> Expect.all
                                    [ expectAnswers [ Just True ] pneumonia
                                    , expectCompleted True pneumonia
                                    ]
                   , test "saved No with a reason, Yes to another medicine under another diagnosis, and back: No and its reason are shown" <|
                        \_ ->
                            pneumoniaRefused
                                |> saveUnder malaria [ Given coartem ]
                                |> Expect.all
                                    [ expectAnswers [ Just False, Just True ] pneumonia
                                    , expectReason amoxicillin NonAdministrationPatientDeclined pneumonia
                                    , expectCompleted True pneumonia
                                    ]
                   , test "saved No with a reason, No with another reason under another diagnosis, and back: No and its own reason are shown" <|
                        \_ ->
                            pneumoniaRefused
                                |> saveUnder malaria [ NotGivenBecause coartem NonAdministrationKnownAllergy ]
                                |> Expect.all
                                    [ expectAnswers [ Just False, Just True ] pneumonia
                                    , expectReason amoxicillin NonAdministrationPatientDeclined pneumonia
                                    , expectCompleted True pneumonia
                                    ]
                   ]
        , describe "A saved No for lemon juice or honey, which has no reason, is also shown again as No, and the task stays completed"
            [ test "shown as No" <|
                \_ -> lemonJuiceRefused |> expectAnswers [ Just False ] cold
            , test "completed, and the visit can be ended" <|
                \_ ->
                    lemonJuiceRefused
                        |> Expect.all [ expectCompleted True cold, expectVisitCanBeEnded True cold ]
            , test "saved again unchanged: still No and completed" <|
                \_ ->
                    lemonJuiceRefused
                        |> saveUnder cold []
                        |> Expect.all [ expectAnswers [ Just False ] cold, expectCompleted True cold ]
            , test "Yes changed to No and saved: No and completed" <|
                \_ ->
                    coldSaved
                        |> saveUnder cold [ NotGiven lemonJuice ]
                        |> Expect.all [ expectAnswers [ Just False ] cold, expectCompleted True cold ]
            , test "No changed to Yes and saved: Yes and completed" <|
                \_ ->
                    lemonJuiceRefused
                        |> saveUnder cold [ Given lemonJuice ]
                        |> Expect.all [ expectAnswers [ Just True ] cold, expectCompleted True cold ]
            , test "answered after Amoxicillin was given for pneumonia: No and completed" <|
                \_ ->
                    visit
                        |> saveUnder pneumonia [ Given amoxicillin ]
                        |> saveUnder cold [ NotGiven lemonJuice ]
                        |> Expect.all [ expectAnswers [ Just False ] cold, expectCompleted True cold ]
            , test "Amoxicillin given for pneumonia in between, and back to cold: No and completed" <|
                \_ ->
                    lemonJuiceRefused
                        |> saveUnder pneumonia [ Given amoxicillin ]
                        |> Expect.all [ expectAnswers [ Just False ] cold, expectCompleted True cold ]
            , test "Amoxicillin refused in between, and back to cold: No and completed" <|
                \_ ->
                    lemonJuiceRefused
                        |> saveUnder pneumonia [ NotGivenBecause amoxicillin NonAdministrationPatientDeclined ]
                        |> Expect.all [ expectAnswers [ Just False ] cold, expectCompleted True cold ]
            , test "it is not a medicine given: the next visit has no Ongoing Treatment to review" <|
                \_ ->
                    lemonJuiceRefused
                        |> Result.toMaybe
                        |> Maybe.andThen
                            (\measurements ->
                                assembleVisit True
                                    EverySet.empty
                                    childOfTwo
                                    "followUp"
                                    [ ( "first", illnessEncounter AcuteIllnessEncounterCHW dayBefore cold, measurements )
                                    , followUpVisit NoAcuteIllnessDiagnosis emptyAcuteIllnessMeasurements
                                    ]
                            )
                        |> Maybe.map (\assembled -> expectActivity currentDate True assembled AcuteIllnessOngoingTreatment)
                        |> Expect.equal (Just False)
            ]
        , describe "A medicine already recorded as given under the earlier diagnosis stays recorded"
            [ test "lemon juice or honey, after Amoxicillin is given" <|
                \_ ->
                    coldSaved
                        |> saveUnder pneumonia [ Given amoxicillin ]
                        |> expectGiven [ LemonJuiceOrHoney, Amoxicillin ]
            , test "lemon juice or honey, after Amoxicillin is not given" <|
                \_ ->
                    coldSaved
                        |> saveUnder pneumonia [ NotGivenBecause amoxicillin NonAdministrationLackOfStock ]
                        |> expectGiven [ LemonJuiceOrHoney ]
            , test "Amoxicillin, after lemon juice or honey is not given" <|
                \_ ->
                    visit
                        |> saveUnder pneumonia [ Given amoxicillin ]
                        |> saveUnder cold [ NotGiven lemonJuice ]
                        |> expectGiven [ Amoxicillin ]
            , test "ORS and Zinc, after Coartem is given" <|
                \_ ->
                    visit
                        |> saveUnder gastro [ Given ors, Given zinc ]
                        |> saveUnder malaria [ Given coartem ]
                        |> expectGiven [ ORS, Zinc, Coartem ]
            , test "Coartem, after ORS and Zinc are not given" <|
                \_ ->
                    visit
                        |> saveUnder malaria [ Given coartem ]
                        |> saveUnder gastro
                            [ NotGivenBecause ors NonAdministrationLackOfStock
                            , NotGivenBecause zinc NonAdministrationLackOfStock
                            ]
                        |> expectGiven [ Coartem ]
            , test "all of them, after three changes of the diagnosis" <|
                \_ ->
                    coldSaved
                        |> saveUnder pneumonia [ Given amoxicillin ]
                        |> saveUnder malaria [ Given coartem ]
                        |> saveUnder gastro [ Given ors, Given zinc ]
                        |> expectGiven [ LemonJuiceOrHoney, Amoxicillin, Coartem, ORS, Zinc ]
            ]
        ]
