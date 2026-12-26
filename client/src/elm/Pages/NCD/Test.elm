module Pages.NCD.Test exposing (all)

import App.Model
import AssocList as Dict
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterType(..))
import Backend.Measurement.Decoder exposing (decodeNCDReferral)
import Backend.Measurement.Encoder exposing (encodeNCDReferral)
import Backend.Measurement.Model
    exposing
        ( CreatinineTestValue
        , GlucoseValue(..)
        , LaboratoryTest(..)
        , Measurement
        , MedicalCondition(..)
        , NCDMeasurements
        , NonReferralSign(..)
        , OutsideCareMedication(..)
        , OutsideCareSign(..)
        , PhaseRecorded(..)
        , ProteinValue(..)
        , RandomBloodSugarTestValue
        , ReasonForNonReferral(..)
        , RecommendedTreatmentSign(..)
        , ReferToFacilitySign(..)
        , ReferralFacility(..)
        , ReferralValue
        , TestExecutionNote(..)
        , TestPrerequisite(..)
        , TestResult(..)
        , UrineDipstickTestValue
        )
import Backend.Measurement.Utils exposing (getCurrentReasonForNonReferral, laboratoryTestToString)
import Backend.Model exposing (emptyModelIndexedDb)
import Backend.NCDActivity.Model exposing (NCDActivity(..))
import Backend.NCDEncounter.Model as NCDEncounterModel
import Backend.NCDEncounter.Types exposing (NCDDiagnosis(..))
import Date
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (Html)
import Json.Decode
import Json.Encode
import Maybe.Extra
import Measurement.Model exposing (LaboratoryTask(..), RangedMeasurement(..), emptyOutsideCareForm, emptyRandomBloodSugarTestForm)
import Measurement.Utils exposing (outsideCareFormWithDefault, rdtKnownAsPositiveUpdate, rdtTestPerformedUpdate, setOutsideCareGivenMedicine, setOutsideCareGivenNewDiagnosis, setOutsideCarePlannedFollowUp, setOutsideCareSeenAtAnotherFacility, toHIVTestValueWithDefault, toOutsideCareValueWithDefault, toPregnancyTestValueWithDefault, toRandomBloodSugarTestValueWithDefault)
import Pages.NCD.Activity.Model exposing (Msg(..), emptyModel)
import Pages.NCD.Activity.Types exposing (NextStepsTask(..))
import Pages.NCD.Activity.Update
import Pages.NCD.Activity.Utils exposing (activityCompleted, expectLaboratoryTask, nextStepsTaskCompleted, resolveNextStepsTasks, resolvePreviousMaybeValue)
import Pages.NCD.Activity.View
import Pages.NCD.Model exposing (AssembledData, NCDEncounterPhase(..), PreviousEncounterData, ReferralForm, emptyReferralForm)
import Pages.NCD.ProgressReport.Svg exposing (viewBloodGlucoseByTime, viewBloodPressureByTime, viewHbA1cByTime)
import Pages.NCD.RecurrentActivity.Model as RecurrentModel
import Pages.NCD.RecurrentActivity.Types as RecurrentTypes
import Pages.NCD.RecurrentActivity.Update as RecurrentUpdate
import Pages.NCD.RecurrentActivity.Utils as RecurrentUtils exposing (labsResultsValueWithResult, resolveLaboratoryResultTasks, resolvedLabsResultsValue, withCompletedTestsFromMeasurements)
import Pages.NCD.Utils
    exposing
        ( generateAssembledData
        , generateNCDDiagnoses
        , lowerHypertensionStageCondition
        , patientIsPregnant
        , referForRenalComplications
        , referralFormWithDefault
        , referralFormWithDefaultInitialPhase
        , referralFormWithDefaultRecurrentPhase
        , resolveReferralInputsAndTasks
        , stage1BloodPressureCondition
        , stage2BloodPressureCondition
        , stage3BloodPressureCondition
        , toReferralValueWithDefaultInitialPhase
        , toReferralValueWithDefaultRecurrentPhase
        )
import Pages.Report.Model exposing (LabResultsCurrentMode(..), LabResultsHistoryMode(..), RandomBloodSugarResult(..))
import Pages.Report.View exposing (viewLabResultsHistoryPane, viewLabResultsPane)
import Regex
import RemoteData
import Restful.Endpoint exposing (EntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, tag, text)
import Test.Runner
import TestFixtures exposing (outsideCareMembers, sameListMembers, sameOutsideCare, testPerson)
import Time
import Translate.Model exposing (Language(..))



-- Expected hypertension staging comes from the NCDs tab of the clinical sheet
-- (the independent oracle), tested at the band boundaries:
--   Stage 1: systolic 140-159 AND diastolic 90-99
--   Stage 2: systolic 160-179 OR  diastolic 100-109
--   Stage 3: systolic >=180   OR  diastolic >=110
--
-- FINDING: for Stage 1 the code uses OR (either value elevated), NOT the
-- sheet's AND. The systolic bands here use a normal diastolic (and vice versa),
-- so they only pass because of that OR; per the sheet they would be False.
-- These pin current behavior and are marked [FINDING]. (Stages 2 and 3 are OR
-- in both code and sheet, so those tests assert the oracle directly.)


stage1Test : Test
stage1Test =
    describe "stage1BloodPressureCondition (sheet: sys 140-159 AND dia 90-99)"
        [ test "both elevated (150/95) -> True" <|
            \_ -> stage1BloodPressureCondition 150 95 |> Expect.equal True
        , test "both normal (130/85) -> False" <|
            \_ -> stage1BloodPressureCondition 130 85 |> Expect.equal False
        , test "sys 139 (dia normal) -> False (below band)" <|
            \_ -> stage1BloodPressureCondition 139 85 |> Expect.equal False
        , test "sys 140 (dia normal) -> True [FINDING: code OR; sheet AND -> False]" <|
            \_ -> stage1BloodPressureCondition 140 85 |> Expect.equal True
        , test "sys 159 (dia normal) -> True (top of band) [FINDING: code OR]" <|
            \_ -> stage1BloodPressureCondition 159 85 |> Expect.equal True
        , test "sys 160 (dia normal) -> False (into stage-2 band)" <|
            \_ -> stage1BloodPressureCondition 160 85 |> Expect.equal False
        , test "dia 89 (sys normal) -> False (below band)" <|
            \_ -> stage1BloodPressureCondition 130 89 |> Expect.equal False
        , test "dia 90 (sys normal) -> True [FINDING: code OR; sheet AND -> False]" <|
            \_ -> stage1BloodPressureCondition 130 90 |> Expect.equal True
        , test "dia 99 (sys normal) -> True (top of band) [FINDING: code OR]" <|
            \_ -> stage1BloodPressureCondition 130 99 |> Expect.equal True
        , test "dia 100 (sys normal) -> False (into stage-2 band)" <|
            \_ -> stage1BloodPressureCondition 130 100 |> Expect.equal False
        ]


stage2Test : Test
stage2Test =
    describe "stage2BloodPressureCondition (sheet: sys 160-179 OR dia 100-109)"
        [ test "both elevated (170/105) -> True" <|
            \_ -> stage2BloodPressureCondition 170 105 |> Expect.equal True
        , test "both in stage-1 range (150/95) -> False" <|
            \_ -> stage2BloodPressureCondition 150 95 |> Expect.equal False
        , test "sys 159 -> False (below band)" <|
            \_ -> stage2BloodPressureCondition 159 85 |> Expect.equal False
        , test "sys 160 -> True (bottom of band)" <|
            \_ -> stage2BloodPressureCondition 160 85 |> Expect.equal True
        , test "sys 179 -> True (top of band)" <|
            \_ -> stage2BloodPressureCondition 179 85 |> Expect.equal True
        , test "sys 180 -> False (into stage-3 band)" <|
            \_ -> stage2BloodPressureCondition 180 85 |> Expect.equal False
        , test "dia 99 -> False (below band)" <|
            \_ -> stage2BloodPressureCondition 130 99 |> Expect.equal False
        , test "dia 100 -> True (bottom of band)" <|
            \_ -> stage2BloodPressureCondition 130 100 |> Expect.equal True
        , test "dia 109 -> True (top of band)" <|
            \_ -> stage2BloodPressureCondition 130 109 |> Expect.equal True
        , test "dia 110 -> False (into stage-3 band)" <|
            \_ -> stage2BloodPressureCondition 130 110 |> Expect.equal False
        ]


stage3Test : Test
stage3Test =
    describe "stage3BloodPressureCondition (sheet: sys >=180 OR dia >=110)"
        [ test "sys 179 -> False" <|
            \_ -> stage3BloodPressureCondition 179 85 |> Expect.equal False
        , test "sys 180 -> True (boundary)" <|
            \_ -> stage3BloodPressureCondition 180 85 |> Expect.equal True
        , test "dia 109 -> False" <|
            \_ -> stage3BloodPressureCondition 130 109 |> Expect.equal False
        , test "dia 110 -> True (boundary)" <|
            \_ -> stage3BloodPressureCondition 130 110 |> Expect.equal True
        , test "both very high (200/120) -> True" <|
            \_ -> stage3BloodPressureCondition 200 120 |> Expect.equal True
        , test "stage-1 range (150/95) -> False" <|
            \_ -> stage3BloodPressureCondition 150 95 |> Expect.equal False
        ]


lowerHypertensionStageTest : Test
lowerHypertensionStageTest =
    -- Oracle: the Vitals tab adult systolic low alert is 100 mmHg.
    describe "lowerHypertensionStageCondition (sys < 100)"
        [ test "sys 99 -> True" <|
            \_ -> lowerHypertensionStageCondition 99 0 |> Expect.equal True
        , test "sys 100 -> False (boundary)" <|
            \_ -> lowerHypertensionStageCondition 100 0 |> Expect.equal False
        , test "normal/high sys 140 -> False" <|
            \_ -> lowerHypertensionStageCondition 140 90 |> Expect.equal False
        ]



-- END-TO-END generateNCDDiagnoses
--
-- ORACLE: the NCDs tab of the clinical sheet. Its diagnosis combos are SETS
-- (e.g. "Stage 1 with Renal Complications" = {Stage1, RenalComplications}).
--
-- No-op constraint that makes the full pipeline reduce to "the set of directly
-- matched diagnoses": every fixture is a FIRST encounter --
-- encounter.diagnoses = EverySet.empty AND previousEncountersData = []. With
-- both empty, resolveCurrentHypertensionCondition returns Nothing, so the
-- hypertension-hierarchy step (applyHypertensionDiagnosesLogic) and the
-- determined-conditions filter (filterDiagnosesOfDeterminedConditions) are
-- both no-ops, and generateNCDDiagnoses == the matcher set.


dummyDate : NominalDate
dummyDate =
    Date.fromCalendarDate 2020 Time.Jun 1


{-| Wrap a measurement value into the shape stored on `NCDMeasurements`, with
`dummyDate` as `dateMeasured`.
-}
wrapMeasurement : value -> Maybe ( EntityUuid id, Measurement encounter value )
wrapMeasurement value =
    TestFixtures.wrapMeasurement dummyDate value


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



-- VALUE BUILDERS


creatinineValueWith : Float -> CreatinineTestValue
creatinineValueWith creatinineResult =
    { executionNote = TestNoteRunToday
    , executionDate = Nothing
    , creatinineResult = Just creatinineResult
    , bunResult = Nothing
    }


{-| Urine dipstick value with only the protein reading set; the matcher reads
`.protein` (renal) and `.glucose` (diabetes), both defaulted otherwise.
-}
urineProteinValue : ProteinValue -> UrineDipstickTestValue
urineProteinValue protein =
    { testVariant = Nothing
    , executionNote = TestNoteRunToday
    , executionDate = Nothing
    , testPrerequisites = Nothing
    , protein = Just protein
    , ph = Nothing
    , glucose = Nothing
    , leukocytes = Nothing
    , nitrite = Nothing
    , urobilinogen = Nothing
    , haemoglobin = Nothing
    , ketone = Nothing
    , bilirubin = Nothing
    }


randomBloodSugarValue : Bool -> Float -> RandomBloodSugarTestValue encounterId
randomBloodSugarValue fasting sugar =
    { executionNote = TestNoteRunToday
    , executionDate = Nothing
    , testPrerequisites =
        Just
            (if fasting then
                EverySet.singleton PrerequisiteFastFor12h

             else
                EverySet.empty
            )
    , sugarCount = Just sugar
    , originatingEncounter = Nothing
    }



-- MEASUREMENT SETTERS


withVitals : Float -> Float -> NCDMeasurements -> NCDMeasurements
withVitals sys dia measurements =
    { measurements | vitals = wrapMeasurement (TestFixtures.vitalsValueWith sys dia) }


withCoMorbidities : EverySet MedicalCondition -> NCDMeasurements -> NCDMeasurements
withCoMorbidities conditions measurements =
    { measurements | coMorbidities = wrapMeasurement conditions }


withCreatinine : Float -> NCDMeasurements -> NCDMeasurements
withCreatinine result measurements =
    { measurements | creatinineTest = wrapMeasurement (creatinineValueWith result) }


withUrineProtein : ProteinValue -> NCDMeasurements -> NCDMeasurements
withUrineProtein protein measurements =
    { measurements | urineDipstickTest = wrapMeasurement (urineProteinValue protein) }


withUrineGlucose : GlucoseValue -> NCDMeasurements -> NCDMeasurements
withUrineGlucose glucose measurements =
    { measurements | urineDipstickTest = wrapMeasurement (TestFixtures.urineGlucoseValue glucose) }


withRandomBloodSugar : Bool -> Float -> NCDMeasurements -> NCDMeasurements
withRandomBloodSugar fasting sugar measurements =
    { measurements | randomBloodSugarTest = wrapMeasurement (randomBloodSugarValue fasting sugar) }


{-| Pregnancy test as recorded on an encounter, with no execution date -- the
shape it has when the patient is reported as known to be pregnant, and when
the test was not performed. The encounter date is then used as the date of
the answer.
-}
withPregnancyTest : TestExecutionNote -> Maybe TestResult -> NCDMeasurements -> NCDMeasurements
withPregnancyTest executionNote testResult measurements =
    { measurements
        | pregnancyTest =
            wrapMeasurement
                { executionNote = executionNote
                , executionDate = Nothing
                , testResult = testResult
                }
    }


{-| Pregnancy test performed on a given date. This is the shape that used to
stop the test being offered at any later encounter.
-}
withPregnancyTestOn : NominalDate -> TestResult -> NCDMeasurements -> NCDMeasurements
withPregnancyTestOn executionDate testResult measurements =
    { measurements
        | pregnancyTest =
            wrapMeasurement
                { executionNote = TestNoteRunToday
                , executionDate = Just executionDate
                , testResult = Just testResult
                }
    }



-- ASSEMBLED DATA FIXTURE


{-| Dummy NCD encounter, carrying no diagnoses. With the history empty too, the
hypertension-hierarchy / determined-conditions pipeline steps are no-ops.
`assembledWithHistory` overrides `diagnoses` where a re-assessment is under test.
-}
dummyEncounter : NCDEncounterModel.NCDEncounter
dummyEncounter =
    { participant = toEntityUuid "dummy-participant"
    , startDate = dummyDate
    , endDate = Nothing
    , diagnoses = EverySet.empty
    , deleted = False
    , shard = Nothing
    }


dummyParticipant : IndividualEncounterParticipant
dummyParticipant =
    TestFixtures.testParticipant dummyDate NCDEncounter


{-| Build a first-encounter `AssembledData` for the given measurements.
`previousEncountersData = []` (combined with empty `encounter.diagnoses`)
is what keeps the full pipeline a no-op around the matcher.
-}
ncdAssembled : NCDMeasurements -> AssembledData
ncdAssembled measurements =
    { id = toEntityUuid "dummy-encounter"
    , encounter = dummyEncounter
    , participant = dummyParticipant
    , person = testPerson
    , measurements = measurements
    , previousEncountersData = []
    }


{-| Base measurements: all empty + a normal vitals reading (sys 120 / dia 80).
-}
baseMeasurements : NCDMeasurements
baseMeasurements =
    emptyNCDMeasurements |> withVitals 120 80


expectDiagnoses : List NCDDiagnosis -> NCDMeasurements -> Expect.Expectation
expectDiagnoses expected measurements =
    generateNCDDiagnoses (ncdAssembled measurements)
        |> Expect.equal (EverySet.fromList expected)


{-| A prior NCD encounter carrying the given diagnoses. Measurements are left
empty: the hypertension hierarchy reads the prior encounter's `.diagnoses`, not
its measurements.
-}
previousEncounterWith : List NCDDiagnosis -> PreviousEncounterData
previousEncounterWith diagnoses =
    { id = toEntityUuid "prev-encounter"
    , startDate = Date.add Date.Months -1 dummyDate
    , diagnoses = EverySet.fromList diagnoses
    , measurements = emptyNCDMeasurements
    }


{-| A prior NCD encounter carrying the given measurements, held the given
number of months before the encounter being assessed.
-}
previousEncounterAt : Int -> NCDMeasurements -> PreviousEncounterData
previousEncounterAt monthsAgo measurements =
    { id = toEntityUuid ("prev-encounter-" ++ String.fromInt monthsAgo)
    , startDate = Date.add Date.Months -monthsAgo dummyDate
    , diagnoses = EverySet.empty
    , measurements = measurements
    }


{-| An `AssembledData` with one prior encounter in the history, and with the
encounter being assessed already carrying `encounterDiagnoses`.
-}
assembledWithHistory : List NCDDiagnosis -> List NCDDiagnosis -> NCDMeasurements -> AssembledData
assembledWithHistory encounterDiagnoses previousDiagnoses measurements =
    { id = toEntityUuid "dummy-encounter"
    , encounter = { dummyEncounter | diagnoses = EverySet.fromList encounterDiagnoses }
    , participant = dummyParticipant
    , person = testPerson
    , measurements = measurements
    , previousEncountersData = [ previousEncounterWith previousDiagnoses ]
    }


{-| Like `expectDiagnoses`, but with one prior encounter in the history -- to
exercise the hypertension escalation / persistence / lowering logic.
-}
expectDiagnosesWithHistory : List NCDDiagnosis -> List NCDDiagnosis -> NCDMeasurements -> Expect.Expectation
expectDiagnosesWithHistory previousDiagnoses expected measurements =
    assembledWithHistory [] previousDiagnoses measurements
        |> generateNCDDiagnoses
        |> Expect.equal (EverySet.fromList expected)


{-| Like `expectDiagnosesWithHistory`, but the encounter being assessed already
carries diagnoses of its own -- the state every assessment after the first
measurement save runs in.
-}
expectDiagnosesOnReassessment :
    List NCDDiagnosis
    -> List NCDDiagnosis
    -> List NCDDiagnosis
    -> NCDMeasurements
    -> Expect.Expectation
expectDiagnosesOnReassessment encounterDiagnoses previousDiagnoses expected measurements =
    assembledWithHistory encounterDiagnoses previousDiagnoses measurements
        |> generateNCDDiagnoses
        |> Expect.equal (EverySet.fromList expected)


{-| An NCD encounter as stored in the database: its start date, the diagnoses
written onto it, and the measurements taken at it.
-}
type alias StoredEncounter =
    { id : String
    , startDate : NominalDate
    , diagnoses : List NCDDiagnosis
    , measurements : NCDMeasurements
    }


{-| A database holding the given encounters of one participant.
-}
dbWithEncounters : List StoredEncounter -> Backend.Model.ModelIndexedDb
dbWithEncounters storedEncounters =
    let
        encounters =
            List.map
                (\stored ->
                    ( toEntityUuid stored.id
                    , { dummyEncounter
                        | startDate = stored.startDate
                        , diagnoses = EverySet.fromList stored.diagnoses
                      }
                    )
                )
                storedEncounters
    in
    { emptyModelIndexedDb
        | ncdEncounters = Dict.fromList <| List.map (Tuple.mapSecond RemoteData.Success) encounters
        , ncdEncountersByParticipant =
            Dict.singleton dummyEncounter.participant (RemoteData.Success <| Dict.fromList encounters)
        , ncdMeasurements =
            Dict.fromList <|
                List.map (\stored -> ( toEntityUuid stored.id, RemoteData.Success stored.measurements )) storedEncounters
        , individualParticipants = Dict.singleton dummyEncounter.participant (RemoteData.Success dummyParticipant)
        , people = Dict.singleton dummyParticipant.person (RemoteData.Success testPerson)
    }


{-| Assemble the encounter with the given id from a database holding the given
encounters of one participant -- the way every NCD page and the assessment run
after a save build their data.
-}
assembledFromDb : String -> List StoredEncounter -> Maybe AssembledData
assembledFromDb encounterId storedEncounters =
    generateAssembledData (toEntityUuid encounterId) (dbWithEncounters storedEncounters)
        |> RemoteData.toMaybe


hypertensionHierarchyTest : Test
hypertensionHierarchyTest =
    -- Across encounters the hypertension stage is adjusted, not just re-derived
    -- from the current reading. The oracle is the clinical principle that
    -- hypertension is a chronic diagnosis: escalate to a higher stage on a
    -- higher reading, but do NOT downgrade on a single lower reading; only a
    -- low reading (systolic < 100) steps the stage DOWN by one. The exact
    -- step-down-by-one rule is the code's, pinned here.
    describe "generateNCDDiagnoses - hypertension hierarchy across encounters"
        [ test "prior Stage 1 + current Stage-3 reading (185) -> escalates to Stage 3" <|
            \_ ->
                (baseMeasurements |> withVitals 185 85)
                    |> expectDiagnosesWithHistory [ DiagnosisHypertensionStage1 ] [ DiagnosisHypertensionStage3 ]
        , test "prior Stage 3 + current Stage-1 reading (145/95) -> persists at Stage 3 (no downgrade)" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95)
                    |> expectDiagnosesWithHistory [ DiagnosisHypertensionStage3 ] [ DiagnosisHypertensionStage3 ]
        , test "prior Stage 2 + low reading (sys 95) -> steps down to Stage 1" <|
            \_ ->
                (baseMeasurements |> withVitals 95 70)
                    |> expectDiagnosesWithHistory [ DiagnosisHypertensionStage2 ] [ DiagnosisHypertensionStage1 ]
        , test "prior Stage 3 + low reading (sys 95) -> steps down to Stage 2" <|
            \_ ->
                (baseMeasurements |> withVitals 95 70)
                    |> expectDiagnosesWithHistory [ DiagnosisHypertensionStage3 ] [ DiagnosisHypertensionStage2 ]
        , test "prior Stage 1 + low reading (sys 95) -> stays at Stage 1 (no lower stage)" <|
            \_ ->
                (baseMeasurements |> withVitals 95 70)
                    |> expectDiagnosesWithHistory [ DiagnosisHypertensionStage1 ] [ DiagnosisHypertensionStage1 ]
        , test "no prior hypertension + low reading (sys 95) -> no diagnosis" <|
            \_ ->
                (baseMeasurements |> withVitals 95 70)
                    |> expectDiagnosesWithHistory [] []
        ]


reassessmentTest : Test
reassessmentTest =
    -- Diagnoses are regenerated on every Vitals, CoMorbidities, RandomBloodSugar,
    -- UrineDipstick and Creatinine save, and the result is written back onto the
    -- encounter. Generation must therefore give the same answer on the second and
    -- third save of a visit as it gave on the first.
    describe "generateNCDDiagnoses - re-assessment of an encounter that already carries diagnoses"
        [ test "prior Stage 3 + low reading, Stage 2 already written -> stays Stage 2 (step down once per visit)" <|
            \_ ->
                (baseMeasurements |> withVitals 95 70)
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisHypertensionStage2 ]
                        [ DiagnosisHypertensionStage3 ]
                        [ DiagnosisHypertensionStage2 ]
        , test "prior Stage 2 + low reading, Stage 1 already written -> stays Stage 1" <|
            \_ ->
                (baseMeasurements |> withVitals 95 70)
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisHypertensionStage1 ]
                        [ DiagnosisHypertensionStage2 ]
                        [ DiagnosisHypertensionStage1 ]
        , test "no history, Stage 3 already written, reading corrected to 145/95 -> Stage 1" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95)
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisHypertensionStage3 ]
                        []
                        [ DiagnosisHypertensionStage1 ]
        , test "no history, Stage 3 already written, reading corrected to 120/80 -> no diagnosis" <|
            \_ ->
                baseMeasurements
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisHypertensionStage3 ]
                        []
                        []
        , test "prior Stage 1 + Stage-3 reading, Stage 3 already written -> stays Stage 3 (escalation is idempotent)" <|
            \_ ->
                (baseMeasurements |> withVitals 185 85)
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisHypertensionStage3 ]
                        [ DiagnosisHypertensionStage1 ]
                        [ DiagnosisHypertensionStage3 ]
        , test "prior Stage 3 + Stage-1 reading, Stage 3 already written -> stays Stage 3 (no downgrade)" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95)
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisHypertensionStage3 ]
                        [ DiagnosisHypertensionStage3 ]
                        [ DiagnosisHypertensionStage3 ]
        , test "diabetes co-morbidity unticked, Diabetes written, sugar count on file -> diagnosed from the sugar count" <|
            \_ ->
                (baseMeasurements |> withRandomBloodSugar True 150)
                    |> expectDiagnosesOnReassessment
                        [ DiagnosisDiabetesInitial ]
                        []
                        [ DiagnosisDiabetesRecurrent ]
        ]


olderEncounterTest : Test
olderEncounterTest =
    -- A lab result can be entered for an encounter after a later encounter of
    -- the same participant has started. The history of the older encounter is
    -- still made of the encounters before it. Here the older encounter is held
    -- on dummyDate, and the later one a month after it.
    let
        olderEncounter diagnoses measurements =
            { id = "older-encounter"
            , startDate = dummyDate
            , diagnoses = diagnoses
            , measurements = measurements
            }

        encounterAt monthsAfter diagnoses =
            { id = "encounter-" ++ String.fromInt monthsAfter
            , startDate = Date.add Date.Months monthsAfter dummyDate
            , diagnoses = diagnoses
            , measurements = emptyNCDMeasurements
            }

        diagnosesOfOlderEncounter storedEncounters =
            assembledFromDb "older-encounter" storedEncounters
                |> Maybe.map generateNCDDiagnoses
    in
    describe "generateAssembledData - an encounter assessed after a later one started"
        [ test "Stage 1 encounter + creatinine 2.0, later encounter at Stage 3 -> stays Stage 1" <|
            \_ ->
                diagnosesOfOlderEncounter
                    [ olderEncounter [ DiagnosisHypertensionStage1 ] (baseMeasurements |> withVitals 145 95 |> withCreatinine 2.0)
                    , encounterAt 1 [ DiagnosisHypertensionStage3 ]
                    ]
                    |> Expect.equal (Just <| EverySet.fromList [ DiagnosisHypertensionStage1, DiagnosisRenalComplications ])
        , test "blood sugar 250, later encounter already diabetic -> diabetes is kept" <|
            \_ ->
                diagnosesOfOlderEncounter
                    [ olderEncounter [] (baseMeasurements |> withRandomBloodSugar False 250)
                    , encounterAt 1 [ DiagnosisDiabetesRecurrent ]
                    ]
                    |> Expect.equal (Just <| EverySet.singleton DiagnosisDiabetesRecurrent)
        , test "renal complications found at recurrent phase, later encounter already has them -> referral is offered" <|
            \_ ->
                assembledFromDb "older-encounter"
                    [ olderEncounter [ DiagnosisHypertensionStage1, DiagnosisRenalComplications ] baseMeasurements
                    , encounterAt 1 [ DiagnosisHypertensionStage1, DiagnosisRenalComplications ]
                    ]
                    |> Maybe.map (referForRenalComplications NCDEncounterPhaseRecurrent)
                    |> Expect.equal (Just True)
        , test "Stage-1 reading, earlier encounter at Stage 3 -> stays Stage 3 (earlier encounters are history)" <|
            \_ ->
                diagnosesOfOlderEncounter
                    [ olderEncounter [] (baseMeasurements |> withVitals 145 95)
                    , encounterAt -1 [ DiagnosisHypertensionStage3 ]
                    ]
                    |> Expect.equal (Just <| EverySet.singleton DiagnosisHypertensionStage3)
        ]


generateNCDDiagnosesTest : Test
generateNCDDiagnosesTest =
    describe "generateNCDDiagnoses (first encounter; oracle = NCDs tab of clinical sheet)"
        [ test "1. normal 120/80 -> no diagnosis" <|
            \_ ->
                baseMeasurements
                    |> expectDiagnoses []
        , test "2. sys 145/dia 95 -> Stage 1 (sheet: Stage One, both values in the 140-159 / 90-99 band)" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95)
                    |> expectDiagnoses [ DiagnosisHypertensionStage1 ]
        , test "3. sys 165/dia 85 -> Stage 2 (sheet: Stage Two)" <|
            \_ ->
                (baseMeasurements |> withVitals 165 85)
                    |> expectDiagnoses [ DiagnosisHypertensionStage2 ]
        , test "4. sys 185/dia 85 -> Stage 3 (sheet: Stage Three)" <|
            \_ ->
                (baseMeasurements |> withVitals 185 85)
                    |> expectDiagnoses [ DiagnosisHypertensionStage3 ]
        , test "5. coMorbidities {Hypertension}, normal BP -> Stage 1 (sheet: Stage One, medical history)" <|
            \_ ->
                (baseMeasurements |> withCoMorbidities (EverySet.singleton MedicalConditionHypertension))
                    |> expectDiagnoses [ DiagnosisHypertensionStage1 ]
        , test "6. sys 145 + creatinine 1.5 -> Stage 1 + Renal (sheet: Stage One with Renal Complications, creatinine >1.3)" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95 |> withCreatinine 1.5)
                    |> expectDiagnoses [ DiagnosisHypertensionStage1, DiagnosisRenalComplications ]
        , test "7. sys 145 + urine protein +1 -> Stage 1 + Renal (sheet: renal by protein >=+1)" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95 |> withUrineProtein ProteinPlus1)
                    |> expectDiagnoses [ DiagnosisHypertensionStage1, DiagnosisRenalComplications ]
        , test "8. sys 145 + coMorbidities {Diabetes} -> Stage 1 + Diabetes Initial (sheet: Stage One with Diabetes)" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95 |> withCoMorbidities (EverySet.singleton MedicalConditionDiabetes))
                    |> expectDiagnoses [ DiagnosisHypertensionStage1, DiagnosisDiabetesInitial ]
        , test "9. sys 165 + coMorbidities {Diabetes} -> Stage 2 + Diabetes Initial (sheet: Stage Two with Diabetes)" <|
            \_ ->
                (baseMeasurements |> withVitals 165 85 |> withCoMorbidities (EverySet.singleton MedicalConditionDiabetes))
                    |> expectDiagnoses [ DiagnosisHypertensionStage2, DiagnosisDiabetesInitial ]
        , test "10. normal BP + fasting RBS 150 -> Diabetes Recurrent (sheet: Diabetes, fasting >126)" <|
            \_ ->
                (baseMeasurements |> withRandomBloodSugar True 150)
                    |> expectDiagnoses [ DiagnosisDiabetesRecurrent ]
        , test "11. normal BP + urine glucose +2 -> Diabetes Recurrent (sheet: Diabetes, urine glucose +2)" <|
            \_ ->
                (baseMeasurements |> withUrineGlucose GlucosePlus2)
                    |> expectDiagnoses [ DiagnosisDiabetesRecurrent ]
        , test "12. normal BP + creatinine 1.5 (no BP, no diabetes) -> Renal alone [CODE: tab only lists renal WITH a hypertension stage; code matches it independently]" <|
            \_ ->
                (baseMeasurements |> withCreatinine 1.5)
                    |> expectDiagnoses [ DiagnosisRenalComplications ]
        , test "13. sys 145/dia 80 (isolated systolic) -> Stage 1 [FINDING: code OR; sheet AND -> no diagnosis]" <|
            \_ ->
                (baseMeasurements |> withVitals 145 80)
                    |> expectDiagnoses [ DiagnosisHypertensionStage1 ]
        , test "14. normal BP + creatinine 1.3 -> no diagnosis (boundary: code uses >1.3)" <|
            \_ ->
                (baseMeasurements |> withCreatinine 1.3)
                    |> expectDiagnoses []
        ]


{-| The Next Steps tasks a first encounter offers for the given measurements.
Generation runs first and its diagnoses are written onto the encounter, which is
the order the app follows: every measurement save re-assesses, and the tasks are
resolved from the set that assessment wrote.
-}
nextStepsTasksFor : NCDMeasurements -> List NextStepsTask
nextStepsTasksFor measurements =
    let
        assembled =
            ncdAssembled measurements

        encounter =
            assembled.encounter
    in
    resolveNextStepsTasks
        { assembled | encounter = { encounter | diagnoses = generateNCDDiagnoses assembled } }


nextStepsTasksTest : Test
nextStepsTasksTest =
    -- A blood sugar or urine glucose read at the point of care diagnoses
    -- diabetes during the initial phase of the encounter, so the initial-phase
    -- tasks have to treat it the same as a diabetes reported as a co-morbidity.
    -- Oracle: a patient diagnosed diabetic is medicated at the visit where the
    -- diagnosis is made.
    describe "resolveNextStepsTasks - diabetes found from a reading taken at the point of care"
        [ test "normal BP + blood sugar 250 -> medication is offered" <|
            \_ ->
                (baseMeasurements |> withRandomBloodSugar False 250)
                    |> nextStepsTasksFor
                    |> Expect.equal [ TaskMedicationDistribution ]
        , test "normal BP + urine glucose +3 -> medication is offered" <|
            \_ ->
                (baseMeasurements |> withUrineGlucose GlucosePlus3)
                    |> nextStepsTasksFor
                    |> Expect.equal [ TaskMedicationDistribution ]
        , test "Stage 1 BP + blood sugar 250 -> medication and referral, and no health education" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95 |> withRandomBloodSugar False 250)
                    |> nextStepsTasksFor
                    |> Expect.equal [ TaskMedicationDistribution, TaskReferral ]
        , test "Stage 1 BP alone -> health education only" <|
            \_ ->
                (baseMeasurements |> withVitals 145 95)
                    |> nextStepsTasksFor
                    |> Expect.equal [ TaskHealthEducation ]
        , test "diabetes reported as a co-morbidity -> medication is offered, as before" <|
            \_ ->
                (baseMeasurements |> withCoMorbidities (EverySet.singleton MedicalConditionDiabetes))
                    |> nextStepsTasksFor
                    |> Expect.equal [ TaskMedicationDistribution ]
        , test "normal BP, no diabetes -> no tasks at all" <|
            \_ ->
                baseMeasurements
                    |> nextStepsTasksFor
                    |> Expect.equal []
        ]


resolvePreviousMaybeValueTest : Test
resolvePreviousMaybeValueTest =
    let
        -- The history is passed most recent first, the order
        -- generatePreviousEncountersData produces.
        resolveSysWith previous =
            let
                assembled =
                    ncdAssembled emptyNCDMeasurements
            in
            resolvePreviousMaybeValue { assembled | previousEncountersData = previous } .vitals .sys
    in
    describe "resolvePreviousMaybeValue"
        [ test "the previous value is the most recent recorded one" <|
            \_ ->
                resolveSysWith
                    [ previousEncounterAt 1 (emptyNCDMeasurements |> withVitals 150 80)
                    , previousEncounterAt 2 (emptyNCDMeasurements |> withVitals 100 80)
                    ]
                    |> Expect.equal (Just 150)
        , test "an encounter where the value was not recorded is skipped" <|
            \_ ->
                resolveSysWith
                    [ previousEncounterAt 1 emptyNCDMeasurements
                    , previousEncounterAt 2 (emptyNCDMeasurements |> withVitals 100 80)
                    ]
                    |> Expect.equal (Just 100)
        ]


pregnancyAcrossEncountersTest : Test
pregnancyAcrossEncountersTest =
    let
        -- The history is passed most recent first, the order
        -- generatePreviousEncountersData produces.
        isPregnantWith previous measurements =
            let
                assembled =
                    ncdAssembled measurements
            in
            patientIsPregnant { assembled | previousEncountersData = previous }
    in
    describe "patientIsPregnant"
        [ test "positive test at the encounter being assessed" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive))
                    |> isPregnantWith []
                    |> Expect.equal True
        , test "reported as known to be pregnant at the encounter being assessed" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteKnownAsPositive Nothing)
                    |> isPregnantWith []
                    |> Expect.equal True
        , test "negative test at the encounter being assessed" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestNegative))
                    |> isPregnantWith []
                    |> Expect.equal False
        , test "the question was never answered" <|
            \_ ->
                emptyNCDMeasurements
                    |> isPregnantWith []
                    |> Expect.equal False
        , test "positive a month ago, nothing recorded since" <|
            \_ ->
                emptyNCDMeasurements
                    |> isPregnantWith
                        [ previousEncounterAt 1 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal True
        , test "reported as known to be pregnant a month ago, nothing recorded since" <|
            \_ ->
                emptyNCDMeasurements
                    |> isPregnantWith
                        [ previousEncounterAt 1 (emptyNCDMeasurements |> withPregnancyTest TestNoteKnownAsPositive Nothing) ]
                    |> Expect.equal True
        , test "positive 8 months ago is still within the validity period" <|
            \_ ->
                emptyNCDMeasurements
                    |> isPregnantWith
                        [ previousEncounterAt 8 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal True
        , test "positive 9 months ago has expired" <|
            \_ ->
                emptyNCDMeasurements
                    |> isPregnantWith
                        [ previousEncounterAt 9 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal False
        , -- Recording the test at all means "is this patient known to be
          -- pregnant" was answered, so a test that was not performed still
          -- carries that answer.
          test "the test was not indicated at the encounter being assessed, over an earlier positive" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteNotIndicated Nothing)
                    |> isPregnantWith
                        [ previousEncounterAt 2 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal False
        , -- A test that could not be run, or whose result is not conclusive,
          -- says nothing about the patient.
          test "an indeterminate result does not override an earlier positive" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestIndeterminate))
                    |> isPregnantWith
                        [ previousEncounterAt 2 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal True
        , test "a test that could not be run does not override an earlier positive" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteNoEquipment Nothing)
                    |> isPregnantWith
                        [ previousEncounterAt 2 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal True
        , -- A record can carry a result left behind when the run was withdrawn:
          -- older builds keep it when "performed" is changed to No.
          test "a negative left behind by a withdrawn test does not override an earlier positive" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteLackOfReagents (Just TestNegative))
                    |> isPregnantWith
                        [ previousEncounterAt 2 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal True
        , test "a positive left behind by a withdrawn test does not count" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteLackOfReagents (Just TestPositive))
                    |> isPregnantWith []
                    |> Expect.equal False
        , test "a positive left behind on a test that was not indicated still answers No" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteNotIndicated (Just TestPositive))
                    |> isPregnantWith []
                    |> Expect.equal False
        , test "reported as known to be pregnant, then not known three months later" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteNotIndicated Nothing)
                    |> isPregnantWith
                        [ previousEncounterAt 3 (emptyNCDMeasurements |> withPregnancyTest TestNoteKnownAsPositive Nothing) ]
                    |> Expect.equal False
        , -- The expiry boundary, measured from an execution date rather than
          -- from the date of the encounter that recorded it.
          test "a positive dated 8 months back is still current when recorded today" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTestOn (Date.add Date.Months -8 dummyDate) TestPositive)
                    |> isPregnantWith []
                    |> Expect.equal True
        , test "a positive dated 9 months back has expired when recorded today" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTestOn (Date.add Date.Months -9 dummyDate) TestPositive)
                    |> isPregnantWith []
                    |> Expect.equal False
        , test "an answer dated before an earlier encounter's answer does not override it" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTestOn (Date.add Date.Months -10 dummyDate) TestPositive)
                    |> isPregnantWith
                        [ previousEncounterAt 1 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal True
        , test "a negative at the encounter being assessed overrides an earlier positive" <|
            \_ ->
                (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestNegative))
                    |> isPregnantWith
                        [ previousEncounterAt 2 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive)) ]
                    |> Expect.equal False
        , test "the most recent answer wins when several encounters answered" <|
            \_ ->
                emptyNCDMeasurements
                    |> isPregnantWith
                        [ previousEncounterAt 1 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestNegative))
                        , previousEncounterAt 2 (emptyNCDMeasurements |> withPregnancyTest TestNoteRunToday (Just TestPositive))
                        ]
                    |> Expect.equal False
        ]


pregnancyTestExpectedTest : Test
pregnancyTestExpectedTest =
    let
        pregnancyTestExpectedWith previous =
            let
                assembled =
                    ncdAssembled emptyNCDMeasurements
            in
            expectLaboratoryTask dummyDate { assembled | previousEncountersData = previous } TaskPregnancyTest
    in
    describe "expectLaboratoryTask TaskPregnancyTest"
        [ test "offered at the first encounter" <|
            \_ ->
                pregnancyTestExpectedWith []
                    |> Expect.equal True
        , test "offered again after a negative test at a previous encounter" <|
            \_ ->
                pregnancyTestExpectedWith
                    [ previousEncounterAt 1
                        (emptyNCDMeasurements
                            |> withPregnancyTestOn (Date.add Date.Months -1 dummyDate) TestNegative
                        )
                    ]
                    |> Expect.equal True
        , test "offered again after a positive test at a previous encounter" <|
            \_ ->
                pregnancyTestExpectedWith
                    [ previousEncounterAt 1
                        (emptyNCDMeasurements
                            |> withPregnancyTestOn (Date.add Date.Months -1 dummyDate) TestPositive
                        )
                    ]
                    |> Expect.equal True
        ]


all : Test
all =
    describe "NCD diagnosis tests"
        [ stage1Test
        , stage2Test
        , stage3Test
        , lowerHypertensionStageTest
        , generateNCDDiagnosesTest
        , hypertensionHierarchyTest
        , reassessmentTest
        , olderEncounterTest
        , nextStepsTasksTest
        , resolvePreviousMaybeValueTest
        , pregnancyAcrossEncountersTest
        , pregnancyTestExpectedTest
        , repeatedTapOnSavedTest
        , randomBloodSugarNotPerformedTest
        , labsEntryClosingTest
        , labsEntryWaitsForNextStepsTest
        , referralTasksTest
        , changedReferralAnswerTest
        , hospitalReferralAnsweredInFirstPartTest
        , changedYesNoReferralTest
        , outsideCareReopenedPageTest
        , hba1cPageTest
        , hba1cChartTest
        , hba1cLabResultsTest
        , bloodGlucoseChartTest
        , bloodPressureChartTest
        ]


{-| The bool inputs of the NCD rapid tests fire on every tap, including one
that repeats the answer shown. On a test loaded from the record the form in
the model is still empty, so the update has to act on the form as displayed
for a repeated tap to leave the saved run and its result alone.
-}
repeatedTapOnSavedTest : Test
repeatedTapOnSavedTest =
    let
        encounterId =
            toEntityUuid "dummy-encounter"

        savedHIVTest =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testPrerequisites = Nothing
            , testResult = Just TestNegative
            , hivSigns = Nothing
            }

        savedPregnancyTest =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testResult = Just TestNegative
            }

        db =
            { emptyModelIndexedDb
                | ncdMeasurements =
                    Dict.singleton encounterId
                        (RemoteData.Success
                            { emptyNCDMeasurements
                                | hivTest = wrapMeasurement savedHIVTest
                                , pregnancyTest = wrapMeasurement savedPregnancyTest
                            }
                        )
            }

        formAfter msg =
            Pages.NCD.Activity.Update.update dummyDate encounterId db msg emptyModel
                |> (\( model, _, _ ) -> model.laboratoryData)
    in
    describe "a repeated tap on a test loaded from the record"
        [ test "HIV test: Yes on performed keeps the saved result" <|
            \_ ->
                formAfter (SetHIVTestFormBoolInput rdtTestPerformedUpdate True)
                    |> .hivTestForm
                    |> toHIVTestValueWithDefault (Just savedHIVTest)
                    |> Maybe.map .testResult
                    |> Expect.equal (Just (Just TestNegative))
        , test "HIV test: No on known as positive keeps the saved run and result" <|
            \_ ->
                formAfter (SetHIVTestFormBoolInput rdtKnownAsPositiveUpdate False)
                    |> .hivTestForm
                    |> toHIVTestValueWithDefault (Just savedHIVTest)
                    |> Maybe.map (\value -> ( value.executionNote, value.testResult ))
                    |> Expect.equal (Just ( TestNoteRunToday, Just TestNegative ))
        , test "pregnancy test: Yes on performed keeps the saved result" <|
            \_ ->
                formAfter (SetPregnancyTestFormBoolInput rdtTestPerformedUpdate True)
                    |> .pregnancyTestForm
                    |> toPregnancyTestValueWithDefault (Just savedPregnancyTest)
                    |> Maybe.map .testResult
                    |> Expect.equal (Just (Just TestNegative))
        , test "pregnancy test: No on performed withdraws the saved result" <|
            \_ ->
                formAfter (SetPregnancyTestFormBoolInput rdtTestPerformedUpdate False)
                    |> .pregnancyTestForm
                    |> toPregnancyTestValueWithDefault (Just savedPregnancyTest)
                    |> Maybe.map .testResult
                    |> Expect.equal Nothing
        ]


{-| A random blood sugar test sent to the lab can be corrected to "not
performed" while the encounter is open. The correction owes no lab result.
-}
randomBloodSugarNotPerformedTest : Test
randomBloodSugarNotPerformedTest =
    let
        encounterId =
            toEntityUuid "dummy-encounter"

        rbsValue executionNote =
            { executionNote = executionNote
            , executionDate = Nothing
            , testPrerequisites = Just (EverySet.singleton NoTestPrerequisites)
            , sugarCount = Nothing
            , originatingEncounter = Nothing
            }

        sentToLab =
            rbsValue TestNoteRunToday

        db =
            { emptyModelIndexedDb
                | ncdMeasurements =
                    Dict.singleton encounterId
                        (RemoteData.Success { emptyNCDMeasurements | randomBloodSugarTest = wrapMeasurement sentToLab })
            }

        -- The form as the "No" answer to "performed?" leaves it.
        answeredNo =
            { emptyRandomBloodSugarTestForm
                | testPerformed = Just False
                , testPerformedDirty = True
                , testPerformedTodayDirty = True
                , executionNoteDirty = True
                , executionDateDirty = True
                , sugarCountDirty = True
            }

        laboratoryData =
            emptyModel.laboratoryData

        savedAfterCorrection =
            Pages.NCD.Activity.Update.update dummyDate
                encounterId
                db
                (SetRandomBloodSugarTestExecutionNote TestNoteNotIndicated)
                { emptyModel | laboratoryData = { laboratoryData | randomBloodSugarTestForm = answeredNo } }
                |> (\( model, _, _ ) -> model.laboratoryData.randomBloodSugarTestForm)
                |> toRandomBloodSugarTestValueWithDefault (Just sentToLab)

        resultTasksWith executionNote =
            { emptyNCDMeasurements | randomBloodSugarTest = wrapMeasurement (rbsValue executionNote) }
                |> ncdAssembled
                |> resolveLaboratoryResultTasks
    in
    describe "a random blood sugar test corrected to not performed"
        [ test "the correction saves no prerequisites" <|
            \_ ->
                savedAfterCorrection
                    |> Maybe.map (\value -> ( value.executionNote, value.testPrerequisites ))
                    |> Expect.equal (Just ( TestNoteNotIndicated, Nothing ))
        , test "a test that was not performed owes no lab result" <|
            \_ ->
                resultTasksWith TestNoteNotIndicated
                    |> Expect.equal []
        , test "a test sent to the lab owes a lab result" <|
            \_ ->
                resultTasksWith TestNoteRunToday
                    |> Expect.equal [ TaskRandomBloodSugarTest ]
        ]


{-| The labs entry is written from the device's copy, which can be behind the
test measurements. Completed tests are read from the measurements too, and the
entry is resolved only when every performed test is completed.
-}
labsEntryClosingTest : Test
labsEntryClosingTest =
    let
        labsEntry =
            TestFixtures.labsEntry dummyDate

        -- Test names, sorted, since set order follows insertion.
        names =
            EverySet.toList >> List.map laboratoryTestToString >> List.sort

        tests value =
            ( names value.performedTests, names value.completedTests )

        withMeasurements measurements entry =
            withCompletedTestsFromMeasurements measurements entry
                |> tests

        -- The entry saved when the test's result is entered, with no Next
        -- Steps required.
        savedWithResult test measurements entry =
            labsResultsValueWithResult dummyDate (ncdAssembled measurements) test entry
                |> Maybe.map (\value -> ( tests value, value.resolutionDate ))

        bothResults =
            emptyNCDMeasurements |> withCreatinine 90 |> withRandomBloodSugar False 6

        -- Resolved two days ago, so its resolution date is not after today.
        resolvedEntry =
            let
                entry =
                    labsEntry [ TestRandomBloodSugar ] [ TestRandomBloodSugar ]
            in
            { entry | resolutionDate = Date.add Date.Days -2 dummyDate }

        sentToLab =
            { emptyNCDMeasurements
                | randomBloodSugarTest =
                    wrapMeasurement
                        { executionNote = TestNoteRunToday
                        , executionDate = Nothing
                        , testPrerequisites = Nothing
                        , sugarCount = Nothing
                        , originatingEncounter = Nothing
                        }
            }

        notPerformedWithResult =
            let
                value =
                    creatinineValueWith 90
            in
            { emptyNCDMeasurements | creatinineTest = wrapMeasurement { value | executionNote = TestNoteNotIndicated } }
    in
    describe "closing the NCD labs entry"
        [ test "a test whose measurement holds its result is completed" <|
            \_ ->
                withMeasurements (withCreatinine 90 sentToLab) (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [])
                    |> Expect.equal ( [ "creatinine", "random-blood-sugar" ], [ "creatinine" ] )
        , test "a test run with its result is performed and completed, though the entry does not list it" <|
            \_ ->
                withMeasurements (withCreatinine 90 sentToLab) (labsEntry [ TestRandomBloodSugar ] [])
                    |> Expect.equal ( [ "creatinine", "random-blood-sugar" ], [ "creatinine" ] )
        , test "a test sent to the lab stays pending until its result is entered" <|
            \_ ->
                withMeasurements sentToLab (labsEntry [ TestRandomBloodSugar ] [])
                    |> Expect.equal ( [ "random-blood-sugar" ], [] )
        , test "a test not performed is not added, though a result is stored" <|
            \_ ->
                withMeasurements notPerformedWithResult (labsEntry [ TestRandomBloodSugar ] [])
                    |> Expect.equal ( [ "random-blood-sugar" ], [] )
        , test "a test completed on the entry stays completed" <|
            \_ ->
                withMeasurements emptyNCDMeasurements (labsEntry [ TestCreatinine ] [ TestCreatinine ])
                    |> Expect.equal ( [ "creatinine" ], [ "creatinine" ] )
        , test "a completed test no longer performed does not resolve an entry with a pending one" <|
            \_ ->
                resolvedLabsResultsValue dummyDate (labsEntry [ TestRandomBloodSugar ] [ TestCreatinine ])
                    |> Expect.equal Nothing
        , test "an entry with every performed test completed is resolved today" <|
            \_ ->
                resolvedLabsResultsValue dummyDate (labsEntry [ TestCreatinine ] [ TestCreatinine ])
                    |> Maybe.map .resolutionDate
                    |> Expect.equal (Just dummyDate)
        , test "an entry behind its measurements is resolved with the tests it was missing" <|
            \_ ->
                withCompletedTestsFromMeasurements bothResults
                    (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [ TestRandomBloodSugar ])
                    |> resolvedLabsResultsValue dummyDate
                    |> Maybe.map (\value -> ( tests value, value.resolutionDate ))
                    |> Expect.equal (Just ( ( [ "creatinine", "random-blood-sugar" ], [ "creatinine", "random-blood-sugar" ] ), dummyDate ))
        , test "entering the last result resolves the entry today" <|
            \_ ->
                savedWithResult TestCreatinine (withCreatinine 90 emptyNCDMeasurements) (labsEntry [ TestCreatinine ] [])
                    |> Expect.equal (Just ( ( [ "creatinine" ], [ "creatinine" ] ), dummyDate ))
        , test "a result entered again saves the completed tests the entry was missing" <|
            \_ ->
                savedWithResult TestRandomBloodSugar bothResults (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [ TestRandomBloodSugar ])
                    |> Expect.equal (Just ( ( [ "creatinine", "random-blood-sugar" ], [ "creatinine", "random-blood-sugar" ] ), dummyDate ))
        , test "a result entered again resolves an open entry that already holds every completed test" <|
            \_ ->
                savedWithResult TestRandomBloodSugar (withRandomBloodSugar False 6 emptyNCDMeasurements) (labsEntry [ TestRandomBloodSugar ] [ TestRandomBloodSugar ])
                    |> Expect.equal (Just ( ( [ "random-blood-sugar" ], [ "random-blood-sugar" ] ), dummyDate ))
        , test "a result entered again saves nothing when the entry is already resolved" <|
            \_ ->
                savedWithResult TestRandomBloodSugar (withRandomBloodSugar False 6 emptyNCDMeasurements) resolvedEntry
                    |> Expect.equal Nothing
        , describe "a result that gives no diagnosis leaves the entry open while the encounter's diagnosis needs Next Steps, though an earlier visit has it too" <|
            List.map
                (\( name, result ) ->
                    test name <|
                        \_ ->
                            let
                                assembled =
                                    emptyNCDMeasurements
                                        |> withRandomBloodSugar False 250
                                        |> labVisit { stored = [ DiagnosisDiabetesRecurrent ], earlier = [ DiagnosisDiabetesRecurrent ] }
                            in
                            TestFixtures.labsEntry labVisitDate [ TestRandomBloodSugar, result ] [ TestRandomBloodSugar ]
                                |> labsResultsValueWithResult dummyDate assembled result
                                |> Maybe.map .resolutionDate
                                |> Expect.equal (Just labVisitEntryExpiry)
                )
                [ ( "lipid panel", TestLipidPanel )
                , ( "liver function", TestLiverFunction )
                ]
        , test "an entry resolved on an earlier day keeps its resolution date" <|
            \_ ->
                resolvedLabsResultsValue dummyDate resolvedEntry
                    |> Expect.equal Nothing
        , test "an expired entry is not resolved" <|
            \_ ->
                resolvedLabsResultsValue (Date.add Date.Days 31 dummyDate) (labsEntry [ TestCreatinine ] [ TestCreatinine ])
                    |> Expect.equal Nothing
        ]


{-| The second part of an NCD visit. Results come from the lab days after the
visit, so the visit started ten days before today (`dummyDate`) and its labs
entry expires thirty days after the visit, twenty days from today.

The assembled data is what the app holds right after the result's measurement is
saved. The measurements include the new result, while the encounter still carries
the diagnoses stored before it: those are the `stored` ones here.

-}
labVisitDate : NominalDate
labVisitDate =
    Date.add Date.Days -10 dummyDate


labVisitEntryExpiry : NominalDate
labVisitEntryExpiry =
    Date.add Date.Days 30 labVisitDate


labVisit : { stored : List NCDDiagnosis, earlier : List NCDDiagnosis } -> NCDMeasurements -> AssembledData
labVisit { stored, earlier } measurements =
    let
        assembled =
            ncdAssembled measurements
    in
    { assembled
        | encounter = { dummyEncounter | startDate = labVisitDate, diagnoses = EverySet.fromList stored }
        , previousEncountersData =
            if List.isEmpty earlier then
                []

            else
                [ previousEncounterWith earlier ]
    }


{-| Vitals of Stage 2 hypertension, with the medication the first part of the
visit gave for it. The first part asks for no referral at this stage.
-}
stage2FirstPart : NCDMeasurements
stage2FirstPart =
    emptyNCDMeasurements
        |> withVitals 170 85
        |> withTreatment [ TreatmentAmlodipine ]


withTreatment : List RecommendedTreatmentSign -> NCDMeasurements -> NCDMeasurements
withTreatment signs measurements =
    { measurements
        | medicationDistribution =
            wrapMeasurement
                { recommendedTreatmentSigns = EverySet.fromList signs
                , guidanceSigns = EverySet.empty
                }
    }


{-| The hospital referral answered Yes in the given part of the visit.
-}
withHospitalReferral : PhaseRecorded -> NCDMeasurements -> NCDMeasurements
withHospitalReferral phase measurements =
    { measurements | referral = wrapMeasurement { hospitalReferred | hospitalReferralPhase = Just phase } }


{-| The labs entry must stay in the NCD Labs pane while the last result's
diagnosis still calls for Next Steps, and leave it when nothing is left to do.
A closed entry's resolution date is today; an open one keeps its expiry date.
-}
labsEntryWaitsForNextStepsTest : Test
labsEntryWaitsForNextStepsTest =
    let
        labsEntry =
            TestFixtures.labsEntry labVisitDate

        -- The resolution date of the entry saved with the result, and whether
        -- the entry lists the test as completed.
        savedWith result assembled entry =
            labsResultsValueWithResult dummyDate assembled result entry
                |> Maybe.map (\value -> ( value.resolutionDate, EverySet.member result value.completedTests ))

        staysOpen name result assembled entry =
            test (name ++ ": the entry stays") <|
                \_ ->
                    savedWith result assembled entry
                        |> Expect.equal (Just ( labVisitEntryExpiry, True ))

        closes name result assembled entry =
            test (name ++ ": the entry closes at once") <|
                \_ ->
                    savedWith result assembled entry
                        |> Expect.equal (Just ( dummyDate, True ))

        sugarPending =
            labsEntry [ TestRandomBloodSugar ] []

        creatininePending =
            labsEntry [ TestCreatinine ] []

        urinePending =
            labsEntry [ TestUrineDipstick ] []

        firstVisit stored =
            labVisit { stored = stored, earlier = [] }

        withEarlier earlier =
            labVisit { stored = [], earlier = earlier }

        normalVitals =
            baseMeasurements

        diabetesVisit =
            normalVitals |> withRandomBloodSugar False 250 |> firstVisit []

        renalVisit =
            stage2FirstPart |> withCreatinine 2 |> firstVisit [ DiagnosisHypertensionStage2 ]

        -- The entry after the result is saved, then the Next Steps saved on
        -- the given date.
        closedByNextSteps date result assembled entry =
            labsResultsValueWithResult dummyDate assembled result entry
                |> Maybe.andThen (resolvedLabsResultsValue date)
                |> Maybe.map .resolutionDate

        -- What saving a Next Steps task writes on the entry that saving the
        -- result left on the device.
        entrySavedByNextSteps msg result assembled entry =
            let
                measurements =
                    assembled.measurements

                db =
                    { emptyModelIndexedDb
                        | ncdMeasurements =
                            Dict.singleton assembled.id
                                (RemoteData.Success
                                    { measurements
                                        | labsResults =
                                            labsResultsValueWithResult dummyDate assembled result entry
                                                |> Maybe.andThen wrapMeasurement
                                    }
                                )
                    }

                savedEntryDate appMsg =
                    case appMsg of
                        App.Model.MsgIndexedDb (Backend.Model.MsgNCDEncounter _ (NCDEncounterModel.SaveLabsResults _ _ value)) ->
                            Just value.resolutionDate

                        _ ->
                            Nothing
            in
            RecurrentUpdate.update dummyDate assembled.id db msg RecurrentModel.emptyModel
                |> (\( _, _, msgs ) -> List.filterMap savedEntryDate msgs)

        personId =
            dummyParticipant.person
    in
    describe "the NCD labs entry and the Next Steps of the last result"
        [ describe "when the last result gives a diagnosis that needs Next Steps, the entry stays"
            [ staysOpen "blood sugar result that gives diabetes"
                TestRandomBloodSugar
                diabetesVisit
                sugarPending
            , staysOpen "blood sugar result that gives diabetes, the encounter stored as having no diagnosis"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar False 250 |> firstVisit [ NoNCDDiagnosis ])
                sugarPending
            , staysOpen "blood sugar 200, not fasting (lowest that gives diabetes)"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar False 200 |> firstVisit [])
                sugarPending
            , staysOpen "blood sugar 127, fasting (above the fasting limit)"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar True 127 |> firstVisit [])
                sugarPending
            , staysOpen "blood sugar result that gives diabetes, with hypertension medicated in the first part"
                TestRandomBloodSugar
                (stage2FirstPart |> withRandomBloodSugar False 250 |> firstVisit [ DiagnosisHypertensionStage2 ])
                sugarPending
            , staysOpen "urine glucose result that gives diabetes"
                TestUrineDipstick
                (normalVitals |> withUrineGlucoseAndProtein GlucosePlus2 Protein0 |> firstVisit [])
                urinePending
            , staysOpen "creatinine result that gives renal complications, hypertension found at this visit"
                TestCreatinine
                renalVisit
                creatininePending
            , staysOpen "creatinine result that gives renal complications, first Stage 1 hypertension, not medicated yet"
                TestCreatinine
                (emptyNCDMeasurements
                    |> withVitals 150 85
                    |> withCreatinine 2
                    |> firstVisit [ DiagnosisHypertensionStage1 ]
                )
                creatininePending
            , staysOpen "creatinine result that gives renal complications, hypertension found at an earlier visit"
                TestCreatinine
                (normalVitals
                    |> withTreatment [ TreatmentAmlodipine ]
                    |> withCreatinine 2
                    |> withEarlier [ DiagnosisHypertensionStage2 ]
                )
                creatininePending
            , -- The first part's hospital referral was for the blood pressure.
              -- The lab results part asks the question again.
              staysOpen "creatinine result that gives renal complications, Stage 3 already referred to hospital in the first part"
                TestCreatinine
                (emptyNCDMeasurements
                    |> withVitals 185 85
                    |> withTreatment [ TreatmentAmlodipine ]
                    |> withHospitalReferral PhaseInitial
                    |> withCreatinine 2
                    |> firstVisit [ DiagnosisHypertensionStage3 ]
                )
                creatininePending
            , staysOpen "creatinine result that gives renal complications, pregnant woman referred to ANC in the first part"
                TestCreatinine
                (referralMeasurements knownPregnant (Just ancReferred)
                    |> withVitals 170 85
                    |> withCreatinine 2
                    |> firstVisit [ DiagnosisHypertensionStage2 ]
                )
                creatininePending
            , staysOpen "urine protein result that gives renal complications, with hypertension"
                TestUrineDipstick
                (stage2FirstPart |> withUrineProtein ProteinPlus1 |> firstVisit [ DiagnosisHypertensionStage2 ])
                urinePending
            , test "the same result saved again while its Next Steps are pending: nothing is saved" <|
                \_ ->
                    savedWith TestRandomBloodSugar
                        (normalVitals |> withRandomBloodSugar False 250 |> firstVisit [ DiagnosisDiabetesRecurrent ])
                        (labsEntry [ TestRandomBloodSugar ] [ TestRandomBloodSugar ])
                        |> Expect.equal Nothing
            ]
        , describe "the entry closes once those Next Steps are completed"
            [ test "diabetes, Next Steps completed the same day: the entry closes that day" <|
                \_ ->
                    closedByNextSteps dummyDate TestRandomBloodSugar diabetesVisit sugarPending
                        |> Expect.equal (Just dummyDate)
            , test "renal complications with hypertension, Next Steps completed three days later: the entry closes on that later day" <|
                \_ ->
                    closedByNextSteps (Date.add Date.Days 3 dummyDate) TestCreatinine renalVisit creatininePending
                        |> Expect.equal (Just (Date.add Date.Days 3 dummyDate))
            , test "saving the medication as the only Next Steps task closes the entry the result left open" <|
                \_ ->
                    entrySavedByNextSteps (RecurrentModel.SaveMedicationDistribution personId Nothing Nothing)
                        TestRandomBloodSugar
                        diabetesVisit
                        sugarPending
                        |> Expect.equal [ dummyDate ]
            , test "saving the referral as the last Next Steps task closes the entry the result left open" <|
                \_ ->
                    entrySavedByNextSteps (RecurrentModel.SaveReferral personId Nothing Nothing)
                        TestCreatinine
                        renalVisit
                        creatininePending
                        |> Expect.equal [ dummyDate ]
            , test "saving the medication with the referral still to do does not close the entry" <|
                \_ ->
                    entrySavedByNextSteps (RecurrentModel.SaveMedicationDistribution personId Nothing (Just RecurrentTypes.TaskReferral))
                        TestRandomBloodSugar
                        (stage2FirstPart |> withRandomBloodSugar False 250 |> firstVisit [ DiagnosisHypertensionStage2 ])
                        sugarPending
                        |> Expect.equal []
            ]
        , describe "when the last result needs no Next Steps, the entry closes at once"
            [ closes "normal blood sugar result"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar False 100 |> firstVisit [])
                sugarPending
            , closes "normal blood sugar result, the encounter stored as having no diagnosis"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar False 100 |> firstVisit [ NoNCDDiagnosis ])
                sugarPending
            , closes "blood sugar 199, not fasting (just below diabetes)"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar False 199 |> firstVisit [])
                sugarPending
            , closes "blood sugar 126, fasting (at the fasting limit)"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar True 126 |> firstVisit [])
                sugarPending
            , closes "normal creatinine result, with hypertension"
                TestCreatinine
                (stage2FirstPart |> withCreatinine 1.3 |> firstVisit [ DiagnosisHypertensionStage2 ])
                creatininePending
            , closes "normal urine dipstick result, with hypertension"
                TestUrineDipstick
                (stage2FirstPart |> withUrineGlucoseAndProtein Glucose0 Protein0 |> firstVisit [ DiagnosisHypertensionStage2 ])
                urinePending
            , closes "renal complications in a patient with no hypertension"
                TestCreatinine
                (normalVitals |> withCreatinine 2 |> firstVisit [])
                creatininePending
            , closes "renal complications already diagnosed at an earlier visit, with hypertension"
                TestCreatinine
                (normalVitals
                    |> withTreatment [ TreatmentAmlodipine ]
                    |> withCreatinine 2
                    |> withEarlier [ DiagnosisHypertensionStage2, DiagnosisRenalComplications ]
                )
                creatininePending
            , closes "diabetes already diagnosed at an earlier visit"
                TestRandomBloodSugar
                (normalVitals
                    |> withTreatment [ TreatmentMetformin1m1e ]
                    |> withRandomBloodSugar False 250
                    |> withEarlier [ DiagnosisDiabetesRecurrent ]
                )
                sugarPending
            , closes "diabetes reported in the first part of this visit"
                TestRandomBloodSugar
                (normalVitals
                    |> withCoMorbidities (EverySet.singleton MedicalConditionDiabetes)
                    |> withTreatment [ TreatmentMetformin1m1e ]
                    |> withRandomBloodSugar False 250
                    |> firstVisit [ DiagnosisDiabetesInitial ]
                )
                sugarPending
            , -- The abnormal result's diagnosis is still stored on the encounter
              -- when the corrected, normal result is saved.
              test "a result corrected to normal while its Next Steps are pending: the entry closes at once" <|
                \_ ->
                    savedWith TestCreatinine
                        (stage2FirstPart
                            |> withCreatinine 1
                            |> firstVisit [ DiagnosisHypertensionStage2, DiagnosisRenalComplications ]
                        )
                        (labsEntry [ TestCreatinine ] [ TestCreatinine ])
                        |> Expect.equal (Just ( dummyDate, True ))
            ]
        , describe "when Next Steps were already completed"
            [ closes "diabetes medicated, then a normal creatinine result"
                TestCreatinine
                (normalVitals
                    |> withRandomBloodSugar False 250
                    |> withTreatment [ TreatmentMetformin1m1e ]
                    |> withCreatinine 1
                    |> firstVisit [ DiagnosisDiabetesRecurrent ]
                )
                (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [ TestRandomBloodSugar ])
            , closes "diabetes with hypertension medicated and referred to hospital, then renal complications, which add nothing"
                TestCreatinine
                (stage2FirstPart
                    |> withRandomBloodSugar False 250
                    |> withTreatment [ TreatmentAmlodipine, TreatmentMetformin1m1e ]
                    |> withHospitalReferral PhaseRecurrent
                    |> withCreatinine 2
                    |> firstVisit [ DiagnosisHypertensionStage2, DiagnosisDiabetesRecurrent ]
                )
                (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [ TestRandomBloodSugar ])
            , staysOpen "renal complications referred to hospital, then diabetes, which adds medication"
                TestRandomBloodSugar
                (stage2FirstPart
                    |> withCreatinine 2
                    |> withHospitalReferral PhaseRecurrent
                    |> withRandomBloodSugar False 250
                    |> firstVisit [ DiagnosisHypertensionStage2, DiagnosisRenalComplications ]
                )
                (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [ TestCreatinine ])
            , staysOpen "only the medication of diabetes with hypertension done, then a normal creatinine result"
                TestCreatinine
                (stage2FirstPart
                    |> withRandomBloodSugar False 250
                    |> withTreatment [ TreatmentAmlodipine, TreatmentMetformin1m1e ]
                    |> withCreatinine 1
                    |> firstVisit [ DiagnosisHypertensionStage2, DiagnosisDiabetesRecurrent ]
                )
                (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [ TestRandomBloodSugar ])
            ]
        , describe "while another test is still waiting for its result"
            [ staysOpen "normal blood sugar result, creatinine pending"
                TestRandomBloodSugar
                (normalVitals |> withRandomBloodSugar False 100 |> firstVisit [])
                (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [])
            , staysOpen "blood sugar result that gives diabetes, creatinine pending"
                TestRandomBloodSugar
                diabetesVisit
                (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [])
            , test "Next Steps of diabetes completed, creatinine pending: the entry stays" <|
                \_ ->
                    closedByNextSteps dummyDate
                        TestRandomBloodSugar
                        diabetesVisit
                        (labsEntry [ TestCreatinine, TestRandomBloodSugar ] [])
                        |> Expect.equal Nothing
            ]
        , describe "an entry left open still expires on the same date"
            [ test "an entry that expires tomorrow still expires tomorrow" <|
                \_ ->
                    savedWith TestRandomBloodSugar
                        diabetesVisit
                        { sugarPending | resolutionDate = Date.add Date.Days 1 dummyDate }
                        |> Expect.equal (Just ( Date.add Date.Days 1 dummyDate, True ))
            , test "an entry left open is not closed by Next Steps after its expiry date" <|
                \_ ->
                    closedByNextSteps (Date.add Date.Days 1 labVisitEntryExpiry) TestRandomBloodSugar diabetesVisit sugarPending
                        |> Expect.equal Nothing
            ]
        ]


{-| Urine dipstick value with both readings a diagnosis depends on.
-}
withUrineGlucoseAndProtein : GlucoseValue -> ProteinValue -> NCDMeasurements -> NCDMeasurements
withUrineGlucoseAndProtein glucose protein measurements =
    let
        value =
            urineProteinValue protein
    in
    { measurements | urineDipstickTest = wrapMeasurement { value | glucose = Just glucose } }



-- REFERRAL TASKS
--
-- The initial Next Steps and the lab-results Next Steps of one NCD visit share
-- one referral record. For a pregnant woman with hypertension the initial phase
-- asks for the ANC services referral, while the lab-results phase asks for the
-- hospital referral (renal complications found from lab results). Each phase's
-- Referral task must be decided by the answer to its own question, and the
-- question of one facility must not open already answered because the other
-- facility's answer is on the record.


{-| The record as the lab-results phase saves it when the hospital referral is
answered Yes and the referral form was handed.
-}
hospitalReferred : ReferralValue
hospitalReferred =
    { referralSigns = EverySet.fromList [ ReferToHospital, ReferralFormHospital ]
    , nonReferralReasons = Nothing
    , hospitalReferralPhase = Nothing
    }


{-| The same record as it reads after a round trip through the backend, where
an empty list of reasons decodes as an empty set rather than as nothing.
-}
hospitalReferredAfterSync : ReferralValue
hospitalReferredAfterSync =
    { hospitalReferred | nonReferralReasons = Just EverySet.empty }


{-| The record saved when the hospital referral is answered No, with a reason.
No referral sign is set, so the answer lives only in the reasons.
-}
hospitalNotReferred : ReferralValue
hospitalNotReferred =
    { referralSigns = EverySet.singleton NoReferToFacilitySigns
    , nonReferralReasons = Just (EverySet.singleton (NonReferralReasonHospital NoAmbulance))
    , hospitalReferralPhase = Nothing
    }


{-| The record saved when the ANC services referral is answered Yes, the form
handed and the patient accompanied.
-}
ancReferred : ReferralValue
ancReferred =
    { referralSigns = EverySet.fromList [ ReferToANCServices, ReferralFormANCServices, AccompanyToANCServices ]
    , nonReferralReasons = Nothing
    , hospitalReferralPhase = Nothing
    }


{-| The record saved when the ANC services referral is answered No, with a
reason.
-}
ancNotReferred : ReferralValue
ancNotReferred =
    { referralSigns = EverySet.singleton NoReferToFacilitySigns
    , nonReferralReasons = Just (EverySet.singleton (NonReferralReasonANCServices ClientRefused))
    , hospitalReferralPhase = Nothing
    }


knownPregnant : NCDMeasurements -> NCDMeasurements
knownPregnant =
    withPregnancyTest TestNoteKnownAsPositive Nothing


testedNotPregnant : NCDMeasurements -> NCDMeasurements
testedNotPregnant =
    withPregnancyTest TestNoteRunToday (Just TestNegative)


{-| Measurements of a visit whose medication was already given, so the
Referral task is the only Next Steps task left to decide whether Next Steps is
complete. Methyldopa is accepted for pregnant and non-pregnant patients alike.
-}
referralMeasurements : (NCDMeasurements -> NCDMeasurements) -> Maybe ReferralValue -> NCDMeasurements
referralMeasurements pregnancy referral =
    { emptyNCDMeasurements
        | medicationDistribution =
            wrapMeasurement
                { recommendedTreatmentSigns = EverySet.singleton TreatmentMethyldopa2
                , guidanceSigns = EverySet.empty
                }
        , referral = Maybe.andThen wrapMeasurement referral
    }
        |> pregnancy


{-| A first visit carrying the given diagnoses on the encounter.
-}
referralAssembled : (NCDMeasurements -> NCDMeasurements) -> List NCDDiagnosis -> Maybe ReferralValue -> AssembledData
referralAssembled pregnancy diagnoses referral =
    let
        assembled =
            ncdAssembled (referralMeasurements pregnancy referral)

        encounter =
            assembled.encounter
    in
    { assembled | encounter = { encounter | diagnoses = EverySet.fromList diagnoses } }


{-| A later visit: hypertension was diagnosed, and pregnancy recorded, at a
visit two months earlier. Only the renal complications found from today's lab
results are on today's encounter.
-}
laterVisitAssembled : Maybe ReferralValue -> AssembledData
laterVisitAssembled referral =
    let
        assembled =
            referralAssembled identity [ DiagnosisRenalComplications ] referral

        previous =
            previousEncounterAt 2 (knownPregnant emptyNCDMeasurements)
    in
    { assembled | previousEncountersData = [ { previous | diagnoses = EverySet.singleton DiagnosisHypertensionStage2 } ] }


{-| The shapes of "pregnant woman with hypertension" the criteria cover. Each
one carries the renal complications that make the lab-results phase ask for a
hospital referral. Stage 3 is the stage that sends a woman who is not pregnant
to hospital, so it checks that pregnancy still decides the facility.
-}
pregnantWithHypertension : List ( String, Maybe ReferralValue -> AssembledData )
pregnantWithHypertension =
    [ ( "Stage 1 at this visit", referralAssembled knownPregnant [ DiagnosisHypertensionStage1, DiagnosisRenalComplications ] )
    , ( "Stage 3 at this visit", referralAssembled knownPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] )
    , ( "hypertension and pregnancy from an earlier visit", laterVisitAssembled )
    ]


{-| Stage 3 hypertension with renal complications, for a woman who is not
pregnant: a negative test, and no pregnancy answer at all.
-}
notPregnantWithHypertension : List ( String, Maybe ReferralValue -> AssembledData )
notPregnantWithHypertension =
    [ ( "pregnancy test negative", referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] )
    , ( "no pregnancy answer", referralAssembled identity [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] )
    ]


initialReferralDone : AssembledData -> Bool
initialReferralDone assembled =
    nextStepsTaskCompleted assembled TaskReferral


recurrentReferralDone : AssembledData -> Bool
recurrentReferralDone assembled =
    RecurrentUtils.nextStepsTaskCompleted assembled RecurrentTypes.TaskReferral


nextStepsCompleted : AssembledData -> Bool
nextStepsCompleted assembled =
    activityCompleted dummyDate assembled Backend.NCDActivity.Model.NextSteps


{-| The answers the Referral form of a phase counts as its tasks, for the given
form as displayed. The first one is the "referred to the facility?" question.
-}
referralTasks : NCDEncounterPhase -> AssembledData -> ReferralForm -> List (Maybe Bool)
referralTasks phase assembled form =
    resolveReferralInputsAndTasks English phase assembled SetReferralBoolInput SetFacilityNonReferralReason form
        |> Tuple.second


{-| The form each phase displays: the form in the model, filled from the saved
record.
-}
displayed : ReferralValue -> ReferralForm -> ReferralForm
displayed saved form =
    referralFormWithDefault form (Just saved)


referralDb : ReferralValue -> Backend.Model.ModelIndexedDb
referralDb saved =
    referralDbWith (Just saved)


referralDbWith : Maybe ReferralValue -> Backend.Model.ModelIndexedDb
referralDbWith saved =
    { emptyModelIndexedDb
        | ncdMeasurements =
            Dict.singleton (toEntityUuid "dummy-encounter")
                (RemoteData.Success { emptyNCDMeasurements | referral = Maybe.andThen wrapMeasurement saved })
    }


{-| The referral form in the initial phase's model after the nurse's inputs,
with the given record already saved.
-}
initialFormAfter : ReferralValue -> List Msg -> ReferralForm
initialFormAfter saved msgs =
    List.foldl
        (\msg model ->
            Pages.NCD.Activity.Update.update dummyDate (toEntityUuid "dummy-encounter") (referralDb saved) msg model
                |> (\( updated, _, _ ) -> updated)
        )
        emptyModel
        msgs
        |> .nextStepsData
        |> .referralForm


{-| The referral form in the lab-results phase's model after the nurse's
inputs, with the given record already saved.
-}
recurrentFormAfter : ReferralValue -> List RecurrentModel.Msg -> ReferralForm
recurrentFormAfter saved msgs =
    List.foldl
        (\msg model ->
            RecurrentUpdate.update dummyDate (toEntityUuid "dummy-encounter") (referralDb saved) msg model
                |> (\( updated, _, _ ) -> updated)
        )
        RecurrentModel.emptyModel
        msgs
        |> .nextStepsData
        |> .referralForm


{-| What the ANC "referred?" answer does to the form, as the Referral form
sets it.
-}
setReferToANCServices : Bool -> ReferralForm -> ReferralForm
setReferToANCServices value form =
    { form | referToANCServices = Just value, referralFormANCServices = Nothing, accompanyToANCServices = Nothing }


setReferralFormANCServices : Bool -> ReferralForm -> ReferralForm
setReferralFormANCServices value form =
    { form | referralFormANCServices = Just value }


setAccompanyToANCServices : Bool -> ReferralForm -> ReferralForm
setAccompanyToANCServices value form =
    { form | accompanyToANCServices = Just value }


{-| What the hospital "referred?" answer does to the form, as the Referral form
sets it.
-}
setReferToHospital : Bool -> ReferralForm -> ReferralForm
setReferToHospital value form =
    { form | referToHospital = Just value, referralFormHospital = Nothing }


setReferralFormHospital : Bool -> ReferralForm -> ReferralForm
setReferralFormHospital value form =
    { form | referralFormHospital = Just value }


{-| The nurse answers the ANC referral Yes, hands the form and accompanies.
-}
ancYesInputs : List Msg
ancYesInputs =
    [ SetReferralBoolInput setReferToANCServices True
    , SetReferralBoolInput setReferralFormANCServices True
    , SetReferralBoolInput setAccompanyToANCServices True
    ]


{-| The nurse answers the ANC referral No and picks a reason.
-}
ancNoInputs : List Msg
ancNoInputs =
    [ SetReferralBoolInput setReferToANCServices False
    , SetFacilityNonReferralReason Nothing FacilityANCServices ClientRefused
    ]


hospitalYesInputs : List RecurrentModel.Msg
hospitalYesInputs =
    [ RecurrentModel.SetReferralBoolInput setReferToHospital True
    , RecurrentModel.SetReferralBoolInput setReferralFormHospital True
    ]


hospitalNoInputs : List RecurrentModel.Msg
hospitalNoInputs =
    [ RecurrentModel.SetReferralBoolInput setReferToHospital False
    , RecurrentModel.SetFacilityNonReferralReason Nothing FacilityHospital NoAmbulance
    ]


{-| The record the initial phase saves after the inputs, over the saved one.
-}
savedAfterInitial : ReferralValue -> List Msg -> Maybe ReferralValue
savedAfterInitial saved msgs =
    toReferralValueWithDefaultInitialPhase (Just saved) (initialFormAfter saved msgs)


savedAfterRecurrent : ReferralValue -> List RecurrentModel.Msg -> Maybe ReferralValue
savedAfterRecurrent saved msgs =
    toReferralValueWithDefaultRecurrentPhase (Just saved) (recurrentFormAfter saved msgs)


hasSigns : List ReferToFacilitySign -> Maybe ReferralValue -> Bool
hasSigns signs =
    Maybe.map (\value -> List.all (\sign -> EverySet.member sign value.referralSigns) signs)
        >> Maybe.withDefault False


reasonsFor : Maybe ReferralValue -> ( Maybe ReasonForNonReferral, Maybe ReasonForNonReferral )
reasonsFor =
    Maybe.andThen .nonReferralReasons
        >> (\reasons ->
                ( getCurrentReasonForNonReferral NonReferralReasonHospital reasons
                , getCurrentReasonForNonReferral NonReferralReasonANCServices reasons
                )
           )


{-| One test per pregnant-with-hypertension scenario.
-}
forEachPregnantScenario : String -> ((Maybe ReferralValue -> AssembledData) -> Expect.Expectation) -> List Test
forEachPregnantScenario name expectation =
    List.map
        (\( scenario, assembledWith ) -> test (scenario ++ ": " ++ name) <| \_ -> expectation assembledWith)
        pregnantWithHypertension


forEachNotPregnantScenario : String -> ((Maybe ReferralValue -> AssembledData) -> Expect.Expectation) -> List Test
forEachNotPregnantScenario name expectation =
    List.map
        (\( scenario, assembledWith ) -> test (scenario ++ ": " ++ name) <| \_ -> expectation assembledWith)
        notPregnantWithHypertension


referralTasksTest : Test
referralTasksTest =
    describe "NCD Next Steps referral tasks of a visit that refers to two facilities"
        [ describe "At an NCD visit of a pregnant woman with hypertension, the initial Next Steps Referral task asks for the ANC services referral and stays not done until it is answered." <|
            forEachPregnantScenario "the initial phase offers the Referral task"
                (\assembledWith ->
                    resolveNextStepsTasks (assembledWith Nothing)
                        |> List.member TaskReferral
                        |> Expect.equal True
                )
                ++ forEachPregnantScenario "the lab-results phase offers its Referral task"
                    (\assembledWith ->
                        RecurrentUtils.resolveNextStepsTasks (assembledWith Nothing)
                            |> List.member RecurrentTypes.TaskReferral
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "the initial Referral form asks the ANC services questions"
                    (\assembledWith ->
                        { emptyReferralForm
                            | referToANCServices = Just True
                            , referralFormANCServices = Just True
                            , accompanyToANCServices = Just True
                        }
                            |> referralTasks NCDEncounterPhaseInitial (assembledWith Nothing)
                            |> Expect.equal [ Just True, Just True, Just True ]
                    )
                ++ forEachPregnantScenario "with no referral saved, the initial Referral task is not done"
                    (\assembledWith ->
                        assembledWith Nothing
                            |> initialReferralDone
                            |> Expect.equal False
                    )
        , describe "This holds when a hospital referral was already saved from lab results in the same visit: the ANC question is still asked, and Next Steps cannot complete until it is answered." <|
            forEachPregnantScenario "hospital referred from lab results, the initial Referral task is not done"
                (\assembledWith ->
                    assembledWith (Just hospitalReferred)
                        |> initialReferralDone
                        |> Expect.equal False
                )
                ++ forEachPregnantScenario "hospital not referred from lab results, with a reason, the initial Referral task is not done"
                    (\assembledWith ->
                        assembledWith (Just hospitalNotReferred)
                            |> initialReferralDone
                            |> Expect.equal False
                    )
                ++ forEachPregnantScenario "hospital referred, record read back after sync, the initial Referral task is not done"
                    (\assembledWith ->
                        assembledWith (Just hospitalReferredAfterSync)
                            |> initialReferralDone
                            |> Expect.equal False
                    )
                ++ forEachPregnantScenario "hospital referred from lab results, Next Steps is not completed"
                    (\assembledWith ->
                        assembledWith (Just hospitalReferred)
                            |> nextStepsCompleted
                            |> Expect.equal False
                    )
                ++ forEachPregnantScenario "hospital referred from lab results, the lab-results Referral task is done"
                    (\assembledWith ->
                        assembledWith (Just hospitalReferred)
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
        , describe "The ANC services question then starts unanswered. It does not show as already answered No." <|
            [ test "hospital referred: the ANC question starts unanswered" <|
                \_ ->
                    displayed hospitalReferred emptyReferralForm
                        |> .referToANCServices
                        |> Expect.equal Nothing
            , test "hospital not referred, with a reason: the ANC question starts unanswered" <|
                \_ ->
                    displayed hospitalNotReferred emptyReferralForm
                        |> .referToANCServices
                        |> Expect.equal Nothing
            , test "hospital referred, record read back after sync: the ANC question starts unanswered" <|
                \_ ->
                    displayed hospitalReferredAfterSync emptyReferralForm
                        |> .referToANCServices
                        |> Expect.equal Nothing
            ]
                ++ forEachPregnantScenario "hospital referred: the ANC question on the initial Referral form is unanswered"
                    (\assembledWith ->
                        displayed hospitalReferred emptyReferralForm
                            |> referralTasks NCDEncounterPhaseInitial (assembledWith (Just hospitalReferred))
                            |> List.head
                            |> Expect.equal (Just Nothing)
                    )
                ++ [ -- The follow-up questions belong to the ANC section too: once
                     -- the nurse answers Yes, "handed the referral form?" and
                     -- "accompanied?" must not open answered No either.
                     test "hospital referred, ANC answered Yes: the handed-form and accompany questions start unanswered" <|
                        \_ ->
                            initialFormAfter hospitalReferred [ SetReferralBoolInput setReferToANCServices True ]
                                |> displayed hospitalReferred
                                |> (\form -> ( form.referToANCServices, form.referralFormANCServices, form.accompanyToANCServices ))
                                |> Expect.equal ( Just True, Nothing, Nothing )
                   , test "hospital referred: the form keeps the hospital answers" <|
                        \_ ->
                            displayed hospitalReferred emptyReferralForm
                                |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                                |> Expect.equal ( Just True, Just True )
                   , test "hospital not referred, with a reason: the hospital question still reads No, with its reason" <|
                        \_ ->
                            displayed hospitalNotReferred emptyReferralForm
                                |> (\form -> ( form.referToHospital, getCurrentReasonForNonReferral NonReferralReasonHospital form.nonReferralReasons ))
                                |> Expect.equal ( Just False, Just NoAmbulance )
                   , test "an ANC answer the nurse gave wins over the saved record" <|
                        \_ ->
                            displayed hospitalReferred { emptyReferralForm | referToANCServices = Just True }
                                |> .referToANCServices
                                |> Expect.equal (Just True)
                   , test "an ANC referral saved as No still reads No" <|
                        \_ ->
                            displayed ancNotReferred emptyReferralForm
                                |> .referToANCServices
                                |> Expect.equal (Just False)
                   , test "an ANC referral saved as Yes reads Yes, with its handed-form and accompany answers" <|
                        \_ ->
                            displayed ancReferred emptyReferralForm
                                |> (\form -> ( form.referToANCServices, form.referralFormANCServices, form.accompanyToANCServices ))
                                |> Expect.equal ( Just True, Just True, Just True )
                   , test "an ANC referral saved as Yes, with no form handed and no one accompanying, reads No for those two" <|
                        \_ ->
                            displayed { ancReferred | referralSigns = EverySet.singleton ReferToANCServices } emptyReferralForm
                                |> (\form -> ( form.referToANCServices, form.referralFormANCServices, form.accompanyToANCServices ))
                                |> Expect.equal ( Just True, Just False, Just False )
                   ]
        , describe "Answering the ANC referral Yes, or No with a reason, marks the task done. The hospital referral saved from lab results stays as it was." <|
            forEachPregnantScenario "hospital referred, then ANC answered Yes: the initial Referral task is done"
                (\assembledWith ->
                    assembledWith (savedAfterInitial hospitalReferred ancYesInputs)
                        |> initialReferralDone
                        |> Expect.equal True
                )
                ++ forEachPregnantScenario "hospital referred, then ANC answered No with a reason: the initial Referral task is done"
                    (\assembledWith ->
                        assembledWith (savedAfterInitial hospitalReferred ancNoInputs)
                            |> initialReferralDone
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "hospital not referred, then ANC answered No with a reason: the initial Referral task is done"
                    (\assembledWith ->
                        assembledWith (savedAfterInitial hospitalNotReferred ancNoInputs)
                            |> initialReferralDone
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "hospital referred, then ANC answered Yes: Next Steps is completed"
                    (\assembledWith ->
                        assembledWith (savedAfterInitial hospitalReferred ancYesInputs)
                            |> nextStepsCompleted
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "hospital referred, then ANC answered Yes: the lab-results Referral task stays done"
                    (\assembledWith ->
                        assembledWith (savedAfterInitial hospitalReferred ancYesInputs)
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "hospital not referred, then ANC answered No: the lab-results Referral task stays done"
                    (\assembledWith ->
                        assembledWith (savedAfterInitial hospitalNotReferred ancNoInputs)
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ [ test "hospital referred, then ANC answered Yes: the record keeps the hospital referral and holds the ANC one" <|
                        \_ ->
                            savedAfterInitial hospitalReferred ancYesInputs
                                |> (\value ->
                                        ( hasSigns [ ReferToHospital, ReferralFormHospital ] value
                                        , hasSigns [ ReferToANCServices, ReferralFormANCServices, AccompanyToANCServices ] value
                                        )
                                   )
                                |> Expect.equal ( True, True )
                   , test "hospital referred, then ANC answered No: the record keeps the hospital referral and holds the ANC reason" <|
                        \_ ->
                            savedAfterInitial hospitalReferred ancNoInputs
                                |> (\value -> ( hasSigns [ ReferToHospital, ReferralFormHospital ] value, reasonsFor value ))
                                |> Expect.equal ( True, ( Nothing, Just ClientRefused ) )
                   , test "hospital not referred, then ANC answered No: the record keeps both reasons" <|
                        \_ ->
                            savedAfterInitial hospitalNotReferred ancNoInputs
                                |> (\value -> ( hasSigns [ ReferToHospital ] value, reasonsFor value ))
                                |> Expect.equal ( False, ( Just NoAmbulance, Just ClientRefused ) )
                   ]
        , describe "In the opposite order, ANC referral saved first, hospital referral asked later from lab results: the hospital question starts unanswered, and that task is done only when it is answered." <|
            [ test "ANC referred: the hospital question starts unanswered" <|
                \_ ->
                    displayed ancReferred emptyReferralForm
                        |> .referToHospital
                        |> Expect.equal Nothing
            , test "ANC not referred, with a reason: the hospital question starts unanswered" <|
                \_ ->
                    displayed ancNotReferred emptyReferralForm
                        |> .referToHospital
                        |> Expect.equal Nothing
            , -- As on the ANC side: once the nurse answers Yes, "handed the
              -- referral form?" must not open answered No.
              test "ANC referred, hospital answered Yes: the handed-form question starts unanswered" <|
                \_ ->
                    recurrentFormAfter ancReferred [ RecurrentModel.SetReferralBoolInput setReferToHospital True ]
                        |> displayed ancReferred
                        |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                        |> Expect.equal ( Just True, Nothing )
            ]
                ++ forEachPregnantScenario "ANC referred: the hospital question on the lab-results Referral form is unanswered"
                    (\assembledWith ->
                        displayed ancReferred emptyReferralForm
                            |> referralTasks NCDEncounterPhaseRecurrent (assembledWith (Just ancReferred))
                            |> List.head
                            |> Expect.equal (Just Nothing)
                    )
                ++ forEachPregnantScenario "the lab-results Referral form asks the hospital questions"
                    (\assembledWith ->
                        { emptyReferralForm | referToHospital = Just True, referralFormHospital = Just True }
                            |> referralTasks NCDEncounterPhaseRecurrent (assembledWith (Just ancReferred))
                            |> Expect.equal [ Just True, Just True ]
                    )
                ++ forEachPregnantScenario "ANC referred: the lab-results Referral task is not done"
                    (\assembledWith ->
                        assembledWith (Just ancReferred)
                            |> recurrentReferralDone
                            |> Expect.equal False
                    )
                ++ forEachPregnantScenario "ANC not referred, with a reason: the lab-results Referral task is not done"
                    (\assembledWith ->
                        assembledWith (Just ancNotReferred)
                            |> recurrentReferralDone
                            |> Expect.equal False
                    )
                ++ forEachPregnantScenario "ANC referred: the initial Referral task is done"
                    (\assembledWith ->
                        assembledWith (Just ancReferred)
                            |> initialReferralDone
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "ANC not referred, with a reason: the initial Referral task is done"
                    (\assembledWith ->
                        assembledWith (Just ancNotReferred)
                            |> initialReferralDone
                            |> Expect.equal True
                    )
                ++ forEachPregnantScenario "ANC referred, then hospital answered Yes: both Referral tasks are done"
                    (\assembledWith ->
                        assembledWith (savedAfterRecurrent ancReferred hospitalYesInputs)
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachPregnantScenario "ANC not referred, then hospital answered No with a reason: both Referral tasks are done"
                    (\assembledWith ->
                        assembledWith (savedAfterRecurrent ancNotReferred hospitalNoInputs)
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ [ test "ANC referred, then hospital answered Yes: the record keeps the ANC referral and holds the hospital one" <|
                        \_ ->
                            savedAfterRecurrent ancReferred hospitalYesInputs
                                |> (\value ->
                                        ( hasSigns [ ReferToANCServices, ReferralFormANCServices, AccompanyToANCServices ] value
                                        , hasSigns [ ReferToHospital, ReferralFormHospital ] value
                                        )
                                   )
                                |> Expect.equal ( True, True )
                   , test "ANC not referred, then hospital answered No: the record keeps both reasons" <|
                        \_ ->
                            savedAfterRecurrent ancNotReferred hospitalNoInputs
                                |> reasonsFor
                                |> Expect.equal ( Just NoAmbulance, Just ClientRefused )
                   ]
        , describe "For a woman who is not pregnant, or has no hypertension, both Referral tasks work as before." <|
            forEachNotPregnantScenario "both phases offer the Referral task"
                (\assembledWith ->
                    ( resolveNextStepsTasks (assembledWith Nothing) |> List.member TaskReferral
                    , RecurrentUtils.resolveNextStepsTasks (assembledWith Nothing) |> List.member RecurrentTypes.TaskReferral
                    )
                        |> Expect.equal ( True, True )
                )
                ++ forEachNotPregnantScenario "the initial Referral form asks the hospital questions"
                    (\assembledWith ->
                        { emptyReferralForm | referToHospital = Just True, referralFormHospital = Just True }
                            |> referralTasks NCDEncounterPhaseInitial (assembledWith Nothing)
                            |> Expect.equal [ Just True, Just True ]
                    )
                ++ forEachNotPregnantScenario "with no referral saved, neither Referral task is done"
                    (\assembledWith ->
                        assembledWith Nothing
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled ))
                            |> Expect.equal ( False, False )
                    )
                ++ forEachNotPregnantScenario "hospital referred: both Referral tasks are done"
                    (\assembledWith ->
                        assembledWith (Just hospitalReferred)
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachNotPregnantScenario "hospital not referred, with a reason: both Referral tasks are done"
                    (\assembledWith ->
                        assembledWith (Just hospitalNotReferred)
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachNotPregnantScenario "hospital referred: Next Steps is completed"
                    (\assembledWith ->
                        assembledWith (Just hospitalReferred)
                            |> nextStepsCompleted
                            |> Expect.equal True
                    )
                ++ [ test "not pregnant, hospital referred: the hospital question reads Yes, with its handed-form answer" <|
                        \_ ->
                            displayed hospitalReferred emptyReferralForm
                                |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                                |> Expect.equal ( Just True, Just True )
                   , test "not pregnant, hospital referred with no form handed: the handed-form question reads No" <|
                        \_ ->
                            displayed { hospitalReferred | referralSigns = EverySet.singleton ReferToHospital } emptyReferralForm
                                |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                                |> Expect.equal ( Just True, Just False )
                   , -- With no hypertension there is no referral at all: the
                     -- renal complications and diabetes referrals both need it.
                     test "pregnant, no hypertension: neither phase offers a Referral task" <|
                        \_ ->
                            referralAssembled knownPregnant [] Nothing
                                |> (\assembled ->
                                        ( resolveNextStepsTasks assembled |> List.member TaskReferral
                                        , RecurrentUtils.resolveNextStepsTasks assembled |> List.member RecurrentTypes.TaskReferral
                                        )
                                   )
                                |> Expect.equal ( False, False )
                   , test "pregnant, no hypertension, renal complications from lab results: neither phase offers a Referral task" <|
                        \_ ->
                            referralAssembled knownPregnant [ DiagnosisRenalComplications ] Nothing
                                |> (\assembled ->
                                        ( resolveNextStepsTasks assembled |> List.member TaskReferral
                                        , RecurrentUtils.resolveNextStepsTasks assembled |> List.member RecurrentTypes.TaskReferral
                                        )
                                   )
                                |> Expect.equal ( False, False )
                   ]
        ]


{-| A saved "referred" answer changed to No on the form: the follow-up answers
saved with it are not shown again, and are not saved beside the No.
-}
changedReferralAnswerTest : Test
changedReferralAnswerTest =
    let
        savedReferral =
            Just
                { referralSigns = EverySet.fromList [ ReferToHospital, ReferralFormHospital ]
                , nonReferralReasons = Nothing
                , hospitalReferralPhase = Nothing
                }

        changedToNo =
            { emptyReferralForm | referToHospital = Just False }
    in
    describe "A saved hospital referral changed to No"
        [ test "the handed-form question is not filled from the record" <|
            \_ ->
                referralFormWithDefaultInitialPhase changedToNo savedReferral
                    |> .referralFormHospital
                    |> Expect.equal Nothing
        , test "the record saved holds no handed-form answer" <|
            \_ ->
                toReferralValueWithDefaultInitialPhase savedReferral changedToNo
                    |> Maybe.map (.referralSigns >> EverySet.member ReferralFormHospital)
                    |> Expect.equal (Just False)
        ]



-- HOSPITAL REFERRAL ANSWERED IN THE FIRST PART
--
-- One NCD visit has two parts: the first part (initial phase) and the lab
-- results part (recurrent phase). Both read and write one referral record.
-- When the first part answers the hospital referral (Stage 3 hypertension) and
-- a lab result then gives a diagnosis that needs a hospital referral as well
-- (renal complications, or diabetes), the lab results part must ask the
-- hospital question again, from an unanswered form, and its Referral task is
-- done only once the nurse answers it there.
--
-- Every record below is produced by driving the two parts' update functions
-- and their save functions the way the screens do: each message is built from
-- the form the screen shows at that moment, and Save writes what the part's
-- save function returns. So the tests do not depend on how the record marks
-- which part answered. Only the "stored shape" tests build that mark by hand,
-- from the meaning the record's `hospitalReferralPhase` field documents.


{-| The pieces of one part of the visit that the nurse's steps go through.
-}
type alias VisitPart msg model =
    { emptyModel : model
    , formShown : ReferralForm -> Maybe ReferralValue -> ReferralForm
    , modelForm : model -> ReferralForm
    , save : Maybe ReferralValue -> ReferralForm -> Maybe ReferralValue
    , setBool : (Bool -> ReferralForm -> ReferralForm) -> Bool -> msg
    , setReason : Maybe ReasonForNonReferral -> ReferralFacility -> ReasonForNonReferral -> msg
    , update : Backend.Model.ModelIndexedDb -> msg -> model -> model
    }


firstPart : VisitPart Msg Pages.NCD.Activity.Model.Model
firstPart =
    { emptyModel = emptyModel
    , formShown = referralFormWithDefaultInitialPhase
    , modelForm = .nextStepsData >> .referralForm
    , save = toReferralValueWithDefaultInitialPhase
    , setBool = SetReferralBoolInput
    , setReason = SetFacilityNonReferralReason
    , update =
        \db msg model ->
            Pages.NCD.Activity.Update.update dummyDate (toEntityUuid "dummy-encounter") db msg model
                |> (\( updated, _, _ ) -> updated)
    }


labResultsPart : VisitPart RecurrentModel.Msg RecurrentModel.Model
labResultsPart =
    { emptyModel = RecurrentModel.emptyModel
    , formShown = referralFormWithDefaultRecurrentPhase
    , modelForm = .nextStepsData >> .referralForm
    , save = toReferralValueWithDefaultRecurrentPhase
    , setBool = RecurrentModel.SetReferralBoolInput
    , setReason = RecurrentModel.SetFacilityNonReferralReason
    , update =
        \db msg model ->
            RecurrentUpdate.update dummyDate (toEntityUuid "dummy-encounter") db msg model
                |> (\( updated, _, _ ) -> updated)
    }


{-| The part's model after the nurse's steps, opened on a fresh model with the
given record saved. Each step gets the form the screen shows at that moment.
-}
modelAfter : VisitPart msg model -> Maybe ReferralValue -> List (ReferralForm -> msg) -> model
modelAfter part saved steps =
    List.foldl
        (\step model ->
            part.update (referralDbWith saved) (step (part.formShown (part.modelForm model) saved)) model
        )
        part.emptyModel
        steps


{-| The form the part shows after the nurse's steps.
-}
shownAfter : VisitPart msg model -> Maybe ReferralValue -> List (ReferralForm -> msg) -> ReferralForm
shownAfter part saved steps =
    part.formShown (part.modelForm (modelAfter part saved steps)) saved


{-| The record after the nurse's steps and a tap on Save. When the part's save
function gives no record, nothing is written and the saved record stays.
-}
savedBy : VisitPart msg model -> Maybe ReferralValue -> List (ReferralForm -> msg) -> Maybe ReferralValue
savedBy part saved steps =
    Maybe.Extra.or (part.save saved (part.modelForm (modelAfter part saved steps))) saved


shownHospitalReason : ReferralForm -> Maybe ReasonForNonReferral
shownHospitalReason form =
    getCurrentReasonForNonReferral NonReferralReasonHospital form.nonReferralReasons


{-| The nurse answers the hospital referral Yes and hands the referral form.
-}
hospitalYes : VisitPart msg model -> List (ReferralForm -> msg)
hospitalYes part =
    [ \_ -> part.setBool setReferToHospital True
    , \_ -> part.setBool setReferralFormHospital True
    ]


{-| The nurse answers the hospital referral No and picks a reason. The screen
sends the reason it shows as the one being replaced.
-}
hospitalNo : VisitPart msg model -> ReasonForNonReferral -> List (ReferralForm -> msg)
hospitalNo part reason =
    [ \_ -> part.setBool setReferToHospital False
    , \form -> part.setReason (shownHospitalReason form) FacilityHospital reason
    ]


ancYesSteps : List (ReferralForm -> Msg)
ancYesSteps =
    List.map always ancYesInputs


ancNoSteps : ReasonForNonReferral -> List (ReferralForm -> Msg)
ancNoSteps reason =
    [ \_ -> SetReferralBoolInput setReferToANCServices False
    , \form -> SetFacilityNonReferralReason (getCurrentReasonForNonReferral NonReferralReasonANCServices form.nonReferralReasons) FacilityANCServices reason
    ]


{-| Back in the first part, the nurse gives again the hospital answer it shows.
-}
reenterShownHospitalAnswer : Maybe ReferralValue -> List (ReferralForm -> Msg)
reenterShownHospitalAnswer saved =
    let
        shown =
            firstPart.formShown emptyReferralForm saved
    in
    case shown.referToHospital of
        Just True ->
            [ \_ -> SetReferralBoolInput setReferToHospital True
            , \_ -> SetReferralBoolInput setReferralFormHospital (Maybe.withDefault True shown.referralFormHospital)
            ]

        Just False ->
            hospitalNo firstPart (Maybe.withDefault ClientUnableToAffordFees (shownHospitalReason shown))

        Nothing ->
            []


{-| Back in the first part, the nurse changes the hospital answer it shows.
-}
changeShownHospitalAnswer : Maybe ReferralValue -> List (ReferralForm -> Msg)
changeShownHospitalAnswer saved =
    case (firstPart.formShown emptyReferralForm saved).referToHospital of
        Just True ->
            hospitalNo firstPart ClientUnableToAffordFees

        _ ->
            hospitalYes firstPart


{-| The first part's hospital answers. The first part's reason is ClientRefused
and the lab results part's reason is NoAmbulance: ClientRefused comes first
where a stored set of reasons is read, so a record that kept both would read
as the first part's reason.
-}
firstPartReferred : Maybe ReferralValue
firstPartReferred =
    savedBy firstPart Nothing (hospitalYes firstPart)


firstPartNotReferred : Maybe ReferralValue
firstPartNotReferred =
    savedBy firstPart Nothing (hospitalNo firstPart ClientRefused)


firstPartAnswers : List ( String, Maybe ReferralValue )
firstPartAnswers =
    [ ( "first part referred to hospital", firstPartReferred )
    , ( "first part did not refer to hospital, with a reason", firstPartNotReferred )
    ]


labResultsReferred : Maybe ReferralValue -> Maybe ReferralValue
labResultsReferred saved =
    savedBy labResultsPart saved (hospitalYes labResultsPart)


labResultsNotReferred : Maybe ReferralValue -> Maybe ReferralValue
labResultsNotReferred saved =
    savedBy labResultsPart saved (hospitalNo labResultsPart NoAmbulance)


labResultsAnswers : List ( String, Maybe ReferralValue -> Maybe ReferralValue )
labResultsAnswers =
    [ ( "lab results referred to hospital", labResultsReferred )
    , ( "lab results did not refer to hospital, with a reason", labResultsNotReferred )
    ]


{-| Every first-part answer followed by every lab results answer.
-}
bothPartsAnswers : List ( String, Maybe ReferralValue )
bothPartsAnswers =
    List.concatMap
        (\( first, firstRecord ) ->
            List.map (\( lab, answer ) -> ( first ++ ", " ++ lab, answer firstRecord )) labResultsAnswers
        )
        firstPartAnswers


{-| The record after it is written to the device's database and read back,
which a reload does. Nothing when it cannot be read back.
-}
afterReload : Maybe ReferralValue -> Maybe ReferralValue
afterReload stored =
    Maybe.andThen wrapMeasurement stored
        |> Maybe.andThen
            (Tuple.second
                >> encodeNCDReferral
                >> Json.Encode.object
                >> Json.Decode.decodeValue decodeNCDReferral
                >> Result.toMaybe
            )
        |> Maybe.map .value


{-| The record as the backend sends it back on sync: read back like on a
reload, with an empty list of reasons arriving as an empty set.
-}
afterSync : Maybe ReferralValue -> Maybe ReferralValue
afterSync stored =
    afterReload stored
        |> Maybe.map (\value -> { value | nonReferralReasons = Just (Maybe.withDefault EverySet.empty value.nonReferralReasons) })


{-| Medication given for both hypertension and diabetes, so the diabetes found
from lab results leaves the Referral task as the one deciding Next Steps.
-}
withDiabetesTreatment : NCDMeasurements -> NCDMeasurements
withDiabetesTreatment measurements =
    { measurements
        | medicationDistribution =
            wrapMeasurement
                { recommendedTreatmentSigns = EverySet.fromList [ TreatmentMethyldopa2, TreatmentMetformin1m1e ]
                , guidanceSigns = EverySet.empty
                }
    }


{-| Stage 3 hypertension diagnosed at a visit two months earlier; only the
renal complications from today's lab results are on today's encounter.
-}
stage3EarlierVisitAssembled : Maybe ReferralValue -> AssembledData
stage3EarlierVisitAssembled referral =
    let
        assembled =
            referralAssembled testedNotPregnant [ DiagnosisRenalComplications ] referral

        previous =
            previousEncounterAt 2 (testedNotPregnant emptyNCDMeasurements)
    in
    { assembled | previousEncountersData = [ { previous | diagnoses = EverySet.singleton DiagnosisHypertensionStage3 } ] }


{-| A patient who is not pregnant, whose first part asks the hospital referral
for Stage 3 hypertension, and whose lab results then give a diagnosis that
needs a hospital referral as well.
-}
hospitalFromLabResults : List ( String, Maybe ReferralValue -> AssembledData )
hospitalFromLabResults =
    [ ( "Stage 3, renal complications from lab results, pregnancy test negative"
      , referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ]
      )
    , ( "Stage 3, renal complications from lab results, no pregnancy answer"
      , referralAssembled identity [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ]
      )
    , ( "Stage 3, diabetes from lab results"
      , referralAssembled (withDiabetesTreatment >> testedNotPregnant) [ DiagnosisHypertensionStage3, DiagnosisDiabetesRecurrent ]
      )
    , ( "Stage 3 from an earlier visit, renal complications from lab results", stage3EarlierVisitAssembled )
    ]


{-| Visits whose first part did not answer the hospital referral: Stage 2
gives the first part no Referral task at all, and with Stage 3 the first part's
Referral task was left unsaved.
-}
noHospitalAnswerInFirstPart : List ( String, Maybe ReferralValue -> AssembledData )
noHospitalAnswerInFirstPart =
    [ ( "Stage 2, renal complications from lab results"
      , referralAssembled testedNotPregnant [ DiagnosisHypertensionStage2, DiagnosisRenalComplications ]
      )
    , ( "Stage 3, renal complications from lab results, first part's Referral left unsaved"
      , referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ]
      )
    ]


firstPartANCAnswers : List ( String, Maybe ReferralValue )
firstPartANCAnswers =
    [ ( "first part referred to ANC services", savedBy firstPart Nothing ancYesSteps )
    , ( "first part did not refer to ANC services, with a reason", savedBy firstPart Nothing (ancNoSteps ClientRefused) )
    ]


{-| Records saved before this release: they say nothing about which part
answered the hospital referral.
-}
legacyHospitalRecords : List ( String, Maybe ReferralValue )
legacyHospitalRecords =
    [ ( "record saved before this release, referred", Just hospitalReferred )
    , ( "record saved before this release, not referred with a reason", Just hospitalNotReferred )
    , ( "record saved before this release, referred, as read after sync", Just hospitalReferredAfterSync )
    , ( "record saved before this release, referred, read back after a reload", afterReload (Just hospitalReferred) )
    , ( "record saved before this release, not referred, read back after a reload", afterReload (Just hospitalNotReferred) )
    ]


{-| One test per scenario and record. The scenario and record names make the
test name.
-}
forEachCase : List ( String, a ) -> List ( String, b ) -> String -> (a -> b -> Expect.Expectation) -> List Test
forEachCase scenarios records name expectation =
    List.concatMap
        (\( scenario, assembledWith ) ->
            List.map
                (\( record, value ) -> test (scenario ++ "; " ++ record ++ ": " ++ name) <| \_ -> expectation assembledWith value)
                records
        )
        scenarios


labResultsOffersReferral : AssembledData -> Bool
labResultsOffersReferral assembled =
    RecurrentUtils.resolveNextStepsTasks assembled
        |> List.member RecurrentTypes.TaskReferral


labResultsNextStepsCompleted : AssembledData -> Bool
labResultsNextStepsCompleted assembled =
    RecurrentUtils.activityCompleted assembled Backend.NCDActivity.Model.RecurrentNextSteps


{-| The lab results Referral task count the screen shows after the nurse's
steps. Save is enabled only when both numbers are equal.
-}
labResultsCount : (Maybe ReferralValue -> AssembledData) -> Maybe ReferralValue -> List (ReferralForm -> RecurrentModel.Msg) -> ( Int, Int )
labResultsCount assembledWith saved steps =
    RecurrentUtils.nextStepsTasksCompletedFromTotal English
        (assembledWith saved)
        (modelAfter labResultsPart saved steps).nextStepsData
        RecurrentTypes.TaskReferral


countComplete : ( Int, Int ) -> Bool
countComplete ( completed, total ) =
    total > 0 && completed == total


hospitalReferralAnsweredInFirstPartTest : Test
hospitalReferralAnsweredInFirstPartTest =
    describe "NCD lab results: a diagnosis needing a hospital referral after the first part already answered it"
        [ describe "When the first part of the visit answered the hospital referral and a lab result then gives a diagnosis that needs a hospital referral, the lab results Next Steps shows the hospital referral as a task to do." <|
            forEachCase hospitalFromLabResults
                [ ( "no referral saved", Nothing ) ]
                "precondition: the first part asks the hospital referral"
                (\assembledWith saved ->
                    ( resolveNextStepsTasks (assembledWith saved) |> List.member TaskReferral
                    , { emptyReferralForm | referToHospital = Just True, referralFormHospital = Just True }
                        |> referralTasks NCDEncounterPhaseInitial (assembledWith saved)
                    )
                        |> Expect.equal ( True, [ Just True, Just True ] )
                )
                ++ forEachCase hospitalFromLabResults
                    firstPartAnswers
                    "precondition: the first part's Referral task is done"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> initialReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    firstPartAnswers
                    "the lab results part offers the Referral task"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> labResultsOffersReferral
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    firstPartAnswers
                    "the lab results Referral task is not done"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> recurrentReferralDone
                            |> Expect.equal False
                    )
                ++ forEachCase hospitalFromLabResults
                    firstPartAnswers
                    "lab results Next Steps is not completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> labResultsNextStepsCompleted
                            |> Expect.equal False
                    )
                ++ forEachCase hospitalFromLabResults
                    (List.map (Tuple.mapSecond afterSync) firstPartAnswers)
                    "record read back after sync, the lab results Referral task is not done"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> recurrentReferralDone
                            |> Expect.equal False
                    )
                ++ [ -- Stored shapes, built by hand from what the record's
                     -- hospitalReferralPhase field means: the part of the visit
                     -- that last answered the hospital referral.
                     test "stored shape: hospital referred, marked as answered by the first part: the lab results Referral task is not done" <|
                        \_ ->
                            referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] (Just { hospitalReferred | hospitalReferralPhase = Just PhaseInitial })
                                |> recurrentReferralDone
                                |> Expect.equal False
                   , test "stored shape: hospital not referred with a reason, marked as answered by the first part: the lab results Referral task is not done" <|
                        \_ ->
                            referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] (Just { hospitalNotReferred | hospitalReferralPhase = Just PhaseInitial })
                                |> recurrentReferralDone
                                |> Expect.equal False
                   , test "stored shape: hospital referred, marked as answered by the lab results part: the lab results Referral task is done" <|
                        \_ ->
                            referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] (Just { hospitalReferred | hospitalReferralPhase = Just PhaseRecurrent })
                                |> recurrentReferralDone
                                |> Expect.equal True
                   , test "stored shape: hospital not referred with a reason, marked as answered by the lab results part: the lab results Referral task is done" <|
                        \_ ->
                            referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3, DiagnosisRenalComplications ] (Just { hospitalNotReferred | hospitalReferralPhase = Just PhaseRecurrent })
                                |> recurrentReferralDone
                                |> Expect.equal True
                   , -- Lab results with no diagnosis that needs a hospital
                     -- referral: the first part's answer is all there is.
                     test "first part referred to hospital, no lab results diagnosis needing a referral: the lab results part has no Next Steps" <|
                        \_ ->
                            referralAssembled testedNotPregnant [ DiagnosisHypertensionStage3 ] firstPartReferred
                                |> (\assembled -> RecurrentUtils.expectActivity assembled Backend.NCDActivity.Model.RecurrentNextSteps)
                                |> Expect.equal False
                   ]
        , describe "That task opens with the hospital question unanswered, not with the first part's answer." <|
            forEachCase hospitalFromLabResults
                firstPartAnswers
                "the hospital question starts unanswered"
                (\_ saved ->
                    shownAfter labResultsPart saved []
                        |> .referToHospital
                        |> Expect.equal Nothing
                )
                ++ forEachCase hospitalFromLabResults
                    firstPartAnswers
                    "the task count reads 0 of 1, so Save is off"
                    (\assembledWith saved ->
                        labResultsCount assembledWith saved []
                            |> Expect.equal ( 0, 1 )
                    )
                ++ forEachCase hospitalFromLabResults
                    (List.map (Tuple.mapSecond afterSync) firstPartAnswers)
                    "record read back after sync, the hospital question starts unanswered"
                    (\_ saved ->
                        shownAfter labResultsPart saved []
                            |> .referToHospital
                            |> Expect.equal Nothing
                    )
                ++ [ -- The follow-up questions belong to the first part's answer
                     -- too: once the nurse answers in the lab results part, they
                     -- must not open filled from the first part.
                     test "first part referred to hospital; lab results nurse answers Yes: the handed-form question starts unanswered" <|
                        \_ ->
                            shownAfter labResultsPart firstPartReferred [ \_ -> labResultsPart.setBool setReferToHospital True ]
                                |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                                |> Expect.equal ( Just True, Nothing )
                   , test "first part did not refer to hospital, with a reason; lab results nurse answers No: no reason is picked yet" <|
                        \_ ->
                            shownAfter labResultsPart firstPartNotReferred [ \_ -> labResultsPart.setBool setReferToHospital False ]
                                |> (\form -> ( form.referToHospital, shownHospitalReason form ))
                                |> Expect.equal ( Just False, Nothing )
                   , test "the first part still shows its own Yes answer" <|
                        \_ ->
                            shownAfter firstPart firstPartReferred []
                                |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                                |> Expect.equal ( Just True, Just True )
                   , test "the first part still shows its own No answer, with its reason" <|
                        \_ ->
                            shownAfter firstPart firstPartNotReferred []
                                |> (\form -> ( form.referToHospital, shownHospitalReason form ))
                                |> Expect.equal ( Just False, Just ClientRefused )
                   ]
        , describe "Next Steps in the lab results part shows as completed only after the nurse answers the hospital question there: referred, or not referred with a reason." <|
            forEachCase hospitalFromLabResults
                bothPartsAnswers
                "the lab results Referral task is done"
                (\assembledWith saved ->
                    assembledWith saved
                        |> recurrentReferralDone
                        |> Expect.equal True
                )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "lab results Next Steps is completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> labResultsNextStepsCompleted
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    firstPartAnswers
                    "lab results nurse answers No but picks no reason: the task count is not complete, so Save stays off"
                    (\assembledWith saved ->
                        labResultsCount assembledWith saved [ \_ -> labResultsPart.setBool setReferToHospital False ]
                            |> Expect.equal ( 1, 2 )
                    )
                ++ [ test "first part did not refer to hospital; lab results did not either, with another reason: the record holds the lab results reason" <|
                        \_ ->
                            labResultsNotReferred firstPartNotReferred
                                |> reasonsFor
                                |> Tuple.first
                                |> Expect.equal (Just NoAmbulance)
                   , test "first part referred to hospital; lab results did not: the record holds no hospital referral" <|
                        \_ ->
                            labResultsNotReferred firstPartReferred
                                |> (\value -> ( hasSigns [ ReferToHospital ] value, reasonsFor value |> Tuple.first ))
                                |> Expect.equal ( False, Just NoAmbulance )
                   , test "first part did not refer to hospital; lab results referred: the record holds the hospital referral" <|
                        \_ ->
                            labResultsReferred firstPartNotReferred
                                |> hasSigns [ ReferToHospital, ReferralFormHospital ]
                                |> Expect.equal True
                   ]
        , describe "Once answered there, the task stays completed after the visit is reopened, after a reload, and after the device syncs." <|
            forEachCase hospitalFromLabResults
                bothPartsAnswers
                "reopened: the task count reads complete"
                (\assembledWith saved ->
                    labResultsCount assembledWith saved []
                        |> countComplete
                        |> Expect.equal True
                )
                ++ forEachCase hospitalFromLabResults
                    (List.map (Tuple.mapSecond afterReload) bothPartsAnswers)
                    "after a reload, the lab results Referral task is done and Next Steps completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> (\assembled -> ( recurrentReferralDone assembled, labResultsNextStepsCompleted assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachCase hospitalFromLabResults
                    (List.map (Tuple.mapSecond afterSync) bothPartsAnswers)
                    "after a sync, the lab results Referral task is done and Next Steps completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> (\assembled -> ( recurrentReferralDone assembled, labResultsNextStepsCompleted assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "reopened and saved again without changes, the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy labResultsPart saved []
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    (List.map (Tuple.mapSecond afterReload) bothPartsAnswers)
                    "reloaded, reopened and saved again without changes, the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy labResultsPart saved []
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ [ test "first part referred; lab results did not refer: reopened, the lab results form shows No with the lab results reason" <|
                        \_ ->
                            shownAfter labResultsPart (labResultsNotReferred firstPartReferred) []
                                |> (\form -> ( form.referToHospital, shownHospitalReason form ))
                                |> Expect.equal ( Just False, Just NoAmbulance )
                   , test "first part did not refer; lab results referred: reopened, the lab results form shows Yes with the form handed" <|
                        \_ ->
                            shownAfter labResultsPart (labResultsReferred firstPartNotReferred) []
                                |> (\form -> ( form.referToHospital, form.referralFormHospital ))
                                |> Expect.equal ( Just True, Just True )
                   , test "first part did not refer; lab results did not either: after a sync, reopened, the lab results form shows No with the lab results reason" <|
                        \_ ->
                            shownAfter labResultsPart (afterSync (labResultsNotReferred firstPartNotReferred)) []
                                |> (\form -> ( form.referToHospital, shownHospitalReason form ))
                                |> Expect.equal ( Just False, Just NoAmbulance )
                   ]
        , describe "The first part's Next Steps stays completed after the hospital question is answered in the lab results part. Going back to it does not reopen the lab results task, unless its hospital answer is changed there." <|
            forEachCase hospitalFromLabResults
                bothPartsAnswers
                "the first part's Referral task is done and its Next Steps completed"
                (\assembledWith saved ->
                    assembledWith saved
                        |> (\assembled -> ( initialReferralDone assembled, nextStepsCompleted assembled ))
                        |> Expect.equal ( True, True )
                )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "back in the first part, saved again without changes: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy firstPart saved []
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "back in the first part, the hospital answer it shows given again: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy firstPart saved (reenterShownHospitalAnswer saved)
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    (List.map (Tuple.mapSecond afterReload) bothPartsAnswers)
                    "after a reload, back in the first part, saved again without changes: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy firstPart saved []
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "back in the first part, the hospital answer changed: the lab results Referral task is not done"
                    (\assembledWith saved ->
                        savedBy firstPart saved (changeShownHospitalAnswer saved)
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal False
                    )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "back in the first part, the hospital answer changed: the first part's Next Steps stays completed"
                    (\assembledWith saved ->
                        savedBy firstPart saved (changeShownHospitalAnswer saved)
                            |> assembledWith
                            |> nextStepsCompleted
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    bothPartsAnswers
                    "back in the first part, the hospital answer changed: the lab results hospital question starts unanswered"
                    (\_ saved ->
                        shownAfter labResultsPart (savedBy firstPart saved (changeShownHospitalAnswer saved)) []
                            |> .referToHospital
                            |> Expect.equal Nothing
                    )
        , describe "A pregnant patient referred to ANC services in the first part is still asked about the hospital in the lab results part, as before." <|
            forEachCase pregnantWithHypertension
                firstPartANCAnswers
                "the lab results part offers the Referral task, not yet done"
                (\assembledWith saved ->
                    assembledWith saved
                        |> (\assembled -> ( labResultsOffersReferral assembled, recurrentReferralDone assembled ))
                        |> Expect.equal ( True, False )
                )
                ++ forEachCase pregnantWithHypertension
                    firstPartANCAnswers
                    "the hospital question starts unanswered and the task count reads 0 of 1"
                    (\assembledWith saved ->
                        ( shownAfter labResultsPart saved [] |> .referToHospital
                        , labResultsCount assembledWith saved []
                        )
                            |> Expect.equal ( Nothing, ( 0, 1 ) )
                    )
                ++ forEachCase pregnantWithHypertension
                    (List.concatMap
                        (\( first, firstRecord ) ->
                            List.map (\( lab, answer ) -> ( first ++ ", " ++ lab, answer firstRecord )) labResultsAnswers
                        )
                        firstPartANCAnswers
                    )
                    "both Referral tasks are done, and both parts' Next Steps completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> (\assembled ->
                                    ( ( initialReferralDone assembled, recurrentReferralDone assembled )
                                    , ( nextStepsCompleted assembled, labResultsNextStepsCompleted assembled )
                                    )
                               )
                            |> Expect.equal ( ( True, True ), ( True, True ) )
                    )
                ++ forEachCase pregnantWithHypertension
                    firstPartANCAnswers
                    "lab results referred to hospital, then the first part's ANC answer changed: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        let
                            afterLabResults =
                                labResultsReferred saved

                            changeANC =
                                if (firstPart.formShown emptyReferralForm afterLabResults).referToANCServices == Just True then
                                    ancNoSteps ClientUnableToAffordFees

                                else
                                    ancYesSteps
                        in
                        savedBy firstPart afterLabResults changeANC
                            |> assembledWith
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachCase pregnantWithHypertension
                    firstPartANCAnswers
                    "lab results did not refer to hospital, then reloaded: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        labResultsNotReferred saved
                            |> afterReload
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
        , describe "When the first part did not answer the hospital referral, the lab results part asks it and completes it as before." <|
            test "precondition: with Stage 2 the first part has no Referral task"
                (\_ ->
                    referralAssembled testedNotPregnant [ DiagnosisHypertensionStage2, DiagnosisRenalComplications ] Nothing
                        |> resolveNextStepsTasks
                        |> List.member TaskReferral
                        |> Expect.equal False
                )
                :: forEachCase noHospitalAnswerInFirstPart
                    [ ( "no referral saved", Nothing ) ]
                    "the lab results part offers the Referral task, not yet done, with the hospital question unanswered and the count at 0 of 1"
                    (\assembledWith saved ->
                        let
                            assembled =
                                assembledWith saved
                        in
                        ( ( labResultsOffersReferral assembled, recurrentReferralDone assembled )
                        , ( shownAfter labResultsPart saved [] |> .referToHospital, labResultsCount assembledWith saved [] )
                        )
                            |> Expect.equal ( ( True, False ), ( Nothing, ( 0, 1 ) ) )
                    )
                ++ forEachCase noHospitalAnswerInFirstPart
                    (List.map (Tuple.mapSecond (\answer -> answer Nothing)) labResultsAnswers)
                    "the lab results Referral task is done and Next Steps completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> (\assembled -> ( recurrentReferralDone assembled, labResultsNextStepsCompleted assembled ))
                            |> Expect.equal ( True, True )
                    )
                ++ forEachCase noHospitalAnswerInFirstPart
                    (List.map (Tuple.mapSecond (\answer -> afterSync (answer Nothing))) labResultsAnswers)
                    "after a sync, the lab results Referral task stays done"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase noHospitalAnswerInFirstPart
                    (List.map (Tuple.mapSecond (\answer -> answer Nothing)) labResultsAnswers)
                    "reopened: the task count reads complete"
                    (\assembledWith saved ->
                        labResultsCount assembledWith saved []
                            |> countComplete
                            |> Expect.equal True
                    )
        , describe "A visit whose lab results Next Steps was completed before this release stays completed." <|
            forEachCase hospitalFromLabResults
                legacyHospitalRecords
                "the lab results Referral task is done and Next Steps completed"
                (\assembledWith saved ->
                    assembledWith saved
                        |> (\assembled -> ( recurrentReferralDone assembled, labResultsNextStepsCompleted assembled ))
                        |> Expect.equal ( True, True )
                )
                ++ forEachCase hospitalFromLabResults
                    legacyHospitalRecords
                    "reopened: the task count reads complete"
                    (\assembledWith saved ->
                        labResultsCount assembledWith saved []
                            |> countComplete
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    legacyHospitalRecords
                    "lab results reopened and saved again without changes: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy labResultsPart saved []
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase hospitalFromLabResults
                    legacyHospitalRecords
                    "first part reopened and saved again without changes: the lab results Referral task stays done"
                    (\assembledWith saved ->
                        savedBy firstPart saved []
                            |> assembledWith
                            |> recurrentReferralDone
                            |> Expect.equal True
                    )
                ++ forEachCase pregnantWithHypertension
                    [ ( "record saved before this release, ANC and hospital both referred"
                      , Just
                            { referralSigns = EverySet.union ancReferred.referralSigns hospitalReferred.referralSigns
                            , nonReferralReasons = Nothing
                            , hospitalReferralPhase = Nothing
                            }
                      )
                    , ( "record saved before this release, ANC and hospital both not referred, with reasons"
                      , Just
                            { referralSigns = EverySet.singleton NoReferToFacilitySigns
                            , nonReferralReasons = Just (EverySet.fromList [ NonReferralReasonANCServices ClientRefused, NonReferralReasonHospital NoAmbulance ])
                            , hospitalReferralPhase = Nothing
                            }
                      )
                    ]
                    "both Referral tasks are done, and lab results Next Steps completed"
                    (\assembledWith saved ->
                        assembledWith saved
                            |> (\assembled -> ( initialReferralDone assembled, recurrentReferralDone assembled, labResultsNextStepsCompleted assembled ))
                            |> Expect.equal ( True, True, True )
                    )
        ]



-- A SAVED REFERRAL ANSWER CHANGED BETWEEN YES AND NO
--
-- The Referral form asks, for each place, "referred?" and then follow-up
-- questions that belong to one answer only: "referral form handed" and
-- "accompanied" belong to Yes, the reason for not referring belongs to No.
-- When a saved answer is changed and the form saved again, the record must
-- hold only the follow-up answers of the new answer. Answers of the other
-- place on the same record stay as they were.
--
-- Each scenario drives the part's update and save functions the way the
-- screens do (see VisitPart above), starting from a record those same
-- functions saved, or from a stored shape of an older record.


{-| The reason for not referring to ANC services that the record stores, if
any. The hospital one is read the same way.
-}
ancReasonFor : Maybe ReferralValue -> Maybe ReasonForNonReferral
ancReasonFor =
    reasonsFor >> Tuple.second


hospitalReasonFor : Maybe ReferralValue -> Maybe ReasonForNonReferral
hospitalReasonFor =
    reasonsFor >> Tuple.first


hasSign : ReferToFacilitySign -> Maybe ReferralValue -> Bool
hasSign sign =
    hasSigns [ sign ]


{-| Whether two records hold the same answers: the same referral signs and the
same reasons for not referring, in any order, and the same part marked as
having answered the hospital. A missing set of reasons counts as an empty one.
-}
sameReferralAnswers : Maybe ReferralValue -> Maybe ReferralValue -> Bool
sameReferralAnswers first second =
    let
        members get =
            Maybe.map (get >> EverySet.toList) >> Maybe.withDefault []

        reasons =
            members (.nonReferralReasons >> Maybe.withDefault EverySet.empty)

        signs =
            members .referralSigns

        containsAll xs ys =
            List.all (\x -> List.member x ys) xs

        sameList xs ys =
            containsAll xs ys && containsAll ys xs
    in
    (Maybe.Extra.isJust first == Maybe.Extra.isJust second)
        && sameList (signs first) (signs second)
        && sameList (reasons first) (reasons second)
        && (Maybe.andThen .hospitalReferralPhase first == Maybe.andThen .hospitalReferralPhase second)


firstPartANCNotReferred : Maybe ReferralValue
firstPartANCNotReferred =
    savedBy firstPart Nothing (ancNoSteps ClientRefused)


firstPartANCReferred : Maybe ReferralValue
firstPartANCReferred =
    savedBy firstPart Nothing ancYesSteps


{-| Records whose hospital answer is a No with a reason, as the first part can
show it again for a change.
-}
firstPartHospitalNoRecords : List ( String, Maybe ReferralValue )
firstPartHospitalNoRecords =
    [ ( "saved by the first part", firstPartNotReferred )
    , ( "saved by the first part, read back after a reload", afterReload firstPartNotReferred )
    , ( "saved by the first part, as read after sync", afterSync firstPartNotReferred )
    , ( "record saved before the part answering the hospital was stored", Just hospitalNotReferred )
    ]


{-| Records whose hospital answer is a No with a reason that the lab results
part shows again for a change: it answered the hospital itself, or the record
says nothing about which part answered.
-}
labResultsHospitalNoRecords : List ( String, Maybe ReferralValue )
labResultsHospitalNoRecords =
    [ ( "lab results did not refer, nothing before", labResultsNotReferred Nothing )
    , ( "first part did not refer with another reason, lab results did not refer", labResultsNotReferred firstPartNotReferred )
    , ( "first part referred, lab results did not refer", labResultsNotReferred firstPartReferred )
    , ( "lab results did not refer, read back after a reload", afterReload (labResultsNotReferred Nothing) )
    , ( "record saved before the part answering the hospital was stored", Just hospitalNotReferred )
    ]


{-| Records the parts saved, and stored shapes of older records, used to check
that saving again without a change keeps every answer.
-}
recordsToResave : List ( String, Maybe ReferralValue )
recordsToResave =
    [ ( "first part referred to hospital", firstPartReferred )
    , ( "first part did not refer to hospital, with a reason", firstPartNotReferred )
    , ( "first part referred to ANC services", firstPartANCReferred )
    , ( "first part did not refer to ANC services, with a reason", firstPartANCNotReferred )
    , ( "first part referred to ANC services, lab results did not refer to hospital", labResultsNotReferred firstPartANCReferred )
    , ( "first part did not refer to ANC services, lab results referred to hospital", labResultsReferred firstPartANCNotReferred )
    , ( "record saved before this release, hospital referred", Just hospitalReferred )
    , ( "record saved before this release, hospital not referred", Just hospitalNotReferred )
    , ( "record saved before this release, ANC referred", Just ancReferred )
    ]
        ++ bothPartsAnswers


changedYesNoReferralTest : Test
changedYesNoReferralTest =
    describe "NCD Referral: a saved Yes/No answer changed and saved again"
        [ describe "NCD Referral: changing a saved \"No\" with a reason to \"Yes\" for a facility and saving stores the referral with no reason for not referring to that facility." <|
            List.map
                (\( name, saved ) ->
                    test ("first part, hospital, " ++ name ++ ": changed to Yes, the record holds the referral and no hospital reason") <|
                        \_ ->
                            savedBy firstPart saved (hospitalYes firstPart)
                                |> (\value -> ( hasSigns [ ReferToHospital, ReferralFormHospital ] value, hospitalReasonFor value ))
                                |> Expect.equal ( True, Nothing )
                )
                firstPartHospitalNoRecords
                ++ [ test "first part, ANC services, saved No with a reason: changed to Yes, the record holds the referral and no ANC reason" <|
                        \_ ->
                            savedBy firstPart firstPartANCNotReferred ancYesSteps
                                |> (\value -> ( hasSigns [ ReferToANCServices, ReferralFormANCServices, AccompanyToANCServices ] value, ancReasonFor value ))
                                |> Expect.equal ( True, Nothing )
                   , test "first part, ANC services, saved No with a reason, read back after a reload: changed to Yes, no ANC reason" <|
                        \_ ->
                            savedBy firstPart (afterReload firstPartANCNotReferred) ancYesSteps
                                |> ancReasonFor
                                |> Expect.equal Nothing
                   , test "first part, hospital changed from No to Yes with the form not handed: the record holds no hospital reason" <|
                        \_ ->
                            savedBy firstPart
                                firstPartNotReferred
                                [ \_ -> SetReferralBoolInput setReferToHospital True
                                , \_ -> SetReferralBoolInput setReferralFormHospital False
                                ]
                                |> (\value -> ( hasSign ReferToHospital value, hasSign ReferralFormHospital value, hospitalReasonFor value ))
                                |> Expect.equal ( True, False, Nothing )
                   ]
        , describe "NCD Referral: other facilities' answers are unchanged when one facility's No is changed to Yes. Each test checks only the facility left alone; the changed one is checked above."
            [ test "ANC services referred in the first part, hospital not referred in lab results; lab results changes the hospital to Yes: ANC referral, form and accompaniment are kept, with no ANC reason" <|
                \_ ->
                    savedBy labResultsPart (labResultsNotReferred firstPartANCReferred) (hospitalYes labResultsPart)
                        |> (\value -> ( hasSigns [ ReferToANCServices, ReferralFormANCServices, AccompanyToANCServices ] value, ancReasonFor value ))
                        |> Expect.equal ( True, Nothing )
            , test "ANC services not referred in the first part, hospital not referred in lab results; lab results changes the hospital to Yes: ANC stays not referred, with its reason" <|
                \_ ->
                    savedBy labResultsPart (labResultsNotReferred firstPartANCNotReferred) (hospitalYes labResultsPart)
                        |> (\value -> ( hasSign ReferToANCServices value, ancReasonFor value ))
                        |> Expect.equal ( False, Just ClientRefused )
            , test "ANC services not referred in the first part, hospital not referred in lab results; the first part changes ANC to Yes: the hospital stays not referred, with its reason" <|
                \_ ->
                    savedBy firstPart (labResultsNotReferred firstPartANCNotReferred) ancYesSteps
                        |> (\value -> ( hasSign ReferToHospital value, hospitalReasonFor value ))
                        |> Expect.equal ( False, Just NoAmbulance )
            , test "record saved before this release, ANC and hospital both not referred; the first part changes ANC to Yes: the hospital stays not referred, with its reason" <|
                \_ ->
                    savedBy firstPart
                        (Just
                            { referralSigns = EverySet.singleton NoReferToFacilitySigns
                            , nonReferralReasons = Just (EverySet.fromList [ NonReferralReasonANCServices ClientRefused, NonReferralReasonHospital NoAmbulance ])
                            , hospitalReferralPhase = Nothing
                            }
                        )
                        ancYesSteps
                        |> (\value -> ( hasSign ReferToHospital value, hospitalReasonFor value ))
                        |> Expect.equal ( False, Just NoAmbulance )
            , test "record saved before this release, ANC and hospital both not referred; the first part changes ANC to Yes: the ANC reason is gone" <|
                \_ ->
                    savedBy firstPart
                        (Just
                            { referralSigns = EverySet.singleton NoReferToFacilitySigns
                            , nonReferralReasons = Just (EverySet.fromList [ NonReferralReasonANCServices ClientRefused, NonReferralReasonHospital NoAmbulance ])
                            , hospitalReferralPhase = Nothing
                            }
                        )
                        ancYesSteps
                        |> (\value -> ( hasSign ReferToANCServices value, ancReasonFor value ))
                        |> Expect.equal ( True, Nothing )
            ]
        , describe "NCD Referral: the same holds for the Referral asked in the lab results part." <|
            List.map
                (\( name, saved ) ->
                    test ("lab results, hospital, " ++ name ++ ": changed to Yes, the record holds the referral and no hospital reason") <|
                        \_ ->
                            savedBy labResultsPart saved (hospitalYes labResultsPart)
                                |> (\value -> ( hasSigns [ ReferToHospital, ReferralFormHospital ] value, hospitalReasonFor value ))
                                |> Expect.equal ( True, Nothing )
                )
                labResultsHospitalNoRecords
                ++ List.map
                    (\( name, saved ) ->
                        test ("lab results, hospital, " ++ name ++ ": answered No with a reason, then Yes, and saved: the record holds the referral and no hospital reason") <|
                            \_ ->
                                savedBy labResultsPart saved (hospitalNo labResultsPart NoAmbulance ++ hospitalYes labResultsPart)
                                    |> (\value -> ( hasSigns [ ReferToHospital, ReferralFormHospital ] value, hospitalReasonFor value ))
                                    |> Expect.equal ( True, Nothing )
                    )
                    (firstPartAnswers ++ bothPartsAnswers)
                ++ [ -- Not in the criteria for NCD, which already clears the
                     -- Yes follow-up answers on a change to No: kept here as a
                     -- guard for the lab results part.
                     test "lab results, hospital, saved Yes by lab results: changed to No, the record holds no handed-form answer and the new reason only" <|
                        \_ ->
                            savedBy labResultsPart (labResultsReferred Nothing) (hospitalNo labResultsPart ClientUnableToAffordFees)
                                |> (\value -> ( hasSign ReferToHospital value, hasSign ReferralFormHospital value, hospitalReasonFor value ))
                                |> Expect.equal ( False, False, Just ClientUnableToAffordFees )
                   ]
        , describe "NCD Referral: a saved Yes changed to No (guard: already holds)."
            [ test "first part, ANC services, saved Yes with form and accompaniment: changed to No, the record holds neither and the reason only" <|
                \_ ->
                    savedBy firstPart firstPartANCReferred (ancNoSteps NoAmbulance)
                        |> (\value ->
                                ( hasSign ReferToANCServices value
                                , hasSign ReferralFormANCServices value || hasSign AccompanyToANCServices value
                                , ancReasonFor value
                                )
                           )
                        |> Expect.equal ( False, False, Just NoAmbulance )
            , test "first part, hospital, saved Yes: changed to No, the reason question opens unanswered" <|
                \_ ->
                    shownAfter firstPart firstPartReferred [ \_ -> SetReferralBoolInput setReferToHospital False ]
                        |> shownHospitalReason
                        |> Expect.equal Nothing
            ]
        , describe "NCD Referral: a saved form reopened and saved without changes keeps all its answers as before." <|
            List.map
                (\( name, saved ) ->
                    test ("first part, " ++ name ++ ": saved again unchanged, the record holds the same answers") <|
                        \_ ->
                            firstPart.save saved emptyReferralForm
                                |> sameReferralAnswers saved
                                |> Expect.equal True
                )
                recordsToResave
                ++ List.map
                    (\( name, saved ) ->
                        test ("lab results, " ++ name ++ ": saved again unchanged, the record holds the same answers") <|
                            \_ ->
                                labResultsPart.save saved emptyReferralForm
                                    |> sameReferralAnswers saved
                                    |> Expect.equal True
                    )
                    recordsToResave
        ]


{-| Outside Care on a reopened record, driven through the NCD page's own
update: every Yes/No tap, diagnosis pick and medicine pick goes in as the
message the screen sends, against a database holding the saved record. What the
screen shows is the page's form read through outsideCareFormWithDefault, and
what Save stores is toOutsideCareValueWithDefault, as the page's view and Save
do.

A question the record never held, or one a No above it cleared, comes back
unanswered after a Yes; a record reopened and saved untouched keeps every
answer.

-}
outsideCareReopenedPageTest : Test
outsideCareReopenedPageTest =
    let
        encounterId =
            toEntityUuid "dummy-encounter"

        save =
            toOutsideCareValueWithDefault NoMedicalConditions

        -- Saved with "seen at another facility" No.
        savedNotSeen =
            save Nothing { emptyOutsideCareForm | seenAtAnotherFacility = Just False }

        -- Saved with new diagnosis Yes (hypertension and anemia), medicine
        -- given Yes with Amlodipine and Iron, follow-up Yes.
        savedGivenMedicine =
            save Nothing
                { emptyOutsideCareForm
                    | seenAtAnotherFacility = Just True
                    , givenNewDiagnosis = Just True
                    , givenMedicine = Just True
                    , plannedFollowUp = Just True
                    , diagnoses = Just [ MedicalConditionHypertension, MedicalConditionAnemia ]
                    , hypertensionMedications = Just [ OutsideCareMedicationAmlodipine ]
                    , anemiaMedications = Just [ OutsideCareMedicationIron1 ]
                }

        outsideCareFormAfter saved msgs =
            let
                db =
                    { emptyModelIndexedDb
                        | ncdMeasurements =
                            Dict.singleton encounterId
                                (RemoteData.Success { emptyNCDMeasurements | outsideCare = Maybe.andThen wrapMeasurement saved })
                    }
            in
            List.foldl
                (\msg model ->
                    Pages.NCD.Activity.Update.update dummyDate encounterId db msg model
                        |> (\( updated, _, _ ) -> updated)
                )
                emptyModel
                msgs
                |> .medicalHistoryData
                |> .outsideCareForm

        outsideCareShownAfter saved msgs =
            outsideCareFormWithDefault (outsideCareFormAfter saved msgs) saved

        outsideCareStoredAfter saved msgs =
            save saved (outsideCareFormAfter saved msgs)

        tap setter value =
            SetOutsideCareSignBoolInput setter value

        newDiagnosisNoThenYes =
            [ tap setOutsideCareGivenNewDiagnosis False, tap setOutsideCareGivenNewDiagnosis True ]

        seenNoThenYes =
            [ tap setOutsideCareSeenAtAnotherFacility False, tap setOutsideCareSeenAtAnotherFacility True ]

        belowNewDiagnosis form =
            ( form.diagnoses, ( form.givenMedicine, form.plannedFollowUp ), ( form.hypertensionMedications, form.anemiaMedications ) )

        unanswered =
            ( Nothing, ( Nothing, Nothing ), ( Nothing, Nothing ) )
    in
    describe "Outside Care (NCD page): a reopened record asks what was never answered"
        [ test "reopen a record saved with \"seen at another facility\" No and tap Yes: \"new diagnosis\" is unanswered" <|
            \_ ->
                (outsideCareShownAfter savedNotSeen [ tap setOutsideCareSeenAtAnotherFacility True ]).givenNewDiagnosis
                    |> Expect.equal Nothing
        , test "reopen a record saved with medicine given and follow-up Yes; tap No on \"new diagnosis\", then Yes: diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered" <|
            \_ ->
                outsideCareShownAfter savedGivenMedicine newDiagnosisNoThenYes
                    |> belowNewDiagnosis
                    |> Expect.equal unanswered
        , test "the same record, No then Yes on \"new diagnosis\", then a hypertension diagnosis picked: \"medicine given\", the medicines and \"planned follow-up\" are still unanswered" <|
            \_ ->
                outsideCareShownAfter savedGivenMedicine (newDiagnosisNoThenYes ++ [ SetOutsideCareDiagnosis MedicalConditionHypertension ])
                    |> belowNewDiagnosis
                    |> Expect.equal ( Just [ MedicalConditionHypertension ], ( Nothing, Nothing ), ( Nothing, Nothing ) )
        , test "the same record, No then Yes on \"seen at another facility\", then Yes on \"new diagnosis\": diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered" <|
            \_ ->
                outsideCareShownAfter savedGivenMedicine (seenNoThenYes ++ [ tap setOutsideCareGivenNewDiagnosis True ])
                    |> belowNewDiagnosis
                    |> Expect.equal unanswered
        , test "the same record, No then Yes on \"new diagnosis\", a hypertension diagnosis, follow-up No, medicine given Yes and Carvedilol picked, then saved: stores Carvedilol only, and no follow-up" <|
            \_ ->
                outsideCareStoredAfter savedGivenMedicine
                    (newDiagnosisNoThenYes
                        ++ [ SetOutsideCareDiagnosis MedicalConditionHypertension
                           , tap setOutsideCarePlannedFollowUp False
                           , tap setOutsideCareGivenMedicine True
                           , SetOutsideCareHypertensionMedication OutsideCareMedicationCarvedilol
                           ]
                    )
                    |> (\stored ->
                            ( outsideCareMembers .medications stored
                            , outsideCareMembers .diagnoses stored
                            , sameListMembers (outsideCareMembers (.signs >> Just) stored) [ SeenAtAnotherFacility, GivenNewDiagnoses, GivenMedicine ]
                            )
                       )
                    |> Expect.equal ( [ OutsideCareMedicationCarvedilol ], [ MedicalConditionHypertension ], True )
        , test "reopen a record saved with only the \"other\" diagnosis, so \"medicine given\" was never asked, and tick a diagnosis that asks for medicine: \"medicine given\" is unanswered" <|
            \_ ->
                let
                    savedOther =
                        save Nothing
                            { emptyOutsideCareForm
                                | seenAtAnotherFacility = Just True
                                , givenNewDiagnosis = Just True
                                , plannedFollowUp = Just True
                                , diagnoses = Just [ MedicalConditionOther ]
                            }
                in
                (outsideCareShownAfter savedOther [ SetOutsideCareDiagnosis MedicalConditionHypertension ]).givenMedicine
                    |> Expect.equal Nothing
        , test "the same record with medicine given and follow-up Yes, every saved diagnosis unticked: no diagnosis is shown" <|
            \_ ->
                (outsideCareShownAfter savedGivenMedicine [ SetOutsideCareDiagnosis MedicalConditionHypertension, SetOutsideCareDiagnosis MedicalConditionAnemia ]).diagnoses
                    |> Expect.equal Nothing
        , test "the same record, every diagnosis that asks for medicine unticked and the \"other\" diagnosis ticked, then saved: no medicine given and no medicines are stored" <|
            \_ ->
                outsideCareStoredAfter savedGivenMedicine
                    [ SetOutsideCareDiagnosis MedicalConditionHypertension, SetOutsideCareDiagnosis MedicalConditionAnemia, SetOutsideCareDiagnosis MedicalConditionOther ]
                    |> (\stored -> ( outsideCareMembers .diagnoses stored, outsideCareMembers .medications stored, sameListMembers (outsideCareMembers (.signs >> Just) stored) [ SeenAtAnotherFacility, GivenNewDiagnoses, PlannedFollowUpCareWithSpecialist ] ))
                    |> Expect.equal ( [ MedicalConditionOther ], [ NoOutsideCareMedications ], True )
        , test "reopening a saved record and saving without changes keeps every saved answer" <|
            \_ ->
                [ savedNotSeen, savedGivenMedicine ]
                    |> List.map (\saved -> sameOutsideCare saved (outsideCareStoredAfter saved []))
                    |> Expect.equal [ True, True ]
        ]


{-| The HBA1C form on the Laboratory page: the page is drawn, its buttons are
pressed, and what they produce goes through the page's update. Seen here is what
reaches the database, whichever messages the page uses to get there.
-}
hba1cPageTest : Test
hba1cPageTest =
    let
        encounterId =
            toEntityUuid "dummy-encounter"

        testDate =
            Date.add Date.Days -10 dummyDate

        dbWith stored =
            dbWithEncounters
                [ { id = "dummy-encounter"
                  , startDate = dummyDate
                  , diagnoses = []
                  , measurements = { emptyNCDMeasurements | hba1cTest = Maybe.andThen wrapMeasurement stored }
                  }
                ]

        resultOf result =
            { executionNote = TestNoteRunPreviously
            , executionDate = Just testDate
            , hba1cResult = Just result
            }

        notDone =
            { executionNote = TestNoteToBeDoneAtHospital
            , executionDate = Nothing
            , hba1cResult = Nothing
            }

        savedValue appMsg =
            case appMsg of
                App.Model.MsgIndexedDb (Backend.Model.MsgNCDEncounter _ (NCDEncounterModel.SaveHbA1cTest _ _ value)) ->
                    Just value

                _ ->
                    Nothing

        -- The page after a message, with the HBA1C values saved so far.
        send stored msg ( model, saved ) =
            let
                ( updated, _, appMsgs ) =
                    Pages.NCD.Activity.Update.update dummyDate encounterId (dbWith stored) msg model
            in
            ( updated, saved ++ List.filterMap savedValue appMsgs )

        view stored model =
            Pages.NCD.Activity.View.view English dummyDate SiteRwanda encounterId Laboratory (dbWith stored) model
                |> Query.fromHtml

        tap stored findElement =
            Result.andThen
                (\page ->
                    view stored (Tuple.first page)
                        |> findElement
                        |> Event.simulate Event.click
                        |> Event.toResult
                        |> Result.map (\msg -> send stored msg page)
                )

        press stored label =
            tap stored (Query.find [ tag "button", containing [ text label ] ])

        answer stored label =
            tap stored (Query.find [ class "got-results-previously" ] >> Query.find [ tag "label", containing [ text label ] ])

        enter stored msg =
            Result.map (send stored msg)

        typeResult stored result =
            enter stored (SetHbA1cTestResult result)

        open stored =
            Ok ( emptyModel, [] )
                |> enter stored (SetActiveLaboratoryTask TaskHbA1cTest)

        -- A new form, up to the result. Closing the calendar is what records
        -- the picked date as the date of the test.
        openNewWithDateOf date =
            open Nothing
                |> answer Nothing "Yes"
                |> enter Nothing (SetHbA1cTestExecutionDate date)
                |> enter Nothing (SetHbA1cTestDateSelectorState Nothing)

        openNewWithDate =
            openNewWithDateOf testDate

        -- The form refers the patient for a new test when the last one is this
        -- old, and still asks for its result.
        oldTestDate =
            Date.add Date.Months -8 dummyDate

        outcome =
            Result.map (\( model, saved ) -> ( model.measurementOutOfRangePopupState, saved ))

        warned =
            Ok ( [ MeasurementHbA1c ], [] )

        savedOnly value =
            Ok ( [], [ value ] )
    in
    describe "the HBA1C form on the Laboratory page"
        [ describe "pressing Save with a result from 2 to 20 % saves it" <|
            List.map
                (\( entered, result ) ->
                    test entered <|
                        \_ ->
                            openNewWithDate
                                |> typeResult Nothing entered
                                |> press Nothing "Save"
                                |> outcome
                                |> Expect.equal (savedOnly (resultOf result))
                )
                [ ( "2", 2 ), ( "7.5", 7.5 ), ( "20", 20 ) ]
        , describe "pressing Save with a result below 2 or above 20 does not save it, and shows the message" <|
            List.map
                (\entered ->
                    test entered <|
                        \_ ->
                            openNewWithDate
                                |> typeResult Nothing entered
                                |> press Nothing "Save"
                                |> outcome
                                |> Expect.equal warned
                )
                [ "0", "1.9", "20.1", "90" ]
        , test "a result of a test older than 6 months is held to the same range" <|
            \_ ->
                List.map
                    (\entered ->
                        openNewWithDateOf oldTestDate
                            |> typeResult Nothing entered
                            |> press Nothing "Save"
                            |> outcome
                            |> Result.map (Tuple.mapSecond (List.map .hba1cResult))
                    )
                    [ "90", "9" ]
                    |> Expect.equal [ Ok ( [ MeasurementHbA1c ], [] ), Ok ( [], [ Just 9 ] ) ]
        , test "after the message is closed, the result can be corrected and saved" <|
            \_ ->
                openNewWithDate
                    |> typeResult Nothing "90"
                    |> press Nothing "Save"
                    |> press Nothing "Close"
                    |> typeResult Nothing "9"
                    |> press Nothing "Save"
                    |> outcome
                    |> Expect.equal (savedOnly (resultOf 9))
        , test "answering that the patient has not had the test is saved" <|
            \_ ->
                open Nothing
                    |> answer Nothing "No"
                    |> press Nothing "Save"
                    |> outcome
                    |> Expect.equal (savedOnly notDone)
        , test "answering that the patient has not had the test, after a result outside the range was typed, is saved" <|
            \_ ->
                openNewWithDate
                    |> typeResult Nothing "90"
                    |> answer Nothing "No"
                    |> press Nothing "Save"
                    |> outcome
                    |> Expect.equal (savedOnly notDone)
        , test "a stored result outside the range, opened again and saved, shows the message and is not saved" <|
            \_ ->
                open (Just (resultOf 90))
                    |> press (Just (resultOf 90)) "Save"
                    |> outcome
                    |> Expect.equal warned
        , test "a stored result outside the range is saved once corrected" <|
            \_ ->
                let
                    stored =
                        Just (resultOf 90)
                in
                open stored
                    |> press stored "Save"
                    |> press stored "Close"
                    |> typeResult stored "9"
                    |> press stored "Save"
                    |> outcome
                    |> Expect.equal (savedOnly (resultOf 9))
        ]



-- PROGRESS REPORT CHARTS


{-| What a chart shows, read from its markup: the readings drawn, as ( x, y )
positions, and the numbers on its vertical axes, each with the height of the
line it stands at. The y position grows downwards.
-}
type alias DrawnChart =
    { readings : List ( Float, Float )
    , axis : List ( Float, Float )
    }


{-| `Test.Html.Query` can match an attribute but not return it, so the markup is
taken from the report of a query that never matches.
-}
drawnChart : Html msg -> DrawnChart
drawnChart chart =
    let
        markup =
            Query.fromHtml chart
                |> Query.has [ tag "no-such-tag" ]
                |> Test.Runner.getFailureReason
                |> Maybe.map .description
                |> Maybe.withDefault ""

        numberPairs pattern =
            Regex.fromString pattern
                |> Maybe.map (\regex -> Regex.find regex markup)
                |> Maybe.withDefault []
                |> List.filterMap
                    (\match ->
                        case List.map (Maybe.andThen String.toFloat) match.submatches of
                            [ Just first, Just second ] ->
                                Just ( first, second )

                            _ ->
                                Nothing
                    )
    in
    { readings = numberPairs "<circle cx=\"([^\"]+)\" cy=\"([^\"]+)\""

    -- A number is written 2 below its line. The numbers of the horizontal axis
    -- are all at 520, under the chart.
    , axis =
        numberPairs "matrix\\(1 0 0 1 [^ ]+ ([^)]+)\\)\">\\s*([0-9.]+)\\s*</text>"
            |> List.filter (\( y, _ ) -> y /= 520)
            |> List.map (\( y, number ) -> ( number, y - 2 ))
    }


{-| The area of the chart readings are drawn in.
-}
chartArea : { top : Float, bottom : Float }
chartArea =
    { top = 119.9, bottom = 506.7 }


countReadings : Html msg -> Int
countReadings =
    drawnChart >> .readings >> List.length


expectWithinChartArea : Html msg -> Expect.Expectation
expectWithinChartArea chart =
    (drawnChart chart).readings
        |> List.filter (\( _, y ) -> y < chartArea.top - 0.01 || y > chartArea.bottom + 0.01)
        |> Expect.equal []


{-| Draws one reading for each number of the axis the chart accepts, and expects
each to be level with that number.
-}
expectReadingsLevelWithAxis : (Float -> Bool) -> (Float -> Html msg) -> Expect.Expectation
expectReadingsLevelWithAxis accepted viewReading =
    let
        numbers =
            (drawnChart (viewReading 0)).axis
                |> List.filter (Tuple.first >> accepted)

        misplaced =
            List.filter
                (\( number, lineY ) ->
                    case (drawnChart (viewReading number)).readings of
                        [ ( _, y ) ] ->
                            abs (y - lineY) > 0.01

                        _ ->
                            True
                )
                numbers
    in
    ( List.isEmpty numbers, misplaced )
        |> Expect.equal ( False, [] )


hba1cChartTest : Test
hba1cChartTest =
    let
        chart =
            viewHbA1cByTime English

        heights =
            drawnChart >> .readings >> List.map Tuple.second

        allowed =
            [ 2, 2.1, 7, 14, 14.1, 17.5, 19.9, 20 ]
    in
    describe "the HBA1C chart"
        [ test "shows every result from 2 to 20 %" <|
            \_ ->
                chart allowed
                    |> countReadings
                    |> Expect.equal (List.length allowed)
        , test "shows exactly 2 and exactly 20 when each is the only result" <|
            \_ ->
                List.map (List.singleton >> chart >> countReadings) [ 2, 20 ]
                    |> Expect.equal [ 1, 1 ]
        , test "draws every result from 2 to 20 % inside the chart" <|
            \_ ->
                chart allowed
                    |> expectWithinChartArea
        , test "draws a result level with its number on the axis" <|
            \_ ->
                expectReadingsLevelWithAxis (\number -> number >= 2 && number <= 20) (List.singleton >> chart)
        , describe "does not draw a stored result outside 2 to 20 %" <|
            List.map
                (\result ->
                    test (String.fromFloat result) <|
                        \_ ->
                            chart [ result ]
                                |> countReadings
                                |> Expect.equal 0
                )
                [ 0, 1, 1.9, 20.1, 90, 5000 ]
        , test "draws only the results within the range when others are outside it" <|
            \_ ->
                -- Compared by height, so that the right ones are drawn, and not
                -- only as many.
                chart [ 0, 7, 90, 18, 1 ]
                    |> heights
                    |> Expect.equal (List.concatMap (List.singleton >> chart >> heights) [ 7, 18 ])
        , test "draws nothing when there are no results" <|
            \_ ->
                chart []
                    |> countReadings
                    |> Expect.equal 0
        ]


{-| Results the chart leaves out are still in the lab results, both in the list
of tests and in the history of this one.
-}
hba1cLabResultsTest : Test
hba1cLabResultsTest =
    let
        noResults =
            { hiv = []
            , randomBloodSugar = []
            , urineDipstick = []
            , bloodGpRs = []
            , hemoglobin = []
            , hepatitisB = []
            , hivPCR = []
            , partnerHIV = []
            , malaria = []
            , syphilis = []
            , creatinine = []
            , liverFunction = []
            , pregnancy = []
            , hba1c = []
            , lipidPanel = []
            }

        displayConfig =
            { bloodGpRs = False
            , hemoglobin = False
            , hepatitisB = False
            , hivPCR = False
            , partnerHIV = False
            , malaria = False
            , syphilis = False
            , creatinine = True
            , liverFunction = True
            , pregnancy = False
            , hba1c = True
            , lipidPanel = True
            }

        value result =
            { executionNote = TestNoteRunPreviously
            , executionDate = Just dummyDate
            , hba1cResult = Just result
            }
    in
    describe "a stored HBA1C result outside 2 to 20 % is still listed in the lab results"
        [ test "in the list of tests" <|
            \_ ->
                viewLabResultsPane English dummyDate False LabResultsCurrentMain identity displayConfig { noResults | hba1c = [ value 90 ] }
                    |> Query.fromHtml
                    |> Query.has [ text "90" ]
        , test "in the history of the test" <|
            \_ ->
                viewLabResultsHistoryPane English dummyDate (LabResultsHistoryHbA1c [ ( dummyDate, Just 90 ), ( dummyDate, Just 1.5 ) ])
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.has [ text "90" ]
                        , Query.has [ text "1.5" ]
                        ]
        ]


bloodGlucoseChartTest : Test
bloodGlucoseChartTest =
    let
        chart =
            viewBloodGlucoseByTime English

        readings =
            List.concatMap (\value -> [ TestRunBeforeMeal value, TestRunAfterMeal value ]) [ 30, 120, 450, 451, 599.9, 600 ]
    in
    describe "the blood glucose chart"
        [ test "shows readings up to 600 mg/dL, before and after a meal" <|
            \_ ->
                chart readings
                    |> countReadings
                    |> Expect.equal (List.length readings)
        , test "draws readings up to 600 mg/dL inside the chart" <|
            \_ ->
                chart readings
                    |> expectWithinChartArea
        , test "draws a reading level with its number on the axis" <|
            \_ ->
                expectReadingsLevelWithAxis (\number -> number >= 30 && number <= 600) (TestRunBeforeMeal >> List.singleton >> chart)
        , test "does not draw a reading above 600 mg/dL" <|
            \_ ->
                chart [ TestRunBeforeMeal 601, TestRunAfterMeal 1200 ]
                    |> countReadings
                    |> Expect.equal 0
        ]


{-| The chart runs from 40 to 320 mmHg, with a number at every 20 between them.
-}
bloodPressureChartTest : Test
bloodPressureChartTest =
    let
        chart =
            viewBloodPressureByTime English

        axisNumbers =
            List.range 1 13
                |> List.map (\index -> toFloat (320 - 20 * index))
    in
    describe "the blood pressure chart is the same as before"
        [ test "shows readings from 40 to 320, and none outside" <|
            \_ ->
                ( countReadings (chart [ 320, 140, 321 ] [ 40, 90, 39 ])
                , countReadings (chart [ 321 ] [ 39 ])
                )
                    |> Expect.equal ( 4, 0 )
        , test "has the same numbers on both axes" <|
            \_ ->
                (drawnChart (chart [] [])).axis
                    |> List.map Tuple.first
                    |> Expect.equal (axisNumbers ++ axisNumbers)
        , test "draws a reading at the same height" <|
            \_ ->
                (drawnChart (chart [ 320, 180 ] [ 40 ])).readings
                    |> List.map (Tuple.second >> (*) 10 >> round)
                    |> Expect.equal [ 1199, 3133, 5067 ]
        , test "draws a reading level with its number on the axis" <|
            \_ ->
                expectReadingsLevelWithAxis (always True) (\value -> chart [ value ] [])
        ]
