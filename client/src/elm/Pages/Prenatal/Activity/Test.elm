module Pages.Prenatal.Activity.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (PrenatalEncounterId)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterType(..))
import Backend.Measurement.Model
    exposing
        ( AbdomenCPESign(..)
        , AdministrationNote(..)
        , BloodGpRsTestValue
        , BloodGroup(..)
        , BloodSmearResult(..)
        , CSectionScar(..)
        , CorePhysicalExamValue
        , DangerSign(..)
        , DangerSignsValue
        , FetalPresentation(..)
        , FollowUpOption(..)
        , GlucoseValue(..)
        , HIVPCRTestValue
        , HIVTestValue
        , HandsCPESign(..)
        , HeightInCm(..)
        , HemoglobinTestValue
        , HepatitisBTestValue
        , IllnessSymptom(..)
        , LegsCPESign(..)
        , LmpDateNotConfidentReason(..)
        , LungsCPESign(..)
        , MalariaTestValue
        , Measurement
        , MedicalHistoryInfectiousDisease(..)
        , MedicalHistoryMentalHealthIssue(..)
        , MedicalHistoryPhysicalCondition(..)
        , MedicalHistorySign(..)
        , MedicationDistributionSign(..)
        , MedicationSign(..)
        , MuacInCm(..)
        , NonReferralSign(..)
        , ObstetricHistoryStep2Sign(..)
        , OccursInFamilySign(..)
        , OutsideCareMedication(..)
        , OutsideCareSign(..)
        , PartnerHIVTestValue
        , PostpartumChildDangerSign(..)
        , PostpartumMotherDangerSign(..)
        , PregnancySign(..)
        , PrenatalAssesment(..)
        , PrenatalHIVSign(..)
        , PrenatalMeasurements
        , PrenatalMentalHealthQuestion(..)
        , PrenatalMentalHealthQuestionOption(..)
        , PrenatalSymptom(..)
        , PrenatalSymptomQuestion(..)
        , PrenatalVaccineType(..)
        , PreviousDeliveryPeriod(..)
        , PreviousDeliverySign(..)
        , ProteinValue(..)
        , RandomBloodSugarTestValue
        , ReasonForNonReferral(..)
        , RecommendedTreatmentSign(..)
        , ReferralFacility(..)
        , Rhesus(..)
        , SpecialityCareSign(..)
        , SyphilisTestValue
        , TestExecutionNote(..)
        , TestPrerequisite(..)
        , TestResult(..)
        , UrineDipstickTestValue
        , VaccineDose(..)
        , ViralLoadStatus(..)
        , VitalsValue
        , WeightInKg(..)
        , emptyPrenatalMeasurements
        )
import Backend.Model exposing (emptyModelIndexedDb)
import Backend.Person.Model exposing (Person)
import Backend.PrenatalActivity.Model exposing (HighRiskFactor(..))
import Backend.PrenatalActivity.Utils exposing (generateHighRiskAlertData)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounter, PrenatalEncounterType(..))
import Backend.PrenatalEncounter.Types exposing (PrenatalDiagnosis(..))
import Date
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (div)
import Measurement.Model exposing (RangedMeasurement(..), emptyHIVPCRResultForm, emptyOutsideCareForm, emptyPartnerHIVTestForm, emptyVaccinationForm)
import Measurement.Utils exposing (emptyContentAndTasksForPerformedLaboratoryUniversalTestConfig, emptyContentAndTasksLaboratoryUniversalTestInitialConfig, hivTestUniversalFormWithDefault, knownAsPositiveUpdate, knownAsPositiveUpdateHIVTest, knownAsPositiveUpdatePartnerHIVTest, outsideCareFormWithDefault, partnerHIVTestFormWithDefault, setOutsideCareGivenMedicine, setOutsideCareGivenNewDiagnosis, setOutsideCarePlannedFollowUp, setOutsideCareSeenAtAnotherFacility, testPerformedUpdatePartnerHIVTest, testResultUpdatePartnerHIVTest, toHIVPCRResultValueWithDefault, toHIVPCRTestValueWithDefault, toHIVTestValueUniversalWithDefault, toHepatitisBTestValueWithDefault, toOutsideCareValueWithDefault, toPartnerHIVTestValueWithDefault, toVaccinationValueWithDefault, vaccinationFormWithDefault, viewHIVTestUniversalForm, viewPartnerHIVTestForm)
import Pages.Prenatal.Activity.Model exposing (Msg(..), UltrasoundForm, emptyModel)
import Pages.Prenatal.Activity.Types exposing (GWGClassification(..), ImmunisationTask(..), MedicationTask(..), NextStepsTask(..), PrePregnancyClassification(..), WarningPopupType(..))
import Pages.Prenatal.Activity.Update exposing (update)
import Pages.Prenatal.Activity.Utils exposing (activityCompleted, bmiToPrePregnancyClassification, expectActivity, generatePrenatalAssesmentForChw, generatePrenatalDiagnosesForNurse, generatePrenatalDiagnosesFromOwnResults, immunisationTasksCompletedFromTotal, mandatoryActivitiesForNextStepsCompleted, nextStepsTaskCompleted, resolveBookingWeight, resolveGWGBaselineWeight, resolveGWGClassification, resolveGWGClassificationForHealthyStart, resolveGWGClassificationSincePreviousVisit, resolveMedicationTasks, resolveNextStepsTasks, resolvePrePregnancyWeight, resolveRequiredReferralFacilities, resolveWarningPopupContentForUrgentDiagnoses, setUltrasoundEDDDays, setUltrasoundEDDWeeks, setUltrasoundExecutionDate, setUltrasoundExecutionDateSelectorState, suicideRiskDiagnosedBySigns, toUltrasoundValueWithDefault, ultrasoundEDDDate, ultrasoundFormWithDefault, ultrasoundTasks, zscoreToPrePregnancyClassification)
import Pages.Prenatal.Encounter.Utils exposing (generateAssembledData, generateGravida, generatePara, getAllActivities, skipObstetricHistorySecondStep)
import Pages.Prenatal.Model exposing (AssembledData, PrenatalEncounterPhase(..), PreviousEncounterData, ReferralForm, emptyHealthEducationForm, emptyReferralForm)
import Pages.Prenatal.ProgressReport.Model exposing (obstetricalDiagnoses)
import Pages.Prenatal.RecurrentActivity.Types
import Pages.Prenatal.RecurrentActivity.Utils
import Pages.Prenatal.Utils exposing (diabetesDiagnoses, diagnosedHypertension, diagnosedPreviouslyAnyOf, diagnosesCausingHospitalReferralByPhase, diagnosisKnownAnyOf, emergencyReferralDiagnoses, healthEducationFormInputsAndTasksForNurse, resolveDiscordantCoupleStatus, resolveNCDReferralDiagnoses, resolvePartnerHIVTestResult, resolveRequiredMedicationsSet, showMebendazoleQuestion, toPrenatalReferralValueWithDefaultInitialPhase, updateHypertensionTreatmentWithMedication)
import RemoteData
import Restful.Endpoint exposing (EntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, tag, text)
import TestFixtures
import Time
import Translate
import Translate.Model exposing (Language(..))



-- Expected classifications come from the WHO standards (the independent
-- oracle), not from the implementation:
--   * adult BMI categories: underweight <18.5, normal 18.5-25, overweight
--     25-30, obese >=30;
--   * BMI-for-age z-score (5-19y): thinness <-2, normal -2..+1, overweight
--     +1..+2, obese >+2.
-- Tests focus on the category boundaries, where a shifted cutoff would hide.


bmiToPrePregnancyClassificationTest : Test
bmiToPrePregnancyClassificationTest =
    describe "bmiToPrePregnancyClassification (WHO adult BMI categories)"
        [ test "17.0 -> underweight" <|
            \_ -> bmiToPrePregnancyClassification 17.0 |> Expect.equal PrePregnancyUnderWeight
        , test "18.4 (just below 18.5) -> underweight" <|
            \_ -> bmiToPrePregnancyClassification 18.4 |> Expect.equal PrePregnancyUnderWeight
        , test "18.5 (boundary) -> normal" <|
            \_ -> bmiToPrePregnancyClassification 18.5 |> Expect.equal PrePregnancyNormal
        , test "24.9 -> normal" <|
            \_ -> bmiToPrePregnancyClassification 24.9 |> Expect.equal PrePregnancyNormal
        , test "25.0 (boundary) -> overweight" <|
            \_ -> bmiToPrePregnancyClassification 25.0 |> Expect.equal PrePregnancyOverweight
        , test "29.9 -> overweight" <|
            \_ -> bmiToPrePregnancyClassification 29.9 |> Expect.equal PrePregnancyOverweight
        , test "30.0 (boundary) -> obese" <|
            \_ -> bmiToPrePregnancyClassification 30.0 |> Expect.equal PrePregnancyObesity
        , test "35.0 -> obese" <|
            \_ -> bmiToPrePregnancyClassification 35.0 |> Expect.equal PrePregnancyObesity
        ]


zscoreToPrePregnancyClassificationTest : Test
zscoreToPrePregnancyClassificationTest =
    describe "zscoreToPrePregnancyClassification (WHO BMI-for-age z-score bands)"
        [ test "-2.5 (thinness) -> underweight" <|
            \_ -> zscoreToPrePregnancyClassification -2.5 |> Expect.equal PrePregnancyUnderWeight
        , test "-2.0 (boundary) -> normal" <|
            \_ -> zscoreToPrePregnancyClassification -2.0 |> Expect.equal PrePregnancyNormal
        , test "+1.0 (boundary) -> normal" <|
            \_ -> zscoreToPrePregnancyClassification 1.0 |> Expect.equal PrePregnancyNormal
        , test "+1.5 -> overweight" <|
            \_ -> zscoreToPrePregnancyClassification 1.5 |> Expect.equal PrePregnancyOverweight
        , test "+2.0 (boundary) -> overweight" <|
            \_ -> zscoreToPrePregnancyClassification 2.0 |> Expect.equal PrePregnancyOverweight
        , test "+2.5 -> obese" <|
            \_ -> zscoreToPrePregnancyClassification 2.5 |> Expect.equal PrePregnancyObesity
        ]



-- HEALTHY START GESTATIONAL WEIGHT GAIN
--
-- Expected gain comes from the Healthy Start protocol (the independent
-- oracle): a woman not severely undernourished at booking is expected to gain
-- 60 g per day, one who was severely undernourished 73 g per day, and 23.5 g
-- per day covers the part of the period before 13 weeks. Gain is adequate when
-- it meets or exceeds the expected gain for the period.
--
-- Both weighings here fall after 13 weeks, so only the later rate applies:
-- 25 days at 60 g per day is an expected gain of 1.5 kg, 30 days one of 1.8 kg.


{-| Classify a gain from 60 kg to `currentWeight` over `days` ending on
`currentDate`. With an LMP 28 weeks back, both weighings are well past 13 weeks
of gestation.
-}
classifyHealthyStartGWG : PrePregnancyClassification -> Int -> Float -> Maybe GWGClassification
classifyHealthyStartGWG prePregnancyClassification days currentWeight =
    resolveGWGClassificationForHealthyStart currentDate
        prePregnancyClassification
        60.0
        (Date.add Date.Days -days currentDate)
        currentWeight
        (testAssembled28Weeks emptyPrenatalMeasurements)


resolveGWGClassificationForHealthyStartTest : Test
resolveGWGClassificationForHealthyStartTest =
    describe "resolveGWGClassificationForHealthyStart (Healthy Start expected daily gain)"
        [ test "over 25 days, a gain of 1.0 kg is below the expected 1.5 kg -> inadequate" <|
            \_ ->
                classifyHealthyStartGWG PrePregnancyNormal 25 61.0
                    |> Expect.equal (Just GWGInadequate)
        , test "over 25 days, a gain of exactly the expected 1.5 kg -> adequate" <|
            \_ ->
                classifyHealthyStartGWG PrePregnancyNormal 25 61.5
                    |> Expect.equal (Just GWGAdequate)
        , test "over 30 days, a gain of exactly the expected 1.8 kg -> adequate" <|
            \_ ->
                classifyHealthyStartGWG PrePregnancyNormal 30 61.8
                    |> Expect.equal (Just GWGAdequate)
        , test "over 25 days, a gain of 2.5 kg is above the expected 1.5 kg -> adequate" <|
            \_ ->
                classifyHealthyStartGWG PrePregnancyNormal 25 62.5
                    |> Expect.equal (Just GWGAdequate)
        , test "1.0 kg lost over the period -> inadequate" <|
            \_ ->
                classifyHealthyStartGWG PrePregnancyNormal 25 59.0
                    |> Expect.equal (Just GWGInadequate)
        , test "severely undernourished at booking: over 25 days, 1.5 kg is short of the expected 1.825 kg -> inadequate" <|
            \_ ->
                classifyHealthyStartGWG PrePregnancyUnderWeight 25 61.5
                    |> Expect.equal (Just GWGInadequate)
        , test "a gain of exactly the expected amount is adequate at every five-day interval up to 20 weeks" <|
            \_ ->
                -- At 60 g per day a five-day interval expects 0.3 kg, so these
                -- are the intervals where a woman exactly on target shows a
                -- whole tenth of a kilogram on the scale. The list is the
                -- intervals that came back anything other than adequate.
                List.range 1 28
                    |> List.filter
                        (\fiveDayBlocks ->
                            classifyHealthyStartGWG PrePregnancyNormal
                                (fiveDayBlocks * 5)
                                (60.0 + 0.3 * toFloat fiveDayBlocks)
                                /= Just GWGAdequate
                        )
                    |> Expect.equal []
        ]



-- HEALTHY START WEIGHT GAIN SINCE THE PREVIOUS VISIT
--
-- The observation period runs from the date of the previous nurse visit where
-- weight was recorded to the date of the current visit. Two other dates are
-- carried on purpose and must not move the period:
--   * the day the previous weight record was last saved (`dateMeasured`), which
--     every re-save or edit restamps;
--   * the day the current visit's weight is saved (`filledOn`), later than
--     the visit when the encounter is reopened. `hsVerdict` stores it as the
--     `dateMeasured` of the current visit's own Nutrition measurement, which
--     holds the weight being entered.
--     Tests about a reopened visit also set the current encounter's `endDate`.
-- The current visit's date lives on the current encounter (`startDate`), the
-- previous visit's date on `PreviousEncounterData.startDate`.
--
-- Rates (the Healthy Start protocol, as in the block above): 23.5 g per day
-- before 13 weeks from LMP, 60 g per day from 13 weeks onward, 73 g per day
-- from 13 weeks onward for a woman severely undernourished at booking.
--
-- Main example: previous visit 1 June 2020 at 60.0 kg, current visit 13 July
-- 2020, 42 days apart, both well past 13 weeks (LMP 1 February 2020, so 13
-- weeks falls on 2 May). Expected gain 42 x 0.06 = 2.52 kg.


{-| LMP for the main example: 13 weeks falls on 2 May 2020, before every
visit date used with it.
-}
hsExampleLmp : NominalDate
hsExampleLmp =
    Date.fromCalendarDate 2020 Time.Feb 1


hsMay1 : NominalDate
hsMay1 =
    Date.fromCalendarDate 2020 Time.May 1


hsJune1 : NominalDate
hsJune1 =
    Date.fromCalendarDate 2020 Time.Jun 1


hsJune11 : NominalDate
hsJune11 =
    Date.fromCalendarDate 2020 Time.Jun 11


hsJune20 : NominalDate
hsJune20 =
    Date.fromCalendarDate 2020 Time.Jun 20


hsJune22 : NominalDate
hsJune22 =
    Date.fromCalendarDate 2020 Time.Jun 22


hsJune25 : NominalDate
hsJune25 =
    Date.fromCalendarDate 2020 Time.Jun 25


hsJune29 : NominalDate
hsJune29 =
    Date.fromCalendarDate 2020 Time.Jun 29


hsJuly13 : NominalDate
hsJuly13 =
    Date.fromCalendarDate 2020 Time.Jul 13


hsJuly20 : NominalDate
hsJuly20 =
    Date.fromCalendarDate 2020 Time.Jul 20


{-| Nutrition measurements holding `weight`, as saved on `savedOn`.
-}
hsNutritionWithWeight : NominalDate -> Float -> PrenatalMeasurements
hsNutritionWithWeight savedOn weight =
    { emptyPrenatalMeasurements
        | nutrition =
            TestFixtures.wrapMeasurement savedOn
                { height = HeightInCm 160
                , weight = WeightInKg weight
                , muac = MuacInCm 25
                }
    }


{-| A previous nurse visit held on `visitDate`, whose weight record was last
saved on `savedOn`.
-}
hsPreviousVisitWithWeight : NominalDate -> NominalDate -> Float -> PreviousEncounterData
hsPreviousVisitWithWeight visitDate savedOn weight =
    { startDate = visitDate
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , measurements = hsNutritionWithWeight savedOn weight
    }


{-| A previous nurse visit held on `visitDate` where no weight was recorded:
no Nutrition measurement at all.
-}
hsPreviousVisitWithoutWeight : NominalDate -> PreviousEncounterData
hsPreviousVisitWithoutWeight visitDate =
    { startDate = visitDate
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , measurements = emptyPrenatalMeasurements
    }


{-| The current nurse visit, held on `visitDate`, with the given LMP and
previous nurse visits (oldest first, as `generateAssembledData` builds them).
-}
hsCurrentVisit : NominalDate -> NominalDate -> List PreviousEncounterData -> AssembledData
hsCurrentVisit lmp visitDate previousVisits =
    let
        base =
            testAssembled emptyPrenatalMeasurements

        encounter =
            base.encounter
    in
    { base
        | encounter = { encounter | startDate = visitDate }
        , globalLmpDate = Just lmp
        , nursePreviousEncountersData = previousVisits
    }


{-| The main example's current visit (13 July), after one previous visit on
1 June at 60.0 kg whose weight record was last saved on `savedOn`.
-}
hsExampleVisit : NominalDate -> AssembledData
hsExampleVisit savedOn =
    hsCurrentVisit hsExampleLmp hsJuly13 [ hsPreviousVisitWithWeight hsJune1 savedOn 60.0 ]


{-| The verdict when the current visit's weight, `currentWeight`, is saved on
`filledOn`. The save is recorded as the current visit's own Nutrition
measurement, dated `filledOn`. This is the only call of the function under test.
-}
hsVerdict : PrePregnancyClassification -> NominalDate -> AssembledData -> Float -> Maybe GWGClassification
hsVerdict prePregnancyClassification filledOn assembled currentWeight =
    let
        measurements =
            assembled.measurements

        withCurrentWeight =
            { assembled
                | measurements =
                    { measurements | nutrition = (hsNutritionWithWeight filledOn currentWeight).nutrition }
            }
    in
    resolveGWGClassificationSincePreviousVisit prePregnancyClassification currentWeight withCurrentWeight


{-| The current visit, reopened and ended again on `endDate`.
-}
hsEndedOn : NominalDate -> AssembledData -> AssembledData
hsEndedOn endDate assembled =
    let
        encounter =
            assembled.encounter
    in
    { assembled | encounter = { encounter | endDate = Just endDate } }


{-| Day `n` counted from `hsSplitLmp`. Day 91 is exactly 13 weeks.
-}
hsSplitDay : Int -> NominalDate
hsSplitDay n =
    Date.add Date.Days n hsSplitLmp


{-| LMP for the 13-week split scenarios.
-}
hsSplitLmp : NominalDate
hsSplitLmp =
    Date.fromCalendarDate 2020 Time.Mar 2


resolveGWGClassificationSincePreviousVisitTest : Test
resolveGWGClassificationSincePreviousVisitTest =
    describe "resolveGWGClassificationSincePreviousVisit (Healthy Start observation period)"
        [ test "At a Healthy Start visit, weight gain is judged over the days from the previous nurse visit where weight was recorded to the date of the current visit" <|
            \_ ->
                -- Previous visit 1 June, its weight record last saved 11 June;
                -- current visit 13 July, form filled 20 July. The period is
                -- still 1 June to 13 July, 42 days, expecting 2.52 kg: a gain
                -- of 2.52 kg is adequate, a gain of 2.4 kg is not.
                let
                    assembled =
                        hsExampleVisit hsJune11
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly20 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 assembled 62.4 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "Re-saving or editing the previous visit's weight on a later day does not change the period used at the next visit" <|
            \_ ->
                -- The 1 June weight was saved again, unchanged, on 29 June.
                -- The period stays 42 days (2.52 kg expected), so 1.0 kg is
                -- not adequate; a 14-day period would have expected 0.84 kg.
                hsVerdict PrePregnancyNormal hsJuly13 (hsExampleVisit hsJune29) 61.0
                    |> Expect.equal (Just GWGInadequate)
        , test "previous weight edited on a later day: the edited weight is measured over the period from the previous visit date" <|
            \_ ->
                -- The 1 June weight was corrected to 60.5 kg on 29 June. Over
                -- 42 days 2.52 kg is expected: 63.0 kg (2.5 kg gained) falls
                -- short, 63.1 kg (2.6 kg gained) meets it.
                let
                    assembled =
                        hsCurrentVisit hsExampleLmp hsJuly13 [ hsPreviousVisitWithWeight hsJune1 hsJune29 60.5 ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 63.0 |> Expect.equal (Just GWGInadequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 63.1 |> Expect.equal (Just GWGAdequate)
                    ]
                    ()
        , test "previous weight re-saved after the current visit's date does not change the period" <|
            \_ ->
                -- The 1 June weight was saved again on 20 July, a week after
                -- the current visit of 13 July began. The period is still
                -- 1 June to 13 July.
                hsVerdict PrePregnancyNormal hsJuly13 (hsExampleVisit hsJuly20) 61.0
                    |> Expect.equal (Just GWGInadequate)
        , test "Reopening the current visit on a later day and saving its weight gives the same verdict as saving it on the visit day" <|
            \_ ->
                -- A gain of exactly the expected 2.52 kg, saved on the visit
                -- day (13 July), and saved on 20 July after reopening, the
                -- visit then ended again that day.
                let
                    assembled =
                        hsExampleVisit hsJune1
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 (hsEndedOn hsJuly20 assembled) 62.52 |> Expect.equal (Just GWGAdequate)
                    ]
                    ()
        , test "current visit ended on the visit day, reopened and its weight saved a week later: same verdict as on the visit day" <|
            \_ ->
                hsVerdict PrePregnancyNormal hsJuly20 (hsEndedOn hsJuly13 (hsExampleVisit hsJune1)) 62.52
                    |> Expect.equal (Just GWGAdequate)
        , test "Earlier visits with no weight recorded are skipped; the period starts at the most recent earlier visit that has one" <|
            \_ ->
                -- Visits on 1 May (58.0 kg) and 1 June (60.0 kg), then 22 June
                -- with no weight. The period starts on 1 June at 60.0 kg:
                -- 42 days, 2.52 kg expected.
                let
                    assembled =
                        hsCurrentVisit hsExampleLmp
                            hsJuly13
                            [ hsPreviousVisitWithWeight hsMay1 hsMay1 58.0
                            , hsPreviousVisitWithWeight hsJune1 hsJune1 60.0
                            , hsPreviousVisitWithoutWeight hsJune22
                            ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.4 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "visit without weight skipped, and the weighed visit's record was re-saved after it: period still starts on the weighed visit's date" <|
            \_ ->
                -- As above, but the 1 June weight record was last saved on
                -- 25 June, after the unweighed 22 June visit.
                let
                    assembled =
                        hsCurrentVisit hsExampleLmp
                            hsJuly13
                            [ hsPreviousVisitWithWeight hsJune1 hsJune25 60.0
                            , hsPreviousVisitWithoutWeight hsJune22
                            ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.4 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "the most recent weighed visit is chosen by visit date, even when an older visit's weight was re-saved later" <|
            \_ ->
                -- The 1 May weight (58.0 kg) was re-saved on 20 June, after
                -- the 1 June visit (60.0 kg). The period still starts on
                -- 1 June at 60.0 kg.
                let
                    assembled =
                        hsCurrentVisit hsExampleLmp
                            hsJuly13
                            [ hsPreviousVisitWithWeight hsMay1 hsJune20 58.0
                            , hsPreviousVisitWithWeight hsJune1 hsJune1 60.0
                            ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.4 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "earlier nurse visits exist but none recorded a weight -> no verdict" <|
            \_ ->
                hsVerdict PrePregnancyNormal
                    hsJuly13
                    (hsCurrentVisit hsExampleLmp hsJuly13 [ hsPreviousVisitWithoutWeight hsJune1, hsPreviousVisitWithoutWeight hsJune22 ])
                    61.0
                    |> Expect.equal Nothing
        , test "a weight recorded at an earlier CHW visit does not start the period; it starts at the previous nurse visit" <|
            \_ ->
                -- A CHW visit on 29 June recorded 61.0 kg. The period still
                -- runs from the 1 June nurse visit at 60.0 kg.
                let
                    base =
                        hsExampleVisit hsJune1

                    assembled =
                        { base | chwPreviousMeasurementsWithDates = [ ( hsJune29, ChwFirstEncounter, hsNutritionWithWeight hsJune29 61.0 ) ] }
                in
                hsVerdict PrePregnancyNormal hsJuly13 assembled 62.4
                    |> Expect.equal (Just GWGInadequate)
        , test "The 13-week split follows the visit dates: days before 13 weeks use the early-pregnancy rate, days from 13 weeks onward the later rate, even when the form is filled after 13 weeks" <|
            \_ ->
                -- Previous visit at 11 weeks (day 77, 55.0 kg), current visit
                -- at 15 weeks (day 105), form filled at 17 weeks (day 119).
                -- 14 days x 0.0235 + 14 days x 0.06 = 1.169 kg expected:
                -- 1.2 kg gained is adequate, 1.1 kg is not.
                let
                    assembled =
                        hsCurrentVisit hsSplitLmp (hsSplitDay 105) [ hsPreviousVisitWithWeight (hsSplitDay 77) (hsSplitDay 77) 55.0 ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal (hsSplitDay 119) assembled 56.2 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal (hsSplitDay 119) assembled 56.1 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "both visits before 13 weeks, form filled after 13 weeks: only the early-pregnancy rate applies" <|
            \_ ->
                -- Previous visit at 9 weeks (day 63, 55.0 kg), current visit at
                -- 12 weeks (day 84), form filled at 14 weeks (day 98).
                -- 21 days x 0.0235 = 0.4935 kg expected: 0.5 kg gained is
                -- adequate, 0.4 kg is not.
                let
                    assembled =
                        hsCurrentVisit hsSplitLmp (hsSplitDay 84) [ hsPreviousVisitWithWeight (hsSplitDay 63) (hsSplitDay 63) 55.0 ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal (hsSplitDay 98) assembled 55.5 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal (hsSplitDay 98) assembled 55.4 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "current visit exactly at 13 weeks, form filled 3 days later: every day of the period is before 13 weeks" <|
            \_ ->
                -- Previous visit at 10 weeks (day 70, 55.0 kg), current visit
                -- on day 91 (13 weeks), form filled on day 94. 21 days x
                -- 0.0235 = 0.4935 kg expected: 0.5 kg gained is adequate.
                hsVerdict PrePregnancyNormal
                    (hsSplitDay 94)
                    (hsCurrentVisit hsSplitLmp (hsSplitDay 91) [ hsPreviousVisitWithWeight (hsSplitDay 70) (hsSplitDay 70) 55.0 ])
                    55.5
                    |> Expect.equal (Just GWGAdequate)
        , test "previous visit exactly at 13 weeks: every day of the period uses the later rate" <|
            \_ ->
                -- Previous visit on day 91 (55.0 kg), current visit on day 112.
                -- 21 days x 0.06 = 1.26 kg expected: 1.3 kg gained is
                -- adequate, 1.2 kg is not.
                let
                    assembled =
                        hsCurrentVisit hsSplitLmp (hsSplitDay 112) [ hsPreviousVisitWithWeight (hsSplitDay 91) (hsSplitDay 91) 55.0 ]
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal (hsSplitDay 112) assembled 56.3 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal (hsSplitDay 112) assembled 56.2 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "previous visit before 13 weeks, its weight re-saved after 13 weeks: the split still follows the previous visit's date" <|
            \_ ->
                -- Previous visit at 11 weeks (day 77, 55.0 kg), its weight
                -- re-saved on day 98; current visit on day 105. As in the
                -- split test, 1.169 kg is expected, so 1.1 kg gained falls
                -- short.
                hsVerdict PrePregnancyNormal
                    (hsSplitDay 105)
                    (hsCurrentVisit hsSplitLmp (hsSplitDay 105) [ hsPreviousVisitWithWeight (hsSplitDay 77) (hsSplitDay 98) 55.0 ])
                    56.1
                    |> Expect.equal (Just GWGInadequate)
        , test "Example: previous visit 1 June at 60.0 kg, current visit 13 July, 61.0 kg is not adequate, even if the 1 June weight was re-saved on 29 June or the current weight was entered on 20 July" <|
            \_ ->
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 (hsExampleVisit hsJune1) 61.0 |> Expect.equal (Just GWGInadequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 (hsExampleVisit hsJune29) 61.0 |> Expect.equal (Just GWGInadequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 (hsExampleVisit hsJune1) 61.0 |> Expect.equal (Just GWGInadequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 (hsExampleVisit hsJune29) 61.0 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "Example: the expected gain over 1 June to 13 July is 2.52 kg, also when the 1 June weight was re-saved on 29 June and the current weight entered on 20 July" <|
            \_ ->
                -- 2.52 kg gained meets the expected gain; 2.51 kg falls short.
                let
                    assembled =
                        hsExampleVisit hsJune29
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly20 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 assembled 62.51 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "severely undernourished at booking: over 1 June to 13 July 3.066 kg is expected, also when the 1 June weight was re-saved on 29 June" <|
            \_ ->
                -- 42 days x 0.073 = 3.066 kg: 3.1 kg gained is adequate,
                -- 3.0 kg is not. A 14-day period would expect only 1.022 kg.
                let
                    assembled =
                        hsExampleVisit hsJune29
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyUnderWeight hsJuly13 assembled 63.1 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyUnderWeight hsJuly13 assembled 63.0 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "Gain is adequate when the actual gain is equal to or greater than the expected gain" <|
            \_ ->
                -- Over 1 June to 13 July, 2.52 kg is expected. Equal, greater
                -- and far greater gains are adequate (Healthy Start has no
                -- "excessive" verdict); 10 g short is not.
                let
                    assembled =
                        hsExampleVisit hsJune1
                in
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 63.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 66.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly13 assembled 62.51 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        , test "The first visit of a pregnancy shows no weight-gain verdict" <|
            \_ ->
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly13 (hsCurrentVisit hsExampleLmp hsJuly13 []) 61.0 |> Expect.equal Nothing
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 (hsCurrentVisit hsExampleLmp hsJuly13 []) 61.0 |> Expect.equal Nothing
                    ]
                    ()
        , test "first nurse visit after CHW visits that recorded a weight: no weight-gain verdict" <|
            \_ ->
                let
                    base =
                        hsCurrentVisit hsExampleLmp hsJuly13 []

                    assembled =
                        { base | chwPreviousMeasurementsWithDates = [ ( hsJune1, ChwFirstEncounter, hsNutritionWithWeight hsJune1 60.0 ) ] }
                in
                hsVerdict PrePregnancyNormal hsJuly13 assembled 61.0
                    |> Expect.equal Nothing
        ]



-- GESTATIONAL WEIGHT GAIN ON SITES WITHOUT HEALTHY START
--
-- The verdict compares the gain since before pregnancy with the gain expected
-- at the visit's pregnancy week: a first-trimester amount up to week 12, then
-- a weekly amount for every week after 12. For a normal pre-pregnancy BMI that
-- is 1 kg, then 0.42 kg per week. The ratio gain / expected grades it:
-- below 0.7 severely inadequate, below 0.9 inadequate, up to 1.25 adequate,
-- above that excessive.
--
-- Every scenario here holds the visit on one day and opens or saves its
-- Nutrition Assessment on a later one. The visit's date is the encounter's
-- start date. The later day is the date of the visit's own Nutrition
-- measurement, as a re-save records it.
-- The verdict must follow the visit's date, not the later day.


{-| LMP for these scenarios. `gwgWeek 20` is exactly 20 weeks after it.
-}
gwgLmp : NominalDate
gwgLmp =
    Date.fromCalendarDate 2020 Time.Jan 6


gwgWeek : Int -> NominalDate
gwgWeek weeks =
    Date.add Date.Weeks weeks gwgLmp


{-| Pre-pregnancy weight used throughout: a current weight of 64.0 kg is a
gain of 4.0 kg.
-}
gwgPrePregnancyWeight : Float
gwgPrePregnancyWeight =
    60.0


{-| A nurse visit held on `visitDate`, with no earlier visits.
-}
gwgVisit : NominalDate -> AssembledData
gwgVisit visitDate =
    hsCurrentVisit gwgLmp visitDate []


{-| The verdict when the visit's weight, `currentWeight`, is entered on
`filledOn`. The entry is recorded as the visit's own Nutrition measurement,
dated `filledOn`. This is the only call of the function under test.
-}
gwgVerdict : PrePregnancyClassification -> NominalDate -> AssembledData -> Float -> Maybe GWGClassification
gwgVerdict prePregnancyClassification filledOn assembled currentWeight =
    let
        measurements =
            assembled.measurements

        withCurrentWeight =
            { assembled
                | measurements =
                    { measurements | nutrition = (hsNutritionWithWeight filledOn currentWeight).nutrition }
            }
    in
    resolveGWGClassification prePregnancyClassification gwgPrePregnancyWeight currentWeight withCurrentWeight


resolveGWGClassificationTest : Test
resolveGWGClassificationTest =
    describe "resolveGWGClassification (sites without Healthy Start: gain since before pregnancy)"
        [ test "On a site without Healthy Start, the weight-gain verdict for a visit is graded at the pregnancy week of the visit's date, not of the day the form is opened or saved" <|
            \_ ->
                -- Normal BMI, visit at week 20, form opened at week 24.
                -- Week 20 expects 1 + 8 x 0.42 = 4.36 kg; week 24 would
                -- expect 6.04 kg. 6.0 kg gained is 1.38 of the week-20
                -- target: excessive. Against week 24 it would read adequate.
                gwgVerdict PrePregnancyNormal (gwgWeek 24) (gwgVisit (gwgWeek 20)) 66.0
                    |> Expect.equal (Just GWGExcessive)
        , test "Opening or re-saving an earlier visit's Nutrition Assessment, with the weights unchanged, gives the same verdict as on the visit day" <|
            \_ ->
                -- The same visit at week 20 with 4.0 kg gained, filled on the
                -- visit day and on four later days.
                let
                    assembled =
                        gwgVisit (gwgWeek 20)

                    onVisitDay =
                        gwgVerdict PrePregnancyNormal (gwgWeek 20) assembled 64.0
                in
                Expect.all
                    [ \_ -> onVisitDay |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (Date.add Date.Days 1 (gwgWeek 20)) assembled 64.0 |> Expect.equal onVisitDay
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 22) assembled 64.0 |> Expect.equal onVisitDay
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 30) assembled 64.0 |> Expect.equal onVisitDay
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 40) assembled 64.0 |> Expect.equal onVisitDay
                    ]
                    ()
        , test "Example: normal pre-pregnancy BMI, visit at week 20, 4.0 kg gained: Adequate, whether saved on the visit day or 4 weeks later" <|
            \_ ->
                -- 4.0 / 4.36 = 0.92: adequate. Against the week-24 target of
                -- 6.04 kg it would be 0.66: severely inadequate.
                let
                    assembled =
                        gwgVisit (gwgWeek 20)
                in
                Expect.all
                    [ \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 20) assembled 64.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 24) assembled 64.0 |> Expect.equal (Just GWGAdequate)
                    ]
                    ()
        , test "A visit in the first trimester (week 12 or earlier) is graded against the first-trimester target, even when re-saved after week 12" <|
            \_ ->
                -- Normal BMI: the first-trimester target is 1 kg, so 1.0 kg
                -- gained is adequate. Re-saved at week 16 the target would be
                -- 2.68 kg, at week 14 it would be 1.84 kg.
                Expect.all
                    [ \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 10) (gwgVisit (gwgWeek 10)) 61.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 16) (gwgVisit (gwgWeek 10)) 61.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 12) (gwgVisit (gwgWeek 12)) 61.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 14) (gwgVisit (gwgWeek 12)) 61.0 |> Expect.equal (Just GWGAdequate)
                    ]
                    ()
        , test "a visit at week 13, re-saved at week 17, is graded against the week-13 target, not the first-trimester one" <|
            \_ ->
                -- Week 13 expects 1.42 kg: 1.0 kg gained is 0.70, inadequate.
                -- The first-trimester target (1 kg) would make it adequate;
                -- the week-17 target (3.1 kg) severely inadequate.
                gwgVerdict PrePregnancyNormal (gwgWeek 17) (gwgVisit (gwgWeek 13)) 61.0
                    |> Expect.equal (Just GWGInadequate)
        , test "Changing the weight on the form still changes the verdict" <|
            \_ ->
                -- Visit at week 20 (4.36 kg expected), filled at week 24.
                let
                    assembled =
                        gwgVisit (gwgWeek 20)
                in
                Expect.all
                    [ \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 24) assembled 62.5 |> Expect.equal (Just GWGSeverelyInadequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 24) assembled 63.5 |> Expect.equal (Just GWGInadequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 24) assembled 64.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 24) assembled 66.0 |> Expect.equal (Just GWGExcessive)
                    ]
                    ()
        , test "The verdict stored on the visit, which the reports read, is the one shown on the form" <|
            \_ ->
                -- Saving stores whether the verdict shown is adequate. Saved
                -- at week 24 for a week-20 visit with 4.0 kg gained, that is
                -- the visit-day verdict, adequate, so the stored indicator
                -- reads adequate as it did on the visit day.
                let
                    assembled =
                        gwgVisit (gwgWeek 20)

                    storedAsAdequate filledOn =
                        gwgVerdict PrePregnancyNormal filledOn assembled 64.0
                            |> Maybe.map ((==) GWGAdequate)
                in
                Expect.all
                    [ \_ -> storedAsAdequate (gwgWeek 20) |> Expect.equal (Just True)
                    , \_ -> storedAsAdequate (gwgWeek 24) |> Expect.equal (Just True)
                    ]
                    ()
        , test "every pre-pregnancy classification: re-saved 4 weeks later, the verdict is the visit day's" <|
            \_ ->
                -- Visit at week 20, filled at week 24. Expected at week 20:
                -- underweight 2 + 8 x 0.51 = 6.08 kg, overweight 1 + 8 x 0.28
                -- = 3.24 kg, obese 0.5 + 8 x 0.22 = 2.26 kg. Each gain below
                -- is adequate there, and falls short of the week-24 target.
                let
                    assembled =
                        gwgVisit (gwgWeek 20)
                in
                Expect.all
                    [ \_ -> gwgVerdict PrePregnancyUnderWeight (gwgWeek 24) assembled 66.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyOverweight (gwgWeek 24) assembled 63.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyObesity (gwgWeek 24) assembled 62.5 |> Expect.equal (Just GWGAdequate)
                    ]
                    ()
        , test "visit reopened and ended again on a later day: still graded at the week of the visit's start date" <|
            \_ ->
                -- Visit started at week 20, ended again at week 24, form
                -- filled at week 26.
                gwgVerdict PrePregnancyNormal (gwgWeek 26) (hsEndedOn (gwgWeek 24) (gwgVisit (gwgWeek 20))) 64.0
                    |> Expect.equal (Just GWGAdequate)
        , test "form filled on the visit day: graded at the visit's week" <|
            \_ ->
                -- 4.0 kg at week 20: adequate; at week 24 the same gain on a
                -- week-24 visit is severely inadequate.
                Expect.all
                    [ \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 20) (gwgVisit (gwgWeek 20)) 64.0 |> Expect.equal (Just GWGAdequate)
                    , \_ -> gwgVerdict PrePregnancyNormal (gwgWeek 24) (gwgVisit (gwgWeek 24)) 64.0 |> Expect.equal (Just GWGSeverelyInadequate)
                    ]
                    ()
        , test "pregnancy with no LMP: no verdict" <|
            \_ ->
                let
                    base =
                        gwgVisit (gwgWeek 20)
                in
                gwgVerdict PrePregnancyNormal (gwgWeek 24) { base | globalLmpDate = Nothing } 64.0
                    |> Expect.equal Nothing
        , test "Sites with Healthy Start are unchanged" <|
            \_ ->
                -- Healthy Start grades the gain since the previous visit: from
                -- 1 June (60.0 kg) to 13 July, 42 days, 2.52 kg expected, also
                -- when the weight is entered on 20 July.
                Expect.all
                    [ \_ -> hsVerdict PrePregnancyNormal hsJuly20 (hsExampleVisit hsJune1) 62.52 |> Expect.equal (Just GWGAdequate)
                    , \_ -> hsVerdict PrePregnancyNormal hsJuly20 (hsExampleVisit hsJune1) 62.4 |> Expect.equal (Just GWGInadequate)
                    ]
                    ()
        ]



-- WEIGHT-GAIN BASELINE (sites without Healthy Start)
--
-- On a site without Healthy Start, a visit's weight gain is measured from a
-- baseline weight: the pre-pregnancy weight when the mother knew it, and
-- otherwise the pregnancy's first Nutrition Assessment weight.
--
-- The visit that holds that first weight has nothing to measure its gain
-- from, so its form gives no weight-gain verdict (and stores no indicator),
-- whether it is the first save or a later reopen or re-save. A re-save is
-- recorded as the visit's own Nutrition measurement, dated the day of the
-- re-save; a reopened visit ended again later carries the later end date.
--
-- The pregnancy used throughout has LMP `gwgLmp`. The first weight is 60.0
-- kg, taken at a visit at week 12. A later visit at week 20 weighs 64.0 kg:
-- 4.0 kg gained, adequate for a normal pre-pregnancy BMI (week-20 target 4.36
-- kg). At week 12 the first-trimester target is 1 kg, so 1.0 kg gained is
-- adequate and no gain at all is severely inadequate.


{-| `measurements` with a Nutrition Assessment weight saved on `savedOn`.
-}
gwgBaselineWithWeight : NominalDate -> Float -> PrenatalMeasurements -> PrenatalMeasurements
gwgBaselineWithWeight savedOn weight measurements =
    { measurements | nutrition = (hsNutritionWithWeight savedOn weight).nutrition }


{-| `measurements` with an LMP record saved on `savedOn`. A `Nothing`
pre-pregnancy weight is the stored shape for "the mother does not know it".
-}
gwgBaselineWithLmp : NominalDate -> Maybe Float -> PrenatalMeasurements -> PrenatalMeasurements
gwgBaselineWithLmp savedOn prePregnancyWeight measurements =
    { measurements
        | lastMenstrualPeriod =
            TestFixtures.wrapMeasurement savedOn
                { date = gwgLmp
                , prePregnancyWeight = Maybe.map WeightInKg prePregnancyWeight
                , confident = True
                , notConfidentReason = Nothing
                , lateFirstVisitReason = Nothing
                , confirmation = True
                }
    }


{-| LMP recorded on `savedOn`, pre-pregnancy weight not known.
-}
gwgBaselineLmpUnknownWeight : NominalDate -> PrenatalMeasurements
gwgBaselineLmpUnknownWeight savedOn =
    gwgBaselineWithLmp savedOn Nothing emptyPrenatalMeasurements


{-| A previous nurse visit held on `visitDate`.
-}
gwgBaselinePreviousVisit : NominalDate -> PrenatalMeasurements -> PreviousEncounterData
gwgBaselinePreviousVisit visitDate measurements =
    { startDate = visitDate
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , measurements = measurements
    }


{-| The current nurse visit, held on `visitDate`, with its own measurements
and the previous nurse visits (oldest first).
-}
gwgBaselineVisit : NominalDate -> PrenatalMeasurements -> List PreviousEncounterData -> AssembledData
gwgBaselineVisit visitDate measurements previousVisits =
    let
        base =
            hsCurrentVisit gwgLmp visitDate previousVisits
    in
    { base | measurements = measurements }


{-| `assembled` with the given earlier CHW encounters.
-}
gwgBaselineWithChw : List ( NominalDate, PrenatalEncounterType, PrenatalMeasurements ) -> AssembledData -> AssembledData
gwgBaselineWithChw chwEncounters assembled =
    { assembled | chwPreviousMeasurementsWithDates = chwEncounters }


{-| The baseline the form measures weight gain from, in kg.
-}
gwgBaselineOf : AssembledData -> Maybe Float
gwgBaselineOf =
    resolveGWGBaselineWeight >> Maybe.map (\(WeightInKg weight) -> weight)


{-| The weight-gain verdict the Nutrition Assessment form shows on a site
without Healthy Start, when its weight input holds `formWeight` and the
pre-pregnancy BMI is normal. No baseline means no verdict.
-}
gwgBaselineVerdict : AssembledData -> Float -> Maybe GWGClassification
gwgBaselineVerdict assembled formWeight =
    gwgBaselineOf assembled
        |> Maybe.andThen
            (\baseline ->
                resolveGWGClassification PrePregnancyNormal baseline formWeight assembled
            )


{-| What saving the form stores on the encounter: `Just True` for the adequate
weight-gain indicator, `Just False` for the inadequate one, `Nothing` for no
indicator.
-}
gwgBaselineStoredIndicator : AssembledData -> Float -> Maybe Bool
gwgBaselineStoredIndicator assembled formWeight =
    gwgBaselineVerdict assembled formWeight
        |> Maybe.map ((==) GWGAdequate)


{-| The week-12 visit holding the pregnancy's first weight, LMP recorded there
with the pre-pregnancy weight unknown, in its four states: before the first
save (form filled, nothing saved yet), saved on the visit day, re-saved a week
later, and saved on the visit day then reopened and ended again 4 weeks later.
-}
gwgFirstWeightVisitStates : List ( String, AssembledData )
gwgFirstWeightVisitStates =
    let
        lmp =
            gwgBaselineLmpUnknownWeight (gwgWeek 12)
    in
    [ ( "before the first save", gwgBaselineVisit (gwgWeek 12) lmp [] )
    , ( "saved on the visit day", gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 60.0 lmp) [] )
    , ( "re-saved a week later"
      , gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 13) 60.0 lmp) []
            |> hsEndedOn (gwgWeek 13)
      )
    , ( "reopened 4 weeks later"
      , gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 60.0 lmp) []
            |> hsEndedOn (gwgWeek 16)
      )
    ]


{-| The previous visit at week 12 that took the first weight, 60.0 kg, with the
pre-pregnancy weight unknown.
-}
gwgFirstWeightPreviousVisit : PreviousEncounterData
gwgFirstWeightPreviousVisit =
    gwgBaselineLmpUnknownWeight (gwgWeek 12)
        |> gwgBaselineWithWeight (gwgWeek 12) 60.0
        |> gwgBaselinePreviousVisit (gwgWeek 12)


{-| The week-20 visit after `gwgFirstWeightPreviousVisit`, in three states:
before its first save, saved at 64.0 kg on the visit day, and re-saved and
ended again 2 weeks later.
-}
gwgLaterVisitStates : List ( String, AssembledData )
gwgLaterVisitStates =
    [ ( "before the first save", gwgBaselineVisit (gwgWeek 20) emptyPrenatalMeasurements [ gwgFirstWeightPreviousVisit ] )
    , ( "saved on the visit day", gwgBaselineVisit (gwgWeek 20) (gwgBaselineWithWeight (gwgWeek 20) 64.0 emptyPrenatalMeasurements) [ gwgFirstWeightPreviousVisit ] )
    , ( "re-saved 2 weeks later"
      , gwgBaselineVisit (gwgWeek 20) (gwgBaselineWithWeight (gwgWeek 22) 64.0 emptyPrenatalMeasurements) [ gwgFirstWeightPreviousVisit ]
            |> hsEndedOn (gwgWeek 22)
      )
    ]


{-| Expect `expected` from `check` for every labelled state, naming the state
that differs.
-}
gwgBaselineForEachState : (AssembledData -> a) -> a -> List ( String, AssembledData ) -> Expect.Expectation
gwgBaselineForEachState check expected states =
    List.map (\( label, assembled ) -> ( label, check assembled )) states
        |> Expect.equal (List.map (\( label, _ ) -> ( label, expected )) states)


resolveGWGBaselineWeightTest : Test
resolveGWGBaselineWeightTest =
    describe "resolveGWGBaselineWeight (sites without Healthy Start: what weight gain is measured from)"
        [ test "On a site without Healthy Start, at the visit holding the pregnancy's first Nutrition Assessment weight, with no pre-pregnancy weight, the form shows no weight-gain verdict, on the first save and on every reopen or re-save, the same day or later" <|
            \_ ->
                -- Without a baseline the form shows neither a verdict nor a
                -- gestational weight gain.
                Expect.all
                    [ \_ -> gwgBaselineForEachState gwgBaselineOf Nothing gwgFirstWeightVisitStates
                    , \_ -> gwgBaselineForEachState (\assembled -> gwgBaselineVerdict assembled 60.0) Nothing gwgFirstWeightVisitStates
                    ]
                    ()
        , test "first-weight visit, no LMP record at all at the visit: no verdict once saved" <|
            \_ ->
                -- The pregnancy is dated (globalLmpDate is set) but the visit
                -- holds no LMP measurement, so no pre-pregnancy weight either.
                let
                    assembled =
                        gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 60.0 emptyPrenatalMeasurements) []
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 60.0 )
                    |> Expect.equal ( Nothing, Nothing )
        , test "first-weight visit after an earlier nurse visit that took no weight: still no verdict once saved" <|
            \_ ->
                -- The week-8 nurse visit recorded the LMP (pre-pregnancy
                -- weight unknown) and no Nutrition Assessment. The week-12
                -- visit holds the first weight.
                let
                    visitWithoutWeight =
                        gwgBaselinePreviousVisit (gwgWeek 8) (gwgBaselineLmpUnknownWeight (gwgWeek 8))

                    assembled =
                        gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 60.0 emptyPrenatalMeasurements) [ visitWithoutWeight ]
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 60.0 )
                    |> Expect.equal ( Nothing, Nothing )
        , test "first-weight visit after an earlier CHW encounter that took no weight: still no verdict once saved" <|
            \_ ->
                -- The week-8 CHW encounter recorded the LMP (pre-pregnancy
                -- weight unknown) and no weight.
                let
                    assembled =
                        gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 60.0 emptyPrenatalMeasurements) []
                            |> gwgBaselineWithChw [ ( gwgWeek 8, ChwFirstEncounter, gwgBaselineLmpUnknownWeight (gwgWeek 8) ) ]
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 60.0 )
                    |> Expect.equal ( Nothing, Nothing )
        , test "Re-saving that visit's Nutrition Assessment doesn't store an inadequate weight-gain indicator on the encounter" <|
            \_ ->
                -- The saved visits from the first-weight scenario, re-saved
                -- with the weight unchanged and with it corrected to 60.5 kg.
                -- With no verdict, no indicator is stored at all.
                let
                    savedStates =
                        List.drop 1 gwgFirstWeightVisitStates
                in
                Expect.all
                    [ \_ -> gwgBaselineForEachState (\assembled -> gwgBaselineStoredIndicator assembled 60.0) Nothing savedStates
                    , \_ -> gwgBaselineForEachState (\assembled -> gwgBaselineStoredIndicator assembled 60.5) Nothing savedStates
                    ]
                    ()
        , test "At a later visit, weight gain is judged against that first weight" <|
            \_ ->
                -- First weight 60.0 kg at week 12, 64.0 kg at week 20:
                -- adequate, before and after the later visit is saved.
                Expect.all
                    [ \_ -> gwgBaselineForEachState gwgBaselineOf (Just 60.0) gwgLaterVisitStates
                    , \_ -> gwgBaselineForEachState (\assembled -> gwgBaselineVerdict assembled 64.0) (Just GWGAdequate) gwgLaterVisitStates
                    , \_ -> gwgBaselineForEachState (\assembled -> gwgBaselineStoredIndicator assembled 64.0) (Just True) gwgLaterVisitStates
                    ]
                    ()
        , test "later visit, an earlier nurse visit without a weight before the first weight: judged against the first weight taken" <|
            \_ ->
                let
                    visitWithoutWeight =
                        gwgBaselinePreviousVisit (gwgWeek 8) (gwgBaselineLmpUnknownWeight (gwgWeek 8))

                    assembled =
                        gwgBaselineVisit (gwgWeek 20)
                            (gwgBaselineWithWeight (gwgWeek 20) 64.0 emptyPrenatalMeasurements)
                            [ visitWithoutWeight
                            , gwgBaselinePreviousVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 60.0 emptyPrenatalMeasurements)
                            ]
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 64.0 )
                    |> Expect.equal ( Just 60.0, Just GWGAdequate )
        , test "later visit after two earlier weights: judged against the first, not the latest" <|
            \_ ->
                -- 60.0 kg at week 12, 62.0 kg at week 16, 64.0 kg at week 20.
                -- Against 62.0 kg the 2.0 kg gain would not be adequate.
                let
                    assembled =
                        gwgBaselineVisit (gwgWeek 20)
                            (gwgBaselineWithWeight (gwgWeek 20) 64.0 emptyPrenatalMeasurements)
                            [ gwgFirstWeightPreviousVisit
                            , gwgBaselinePreviousVisit (gwgWeek 16) (gwgBaselineWithWeight (gwgWeek 16) 62.0 emptyPrenatalMeasurements)
                            ]
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 64.0 )
                    |> Expect.equal ( Just 60.0, Just GWGAdequate )
        , test "When the pre-pregnancy weight was entered, every visit's verdict is judged against it" <|
            \_ ->
                -- Pre-pregnancy weight 60.0 kg. The week-12 visit weighs 61.0
                -- kg: 1.0 kg gained, adequate. The week-20 visit weighs 64.0
                -- kg: 4.0 kg gained, adequate. Against the first Nutrition
                -- Assessment weight (61.0 kg) the week-12 gain would be zero
                -- and the week-20 gain 3.0 kg, neither adequate.
                let
                    firstVisitMeasurements =
                        gwgBaselineWithLmp (gwgWeek 12) (Just 60.0) emptyPrenatalMeasurements
                            |> gwgBaselineWithWeight (gwgWeek 12) 61.0

                    firstVisitSaved =
                        gwgBaselineVisit (gwgWeek 12) firstVisitMeasurements []

                    firstVisitResavedLater =
                        gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 14) 61.0 firstVisitMeasurements) []
                            |> hsEndedOn (gwgWeek 14)

                    laterVisit =
                        gwgBaselineVisit (gwgWeek 20)
                            (gwgBaselineWithWeight (gwgWeek 20) 64.0 emptyPrenatalMeasurements)
                            [ gwgBaselinePreviousVisit (gwgWeek 12) firstVisitMeasurements ]
                in
                Expect.all
                    [ \_ -> gwgBaselineForEachState gwgBaselineOf (Just 60.0) [ ( "first visit", firstVisitSaved ), ( "first visit re-saved later", firstVisitResavedLater ), ( "later visit", laterVisit ) ]
                    , \_ -> gwgBaselineForEachState (\assembled -> gwgBaselineVerdict assembled 61.0) (Just GWGAdequate) [ ( "first visit", firstVisitSaved ), ( "first visit re-saved later", firstVisitResavedLater ) ]
                    , \_ -> gwgBaselineVerdict laterVisit 64.0 |> Expect.equal (Just GWGAdequate)
                    ]
                    ()
        , test "pre-pregnancy weight entered at the visit, before its first save: judged against it" <|
            \_ ->
                -- The LMP record with the weight is saved, the Nutrition
                -- Assessment not yet.
                let
                    assembled =
                        gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithLmp (gwgWeek 12) (Just 60.0) emptyPrenatalMeasurements) []
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 61.0 )
                    |> Expect.equal ( Just 60.0, Just GWGAdequate )
        , test "pre-pregnancy weight entered at an earlier CHW encounter: the first nurse visit is judged against it" <|
            \_ ->
                -- CHW encounter at week 8 recorded the LMP with a 60.0 kg
                -- pre-pregnancy weight; the week-12 nurse visit weighs 61.0 kg.
                let
                    assembled =
                        gwgBaselineVisit (gwgWeek 12) (gwgBaselineWithWeight (gwgWeek 12) 61.0 emptyPrenatalMeasurements) []
                            |> gwgBaselineWithChw [ ( gwgWeek 8, ChwFirstEncounter, gwgBaselineWithLmp (gwgWeek 8) (Just 60.0) emptyPrenatalMeasurements ) ]
                in
                ( gwgBaselineOf assembled, gwgBaselineVerdict assembled 61.0 )
                    |> Expect.equal ( Just 60.0, Just GWGAdequate )
        , test "The progress report's weight-gain chart still starts from the first Nutrition Assessment weight" <|
            \_ ->
                -- With no pre-pregnancy weight, the chart's starting weight
                -- is 60.0 kg at the visit that took it, once saved, and at
                -- every later visit.
                let
                    startingWeight =
                        resolvePrePregnancyWeight >> Maybe.map (\(WeightInKg weight) -> weight)
                in
                Expect.all
                    [ \_ -> gwgBaselineForEachState startingWeight (Just 60.0) (List.drop 1 gwgFirstWeightVisitStates)
                    , \_ -> gwgBaselineForEachState startingWeight (Just 60.0) gwgLaterVisitStates
                    ]
                    ()
        , test "progress report chart, pre-pregnancy weight entered: starts from it" <|
            \_ ->
                let
                    assembled =
                        gwgBaselineVisit (gwgWeek 20)
                            (gwgBaselineWithWeight (gwgWeek 20) 64.0 emptyPrenatalMeasurements)
                            [ gwgBaselinePreviousVisit (gwgWeek 12)
                                (gwgBaselineWithLmp (gwgWeek 12) (Just 58.0) emptyPrenatalMeasurements
                                    |> gwgBaselineWithWeight (gwgWeek 12) 60.0
                                )
                            ]
                in
                resolvePrePregnancyWeight assembled
                    |> Expect.equal (Just (WeightInKg 58.0))
        , test "Sites with Healthy Start are unchanged" <|
            \_ ->
                -- Healthy Start measures from the booking weight: the first
                -- visit's own weight there, an earlier visit's weight later.
                Expect.all
                    [ \_ -> gwgBaselineForEachState resolveBookingWeight (Just (WeightInKg 60.0)) (List.drop 1 gwgFirstWeightVisitStates)
                    , \_ -> gwgBaselineForEachState resolveBookingWeight (Just (WeightInKg 60.0)) gwgLaterVisitStates
                    ]
                    ()
        ]



-- LAB-DRIVEN DIAGNOSIS FIXTURES
--
-- End-to-end tests for `generatePrenatalDiagnosesForNurse` on an initial-phase
-- nurse encounter (`NurseEncounter`). The oracle is the ANC Nurse tab of the
-- clinical sheet: a positive disease lab produces that disease's diagnosis.
-- The disease-level mapping is the oracle; the exact `*InitialPhase` variant
-- is structural (this is an initial-phase encounter, and all lab results are
-- entered with the "immediate result" prerequisite).


{-| The reference "current date" for the lab-driven diagnosis tests.
-}
currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2020 Time.Jun 1


{-| LMP ~20 weeks before `currentDate`, giving EGA ~20 weeks: past the week-12
gates that open the disease diagnoses, and mid-pregnancy (not postpartum).
-}
lmpDate : NominalDate
lmpDate =
    Date.add Date.Weeks -20 currentDate


{-| A dummy date used as `dateMeasured`/`executionDate` for measurements.
-}
dummyDate : NominalDate
dummyDate =
    currentDate


{-| Wrap a measurement `value` into the shape the `PrenatalMeasurements`
fields require, with `dummyDate` as `dateMeasured`.
-}
wrapMeasurement : value -> Maybe ( EntityUuid id, Measurement encounter value )
wrapMeasurement value =
    TestFixtures.wrapMeasurement dummyDate value


{-| The shared adult female fixture, but born 1990: age 30 at `currentDate`.
-}
testPerson : Person
testPerson =
    let
        base =
            TestFixtures.testPerson
    in
    { base | birthDate = Just (Date.fromCalendarDate 1990 Time.Jan 1) }


{-| An initial-phase nurse encounter (`NurseEncounter`), with no prior
diagnoses.
-}
testEncounter : PrenatalEncounter
testEncounter =
    { participant = toEntityUuid "dummy-participant"
    , startDate = currentDate
    , endDate = Nothing
    , encounterType = NurseEncounter
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , indicators = EverySet.empty
    , nextVisitDate = Nothing
    , deleted = False
    , shard = Nothing
    }


testParticipant : IndividualEncounterParticipant
testParticipant =
    TestFixtures.testParticipant currentDate AntenatalEncounter


{-| One reusable `AssembledData` for an initial-phase nurse encounter at
EGA ~20 weeks, parameterized only by the measurements under test.
-}
testAssembled : PrenatalMeasurements -> AssembledData
testAssembled measurements =
    { id = toEntityUuid "dummy-encounter"
    , encounter = testEncounter
    , participant = testParticipant
    , person = testPerson
    , measurements = measurements
    , nursePreviousEncountersData = []
    , chwPreviousMeasurementsWithDates = []
    , globalLmpDate = Just lmpDate
    , globalObstetricHistory = Nothing
    , vaccinationHistory = Dict.empty
    , vaccinationProgress = Dict.empty
    }


{-| LMP ~28 weeks before `currentDate`, putting EGA safely mid-window for the
moderate-preeclampsia [20,37) gate (away from either boundary).
-}
lmpDate28Weeks : NominalDate
lmpDate28Weeks =
    Date.add Date.Weeks -28 currentDate


{-| The `testAssembled` fixture with a CHW antenatal encounter type
(`ChwFirstEncounter`, a regular -- not postpartum -- CHW encounter). The CHW
assessment reads danger signs from the `.signs` set, which the non-postpartum
branch of `noDangerSigns` consults.
-}
chwAssembled : PrenatalMeasurements -> AssembledData
chwAssembled measurements =
    let
        base =
            testAssembled measurements

        encounter =
            base.encounter
    in
    { base | encounter = { encounter | encounterType = ChwFirstEncounter } }


{-| The `testAssembled` fixture with EGA ~28 weeks, used by the
moderate-preeclampsia group so the result is insensitive to the exact gate
boundary.
-}
testAssembled28Weeks : PrenatalMeasurements -> AssembledData
testAssembled28Weeks measurements =
    let
        base =
            testAssembled measurements
    in
    { base | globalLmpDate = Just lmpDate28Weeks }


{-| LMP ~16 weeks before `currentDate`, giving EGA ~16 weeks (< 20), used by the
chronic-hypertension group: chronic hypertension is the EGA < 20 branch of the
hypertension matchers, gestational is the EGA >= 20 branch.
-}
lmpDate16Weeks : NominalDate
lmpDate16Weeks =
    Date.add Date.Weeks -16 currentDate


{-| The `testAssembled` fixture with EGA ~16 weeks (< 20 weeks).
-}
testAssembled16Weeks : PrenatalMeasurements -> AssembledData
testAssembled16Weeks measurements =
    let
        base =
            testAssembled measurements
    in
    { base | globalLmpDate = Just lmpDate16Weeks }


{-| LMP ~38 weeks before `currentDate`, giving EGA ~38 weeks (>= 37), used by the
EGA37+ pre-eclampsia group. At EGA >= 37 the recurrent moderate/severe
pre-eclampsia diagnoses land on the `*EGA37Plus` emergency-referral variants.
-}
lmpDate38Weeks : NominalDate
lmpDate38Weeks =
    Date.add Date.Weeks -38 currentDate


{-| The `testAssembled` fixture with EGA ~38 weeks (>= 37 weeks).
-}
testAssembled38Weeks : PrenatalMeasurements -> AssembledData
testAssembled38Weeks measurements =
    let
        base =
            testAssembled measurements
    in
    { base | globalLmpDate = Just lmpDate38Weeks }



-- LAB VALUE BUILDERS / SETTERS
--
-- Each lab diagnosis at the initial phase requires the test to have been
-- "performed" (executionNote in {TestNoteRunToday, TestNoteRunPreviously,
-- TestNoteRunConfirmedByLabTech}),
-- a positive result, AND the `PrerequisiteImmediateResult` prerequisite
-- (so the result is available immediately, not deferred to case management).


immediateResultPrerequisites : Maybe (EverySet TestPrerequisite)
immediateResultPrerequisites =
    Just (EverySet.singleton PrerequisiteImmediateResult)


{-| What a test sent to the lab stores: the immediate-result question was
asked and answered No. Distinct from `Nothing`, which is what a test stores
when the question was never asked at all - a partner known to be positive, a
result taken from history, or a record from before the question existed.
-}
deferredResultPrerequisites : Maybe (EverySet TestPrerequisite)
deferredResultPrerequisites =
    Just (EverySet.singleton NoTestPrerequisites)


{-| HIV test with the given execution note, prerequisites and result. No
partner/HIV signs (so this never trips discordant-partnership).
-}
hivTestValueCustom : TestExecutionNote -> Maybe (EverySet TestPrerequisite) -> TestResult -> HIVTestValue
hivTestValueCustom executionNote prerequisites result =
    { executionNote = executionNote
    , executionDate = Just dummyDate
    , testPrerequisites = prerequisites
    , testResult = Just result
    , hivSigns = Nothing
    }


{-| HIV test, run today with the given positive/negative result, immediate
result.
-}
hivTestValueWith : TestResult -> HIVTestValue
hivTestValueWith =
    hivTestValueCustom TestNoteRunToday immediateResultPrerequisites


syphilisTestValueWith : TestResult -> SyphilisTestValue encounterId
syphilisTestValueWith result =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = immediateResultPrerequisites
    , testResult = Just result

    -- No symptoms -> plain Syphilis (not WithComplications / Neurosyphilis).
    , symptoms = Nothing
    , originatingEncounter = Nothing
    }


hepatitisBTestValueWith : TestResult -> HepatitisBTestValue encounterId
hepatitisBTestValueWith result =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = immediateResultPrerequisites
    , testResult = Just result
    , originatingEncounter = Nothing
    }


{-| Malaria RDT, run today with the given positive/negative result, immediate
result. Blood smear not taken (RDT path is used directly).
-}
malariaTestValueWith : TestResult -> MalariaTestValue
malariaTestValueWith result =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = immediateResultPrerequisites
    , testResult = Just result
    , bloodSmearResult = BloodSmearNotTaken
    , bloodSmearOrdered = False
    }


withHIVTest : TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withHIVTest result measurements =
    { measurements | hivTest = wrapMeasurement (hivTestValueWith result) }


withSyphilisTest : TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withSyphilisTest result measurements =
    { measurements | syphilisTest = wrapMeasurement (syphilisTestValueWith result) }


withHepatitisBTest : TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withHepatitisBTest result measurements =
    { measurements | hepatitisBTest = wrapMeasurement (hepatitisBTestValueWith result) }


withMalariaTest : TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withMalariaTest result measurements =
    { measurements | malariaTest = wrapMeasurement (malariaTestValueWith result) }


withCoartem : PrenatalMeasurements -> PrenatalMeasurements
withCoartem measurements =
    { measurements
        | medicationDistribution =
            wrapMeasurement
                { distributionSigns = EverySet.empty
                , nonAdministrationSigns = EverySet.empty
                , recommendedTreatmentSigns = Just (EverySet.singleton TreatmentCoartem)
                , avoidingGuidanceReason = Nothing
                , reinforceTreatmentSigns = Nothing
                }
    }



-- NON-IMMEDIATE-RESULT LAB VALUE BUILDERS / SETTERS
--
-- Identical to the positive immediate-result builders above (performed
-- executionNote + positive result), EXCEPT `testPrerequisites = Nothing`.
--
-- This is the documented representation for a "non-immediate" result:
-- `labTestWithImmediateResult` does `Maybe.andThen .testPrerequisites`, so a
-- `Nothing` prerequisite set makes `immediateResult` False, while
-- `testedPositiveAt` (which only reads executionNote + testResult) stays True.
-- A positive lab entered this way therefore fails the `*InitialPhase` matcher
-- (which requires `immediateResult`) and instead routes to the
-- `*RecurrentPhase` matcher (positive test WITHOUT the immediate-result
-- requirement) on the SAME initial-phase nurse encounter.


hivTestValueNonImmediate : HIVTestValue
hivTestValueNonImmediate =
    hivTestValueCustom TestNoteRunToday Nothing TestPositive


syphilisTestValueNonImmediate : SyphilisTestValue encounterId
syphilisTestValueNonImmediate =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Nothing
    , testResult = Just TestPositive
    , symptoms = Nothing
    , originatingEncounter = Nothing
    }


hepatitisBTestValueNonImmediate : HepatitisBTestValue encounterId
hepatitisBTestValueNonImmediate =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Nothing
    , testResult = Just TestPositive
    , originatingEncounter = Nothing
    }


malariaTestValueNonImmediate : MalariaTestValue
malariaTestValueNonImmediate =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Nothing
    , testResult = Just TestPositive
    , bloodSmearResult = BloodSmearNotTaken
    , bloodSmearOrdered = False
    }


withHIVTestNonImmediate : PrenatalMeasurements -> PrenatalMeasurements
withHIVTestNonImmediate measurements =
    { measurements | hivTest = wrapMeasurement hivTestValueNonImmediate }


withSyphilisTestNonImmediate : PrenatalMeasurements -> PrenatalMeasurements
withSyphilisTestNonImmediate measurements =
    { measurements | syphilisTest = wrapMeasurement syphilisTestValueNonImmediate }


withHepatitisBTestNonImmediate : PrenatalMeasurements -> PrenatalMeasurements
withHepatitisBTestNonImmediate measurements =
    { measurements | hepatitisBTest = wrapMeasurement hepatitisBTestValueNonImmediate }


withMalariaTestNonImmediate : PrenatalMeasurements -> PrenatalMeasurements
withMalariaTestNonImmediate measurements =
    { measurements | malariaTest = wrapMeasurement malariaTestValueNonImmediate }



-- DISCORDANT-PARTNERSHIP BUILDERS
--
-- The diagnosis has two sources: the partner's own HIV test, and the partner
-- signs recorded on the patient's own HIV test. The second question is drawn
-- on the HIV test form while the partner's own result is unavailable, so both
-- sources are live. The Initial/Recurrent split follows the source that
-- matched, so these builders vary the execution note and prerequisites of each
-- test on its own.


{-| Partner HIV test with the given execution note and prerequisites, positive,
partner not taking ARVs - the discordant-partnership condition. A partner known
to be positive is not tested, so no result is recorded for that note, and the
immediate-result question is never asked - the prerequisites stay `Nothing`.
-}
partnerHIVTestValuePositive : TestExecutionNote -> Maybe (EverySet TestPrerequisite) -> PartnerHIVTestValue
partnerHIVTestValuePositive executionNote prerequisites =
    { executionNote = executionNote
    , executionDate = Just dummyDate
    , testPrerequisites = prerequisites
    , testResult =
        if executionNote == TestNoteKnownAsPositive then
            Nothing

        else
            Just TestPositive
    , hivSigns = Just (EverySet.singleton NoPrenatalHIVSign)
    }


withPartnerHIVTestPositive : TestExecutionNote -> Maybe (EverySet TestPrerequisite) -> PrenatalMeasurements -> PrenatalMeasurements
withPartnerHIVTestPositive executionNote prerequisites measurements =
    { measurements | partnerHIVTest = wrapMeasurement (partnerHIVTestValuePositive executionNote prerequisites) }


{-| Partner HIV test entered by a lab technician, with the partner signs in the
state the given step leaves them: the lab technician's own save marks them
pending, since only the nurse answers the follow up questions, and the nurse's
follow ups replace that marker with the answers.
-}
withPartnerHIVTestByLabTech : TestResult -> EverySet PrenatalHIVSign -> PrenatalMeasurements -> PrenatalMeasurements
withPartnerHIVTestByLabTech result hivSigns =
    withPartnerHIVTest TestNoteRunConfirmedByLabTech deferredResultPrerequisites (Just result) (Just hivSigns)


withPartnerHIVTest :
    TestExecutionNote
    -> Maybe (EverySet TestPrerequisite)
    -> Maybe TestResult
    -> Maybe (EverySet PrenatalHIVSign)
    -> PrenatalMeasurements
    -> PrenatalMeasurements
withPartnerHIVTest executionNote prerequisites result hivSigns measurements =
    { measurements
        | partnerHIVTest =
            wrapMeasurement
                { executionNote = executionNote
                , executionDate = Just dummyDate
                , testPrerequisites = prerequisites
                , testResult = result
                , hivSigns = hivSigns
                }
    }


{-| Patient's HIV test, negative, carrying the given partner signs.
-}
withHIVTestNegativeWithSigns : TestExecutionNote -> Maybe (EverySet TestPrerequisite) -> EverySet PrenatalHIVSign -> PrenatalMeasurements -> PrenatalMeasurements
withHIVTestNegativeWithSigns executionNote prerequisites hivSigns measurements =
    let
        value =
            hivTestValueCustom executionNote prerequisites TestNegative
    in
    { measurements | hivTest = wrapMeasurement { value | hivSigns = Just hivSigns } }


withHIVTestNegative : TestExecutionNote -> Maybe (EverySet TestPrerequisite) -> PrenatalMeasurements -> PrenatalMeasurements
withHIVTestNegative executionNote prerequisites measurements =
    { measurements | hivTest = wrapMeasurement (hivTestValueCustom executionNote prerequisites TestNegative) }


{-| Patient's HIV test, negative, carrying the partner signs: partner positive,
not taking ARVs.
-}
withHIVTestPartnerPositiveSigns : TestExecutionNote -> Maybe (EverySet TestPrerequisite) -> PrenatalMeasurements -> PrenatalMeasurements
withHIVTestPartnerPositiveSigns executionNote prerequisites =
    withHIVTestNegativeWithSigns executionNote prerequisites (EverySet.singleton PartnerHIVPositive)


{-| Patient's HIV test answered as known as positive, still carrying the
negative result and the partner signs of the test that answer replaced.
-}
withHIVTestKnownAsPositiveCarryingSigns : PrenatalMeasurements -> PrenatalMeasurements
withHIVTestKnownAsPositiveCarryingSigns =
    withHIVTestNegativeWithSigns TestNoteKnownAsPositive immediateResultPrerequisites (EverySet.singleton PartnerHIVPositive)


{-| Hemoglobin test, run today with the given count, immediate result. The
anemia/malaria-with-anemia diagnoses gate on `immediateResult .hemoglobinTest`,
so the `PrerequisiteImmediateResult` prerequisite is required just like the
disease labs.
-}
hemoglobinTestValueWith : Float -> HemoglobinTestValue
hemoglobinTestValueWith count =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = immediateResultPrerequisites
    , hemoglobinCount = Just count
    }


withHemoglobin : Float -> PrenatalMeasurements -> PrenatalMeasurements
withHemoglobin count measurements =
    { measurements | hemoglobinTest = wrapMeasurement (hemoglobinTestValueWith count) }


{-| Hemoglobin test with the given count entered NON-immediately
(`testPrerequisites = Nothing`). `resolveHemoglobinCount` reads `hemoglobinCount`
directly, so the count is still available, but `immediateResult .hemoglobinTest`
is False -- so the `*InitialPhase` anemia matcher (which requires the immediate
result) fails and the diagnosis routes to the `*RecurrentPhase` variant.
-}
hemoglobinTestValueNonImmediate : Float -> HemoglobinTestValue
hemoglobinTestValueNonImmediate count =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Nothing
    , hemoglobinCount = Just count
    }


withHemoglobinNonImmediate : Float -> PrenatalMeasurements -> PrenatalMeasurements
withHemoglobinNonImmediate count measurements =
    { measurements | hemoglobinTest = wrapMeasurement (hemoglobinTestValueNonImmediate count) }


{-| Vitals with the given systolic/diastolic blood pressure.
-}
withVitals : Float -> Float -> PrenatalMeasurements -> PrenatalMeasurements
withVitals sys dia measurements =
    { measurements | vitals = wrapMeasurement (TestFixtures.vitalsValueWith sys dia) }


{-| Vitals with a normal initial reading (120/80, so the _initial_ BP is not
itself high) and the given REPEATED systolic/diastolic blood pressure. The
recurrent-phase preeclampsia/hypertension matchers read `sysRepeated`/
`diaRepeated`; `repeatedTestForMarginalBloodPressure` needs BOTH present and
fires when `diaRepeated >= 90 || sysRepeated >= 140`.
-}
vitalsValueRepeatedWith : Float -> Float -> VitalsValue
vitalsValueRepeatedWith sysRepeated diaRepeated =
    { sys = Just 120
    , dia = Just 80
    , heartRate = Nothing
    , respiratoryRate = Nothing
    , bodyTemperature = Nothing
    , sysRepeated = Just sysRepeated
    , diaRepeated = Just diaRepeated
    }


withVitalsRepeated : Float -> Float -> PrenatalMeasurements -> PrenatalMeasurements
withVitalsRepeated sysRepeated diaRepeated measurements =
    { measurements | vitals = wrapMeasurement (vitalsValueRepeatedWith sysRepeated diaRepeated) }


{-| Urine dipstick with the given protein level, immediate result.
`highUrineProteinInitialPhase` also gates on `PrerequisiteImmediateResult`.
-}
urineDipstickValueWith : ProteinValue -> UrineDipstickTestValue
urineDipstickValueWith protein =
    { testVariant = Nothing
    , executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = immediateResultPrerequisites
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


withUrineProtein : ProteinValue -> PrenatalMeasurements -> PrenatalMeasurements
withUrineProtein protein measurements =
    { measurements | urineDipstickTest = wrapMeasurement (urineDipstickValueWith protein) }


{-| Random blood sugar test with the given sugar count, entered NON-immediately.

`diabetesBySugarCount` reads `PrerequisiteFastFor12h`: when present it diagnoses
diabetes at sugarCount > 126; here the prerequisite set holds ONLY
`PrerequisiteFastFor12h` (NOT `PrerequisiteImmediateResult`), so a count above
126 satisfies `diabetesBySugarCount` while `immediateResult .randomBloodSugarTest`
stays False. The `*InitialPhase` diabetes matcher (which requires the immediate
result via `diabetesDiagnosedInitialPhase`) therefore fails and the diagnosis
routes to the `*RecurrentPhase` variant, which gates on `diabetesDiagnosedAnyPhase`
(no immediate-result requirement).

-}
randomBloodSugarValueNonImmediate : Float -> RandomBloodSugarTestValue encounterId
randomBloodSugarValueNonImmediate count =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Just (EverySet.singleton PrerequisiteFastFor12h)
    , sugarCount = Just count
    , originatingEncounter = Nothing
    }


withRandomBloodSugarNonImmediate : Float -> PrenatalMeasurements -> PrenatalMeasurements
withRandomBloodSugarNonImmediate count measurements =
    { measurements | randomBloodSugarTest = wrapMeasurement (randomBloodSugarValueNonImmediate count) }


{-| Blood group / Rhesus test with the given rhesus result, entered
NON-immediately. `rhesusNegativeDiagnosed` reads `.rhesus` directly (no immediate
requirement), but `immediateResult .bloodGpRsTest` is False, so the
`DiagnosisRhesusNegativeInitialPhase` matcher fails and the diagnosis routes to
`DiagnosisRhesusNegativeRecurrentPhase`.
-}
bloodGpRsValueNonImmediate : Rhesus -> BloodGpRsTestValue encounterId
bloodGpRsValueNonImmediate rhesus =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Nothing
    , bloodGroup = Nothing
    , rhesus = Just rhesus
    , originatingEncounter = Nothing
    }


withBloodGpRsNonImmediate : Rhesus -> PrenatalMeasurements -> PrenatalMeasurements
withBloodGpRsNonImmediate rhesus measurements =
    { measurements | bloodGpRsTest = wrapMeasurement (bloodGpRsValueNonImmediate rhesus) }


{-| HIV PCR test carrying the given viral load, entered NON-immediately.
`hivDetectableViralLoadDiagnosed` reads `.hivViralLoad` and fires when it is
20 or above (a detectable viral load); with `testPrerequisites = Nothing`,
`immediateResult .hivPCRTest` is False, so the
`DiagnosisHIVDetectableViralLoadInitialPhase` matcher fails and the diagnosis
routes to `DiagnosisHIVDetectableViralLoadRecurrentPhase`.
-}
hivPCRValueNonImmediate : Float -> HIVPCRTestValue
hivPCRValueNonImmediate viralLoad =
    { executionNote = TestNoteRunToday
    , executionDate = Just dummyDate
    , testPrerequisites = Nothing
    , hivViralLoadStatus = Just ViralLoadDetectable
    , hivViralLoad = Just viralLoad
    }


withHIVPCRNonImmediate : Float -> PrenatalMeasurements -> PrenatalMeasurements
withHIVPCRNonImmediate viralLoad measurements =
    { measurements | hivPCRTest = wrapMeasurement (hivPCRValueNonImmediate viralLoad) }


{-| Core physical exam carrying the given lungs/abdomen severe-preeclampsia
signs (everything else empty). `severePreeclampsiaSigns` reads
`Wheezes`/`Crackles` in `lungs` or `TPRightUpper` in `abdomen`.
-}
corePhysicalExamValueWith : EverySet LungsCPESign -> EverySet AbdomenCPESign -> CorePhysicalExamValue
corePhysicalExamValueWith lungs abdomen =
    { hairHead = EverySet.empty
    , eyes = EverySet.empty
    , heart = EverySet.empty
    , heartMurmur = False
    , neck = EverySet.empty
    , lungs = lungs
    , abdomen = abdomen
    , hands = EverySet.empty
    , legs = EverySet.empty
    }


{-| Core physical exam carrying a severe-preeclampsia sign (`TPRightUpper` in
the abdomen), so `severePreeclampsiaSigns` fires.
-}
withSeverePreeclampsiaSigns : PrenatalMeasurements -> PrenatalMeasurements
withSeverePreeclampsiaSigns measurements =
    { measurements
        | corePhysicalExam =
            wrapMeasurement
                (corePhysicalExamValueWith EverySet.empty (EverySet.singleton TPRightUpper))
    }


{-| Danger-signs measurement carrying the given antenatal danger signs.
-}
dangerSignsValueWith : EverySet DangerSign -> DangerSignsValue
dangerSignsValueWith signs =
    { signs = signs
    , postpartumMother = EverySet.empty
    , postpartumChild = EverySet.empty
    }


withDangerSigns : EverySet DangerSign -> PrenatalMeasurements -> PrenatalMeasurements
withDangerSigns signs measurements =
    { measurements | dangerSigns = wrapMeasurement (dangerSignsValueWith signs) }


{-| Run the function under test on an initial-phase nurse encounter with the
given measurements. Hemoglobin is left unset throughout, so malaria stays at
the plain (non-anemia) variant.
-}
diagnoseNurse : PrenatalMeasurements -> EverySet PrenatalDiagnosis
diagnoseNurse measurements =
    generatePrenatalDiagnosesForNurse (testAssembled measurements)


{-| Like `diagnoseNurse`, after one earlier nurse encounter, four weeks back,
holding the given diagnoses and measurements.
-}
diagnoseNurseAfter : List PrenatalDiagnosis -> PrenatalMeasurements -> PrenatalMeasurements -> EverySet PrenatalDiagnosis
diagnoseNurseAfter previousDiagnoses previousMeasurements measurements =
    let
        assembled =
            testAssembled measurements

        previousEncounter =
            { startDate = Date.add Date.Weeks -4 currentDate
            , diagnoses = EverySet.fromList previousDiagnoses
            , pastDiagnoses = EverySet.empty
            , measurements = previousMeasurements
            }
    in
    generatePrenatalDiagnosesForNurse
        { assembled | nursePreviousEncountersData = [ previousEncounter ] }


{-| The four lab-driven disease diagnoses under test, in their plain
initial-phase form.
-}
diseaseDiagnoses : List PrenatalDiagnosis
diseaseDiagnoses =
    [ DiagnosisHIVInitialPhase
    , DiagnosisSyphilisInitialPhase
    , DiagnosisMalariaInitialPhase
    , DiagnosisHepatitisBInitialPhase
    ]


generatePrenatalDiagnosesForNurseLabsTest : Test
generatePrenatalDiagnosesForNurseLabsTest =
    describe "generatePrenatalDiagnosesForNurse - lab-driven disease diagnoses (initial-phase nurse encounter, ANC Nurse sheet)"
        [ test "HIV Lab = Positive -> DiagnosisHIVInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTest TestPositive
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisHIVInitialPhase
                    |> Expect.equal True
        , test "Syphilis Lab = Positive -> DiagnosisSyphilisInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withSyphilisTest TestPositive
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisSyphilisInitialPhase
                    |> Expect.equal True
        , test "Malaria RDT = Positive -> DiagnosisMalariaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMalariaTest TestPositive
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal True
        , test "Hep B Lab = Positive -> DiagnosisHepatitisBInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHepatitisBTest TestPositive
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisHepatitisBInitialPhase
                    |> Expect.equal True
        , test "all four disease labs negative -> none of the four disease diagnoses present (ANC Nurse sheet negative controls)" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHIVTest TestNegative
                            |> withSyphilisTest TestNegative
                            |> withMalariaTest TestNegative
                            |> withHepatitisBTest TestNegative
                            |> diagnoseNurse
                in
                List.filter (\diagnosis -> EverySet.member diagnosis diagnoses) diseaseDiagnoses
                    |> Expect.equal []
        ]



-- GROUP 1 -- CHW ASSESSMENT
--
-- `generatePrenatalAssesmentForChw` collapses to: any danger sign present ->
-- HighRisk, otherwise Normal. Oracle: ANC CHW tab ("any danger sign present ->
-- refer"). Uses a regular CHW antenatal encounter (`ChwFirstEncounter`), whose
-- danger signs come from the `.signs` set of the danger-signs measurement.


generatePrenatalAssesmentForChwTest : Test
generatePrenatalAssesmentForChwTest =
    describe "generatePrenatalAssesmentForChw - CHW danger-sign assessment (ANC CHW tab)"
        [ test "no danger-signs measurement -> AssesmentNormalPregnancy" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> chwAssembled
                    |> generatePrenatalAssesmentForChw
                    |> Expect.equal AssesmentNormalPregnancy
        , test "danger sign present (VaginalBleeding) -> AssesmentHighRiskPregnancy" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withDangerSigns (EverySet.singleton VaginalBleeding)
                    |> chwAssembled
                    |> generatePrenatalAssesmentForChw
                    |> Expect.equal AssesmentHighRiskPregnancy
        ]



-- GROUP 2 -- ANEMIA (nurse)
--
-- Hb comes from `measurements.hemoglobinTest`. Oracle: WHO pregnancy / Labs
-- tab -- severe <7, moderate 7..<11, none >=11. Anemia only fires when malaria
-- is NOT positive (here malaria is left unset, so never positive).


generatePrenatalDiagnosesForNurseAnemiaTest : Test
generatePrenatalDiagnosesForNurseAnemiaTest =
    describe "generatePrenatalDiagnosesForNurse - anemia by hemoglobin count (no malaria; WHO Labs tab)"
        [ test "Hb 9 (7..<11), no malaria -> DiagnosisModerateAnemiaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHemoglobin 9
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisModerateAnemiaInitialPhase
                    |> Expect.equal True
        , test "Hb 6 (<7), no malaria, no anemia-complication danger signs -> DiagnosisSevereAnemiaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHemoglobin 6
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisSevereAnemiaInitialPhase
                    |> Expect.equal True
        , test "Hb 12 (>=11) -> neither moderate nor severe anemia present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHemoglobin 12
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisModerateAnemiaInitialPhase diagnoses
                , EverySet.member DiagnosisSevereAnemiaInitialPhase diagnoses
                )
                    |> Expect.equal ( False, False )
        ]



-- GROUP 3 -- MALARIA WITH ANEMIA (nurse)
--
-- Positive malaria RDT combined with an anemic Hb. Hb 7..<11 -> moderate
-- (MalariaWithAnemia); Hb <7 -> MalariaWithSevereAnemia. Plain anemia does
-- not fire because anemia requires malaria to be negative (expected).


generatePrenatalDiagnosesForNurseMalariaWithAnemiaTest : Test
generatePrenatalDiagnosesForNurseMalariaWithAnemiaTest =
    let
        -- RDT positive and Hb 9: malaria with mild to moderate anemia.
        currentMalariaWithAnemia =
            emptyPrenatalMeasurements
                |> withMalariaTest TestPositive
                |> withHemoglobin 9

        -- Every malaria diagnosis, so a second one firing alongside shows up.
        malariaVariants =
            EverySet.toList
                >> List.filter
                    (\diagnosis ->
                        List.member diagnosis
                            [ DiagnosisMalariaInitialPhase
                            , DiagnosisMalariaRecurrentPhase
                            , DiagnosisMalariaMedicatedContinuedInitialPhase
                            , DiagnosisMalariaMedicatedContinuedRecurrentPhase
                            , DiagnosisMalariaWithAnemiaInitialPhase
                            , DiagnosisMalariaWithAnemiaRecurrentPhase
                            , DiagnosisMalariaWithAnemiaMedicatedContinuedInitialPhase
                            , DiagnosisMalariaWithAnemiaMedicatedContinuedRecurrentPhase
                            , DiagnosisMalariaWithSevereAnemiaInitialPhase
                            , DiagnosisMalariaWithSevereAnemiaRecurrentPhase
                            ]
                    )
    in
    describe "generatePrenatalDiagnosesForNurse - malaria combined with anemia"
        [ test "malaria RDT positive + Hb 9 (7..<11) -> DiagnosisMalariaWithAnemiaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMalariaTest TestPositive
                    |> withHemoglobin 9
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaWithAnemiaInitialPhase
                    |> Expect.equal True
        , test "malaria RDT positive + Hb 6 (<7) -> DiagnosisMalariaWithSevereAnemiaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMalariaTest TestPositive
                    |> withHemoglobin 6
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaWithSevereAnemiaInitialPhase
                    |> Expect.equal True
        , test "after a treated malaria with severe anemia, Hb 9 -> the medicated-continued diagnosis only" <|
            \_ ->
                currentMalariaWithAnemia
                    |> diagnoseNurseAfter [ DiagnosisMalariaWithSevereAnemiaInitialPhase ] (withCoartem emptyPrenatalMeasurements)
                    |> malariaVariants
                    |> Expect.equal [ DiagnosisMalariaWithAnemiaMedicatedContinuedInitialPhase ]
        , test "after a treated malaria with severe anemia, Hb 9 at a recurrent phase -> the medicated-continued diagnosis only" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMalariaTestNonImmediate
                    |> withHemoglobinNonImmediate 9
                    |> diagnoseNurseAfter [ DiagnosisMalariaWithSevereAnemiaRecurrentPhase ] (withCoartem emptyPrenatalMeasurements)
                    |> malariaVariants
                    |> Expect.equal [ DiagnosisMalariaWithAnemiaMedicatedContinuedRecurrentPhase ]
        , test "after a treated malaria with anemia, Hb 9 -> the medicated-continued diagnosis only" <|
            \_ ->
                currentMalariaWithAnemia
                    |> diagnoseNurseAfter [ DiagnosisMalariaWithAnemiaInitialPhase ] (withCoartem emptyPrenatalMeasurements)
                    |> malariaVariants
                    |> Expect.equal [ DiagnosisMalariaWithAnemiaMedicatedContinuedInitialPhase ]
        , test "after an untreated malaria with severe anemia, Hb 9 -> a new episode" <|
            \_ ->
                currentMalariaWithAnemia
                    |> diagnoseNurseAfter [ DiagnosisMalariaWithSevereAnemiaInitialPhase ] emptyPrenatalMeasurements
                    |> malariaVariants
                    |> Expect.equal [ DiagnosisMalariaWithAnemiaInitialPhase ]
        , test "after a treated malaria, Hb 12 -> the medicated-continued diagnosis only" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMalariaTest TestPositive
                    |> withHemoglobin 12
                    |> diagnoseNurseAfter [ DiagnosisMalariaInitialPhase ] (withCoartem emptyPrenatalMeasurements)
                    |> malariaVariants
                    |> Expect.equal [ DiagnosisMalariaMedicatedContinuedInitialPhase ]
        ]



-- GROUP 4 -- MODERATE PRE-ECLAMPSIA (nurse)
--
-- `DiagnosisModeratePreeclampsiaInitialPhase` requires EGA in [20,37) AND high
-- blood pressure AND (high urine protein OR edema). FINDING-adjacent nuance:
-- the code's `highBloodPressureCondition dia sys = dia >= 110 || sys >= 160`
-- uses the SEVERE BP threshold (>=160/110), NOT the clinical >=140/90 starting
-- point at which pre-eclampsia screening normally begins. EGA is set to ~28
-- weeks so the result is insensitive to the [20,37) boundaries.


diagnoseNurse28Weeks : PrenatalMeasurements -> EverySet PrenatalDiagnosis
diagnoseNurse28Weeks measurements =
    generatePrenatalDiagnosesForNurse (testAssembled28Weeks measurements)


{-| Run the function under test at EGA ~16 weeks (< 20).
-}
diagnoseNurse16Weeks : PrenatalMeasurements -> EverySet PrenatalDiagnosis
diagnoseNurse16Weeks measurements =
    generatePrenatalDiagnosesForNurse (testAssembled16Weeks measurements)


{-| Run the function under test at EGA ~38 weeks (>= 37).
-}
diagnoseNurse38Weeks : PrenatalMeasurements -> EverySet PrenatalDiagnosis
diagnoseNurse38Weeks measurements =
    generatePrenatalDiagnosesForNurse (testAssembled38Weeks measurements)


generatePrenatalDiagnosesForNurseModeratePreeclampsiaTest : Test
generatePrenatalDiagnosesForNurseModeratePreeclampsiaTest =
    describe "generatePrenatalDiagnosesForNurse - moderate pre-eclampsia (EGA ~28 weeks)"
        [ test "BP 165/115 (>=160/110) + urine protein +1 -> DiagnosisModeratePreeclampsiaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withUrineProtein ProteinPlus1
                    |> diagnoseNurse28Weeks
                    |> EverySet.member DiagnosisModeratePreeclampsiaInitialPhase
                    |> Expect.equal True

        -- FINDING: marginal BP 145/95 is hypertensive by the clinical
        -- >=140/90 definition, but the code's "moderate pre-eclampsia" gate
        -- demands the SEVERE >=160/110 threshold, so no diagnosis fires here.
        , test "BP 145/95 (marginal, <160/110) + urine protein +1 -> DiagnosisModeratePreeclampsiaInitialPhase NOT present (severe BP threshold)" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 145 95
                    |> withUrineProtein ProteinPlus1
                    |> diagnoseNurse28Weeks
                    |> EverySet.member DiagnosisModeratePreeclampsiaInitialPhase
                    |> Expect.equal False
        ]



-- GROUP A -- RECURRENT-PHASE DISEASE DIAGNOSES (nurse)
--
-- KEY MECHANISM: every non-postpartum nurse encounter offers BOTH the
-- `*InitialPhase` and `*RecurrentPhase` variant of each disease in its
-- candidate list (`resolveLabResultsAndExaminationDiagnoses`). The Initial
-- variant requires the lab's result to be immediate
-- (`testedPositiveAt ... && immediateResult ...`); the Recurrent variant
-- matches a positive test WITHOUT that requirement, additionally gated on
-- `not (diagnosed the Initial variant)`. So a positive lab entered WITHOUT the
-- `PrerequisiteImmediateResult` prerequisite (here: `testPrerequisites =
-- Nothing`) fails Initial and lands on Recurrent on the SAME initial-phase
-- `NurseEncounter`.
--
-- Oracle = ANC Nurse tab: a positive disease lab produces that disease's
-- diagnosis. The disease-level mapping (HIV+ -> an HIV diagnosis) is the
-- oracle; that a NON-immediate result lands on the Recurrent (not Initial)
-- variant is the structural assertion.


generatePrenatalDiagnosesForNurseRecurrentLabsTest : Test
generatePrenatalDiagnosesForNurseRecurrentLabsTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent-phase disease diagnoses (positive lab WITHOUT immediate result)"
        [ test "HIV positive, non-immediate -> DiagnosisHIVRecurrentPhase present AND DiagnosisHIVInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHIVTestNonImmediate
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisHIVRecurrentPhase diagnoses
                , EverySet.member DiagnosisHIVInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "Syphilis positive, non-immediate -> DiagnosisSyphilisRecurrentPhase present AND DiagnosisSyphilisInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withSyphilisTestNonImmediate
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisSyphilisRecurrentPhase diagnoses
                , EverySet.member DiagnosisSyphilisInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "Malaria RDT positive, non-immediate -> DiagnosisMalariaRecurrentPhase present AND DiagnosisMalariaInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withMalariaTestNonImmediate
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisMalariaRecurrentPhase diagnoses
                , EverySet.member DiagnosisMalariaInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "Hep B positive, non-immediate -> DiagnosisHepatitisBRecurrentPhase present AND DiagnosisHepatitisBInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHepatitisBTestNonImmediate
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisHepatitisBRecurrentPhase diagnoses
                , EverySet.member DiagnosisHepatitisBInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        ]



-- GROUP B -- RECURRENT MODERATE PRE-ECLAMPSIA (nurse)
--
-- `moderatePreeclampsiaByMeasurementsRecurrentPhase` is
--   (highBloodPressure && highUrineProtein)
--     || ((repeatedTestForMarginalBloodPressure || firstReadingConfirmed)
--           && (edema || highUrineProtein)).
-- No hypertension was diagnosed earlier here, so the repeated reading decides.
-- Here the *initial* reading is normal (120/80, so `highBloodPressure` is
-- False and the Initial-phase variant does not fire), but the REPEATED reading
-- is marginal (`sysRepeated` 145 >= 140), so `repeatedTestForMarginalBloodPressure`
-- is True; combined with urine protein +1 this satisfies the recurrent
-- measurement condition. EGA ~28 weeks sits inside the [20,37) gate.
--
-- This fires on the plain initial-phase `NurseEncounter`: that encounter's
-- candidate list includes `DiagnosisModeratePreeclampsiaRecurrentPhase`, the
-- Initial variant does not fire (normal initial BP), there is no prior
-- diagnosis, and in `applyDiagnosesHierarchy` moderate-preeclampsia-recurrent
-- (rank 11) outranks the competing gestational-hypertension-after-recheck
-- (rank 1) that the marginal repeated BP also produces.


generatePrenatalDiagnosesForNurseModeratePreeclampsiaRecurrentTest : Test
generatePrenatalDiagnosesForNurseModeratePreeclampsiaRecurrentTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent moderate pre-eclampsia (EGA ~28 weeks)"
        [ test "repeated BP marginal (sysRepeated 145) + urine protein +1, normal initial BP -> DiagnosisModeratePreeclampsiaRecurrentPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 145 80
                    |> withUrineProtein ProteinPlus1
                    |> diagnoseNurse28Weeks
                    |> EverySet.member DiagnosisModeratePreeclampsiaRecurrentPhase
                    |> Expect.equal True
        ]



-- GROUP C -- RECURRENT-PHASE ANEMIA / MALARIA-WITH-ANEMIA (nurse)
--
-- Same mechanism as GROUP A: the hemoglobin (and malaria) result is entered
-- NON-immediately (`testPrerequisites = Nothing`). `resolveHemoglobinCount`
-- reads the count regardless, so the anemia condition still matches, but
-- `immediateResult .hemoglobinTest` is False, so the `*InitialPhase` matcher
-- fails and the diagnosis routes to the `*RecurrentPhase` variant.
--
-- Oracle = WHO Labs tab: severe Hb < 7, moderate 7..<11; combined with a
-- positive malaria RDT -> the malaria-with-(severe-)anemia diagnoses.


generatePrenatalDiagnosesForNurseAnemiaRecurrentTest : Test
generatePrenatalDiagnosesForNurseAnemiaRecurrentTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent-phase anemia / malaria-with-anemia (non-immediate labs)"
        [ test "Hb 9 (7..<11) non-immediate, no malaria -> DiagnosisModerateAnemiaRecurrentPhase present AND DiagnosisModerateAnemiaInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHemoglobinNonImmediate 9
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisModerateAnemiaRecurrentPhase diagnoses
                , EverySet.member DiagnosisModerateAnemiaInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "Hb 6 (<7) non-immediate, no malaria, no anemia-complication signs -> DiagnosisSevereAnemiaRecurrentPhase present AND DiagnosisSevereAnemiaInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHemoglobinNonImmediate 6
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisSevereAnemiaRecurrentPhase diagnoses
                , EverySet.member DiagnosisSevereAnemiaInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "malaria RDT positive + Hb 9 (7..<11), both non-immediate -> DiagnosisMalariaWithAnemiaRecurrentPhase present AND DiagnosisMalariaWithAnemiaInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withMalariaTestNonImmediate
                            |> withHemoglobinNonImmediate 9
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisMalariaWithAnemiaRecurrentPhase diagnoses
                , EverySet.member DiagnosisMalariaWithAnemiaInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "malaria RDT positive + Hb 6 (<7), both non-immediate -> DiagnosisMalariaWithSevereAnemiaRecurrentPhase present AND DiagnosisMalariaWithSevereAnemiaInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withMalariaTestNonImmediate
                            |> withHemoglobinNonImmediate 6
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisMalariaWithSevereAnemiaRecurrentPhase diagnoses
                , EverySet.member DiagnosisMalariaWithSevereAnemiaInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        ]



-- GROUP D -- RECURRENT-PHASE DIABETES / RHESUS (nurse, non-immediate labs)
--
-- Diabetes: `diabetesBySugarCount` reads `PrerequisiteFastFor12h` (here the
-- ONLY prerequisite, so the result is NON-immediate); a count > 126 satisfies
-- it. The `*InitialPhase` matcher gates on `immediateResult`, so it fails, and
-- the diagnosis routes to the recurrent variant. The EGA gate splits the
-- recurrent diabetes diagnosis: EGA <= 20 -> DiagnosisDiabetesRecurrentPhase;
-- EGA > 20 -> DiagnosisGestationalDiabetesRecurrentPhase. `diagnoseNurse` is at
-- EGA exactly 20 (<= 20), so the code produces DiagnosisDiabetesRecurrentPhase.
--
-- Rhesus: `rhesusNegativeDiagnosed` reads `.rhesus == RhesusNegative` directly;
-- non-immediate entry routes to DiagnosisRhesusNegativeRecurrentPhase.


generatePrenatalDiagnosesForNurseDiabetesRhesusRecurrentTest : Test
generatePrenatalDiagnosesForNurseDiabetesRhesusRecurrentTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent-phase diabetes / rhesus (non-immediate labs)"
        [ test "random blood sugar 200 (fasting, > 126) non-immediate, EGA <= 20 -> DiagnosisDiabetesRecurrentPhase present AND DiagnosisDiabetesInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withRandomBloodSugarNonImmediate 200
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisDiabetesRecurrentPhase diagnoses
                , EverySet.member DiagnosisDiabetesInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        , test "blood group / Rh test rhesus = RhesusNegative, non-immediate -> DiagnosisRhesusNegativeRecurrentPhase present AND DiagnosisRhesusNegativeInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withBloodGpRsNonImmediate RhesusNegative
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisRhesusNegativeRecurrentPhase diagnoses
                , EverySet.member DiagnosisRhesusNegativeInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        ]



-- GROUP E -- HYPERTENSION AFTER RECHECK (nurse)
--
-- A repeated marginal BP reading (`sysRepeated` 145 >= 140, normal initial
-- reading) with no proteinuria fires `repeatedTestForMarginalBloodPressure`,
-- which (without proteinuria/edema) yields hypertension-after-recheck rather
-- than recurrent pre-eclampsia. The EGA gate splits the two variants:
--   * EGA < 20  -> DiagnosisChronicHypertensionAfterRecheck
--   * EGA >= 20 -> DiagnosisGestationalHypertensionAfterRecheck
-- That EGA cutoff (chronicHypertensionByMeasurementsAfterRecheck uses
-- egaWeeks < 20; gestationalHypertensionByMeasurementsAfterRecheck uses
-- egaWeeks >= 20) is the ONLY thing distinguishing chronic from gestational
-- here -- no prior-encounter / medical-history data is needed.
--
-- These are the surviving (top) blood-pressure diagnosis after
-- `applyHypertensionlikeDiagnosesHierarchy`: with normal initial BP and no
-- proteinuria, no higher-ranked BP diagnosis competes.


generatePrenatalDiagnosesForNurseHypertensionRecheckTest : Test
generatePrenatalDiagnosesForNurseHypertensionRecheckTest =
    describe "generatePrenatalDiagnosesForNurse - hypertension after recheck (repeated marginal BP, no proteinuria)"
        [ test "EGA >= 20, repeated BP marginal (sysRepeated 145), normal initial BP, no proteinuria -> DiagnosisGestationalHypertensionAfterRecheck present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 145 80
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisGestationalHypertensionAfterRecheck
                    |> Expect.equal True
        , test "EGA < 20 (~16 weeks), repeated BP marginal (sysRepeated 145), normal initial BP, no proteinuria -> DiagnosisChronicHypertensionAfterRecheck present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 145 80
                    |> diagnoseNurse16Weeks
                    |> EverySet.member DiagnosisChronicHypertensionAfterRecheck
                    |> Expect.equal True
        ]



-- GROUP F -- SEVERE PRE-ECLAMPSIA RECURRENT (nurse, EGA < 37)
--
-- `severePreeclampsiaRecurrentPhase` =
--   (initial BP >=160/110 OR repeated BP >=160/110)
--     && highUrineProtein && severePreeclampsiaSigns.
-- The initial reading is normal (120/80) and the REPEATED reading is severe
-- (165/115 >= 160/110), so the recurrent (not initial) severe-BP branch fires;
-- combined with urine protein and a severe-preeclampsia core-physical-exam sign
-- (TPRightUpper in the abdomen) the diagnosis fires. EGA ~28 weeks (< 37) keeps
-- it off the EGA37+ emergency-referral variant.


generatePrenatalDiagnosesForNurseSeverePreeclampsiaRecurrentTest : Test
generatePrenatalDiagnosesForNurseSeverePreeclampsiaRecurrentTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent severe pre-eclampsia (EGA ~28 weeks, < 37)"
        [ test "repeated BP severe (165/115 >=160/110) + urine protein +1 + severe-preeclampsia sign, normal initial BP -> DiagnosisSeverePreeclampsiaRecurrentPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 165 115
                    |> withUrineProtein ProteinPlus1
                    |> withSeverePreeclampsiaSigns
                    |> diagnoseNurse28Weeks
                    |> EverySet.member DiagnosisSeverePreeclampsiaRecurrentPhase
                    |> Expect.equal True
        ]



-- GROUP G -- RECURRENT HIV DETECTABLE VIRAL LOAD (nurse)
--
-- `hivDetectableViralLoadDiagnosed` reads `.hivViralLoad` and fires when it is
-- >= 20 (a detectable viral load). Entered non-immediately
-- (`testPrerequisites = Nothing`), `immediateResult .hivPCRTest` is False, so
-- the `*InitialPhase` matcher fails and the diagnosis routes to the
-- `*RecurrentPhase` variant.


generatePrenatalDiagnosesForNurseHIVViralLoadRecurrentTest : Test
generatePrenatalDiagnosesForNurseHIVViralLoadRecurrentTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent HIV detectable viral load (non-immediate PCR)"
        [ test "HIV PCR viral load 1000 (>= 20, detectable), non-immediate -> DiagnosisHIVDetectableViralLoadRecurrentPhase present AND DiagnosisHIVDetectableViralLoadInitialPhase NOT present" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withHIVPCRNonImmediate 1000
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisHIVDetectableViralLoadRecurrentPhase diagnoses
                , EverySet.member DiagnosisHIVDetectableViralLoadInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        ]


{-| A viral load answered "undetectable" is under 20 copies, so it is saved
without a number. A number typed before stays on the form, so a mistaken Yes can
be undone, and a record that still holds one is not diagnosed from it.
-}
hivViralLoadUndetectableTest : Test
hivViralLoadUndetectableTest =
    let
        savedDetectable =
            hivPCRValueNonImmediate 5000

        valueAfter msgs =
            msgs
                |> List.foldl
                    (\msg model ->
                        update dummyDate SiteRwanda (toEntityUuid "encounter") emptyModelIndexedDb msg model
                            |> (\( updated, _, _ ) -> updated)
                    )
                    emptyModel
                |> .laboratoryData
                |> .hivPCRTestForm
                |> toHIVPCRTestValueWithDefault (Just savedDetectable)

        statusAndLoad value =
            ( value.hivViralLoadStatus, value.hivViralLoad )

        detectableDiagnosed value =
            { emptyPrenatalMeasurements | hivPCRTest = wrapMeasurement value }
                |> diagnoseNurse
                |> EverySet.member DiagnosisHIVDetectableViralLoadRecurrentPhase
    in
    describe "HIV PCR viral load answered undetectable"
        [ test "first visit: Yes on a saved detectable result saves no number" <|
            \_ ->
                valueAfter [ SetHIVViralLoadUndetectable True ]
                    |> Maybe.map statusAndLoad
                    |> Expect.equal (Just ( Just ViralLoadUndetectable, Nothing ))
        , test "first visit: Yes then No on a saved detectable result keeps its number" <|
            \_ ->
                valueAfter [ SetHIVViralLoadUndetectable True, SetHIVViralLoadUndetectable False ]
                    |> Maybe.map statusAndLoad
                    |> Expect.equal (Just ( Just ViralLoadDetectable, Just 5000 ))
        , test "first visit: a typed number survives a mistaken Yes" <|
            \_ ->
                valueAfter [ SetHIVViralLoad "300", SetHIVViralLoadUndetectable True, SetHIVViralLoadUndetectable False ]
                    |> Maybe.map statusAndLoad
                    |> Expect.equal (Just ( Just ViralLoadDetectable, Just 300 ))
        , test "lab results: a saved detectable result answered undetectable saves no number" <|
            \_ ->
                { emptyHIVPCRResultForm | hivViralLoadStatus = Just ViralLoadUndetectable }
                    |> toHIVPCRResultValueWithDefault (Just savedDetectable)
                    |> Maybe.map statusAndLoad
                    |> Expect.equal (Just ( Just ViralLoadUndetectable, Nothing ))
        , test "a record answered undetectable is not diagnosed from the number it holds" <|
            \_ ->
                ( detectableDiagnosed { savedDetectable | hivViralLoadStatus = Just ViralLoadUndetectable }
                , detectableDiagnosed savedDetectable
                )
                    |> Expect.equal ( False, True )
        ]


{-| The discordant-partnership diagnosis carries an Initial and a Recurrent
variant, and only the Recurrent one prescribes PrEP at the recurrent phase. The
variant has to follow the test that produced the match: the partner's own test
when the match came from there, and the patient's test when it came from the
partner signs recorded on it. A match from the partner's test also needs the
patient's own result, so that result must be known at the initial phase too -
run with an immediate result, or taken from the patient's history.
-}
generatePrenatalDiagnosesForNurseDiscordantPartnershipTest : Test
generatePrenatalDiagnosesForNurseDiscordantPartnershipTest =
    let
        discordantPartnershipPhases measurements =
            let
                diagnoses =
                    diagnoseNurse measurements
            in
            ( EverySet.member DiagnosisDiscordantPartnershipInitialPhase diagnoses
            , EverySet.member DiagnosisDiscordantPartnershipRecurrentPhase diagnoses
            )
    in
    describe "generatePrenatalDiagnosesForNurse - discordant partnership phase"
        [ test "partner test positive and immediate, patient HIV negative and immediate -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteRunToday immediateResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner test positive and NOT immediate, patient HIV negative and immediate -> Recurrent phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteRunToday deferredResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, True )
        , test "partner test positive and immediate, patient HIV negative and NOT immediate -> Recurrent phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday deferredResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteRunToday immediateResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, True )
        , test "partner test positive and immediate, patient HIV negative from history -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunPreviously Nothing
                    |> withPartnerHIVTestPositive TestNoteRunToday immediateResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner known to be HIV positive, patient HIV negative and immediate -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteKnownAsPositive Nothing
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner known to be HIV positive after a point of care test, patient HIV negative and immediate -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteKnownAsPositive immediateResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner known to be HIV positive after the test was sent to the lab, patient HIV negative and immediate -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteKnownAsPositive deferredResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner test positive from history, patient HIV negative and immediate -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestPositive TestNoteRunPreviously Nothing
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner signs on the patient's immediate HIV test, no partner test -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner signs on the patient's HIV test taken from history -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunPreviously Nothing
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        , test "partner signs on the patient's HIV test sent to the lab -> Recurrent phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday deferredResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, True )
        , test "partner test positive entered by a lab technician, the nurse has not answered the follow ups yet -> no diagnosis" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.singleton PrenatalHIVSignPendingInput)
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "partner test positive entered by a lab technician, nurse answers partner not on ARVs -> Recurrent phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.singleton NoPrenatalHIVSign)
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, True )
        , test "both tests sent to the lab, partner positive and patient negative entered there -> Recurrent phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunConfirmedByLabTech deferredResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.singleton NoPrenatalHIVSign)
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, True )
        , test "partner test positive entered by a lab technician, nurse answers partner on ARVs with a surpressed viral load -> no diagnosis" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.fromList [ PartnerTakingARV, PartnerSurpressedViralLoad ])
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "patient known as positive, partner signs of the replaced negative test still on it -> neither phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestKnownAsPositiveCarryingSigns
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "patient known as positive, partner test positive -> neither phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestKnownAsPositiveCarryingSigns
                    |> withPartnerHIVTestPositive TestNoteRunToday immediateResultPrerequisites
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "partner signs on the patient's HIV test, partner then tested negative -> neither phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTest TestNoteRunToday immediateResultPrerequisites (Just TestNegative) Nothing
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "partner signs on the patient's HIV test, partner test then sent to the lab -> neither phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTest TestNoteRunToday deferredResultPrerequisites Nothing Nothing
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "partner signs not on ARVs on the patient's HIV test, partner tested positive, on ARVs with a surpressed viral load -> neither phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTest TestNoteRunToday
                        immediateResultPrerequisites
                        (Just TestPositive)
                        (Just <| EverySet.fromList [ PartnerTakingARV, PartnerSurpressedViralLoad ])
                    |> discordantPartnershipPhases
                    |> Expect.equal ( False, False )
        , test "partner signs on the patient's HIV test, partner test not run for lack of reagents -> Initial phase" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTest TestNoteLackOfReagents Nothing Nothing Nothing
                    |> discordantPartnershipPhases
                    |> Expect.equal ( True, False )
        ]


{-| The partner's HIV result decides whether the nurse is asked for the
partner's status by hand: that question is drawn on the patient's own HIV test
form only while the result resolves to `TestIndeterminate`. A result a lab
technician entered carries its own execution note, and has to resolve like any
other, so the question the lab already answered is not asked again.
-}
resolvePartnerHIVTestResultTest : Test
resolvePartnerHIVTestResultTest =
    describe "resolvePartnerHIVTestResult"
        [ test "positive result entered by a lab technician -> TestPositive" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.singleton PrenatalHIVSignPendingInput)
                    |> resolvePartnerHIVTestResult
                    |> Expect.equal TestPositive
        , test "negative result entered by a lab technician -> TestNegative" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withPartnerHIVTestByLabTech TestNegative (EverySet.singleton PrenatalHIVSignPendingInput)
                    |> resolvePartnerHIVTestResult
                    |> Expect.equal TestNegative
        , test "positive result the nurse ran today -> TestPositive" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withPartnerHIVTestPositive TestNoteRunToday immediateResultPrerequisites
                    |> resolvePartnerHIVTestResult
                    |> Expect.equal TestPositive
        , test "no partner test -> TestIndeterminate" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> resolvePartnerHIVTestResult
                    |> Expect.equal TestIndeterminate
        ]


{-| The line the progress report shows for a discordant couple states what the
partner's ARV and viral load status is. A lab technician can enter the partner's
result but not those answers, so until the nurse answers them there is no status
to state.
-}
resolveDiscordantCoupleStatusTest : Test
resolveDiscordantCoupleStatusTest =
    describe "resolveDiscordantCoupleStatus"
        [ test "partner positive by a lab technician, follow ups not answered yet -> no status" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.singleton PrenatalHIVSignPendingInput)
                    |> resolveDiscordantCoupleStatus
                    |> Expect.equal Nothing
        , test "partner positive by a lab technician, nurse answers partner not on ARVs -> not taking ARVs" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.singleton NoPrenatalHIVSign)
                    |> resolveDiscordantCoupleStatus
                    |> Expect.equal (Just <| Translate.DiscordantCoupleStatus False False)
        , test "partner positive by a lab technician, nurse answers partner on ARVs and surpressed -> taking ARVs, surpressed" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTestByLabTech TestPositive (EverySet.fromList [ PartnerTakingARV, PartnerSurpressedViralLoad ])
                    |> resolveDiscordantCoupleStatus
                    |> Expect.equal (Just <| Translate.DiscordantCoupleStatus True True)
        , test "partner signs on the patient's own HIV test -> status from those signs" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> resolveDiscordantCoupleStatus
                    |> Expect.equal (Just <| Translate.DiscordantCoupleStatus False False)
        , test "partner signs on the patient's own HIV test, partner then tested negative -> no status" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestPartnerPositiveSigns TestNoteRunToday immediateResultPrerequisites
                    |> withPartnerHIVTest TestNoteRunToday immediateResultPrerequisites (Just TestNegative) Nothing
                    |> resolveDiscordantCoupleStatus
                    |> Expect.equal Nothing
        , test "no partner test and no partner signs -> no status" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                    |> resolveDiscordantCoupleStatus
                    |> Expect.equal Nothing
        ]


{-| The partner signs on the patient's own HIV test are asked only while the
partner has no test result. Once the partner is tested, the partner's test is
what the medication helper text and the HIV health education follow.
-}
partnerSignsAfterPartnerTestedTest : Test
partnerSignsAfterPartnerTestedTest =
    let
        medicationHelpers measurements =
            let
                assembled =
                    testAssembled measurements
            in
            resolveRequiredMedicationsSet English
                currentDate
                PrenatalEncounterPhaseInitial
                { assembled
                    | encounter =
                        { testEncounter | diagnoses = EverySet.singleton DiagnosisDiscordantPartnershipInitialPhase }
                }
                |> List.map (\( helper, _, _ ) -> helper)

        hivEducationTasks measurements =
            healthEducationFormInputsAndTasksForNurse English
                PrenatalEncounterPhaseInitial
                (\_ _ -> ())
                (testAssembled measurements)
                emptyHealthEducationForm
                |> Tuple.second
                |> List.length

        partnerOnARVsSurpressed =
            EverySet.fromList [ PartnerHIVPositive, PartnerTakingARV, PartnerSurpressedViralLoad ]
    in
    describe "partner signs on the patient's HIV test once the partner is tested"
        [ test "partner signs on ARVs, partner tested positive and not on ARVs -> helper for a partner not on ARVs" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegativeWithSigns TestNoteRunToday immediateResultPrerequisites partnerOnARVsSurpressed
                    |> withPartnerHIVTestPositive TestNoteRunToday immediateResultPrerequisites
                    |> medicationHelpers
                    |> Expect.equal [ Translate.MedicationDistributionHelperDiscordantPartnershipNoARVs ]
        , test "partner signs on ARVs, no partner test -> helper for a partner on ARVs" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegativeWithSigns TestNoteRunToday immediateResultPrerequisites partnerOnARVsSurpressed
                    |> medicationHelpers
                    |> Expect.equal [ Translate.MedicationDistributionHelperDiscordantPartnership ]
        , test "partner signs on ARVs and surpressed, partner tested negative -> partner testing education asked" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withHIVTestNegativeWithSigns TestNoteRunToday immediateResultPrerequisites partnerOnARVsSurpressed
                    |> withPartnerHIVTest TestNoteRunToday immediateResultPrerequisites (Just TestNegative) Nothing
                    |> hivEducationTasks
                    |> Expect.equal
                        (emptyPrenatalMeasurements
                            |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                            |> hivEducationTasks
                        )
        , test "partner signs on ARVs and surpressed, no partner test -> partner testing education not asked" <|
            \_ ->
                (emptyPrenatalMeasurements
                    |> withHIVTestNegativeWithSigns TestNoteRunToday immediateResultPrerequisites partnerOnARVsSurpressed
                    |> hivEducationTasks
                )
                    |> Expect.equal
                        ((emptyPrenatalMeasurements
                            |> withHIVTestNegative TestNoteRunToday immediateResultPrerequisites
                            |> hivEducationTasks
                         )
                            - 1
                        )
        ]



-- GROUP H -- EGA37+ RECURRENT PRE-ECLAMPSIA (nurse, EGA >= 37)
--
-- The same recurrent moderate / severe pre-eclampsia recipes as GROUP B / F,
-- but at EGA ~38 weeks (>= 37). At that EGA the recurrent pre-eclampsia
-- diagnoses are produced by `matchEmergencyReferralPrenatalDiagnosis` as the
-- `*EGA37Plus` emergency-referral variants instead.
--
--   * Moderate: repeated marginal BP (sysRepeated 145) + urine protein, normal
--     initial BP -> DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus.
--   * Severe: repeated severe BP (165/115) + urine protein + severe sign,
--     normal initial BP -> DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus.
--
-- The EGA37+ variants are the surviving (top) blood-pressure diagnosis after
-- `applyHypertensionlikeDiagnosesHierarchy` (ranks 31 / 41).


generatePrenatalDiagnosesForNurseEGA37PlusPreeclampsiaRecurrentTest : Test
generatePrenatalDiagnosesForNurseEGA37PlusPreeclampsiaRecurrentTest =
    describe "generatePrenatalDiagnosesForNurse - recurrent pre-eclampsia EGA37+ (EGA ~38 weeks, >= 37)"
        [ test "repeated BP marginal (sysRepeated 145) + urine protein +1, normal initial BP, EGA >= 37 -> DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 145 80
                    |> withUrineProtein ProteinPlus1
                    |> diagnoseNurse38Weeks
                    |> EverySet.member DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus
                    |> Expect.equal True
        , test "repeated BP severe (165/115 >=160/110) + urine protein +1 + severe-preeclampsia sign, normal initial BP, EGA >= 37 -> DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 165 115
                    |> withUrineProtein ProteinPlus1
                    |> withSeverePreeclampsiaSigns
                    |> diagnoseNurse38Weeks
                    |> EverySet.member DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus
                    |> Expect.equal True
        ]


suicideRiskDiagnosedBySignsTest : Test
suicideRiskDiagnosedBySignsTest =
    -- Oracle: the suicide-risk screening item (question 10). Any positive
    -- response (Option1/2/3) flags risk; Option0 (none) does not; an unanswered
    -- question 10 yields Nothing.
    let
        withQuestion10 option =
            Dict.fromList [ ( MentalHealthQuestion10, option ) ]
    in
    describe "suicideRiskDiagnosedBySigns"
        [ test "Q10 = Option0 (none) -> Just False" <|
            \_ -> suicideRiskDiagnosedBySigns (withQuestion10 MentalHealthQuestionOption0) |> Expect.equal (Just False)
        , test "Q10 = Option1 -> Just True" <|
            \_ -> suicideRiskDiagnosedBySigns (withQuestion10 MentalHealthQuestionOption1) |> Expect.equal (Just True)
        , test "Q10 = Option2 -> Just True" <|
            \_ -> suicideRiskDiagnosedBySigns (withQuestion10 MentalHealthQuestionOption2) |> Expect.equal (Just True)
        , test "Q10 = Option3 -> Just True" <|
            \_ -> suicideRiskDiagnosedBySigns (withQuestion10 MentalHealthQuestionOption3) |> Expect.equal (Just True)
        , test "no question 10 answered -> Nothing" <|
            \_ -> suicideRiskDiagnosedBySigns Dict.empty |> Expect.equal Nothing
        , test "only other questions answered (Q10 absent) -> Nothing" <|
            \_ -> suicideRiskDiagnosedBySigns (Dict.fromList [ ( MentalHealthQuestion1, MentalHealthQuestionOption3 ) ]) |> Expect.equal Nothing
        ]


{-| Abnormal vaginal discharge splits into three diagnoses by the two follow up
questions. Answering no to both is trichomonas or bacterial vaginosis; each
diagnosis then has a "continued" variant, chosen by whether the patient was
given that same diagnosis at an earlier nurse encounter. The plain variant
prescribes medication, the continued one refers to hospital.
-}
vaginalDischargeContinuedTest : Test
vaginalDischargeContinuedTest =
    let
        withVaginalDischarge questions measurements =
            { measurements
                | symptomReview =
                    wrapMeasurement
                        { symptoms = EverySet.singleton AbnormalVaginalDischarge
                        , symptomQuestions = questions
                        , flankPainSign = Nothing
                        }
            }

        -- No vaginal itching and no partner urethral discharge.
        bacterialVaginosis =
            withVaginalDischarge EverySet.empty

        gonorrhea =
            withVaginalDischarge (EverySet.singleton SymptomQuestionPartnerUrethralDischarge)

        diagnoseNurseAfterDiagnoses previousDiagnoses =
            diagnoseNurseAfter previousDiagnoses emptyPrenatalMeasurements
    in
    describe "generatePrenatalDiagnosesForNurse - abnormal vaginal discharge, continued variants"
        [ test "first episode -> the plain diagnosis" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> bacterialVaginosis
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisTrichomonasOrBacterialVaginosis
                    |> Expect.equal True
        , test "diagnosed at an earlier encounter -> the continued diagnosis" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> bacterialVaginosis
                    |> diagnoseNurseAfterDiagnoses [ DiagnosisTrichomonasOrBacterialVaginosis ]
                    |> EverySet.member DiagnosisTrichomonasOrBacterialVaginosisContinued
                    |> Expect.equal True
        , test "diagnosed at an earlier encounter -> the plain diagnosis is not given as well" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> bacterialVaginosis
                    |> diagnoseNurseAfterDiagnoses [ DiagnosisTrichomonasOrBacterialVaginosis ]
                    |> EverySet.member DiagnosisTrichomonasOrBacterialVaginosis
                    |> Expect.equal False
        , test "an earlier gonorrhea does not make a first episode continued" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> bacterialVaginosis
                    |> diagnoseNurseAfterDiagnoses [ DiagnosisGonorrhea ]
                    |> EverySet.member DiagnosisTrichomonasOrBacterialVaginosisContinued
                    |> Expect.equal False
        , test "an earlier gonorrhea leaves a first episode at the plain diagnosis" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> bacterialVaginosis
                    |> diagnoseNurseAfterDiagnoses [ DiagnosisGonorrhea ]
                    |> EverySet.member DiagnosisTrichomonasOrBacterialVaginosis
                    |> Expect.equal True
        , test "an earlier bacterial vaginosis does not make a first gonorrhea continued" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> gonorrhea
                    |> diagnoseNurseAfterDiagnoses [ DiagnosisTrichomonasOrBacterialVaginosis ]
                    |> EverySet.member DiagnosisGonorrheaContinued
                    |> Expect.equal False
        , test "gonorrhea diagnosed at an earlier encounter -> the continued diagnosis" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> gonorrhea
                    |> diagnoseNurseAfterDiagnoses [ DiagnosisGonorrhea ]
                    |> EverySet.member DiagnosisGonorrheaContinued
                    |> Expect.equal True
        ]



-- HISTORY OF AN OLDER ENCOUNTER
--
-- A lab result can be entered for an encounter after a later encounter of the
-- pregnancy has started, and the older encounter is then diagnosed again. Its
-- history is the encounters started on an earlier day. There is one encounter a
-- day, so another encounter of the same day is not part of it either.


{-| A prenatal encounter as stored in the database: its id, start date, type,
diagnoses, the diagnoses reported to it from late lab results, and the
measurements taken at it.
-}
type alias StoredEncounter =
    { id : String
    , startDate : NominalDate
    , encounterType : PrenatalEncounterType
    , diagnoses : List PrenatalDiagnosis
    , pastDiagnoses : List PrenatalDiagnosis
    , measurements : PrenatalMeasurements
    }


storedNurseEncounter : String -> NominalDate -> List PrenatalDiagnosis -> PrenatalMeasurements -> StoredEncounter
storedNurseEncounter id startDate diagnoses measurements =
    { id = id
    , startDate = startDate
    , encounterType = NurseEncounter
    , diagnoses = diagnoses
    , pastDiagnoses = []
    , measurements = measurements
    }


{-| Assemble the encounter with the given id from a database holding the given
encounters of one pregnancy -- the way the pages and the assessment run after
a save build their data. EGA is fixed at ~20 weeks, as for `testAssembled`.
-}
assembledFromDb : String -> List StoredEncounter -> Maybe AssembledData
assembledFromDb encounterId storedEncounters =
    let
        encounters =
            List.map
                (\stored ->
                    ( toEntityUuid stored.id
                    , { testEncounter
                        | startDate = stored.startDate
                        , encounterType = stored.encounterType
                        , diagnoses = EverySet.fromList stored.diagnoses
                        , pastDiagnoses = EverySet.fromList stored.pastDiagnoses
                      }
                    )
                )
                storedEncounters

        db =
            { emptyModelIndexedDb
                | prenatalEncounters = Dict.fromList <| List.map (Tuple.mapSecond RemoteData.Success) encounters
                , prenatalEncountersByParticipant =
                    Dict.singleton testEncounter.participant (RemoteData.Success <| Dict.fromList encounters)
                , prenatalMeasurements =
                    Dict.fromList <|
                        List.map (\stored -> ( toEntityUuid stored.id, RemoteData.Success stored.measurements )) storedEncounters
                , individualParticipants = Dict.singleton testEncounter.participant (RemoteData.Success testParticipant)
                , people = Dict.singleton testParticipant.person (RemoteData.Success testPerson)
            }
    in
    generateAssembledData (toEntityUuid encounterId) db
        |> RemoteData.toMaybe
        |> Maybe.map (\assembled -> { assembled | globalLmpDate = Just lmpDate })


historyBeforeEncounterTest : Test
historyBeforeEncounterTest =
    let
        withSymptom symptom measurements =
            { measurements
                | symptomReview =
                    wrapMeasurement
                        { symptoms = EverySet.singleton symptom
                        , symptomQuestions = EverySet.empty
                        , flankPainSign = Nothing
                        }
            }

        weekAgo =
            Date.add Date.Weeks -1 currentDate

        weekLater =
            Date.add Date.Weeks 1 currentDate

        diagnosesOf encounterId storedEncounters =
            assembledFromDb encounterId storedEncounters
                |> Maybe.map (generatePrenatalDiagnosesForNurse >> EverySet.toList)

        hasDiagnosis diagnosis encounterId storedEncounters =
            diagnosesOf encounterId storedEncounters
                |> Maybe.map (List.member diagnosis)

        diagnosesAmong candidates encounterId storedEncounters =
            diagnosesOf encounterId storedEncounters
                |> Maybe.map (List.filter (\diagnosis -> List.member diagnosis candidates))

        pelvicPain =
            withSymptom PelvicPain emptyPrenatalMeasurements

        nauseaAndVomiting =
            withSymptom NauseaAndVomiting emptyPrenatalMeasurements
    in
    describe "generatePrenatalDiagnosesForNurse - history of an older encounter"
        [ test "pelvic pain at a LATER encounter does not make the older encounter's pelvic pain continued" <|
            \_ ->
                hasDiagnosis DiagnosisPelvicPainContinued
                    "older"
                    [ storedNurseEncounter "older" currentDate [] pelvicPain
                    , storedNurseEncounter "later" weekLater [] pelvicPain
                    ]
                    |> Expect.equal (Just False)
        , test "nausea and vomiting at a LATER encounter does not send the older encounter to hospital" <|
            \_ ->
                diagnosesAmong [ DiagnosisHyperemesisGravidumBySymptoms, DiagnosisSevereVomitingBySymptoms ]
                    "older"
                    [ storedNurseEncounter "older" currentDate [] nauseaAndVomiting
                    , storedNurseEncounter "later" weekLater [] nauseaAndVomiting
                    ]
                    |> Expect.equal (Just [])
        , test "malaria treated at a LATER encounter does not make the older encounter's malaria medicated-continued" <|
            \_ ->
                diagnosesAmong
                    [ DiagnosisMalariaInitialPhase
                    , DiagnosisMalariaMedicatedContinuedInitialPhase
                    , DiagnosisMalariaMedicatedContinuedRecurrentPhase
                    ]
                    "older"
                    [ storedNurseEncounter "older" currentDate [] (withMalariaTest TestPositive emptyPrenatalMeasurements)
                    , storedNurseEncounter "later" weekLater [ DiagnosisMalariaInitialPhase ] (withCoartem emptyPrenatalMeasurements)
                    ]
                    |> Expect.equal (Just [ DiagnosisMalariaInitialPhase ])
        , test "pelvic pain at an EARLIER encounter makes the pelvic pain continued" <|
            \_ ->
                hasDiagnosis DiagnosisPelvicPainContinued
                    "current"
                    [ storedNurseEncounter "earlier" weekAgo [] pelvicPain
                    , storedNurseEncounter "current" currentDate [] pelvicPain
                    ]
                    |> Expect.equal (Just True)
        , test "pelvic pain at another encounter of the SAME day does not make the pelvic pain continued" <|
            \_ ->
                hasDiagnosis DiagnosisPelvicPainContinued
                    "current"
                    [ storedNurseEncounter "same-day" currentDate [] pelvicPain
                    , storedNurseEncounter "current" currentDate [] pelvicPain
                    ]
                    |> Expect.equal (Just False)
        , test "only CHW encounters started on an earlier day are in the history" <|
            \_ ->
                let
                    storedChwEncounter id startDate encounterType =
                        { id = id
                        , startDate = startDate
                        , encounterType = encounterType
                        , diagnoses = []
                        , pastDiagnoses = []
                        , measurements = emptyPrenatalMeasurements
                        }
                in
                assembledFromDb "current"
                    [ storedChwEncounter "chw-earlier" weekAgo ChwFirstEncounter
                    , storedChwEncounter "chw-same-day" currentDate ChwSecondEncounter
                    , storedNurseEncounter "current" currentDate [] emptyPrenatalMeasurements
                    , storedChwEncounter "chw-later" weekLater ChwThirdPlusEncounter
                    ]
                    |> Maybe.map (.chwPreviousMeasurementsWithDates >> List.map (\( date, encounterType, _ ) -> ( date, encounterType )))
                    |> Expect.equal (Just [ ( weekAgo, ChwFirstEncounter ) ])
        ]



-- BLOOD SMEAR AS THE MALARIA DIAGNOSIS
--
-- When the rapid test cannot be run, a blood smear is taken instead and read
-- at the lab; issue #631 introduced it as "a different way to diagnose
-- malaria". Whoever reads the smear, the smear result is the diagnosis.
--
-- Two people can record that result, and they leave DIFFERENT execution notes.
-- A nurse entering it keeps the nurse's reason for not running the RDT; a lab
-- technician confirming the run replaces the note with
-- `TestNoteRunConfirmedByLabTech` (`toMalariaResultValue`). Neither of them
-- writes a `testResult`, because the form shows the smear input instead.


{-| A malaria test the nurse did not run as an RDT, with a blood smear read in
its place — under the execution note the given reader leaves behind.
-}
malariaTestValueWithBloodSmear : TestExecutionNote -> BloodSmearResult -> MalariaTestValue
malariaTestValueWithBloodSmear executionNote bloodSmearResult =
    { executionNote = executionNote
    , executionDate = Just dummyDate
    , testPrerequisites = immediateResultPrerequisites
    , testResult = Nothing
    , bloodSmearResult = bloodSmearResult
    , bloodSmearOrdered = True
    }


{-| A blood smear that also carries a rapid test result, the way a client that
does not know about the smear order writes one.
-}
withBloodSmearAndRapidTestResult : TestExecutionNote -> BloodSmearResult -> TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withBloodSmearAndRapidTestResult executionNote bloodSmearResult testResult measurements =
    let
        value =
            malariaTestValueWithBloodSmear executionNote bloodSmearResult
    in
    { measurements | malariaTest = wrapMeasurement { value | testResult = Just testResult } }


{-| The same record as written before `bloodSmearOrdered` existed: the smear
result is all that says a smear was taken.
-}
withLegacyBloodSmearAndRapidTestResult : TestExecutionNote -> BloodSmearResult -> TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withLegacyBloodSmearAndRapidTestResult executionNote bloodSmearResult testResult measurements =
    let
        value =
            malariaTestValueWithBloodSmear executionNote bloodSmearResult
    in
    { measurements
        | malariaTest =
            wrapMeasurement { value | testResult = Just testResult, bloodSmearOrdered = False }
    }


withBloodSmear : TestExecutionNote -> BloodSmearResult -> PrenatalMeasurements -> PrenatalMeasurements
withBloodSmear executionNote bloodSmearResult measurements =
    { measurements
        | malariaTest = wrapMeasurement (malariaTestValueWithBloodSmear executionNote bloodSmearResult)
    }


generatePrenatalDiagnosesForNurseBloodSmearTest : Test
generatePrenatalDiagnosesForNurseBloodSmearTest =
    describe "generatePrenatalDiagnosesForNurse - malaria read from a blood smear"
        [ test "smear + under the nurse's reason -> DiagnosisMalariaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withBloodSmear TestNoteLackOfReagents BloodSmearPlus
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal True
        , test "smear + under the lab technician's confirmed-run note -> DiagnosisMalariaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withBloodSmear TestNoteRunConfirmedByLabTech BloodSmearPlus
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal True
        , test "smear +++ under the lab technician's confirmed-run note -> DiagnosisMalariaInitialPhase present" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withBloodSmear TestNoteRunConfirmedByLabTech BloodSmearPlusPlusPlus
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal True
        , test "smear negative under the lab technician's confirmed-run note -> DiagnosisMalariaInitialPhase absent" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withBloodSmear TestNoteRunConfirmedByLabTech BloodSmearNegative
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal False
        , test "a smear still awaited by the lab diagnoses nothing" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withBloodSmear TestNoteLackOfReagents BloodSmearPendingInput
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal False
        , -- A record that ordered a smear did not run the rapid test, so a
          -- rapid test result on it is one nobody entered for it. An older
          -- client that still writes one must not diagnose through it.
          test "a positive rapid test result on a record that ordered a smear diagnoses nothing" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withBloodSmearAndRapidTestResult TestNoteRunConfirmedByLabTech BloodSmearNegative TestPositive
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal False
        , -- Same record, written before the order was recorded: the smear
          -- result is the only thing that says a smear was taken.
          test "a positive rapid test result on a legacy smear record diagnoses nothing" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withLegacyBloodSmearAndRapidTestResult TestNoteRunConfirmedByLabTech BloodSmearNegative TestPositive
                    |> diagnoseNurse
                    |> EverySet.member DiagnosisMalariaInitialPhase
                    |> Expect.equal False
        , test "smear + read by the lab technician, with Hb 9, is malaria WITH anemia - not anemia alone" <|
            \_ ->
                let
                    diagnoses =
                        emptyPrenatalMeasurements
                            |> withBloodSmear TestNoteRunConfirmedByLabTech BloodSmearPlus
                            |> withHemoglobin 9
                            |> diagnoseNurse
                in
                ( EverySet.member DiagnosisMalariaWithAnemiaInitialPhase diagnoses
                , EverySet.member DiagnosisModerateAnemiaInitialPhase diagnoses
                )
                    |> Expect.equal ( True, False )
        ]


reportedBloodSugarNotPerformedTest : Test
reportedBloodSugarNotPerformedTest =
    let
        urineGlucosePlus2 measurements =
            withUrineDipstickAt ( 14, 0 ) (Just Protein0) measurements
                |> (\withDipstick ->
                        { withDipstick
                            | urineDipstickTest =
                                Maybe.map (Tuple.mapSecond (\m -> { m | value = (\v -> { v | glucose = Just GlucosePlus2 }) m.value }))
                                    withDipstick.urineDipstickTest
                        }
                   )

        bloodSugarNotPerformedFromLabHistory measurements =
            withBloodSugarAt ( 14, 0 ) (Just laterVisitId) Nothing measurements
                |> (\withSugar ->
                        { withSugar
                            | randomBloodSugarTest =
                                Maybe.map (Tuple.mapSecond (\m -> { m | value = (\v -> { v | executionNote = TestNoteLackOfReagents }) m.value }))
                                    withSugar.randomBloodSugarTest
                        }
                   )
    in
    describe "a test reported from lab history as not performed"
        [ test "a blood group test holding a rhesus negative value gives no rhesus negative on the earlier visit" <|
            \_ ->
                { emptyPrenatalMeasurements
                    | bloodGpRsTest =
                        TestFixtures.wrapMeasurement (dayAtEga ( 14, 0 ))
                            { executionNote = TestNoteLackOfReagents
                            , executionDate = Nothing
                            , testPrerequisites = Nothing
                            , bloodGroup = Nothing
                            , rhesus = Just RhesusNegative
                            , originatingEncounter = Just laterVisitId
                            }
                }
                    |> nurseVisitAt ( 14, 0 ) [] []
                    |> generatePrenatalDiagnosesFromOwnResults
                    |> EverySet.toList
                    |> List.any (\diagnosis -> List.member diagnosis [ DiagnosisRhesusNegativeInitialPhase, DiagnosisRhesusNegativeRecurrentPhase ])
                    |> Expect.equal False
        , test "a blood sugar leaves urine glucose to decide diabetes on the earlier visit" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> bloodSugarNotPerformedFromLabHistory
                    |> urineGlucosePlus2
                    |> nurseVisitAt ( 14, 0 ) [] []
                    |> generatePrenatalDiagnosesFromOwnResults
                    |> EverySet.toList
                    |> List.any (\diagnosis -> List.member diagnosis diabetesDiagnoses)
                    |> Expect.equal True
        ]


all : Test
all =
    describe "Prenatal Activity tests"
        [ measurementOutOfRangeTest
        , bmiToPrePregnancyClassificationTest
        , zscoreToPrePregnancyClassificationTest
        , resolveGWGClassificationForHealthyStartTest
        , resolveGWGClassificationSincePreviousVisitTest
        , resolveGWGClassificationTest
        , resolveGWGBaselineWeightTest
        , generatePrenatalDiagnosesForNurseLabsTest
        , generatePrenatalDiagnosesForNurseRecurrentLabsTest
        , generatePrenatalAssesmentForChwTest
        , generatePrenatalDiagnosesForNurseAnemiaTest
        , generatePrenatalDiagnosesForNurseMalariaWithAnemiaTest
        , generatePrenatalDiagnosesForNurseBloodSmearTest
        , generatePrenatalDiagnosesForNurseModeratePreeclampsiaTest
        , generatePrenatalDiagnosesForNurseModeratePreeclampsiaRecurrentTest
        , generatePrenatalDiagnosesForNurseAnemiaRecurrentTest
        , generatePrenatalDiagnosesForNurseDiabetesRhesusRecurrentTest
        , generatePrenatalDiagnosesForNurseHypertensionRecheckTest
        , generatePrenatalDiagnosesForNurseSeverePreeclampsiaRecurrentTest
        , generatePrenatalDiagnosesForNurseHIVViralLoadRecurrentTest
        , hivViralLoadUndetectableTest
        , generatePrenatalDiagnosesForNurseDiscordantPartnershipTest
        , resolvePartnerHIVTestResultTest
        , resolveDiscordantCoupleStatusTest
        , partnerSignsAfterPartnerTestedTest
        , generatePrenatalDiagnosesForNurseEGA37PlusPreeclampsiaRecurrentTest
        , suicideRiskDiagnosedBySignsTest
        , vaginalDischargeContinuedTest
        , historyBeforeEncounterTest
        , repeatedTapOnSavedTest
        , labTechPendingSignsTest
        , withdrawnPartnerHIVTestTest
        , diagnosisKnownAnyOfTest
        , obstetricHistoryFirstPregnancyTest
        , nextVisitTaskTest
        , lateLabResultSameDayTest
        , lateLabResultHypertensionTest
        , lateLabResultDiabetesTest
        , lateLabResultModeratePreeclampsiaTest
        , lateLabResultHyperemesisTest
        , lateLabResultAddsNothingTest
        , lateLabResultPreeclampsiaRiskTest
        , lateLabResultLabTechAndHistoryTest
        , lateUrineProteinSeverePreeclampsiaTest
        , preeclampsiaRiskAfterTheVisitTest
        , gestationalHypertensionAndPreeclampsiaRiskTest
        , knownHypertensionModeratePreeclampsiaTest
        , knownHypertensionRecordedRecheckTest
        , ultrasoundFormTest
        , preeclampsiaRiskSevereAt37PlusTest
        , preeclampsiaRiskModerateAt37PlusTest
        , preeclampsiaRiskEclampsiaTest
        , preeclampsiaRiskLabResultsAt37PlusTest
        , preeclampsiaRiskBefore37Test
        , preeclampsiaRiskHypertensionAt37PlusTest
        , preeclampsiaRiskReferralUnchangedTest
        , tetanusDoseFallingDueTodayTest
        , medicationAtFollowUpVisitTest
        , calciumAtFollowUpVisitTest
        , mmsAtFollowUpVisitTest
        , fefolIronFolateAtFollowUpVisitTest
        , mebendazoleInMedicationAtFollowUpVisitTest
        , mebendazoleQuestionInTreatmentReviewTest
        , mebendazoleNotInNextStepsWhenGivenInMedicationTest
        , noMedicationWhenEverySupplementGivenTest
        , nextStepsAfterMedicationAtFollowUpVisitTest
        , firstNurseVisitUnchangedTest
        , mebendazoleNotInMedicationWhenGivenFromNextStepsTodayTest
        , mebendazoleInMedicationUntilGivenOrReceivedTest
        , mebendazoleQuestionWhileNotGivenOrReceivedTest
        , ironFolicAcidAnswerDoesNotStopFefolIronFolateTest
        , chwReferralToHealthCentreTest
        , nurseReferralToFacilitiesTest
        , reportedDiabetesPreeclampsiaRiskTest
        , reportedDiabetesKnownAtLaterVisitTest
        , reportedDiabetesKnownAtReportingVisitTest
        , secondLabHistoryResultTest
        , reportedBloodSugarNotPerformedTest
        , outsideCareReopenedPageTest
        , mentalHealthReferralTest
        ]


{-| Next ANC Visit shows a date computed from the pregnancy's EGA, and only
saves that date. A pregnancy with no LMP has none, so the task must not be
asked: it could never be completed, and the visit could never be ended.

CHW visits 2 and 3 have no Pregnancy Dating activity, so an undated
pregnancy stays undated there.

-}
nextVisitTaskTest : Test
nextVisitTaskTest =
    let
        withEncounterType encounterType assembled =
            let
                encounter =
                    assembled.encounter
            in
            { assembled | encounter = { encounter | encounterType = encounterType } }

        undated assembled =
            { assembled | globalLmpDate = Nothing }

        asksNextVisit assembled =
            resolveNextStepsTasks currentDate assembled
                |> List.member NextStepsNextVisit

        -- The CHW's other Next Steps tasks on a visit without danger signs.
        withAppointmentAndFollowUp measurements =
            { measurements
                | appointmentConfirmation = wrapMeasurement { date = Date.add Date.Weeks 4 currentDate }
                , followUp =
                    wrapMeasurement
                        { options = EverySet.singleton OneDay
                        , resolutionDate = Nothing
                        , assesment = AssesmentNormalPregnancy
                        }
            }

        nextStepsCompleted assembled =
            activityCompleted currentDate SiteRwanda EverySet.empty assembled Backend.PrenatalActivity.Model.NextSteps
    in
    describe "Next Steps › Next ANC Visit"
        [ test "CHW visit 2 on an undated pregnancy does not ask for it" <|
            \_ ->
                testAssembled emptyPrenatalMeasurements
                    |> withEncounterType ChwSecondEncounter
                    |> undated
                    |> asksNextVisit
                    |> Expect.equal False
        , test "CHW visit 3 on an undated pregnancy does not ask for it" <|
            \_ ->
                testAssembled emptyPrenatalMeasurements
                    |> withEncounterType ChwThirdPlusEncounter
                    |> undated
                    |> asksNextVisit
                    |> Expect.equal False
        , test "a nurse visit on an undated pregnancy does not ask for it" <|
            \_ ->
                testAssembled emptyPrenatalMeasurements
                    |> undated
                    |> asksNextVisit
                    |> Expect.equal False
        , test "CHW visit 2 on an undated pregnancy completes Next Steps once its other tasks are saved" <|
            \_ ->
                testAssembled (withAppointmentAndFollowUp emptyPrenatalMeasurements)
                    |> withEncounterType ChwSecondEncounter
                    |> undated
                    |> nextStepsCompleted
                    |> Expect.equal True
        , test "CHW visit 2 on a dated pregnancy still needs Next ANC Visit to complete Next Steps" <|
            \_ ->
                testAssembled (withAppointmentAndFollowUp emptyPrenatalMeasurements)
                    |> withEncounterType ChwSecondEncounter
                    |> nextStepsCompleted
                    |> Expect.equal False
        , test "CHW visit 2 on a dated pregnancy asks for it" <|
            \_ ->
                testAssembled emptyPrenatalMeasurements
                    |> withEncounterType ChwSecondEncounter
                    |> asksNextVisit
                    |> Expect.equal True
        , test "a nurse visit on a dated pregnancy asks for it" <|
            \_ ->
                testAssembled emptyPrenatalMeasurements
                    |> asksNextVisit
                    |> Expect.equal True
        ]


{-| Nothing was checked on this encounter, so a mistyped height, weight, MUAC or
fundal height saved without a word. Each is named on a warning now, and nothing
is saved until it is entered again.

A height measured at an earlier encounter is carried over and its input is not
drawn, so it is not asked about: there would be nothing on screen to correct.

-}
measurementOutOfRangeTest : Test
measurementOutOfRangeTest =
    let
        person =
            toEntityUuid "person"

        preSaveNutrition site carriedOverHeight height weight muac =
            let
                data =
                    emptyModel.examinationData

                form =
                    data.nutritionAssessmentForm

                model =
                    { emptyModel
                        | examinationData =
                            { data
                                | nutritionAssessmentForm =
                                    { form | height = height, weight = weight, muac = muac }
                            }
                    }

                ( updatedModel, _, appMsgs ) =
                    update (Date.fromCalendarDate 2026 Time.Jul 28)
                        site
                        (toEntityUuid "encounter")
                        emptyModelIndexedDb
                        (PreSaveNutritionAssessment person Nothing carriedOverHeight Nothing Nothing)
                        model
            in
            -- What the warning names, and whether anything was saved.
            ( updatedModel.warningPopupState, not <| List.isEmpty appMsgs )

        preSaveObstetrical palpable fundalHeight =
            let
                data =
                    emptyModel.examinationData

                form =
                    data.obstetricalExamForm

                model =
                    { emptyModel
                        | examinationData =
                            { data
                                | obstetricalExamForm =
                                    { form | fundalPalpable = palpable, fundalHeight = fundalHeight }
                            }
                    }

                ( updatedModel, _, appMsgs ) =
                    update (Date.fromCalendarDate 2026 Time.Jul 28)
                        SiteRwanda
                        (toEntityUuid "encounter")
                        emptyModelIndexedDb
                        (PreSaveObstetricalExam person Nothing Nothing)
                        model
            in
            ( updatedModel.warningPopupState, not <| List.isEmpty appMsgs )

        named measurements =
            Just (WarningPopupMeasurementOutOfRange measurements)
    in
    describe "the ANC save gate"
        [ test "a height of 1050 cm is named and saves nothing" <|
            \_ ->
                preSaveNutrition SiteRwanda Nothing (Just 1050) Nothing Nothing
                    |> Expect.equal ( named [ MeasurementHeight ], False )
        , test "a weight of 850 kg is named and saves nothing" <|
            \_ ->
                preSaveNutrition SiteRwanda Nothing Nothing (Just 850) Nothing
                    |> Expect.equal ( named [ MeasurementWeight ], False )
        , test "a MUAC of 125, being millimetres, is named and saves nothing" <|
            \_ ->
                preSaveNutrition SiteRwanda Nothing Nothing Nothing (Just 125)
                    |> Expect.equal ( named [ MeasurementMuac ], False )
        , test "Burundi holds MUAC in centimetres too, so 12.5 is within range there" <|
            \_ ->
                preSaveNutrition SiteBurundi Nothing Nothing Nothing (Just 12.5)
                    |> Expect.equal ( Nothing, True )
        , test "every one that is wrong is named, not just the first" <|
            \_ ->
                preSaveNutrition SiteRwanda Nothing (Just 1050) (Just 850) (Just 125)
                    |> Expect.equal
                        ( named [ MeasurementHeight, MeasurementWeight, MeasurementMuac ], False )
        , test "a height carried over from an earlier encounter is not asked about" <|
            \_ ->
                preSaveNutrition SiteRwanda (Just 165) (Just 1050) Nothing Nothing
                    |> Expect.equal ( Nothing, True )
        , test "measurements within range save with no warning" <|
            \_ ->
                preSaveNutrition SiteRwanda Nothing (Just 165) (Just 65) (Just 25)
                    |> Expect.equal ( Nothing, True )
        , test "a fundal height of 120 cm is named and saves nothing" <|
            \_ ->
                preSaveObstetrical (Just True) (Just 120)
                    |> Expect.equal ( named [ MeasurementFundalHeight ], False )
        , test "a fundal height within range saves with no warning" <|
            \_ ->
                preSaveObstetrical (Just True) (Just 30)
                    |> Expect.equal ( Nothing, True )
        , test "nothing is asked when the uterus cannot be felt" <|
            \_ ->
                preSaveObstetrical (Just False) (Just 120)
                    |> Expect.equal ( Nothing, True )
        ]


{-| A lab technician leaves the partner's ARV questions pending for the nurse.
Saving the visit's task keeps them pending only while the result is unchanged.
-}
labTechPendingSignsTest : Test
labTechPendingSignsTest =
    let
        pending =
            Just (EverySet.singleton PrenatalHIVSignPendingInput)

        savedByLabTech =
            { executionNote = TestNoteRunConfirmedByLabTech
            , executionDate = Just dummyDate
            , testPrerequisites = deferredResultPrerequisites
            , testResult = Just TestPositive
            , hivSigns = pending
            }

        savedSigns form =
            toPartnerHIVTestValueWithDefault (Just savedByLabTech) form
                |> Maybe.andThen .hivSigns
    in
    describe "partner HIV test saved again after a lab technician's result"
        [ test "unchanged, the questions stay pending" <|
            \_ ->
                savedSigns emptyPartnerHIVTestForm
                    |> Expect.equal pending
        , test "changed to Negative, no questions are left pending" <|
            \_ ->
                emptyPartnerHIVTestForm
                    |> testResultUpdatePartnerHIVTest (Just TestNegative)
                    |> savedSigns
                    |> Expect.equal (Just (EverySet.singleton NoPrenatalHIVSign))
        , test "a known positive partner saved without signs is asked about ARVs" <|
            \_ ->
                Just { savedByLabTech | executionNote = TestNoteKnownAsPositive, testResult = Nothing, hivSigns = Nothing }
                    |> partnerHIVTestFormWithDefault emptyPartnerHIVTestForm
                    |> .partnerTakingARV
                    |> Expect.equal Nothing
        ]


{-| A saved partner HIV test is reopened and changed to "will not be performed
today". Nothing about the withdrawn result may stay on the record, since HIV
health education leaves out partner testing when the record says the partner is
on ARVs with a suppressed viral load.

The nurse's taps go through the Laboratory activity's own `update`, on a page
holding the saved measurements. A Save resolves the form with the saved value,
and a reopened page starts from an empty form.

-}
withdrawnPartnerHIVTestTest : Test
withdrawnPartnerHIVTestTest =
    let
        encounterId =
            toEntityUuid "encounter"

        -- The saved partner tests.
        partnerPositive hivSigns =
            { executionNote = TestNoteRunToday
            , executionDate = Just dummyDate
            , testPrerequisites = immediateResultPrerequisites
            , testResult = Just TestPositive
            , hivSigns = hivSigns
            }

        onARVsSuppressed =
            partnerPositive (Just (EverySet.fromList [ PartnerTakingARV, PartnerSurpressedViralLoad ]))

        onARVsNotSuppressed =
            partnerPositive (Just (EverySet.singleton PartnerTakingARV))

        notOnARVs =
            partnerPositive (Just (EverySet.singleton NoPrenatalHIVSign))

        pendingAfterLabTech =
            { onARVsSuppressed
                | executionNote = TestNoteRunConfirmedByLabTech
                , testPrerequisites = deferredResultPrerequisites
                , hivSigns = Just (EverySet.singleton PrenatalHIVSignPendingInput)
            }

        savedWithoutSigns =
            partnerPositive Nothing

        -- The page.
        womanNegative =
            withHIVTestNegative TestNoteRunToday immediateResultPrerequisites emptyPrenatalMeasurements

        withPartner value measurements =
            { measurements | partnerHIVTest = wrapMeasurement value }

        dataAfter measurements taps =
            let
                db =
                    { emptyModelIndexedDb
                        | prenatalMeasurements = Dict.singleton encounterId (RemoteData.Success measurements)
                    }
            in
            List.foldl
                (\msg model ->
                    update dummyDate SiteRwanda encounterId db msg model
                        |> (\( updated, _, _ ) -> updated)
                )
                emptyModel
                taps
                |> .laboratoryData

        partnerFormAfter saved taps =
            partnerHIVTestFormWithDefault
                (dataAfter (withPartner saved womanNegative) taps).partnerHIVTestForm
                (Just saved)

        partnerSavedAfter saved taps =
            toPartnerHIVTestValueWithDefault
                (Just saved)
                (dataAfter (withPartner saved womanNegative) taps).partnerHIVTestForm

        -- The nurse's taps.
        willBePerformed =
            SetPartnerHIVTestFormBoolInput
                (\value ->
                    testPerformedUpdatePartnerHIVTest
                        (if value then
                            ( Just TestNoteRunToday, Just dummyDate )

                         else
                            ( Nothing, Nothing )
                        )
                        value
                )

        withdraw reason =
            [ willBePerformed False, SetPartnerHIVTestExecutionNote reason ]

        immediateResult =
            SetPartnerHIVTestFormBoolInput
                (\value form ->
                    testResultUpdatePartnerHIVTest Nothing
                        { form | immediateResult = Just value, testResultDirty = True }
                )

        performedPositive =
            [ willBePerformed True, immediateResult True, SetPartnerHIVTestResult "positive" ]

        answerTakingARV =
            SetPartnerHIVTestFormBoolInput
                (\value form ->
                    { form
                        | partnerTakingARV = Just value
                        , partnerTakingARVDirty = True
                        , partnerSurpressedViralLoad = Nothing
                        , partnerSurpressedViralLoadDirty = True
                    }
                )

        -- What the nurse sees, and what is on the record.
        answers form =
            ( form.partnerTakingARV, form.partnerSurpressedViralLoad )

        readBack value =
            partnerHIVTestFormWithDefault emptyPartnerHIVTestForm (Just value)

        signsHeld value =
            Maybe.map
                (\signs ->
                    List.filter (\sign -> EverySet.member sign signs)
                        [ PartnerSurpressedViralLoad, PartnerTakingARV, PrenatalHIVSignPendingInput ]
                )
                value.hivSigns
                |> Maybe.withDefault []

        initialConfig =
            let
                config =
                    emptyContentAndTasksLaboratoryUniversalTestInitialConfig NoOp
            in
            { config
                | setHIVTestFormBoolInputMsg = SetHIVTestFormBoolInput
                , setPartnerHIVTestFormBoolInputMsg = SetPartnerHIVTestFormBoolInput
            }

        performedConfig =
            emptyContentAndTasksForPerformedLaboratoryUniversalTestConfig NoOp

        drawPartnerForm form =
            let
                ( html, _, _ ) =
                    viewPartnerHIVTestForm English dummyDate initialConfig performedConfig form
            in
            div [] [ html ]

        drawWomanForm form =
            let
                ( html, _, _ ) =
                    viewHIVTestUniversalForm English dummyDate initialConfig performedConfig TestIndeterminate form
            in
            div [] [ html ]

        -- No, on the drawn "Will this test be performed today" question.
        tapWillNotBePerformed html =
            Query.fromHtml html
                |> Query.find [ class "test-performed" ]
                |> Query.findAll [ tag "label" ]
                |> Query.index 1
                |> Event.simulate Event.click
                |> Event.toResult

        askedWithNoAnswer inputClass form =
            drawPartnerForm form
                |> Query.fromHtml
                |> Query.find [ class inputClass ]
                |> Query.hasNot [ class "checked" ]

        educationInputs phase measurements =
            healthEducationFormInputsAndTasksForNurse English
                phase
                (\_ _ -> ())
                (testAssembled measurements)
                emptyHealthEducationForm
                |> Tuple.first
                |> div []
                |> Query.fromHtml

        asksSaferSexAndPartnerTesting =
            Expect.all
                [ Query.has [ class "safer-sex-hiv" ]
                , Query.has [ class "partner-testing" ]
                ]

        asksSaferSexOnly =
            Expect.all
                [ Query.has [ class "safer-sex-hiv" ]
                , Query.hasNot [ class "partner-testing" ]
                ]

        expectSaved expectation =
            Maybe.map expectation
                >> Maybe.withDefault (Expect.fail "Nothing was saved")

        withdrawnTests ( label, saved ) =
            describe ("saved as positive, " ++ label)
                [ test "the result is removed" <|
                    \_ ->
                        partnerSavedAfter saved (withdraw TestNoteNotPresent)
                            |> Maybe.map (\value -> ( value.executionNote, value.testResult ))
                            |> Expect.equal (Just ( TestNoteNotPresent, Nothing ))
                , test "no ARV or viral load sign is left on the record" <|
                    \_ ->
                        partnerSavedAfter saved (withdraw TestNoteNotPresent)
                            |> Maybe.map signsHeld
                            |> Expect.equal (Just [])
                , test "both questions read back as not answered, rather than as No" <|
                    \_ ->
                        partnerSavedAfter saved (withdraw TestNoteNotPresent)
                            |> Maybe.map (readBack >> answers)
                            |> Expect.equal (Just ( Nothing, Nothing ))
                , test "health education asks about both safer sex and partner testing" <|
                    \_ ->
                        partnerSavedAfter saved (withdraw TestNoteNotPresent)
                            |> expectSaved
                                (\value ->
                                    withPartner value womanNegative
                                        |> educationInputs PrenatalEncounterPhaseInitial
                                        |> asksSaferSexAndPartnerTesting
                                )
                ]
    in
    describe "a saved partner HIV test changed to \"will not be performed today\""
        [ describe "changing it removes the result and both answers about the partner's ARVs and viral load" <|
            List.map withdrawnTests
                [ ( "on ARVs with a suppressed viral load", onARVsSuppressed )
                , ( "on ARVs, viral load not suppressed", onARVsNotSuppressed )
                , ( "not on ARVs", notOnARVs )
                , ( "entered by a lab technician, questions pending", pendingAfterLabTech )
                , ( "without signs", savedWithoutSigns )
                ]
        , test "the answers are removed whichever reason is given" <|
            \_ ->
                [ TestNoteBrokenEquipment
                , TestNoteLackOfOtherSupplies
                , TestNoteLackOfReagents
                , TestNoteNoEquipment
                , TestNoteNotIndicated
                , TestNoteNotPresent
                ]
                    |> List.filter
                        (\reason ->
                            (partnerSavedAfter onARVsSuppressed (withdraw reason)
                                |> Maybe.map signsHeld
                            )
                                /= Just []
                        )
                    |> Expect.equal []
        , test "the No tapped on the drawn form clears both answers" <|
            \_ ->
                case tapWillNotBePerformed (drawPartnerForm (partnerFormAfter onARVsSuppressed [])) of
                    Err error ->
                        Expect.fail error

                    Ok msg ->
                        partnerFormAfter onARVsSuppressed [ msg ]
                            |> (\form -> ( form.testPerformed, form.testResult, answers form ))
                            |> Expect.equal ( Just False, Nothing, ( Nothing, Nothing ) )
        , test "HIV test sent to the lab: Lab Results health education asks about both safer sex and partner testing" <|
            \_ ->
                partnerSavedAfter onARVsSuppressed (withdraw TestNoteNotPresent)
                    |> expectSaved
                        (\value ->
                            emptyPrenatalMeasurements
                                |> withHIVTestNegative TestNoteRunConfirmedByLabTech deferredResultPrerequisites
                                |> withPartner value
                                |> educationInputs PrenatalEncounterPhaseRecurrent
                                |> asksSaferSexAndPartnerTesting
                        )
        , describe "changed back to performed and positive, the questions are asked again with no answer selected"
            [ test "changed back before saving: ARVs" <|
                \_ ->
                    partnerFormAfter onARVsSuppressed (withdraw TestNoteNotPresent ++ performedPositive)
                        |> askedWithNoAnswer "partner-taking-arv"
            , test "changed back before saving: viral load, after Yes to ARVs" <|
                \_ ->
                    partnerFormAfter onARVsSuppressed
                        (withdraw TestNoteNotPresent ++ performedPositive ++ [ answerTakingARV True ])
                        |> askedWithNoAnswer "partner-surpressed-viral-load"
            , test "changed back as soon as it was withdrawn, no answer is carried over" <|
                \_ ->
                    partnerFormAfter onARVsSuppressed [ willBePerformed False, willBePerformed True ]
                        |> answers
                        |> Expect.equal ( Nothing, Nothing )
            , test "withdrawn and saved, then reopened: ARVs" <|
                \_ ->
                    partnerSavedAfter onARVsSuppressed (withdraw TestNoteNotPresent)
                        |> expectSaved
                            (\value ->
                                partnerFormAfter value performedPositive
                                    |> askedWithNoAnswer "partner-taking-arv"
                            )
            , test "withdrawn and saved, then reopened: viral load, after Yes to ARVs" <|
                \_ ->
                    partnerSavedAfter onARVsSuppressed (withdraw TestNoteNotPresent)
                        |> expectSaved
                            (\value ->
                                partnerFormAfter value (performedPositive ++ [ answerTakingARV True ])
                                    |> askedWithNoAnswer "partner-surpressed-viral-load"
                            )
            ]
        , describe "a partner test that stays positive, on ARVs with a suppressed viral load"
            [ test "saved again unchanged, keeps its result and answers" <|
                \_ ->
                    partnerSavedAfter onARVsSuppressed []
                        |> Maybe.map (readBack >> (\form -> ( form.testResult, answers form )))
                        |> Expect.equal (Just ( Just TestPositive, ( Just True, Just True ) ))
            , test "health education asks about safer sex only" <|
                \_ ->
                    partnerSavedAfter onARVsSuppressed []
                        |> expectSaved
                            (\value ->
                                withPartner value womanNegative
                                    |> educationInputs PrenatalEncounterPhaseInitial
                                    |> asksSaferSexOnly
                            )
            ]
        , describe "the woman's own HIV test behaves as today"
            [ test "changed to \"will not be performed today\", its result and signs are removed" <|
                \_ ->
                    let
                        saved =
                            hivTestValueWith TestNegative
                                |> (\value ->
                                        { value | hivSigns = Just (EverySet.fromList [ PartnerHIVPositive, PartnerTakingARV, PartnerSurpressedViralLoad ]) }
                                   )

                        measurements =
                            { emptyPrenatalMeasurements | hivTest = wrapMeasurement saved }
                    in
                    case tapWillNotBePerformed (drawWomanForm (hivTestUniversalFormWithDefault (dataAfter measurements []).hivTestForm (Just saved))) of
                        Err error ->
                            Expect.fail error

                        Ok msg ->
                            (dataAfter measurements [ msg, SetHIVTestExecutionNote TestNoteNotIndicated ]).hivTestForm
                                |> toHIVTestValueUniversalWithDefault (Just saved)
                                |> Maybe.map (\value -> ( value.executionNote, value.testResult, signsHeld value ))
                                |> Expect.equal (Just ( TestNoteNotIndicated, Nothing, [] ))
            , test "withdrawing the partner's test leaves her form untouched" <|
                \_ ->
                    (dataAfter (withPartner onARVsSuppressed womanNegative) (withdraw TestNoteNotPresent)).hivTestForm
                        |> Expect.equal emptyModel.laboratoryData.hivTestForm
            ]
        ]


{-| "Known as positive" fires on every tap, including one that repeats the
answer shown. On a test loaded from the record the form in the model is still
empty, so the update acts on the form as displayed; otherwise a repeated No
would clear a saved test.
-}
repeatedTapOnSavedTest : Test
repeatedTapOnSavedTest =
    let
        encounterId =
            toEntityUuid "encounter"

        savedHIVTest =
            hivTestValueWith TestNegative

        savedPartnerHIVTest =
            partnerHIVTestValuePositive TestNoteRunToday immediateResultPrerequisites

        savedHepatitisBTest =
            hepatitisBTestValueWith TestNegative

        db =
            { emptyModelIndexedDb
                | prenatalMeasurements =
                    Dict.singleton encounterId
                        (RemoteData.Success
                            { emptyPrenatalMeasurements
                                | hivTest = wrapMeasurement savedHIVTest
                                , partnerHIVTest = wrapMeasurement savedPartnerHIVTest
                                , hepatitisBTest = wrapMeasurement savedHepatitisBTest
                            }
                        )
            }

        dataAfter msg =
            update dummyDate SiteRwanda encounterId db msg emptyModel
                |> (\( model, _, _ ) -> model.laboratoryData)

        noteAndResult value =
            ( value.executionNote, value.testResult )
    in
    describe "a repeated tap on known as positive, on a test loaded from the record"
        [ test "HIV test: No keeps the saved run and result" <|
            \_ ->
                (dataAfter (SetHIVTestFormBoolInput knownAsPositiveUpdateHIVTest False)).hivTestForm
                    |> toHIVTestValueUniversalWithDefault (Just savedHIVTest)
                    |> Maybe.map noteAndResult
                    |> Expect.equal (Just ( TestNoteRunToday, Just TestNegative ))
        , test "HIV test: Yes still replaces the run" <|
            \_ ->
                (dataAfter (SetHIVTestFormBoolInput knownAsPositiveUpdateHIVTest True)).hivTestForm
                    |> toHIVTestValueUniversalWithDefault (Just savedHIVTest)
                    |> Maybe.map noteAndResult
                    |> Expect.equal (Just ( TestNoteKnownAsPositive, Nothing ))
        , test "partner HIV test: No keeps the saved run and result" <|
            \_ ->
                (dataAfter (SetPartnerHIVTestFormBoolInput knownAsPositiveUpdatePartnerHIVTest False)).partnerHIVTestForm
                    |> toPartnerHIVTestValueWithDefault (Just savedPartnerHIVTest)
                    |> Maybe.map noteAndResult
                    |> Expect.equal (Just ( TestNoteRunToday, Just TestPositive ))
        , test "hepatitis B test: No keeps the saved run and result" <|
            \_ ->
                (dataAfter (SetHepatitisBTestFormBoolInput knownAsPositiveUpdate False)).hepatitisBTestForm
                    |> toHepatitisBTestValueWithDefault (Just savedHepatitisBTest)
                    |> Maybe.map noteAndResult
                    |> Expect.equal (Just ( TestNoteRunToday, Just TestNegative ))
        ]



-- WHAT THE ENCOUNTER A LATE LAB RESULT REPORTS TO ALREADY KNOWS
--
-- A lab result entered for an older encounter from a later one reports the
-- diagnosis it adds back to the later encounter, unless that encounter already
-- knows it. The older encounter's history cannot hold a diagnosis made at a
-- visit after it, so the question is asked of the later encounter.


diagnosisKnownAnyOfTest : Test
diagnosisKnownAnyOfTest =
    let
        weekAgo =
            Date.add Date.Weeks -1 currentDate

        weekLater =
            Date.add Date.Weeks 1 currentDate

        rhesusNegative =
            [ DiagnosisRhesusNegativeInitialPhase, DiagnosisRhesusNegativeRecurrentPhase ]

        older =
            storedNurseEncounter "older" weekAgo [] emptyPrenatalMeasurements

        rhesusAtMiddle =
            storedNurseEncounter "middle" currentDate [ DiagnosisRhesusNegativeRecurrentPhase ] emptyPrenatalMeasurements

        current =
            storedNurseEncounter "current" weekLater [] emptyPrenatalMeasurements

        known diagnoses encounterId storedEncounters =
            assembledFromDb encounterId storedEncounters
                |> Maybe.map (diagnosisKnownAnyOf diagnoses)
    in
    describe "diagnosisKnownAnyOf - what the encounter a late lab result reports to already knows"
        [ test "a diagnosis made at a visit between the older encounter and the current one is known to the current one" <|
            \_ ->
                known rhesusNegative "current" [ older, rhesusAtMiddle, current ]
                    |> Expect.equal (Just True)
        , test "the older encounter's own history cannot see that visit, which is why the current one is asked" <|
            \_ ->
                assembledFromDb "older" [ older, rhesusAtMiddle, current ]
                    |> Maybe.map (diagnosedPreviouslyAnyOf rhesusNegative)
                    |> Expect.equal (Just False)
        , test "a diagnosis reported to a visit between the older encounter and the current one is known to the current one" <|
            \_ ->
                known rhesusNegative "current" [ older, { rhesusAtMiddle | diagnoses = [], pastDiagnoses = [ DiagnosisRhesusNegativeRecurrentPhase ] }, current ]
                    |> Expect.equal (Just True)
        , test "a diagnosis made at the current encounter itself is known" <|
            \_ ->
                known rhesusNegative "current" [ older, { current | diagnoses = [ DiagnosisRhesusNegativeRecurrentPhase ] } ]
                    |> Expect.equal (Just True)
        , test "a diagnosis reported to the current encounter by an earlier late result is known" <|
            \_ ->
                known diabetesDiagnoses "current" [ older, { current | pastDiagnoses = [ DiagnosisDiabetesRecurrentPhase ] } ]
                    |> Expect.equal (Just True)
        , test "a diagnosis made nowhere in the pregnancy is not known" <|
            \_ ->
                known rhesusNegative "current" [ older, current ]
                    |> Expect.equal (Just False)
        ]


{-| Step 1 corrected to a first pregnancy leaves the step 2 answers on the
encounter. They describe deliveries that never happened, so no reader counts them.
-}
obstetricHistoryFirstPregnancyTest : Test
obstetricHistoryFirstPregnancyTest =
    let
        firstPregnancy =
            { currentlyPregnant = True
            , termPregnancy = 0
            , preTermPregnancy = 0
            , stillbirthsAtTerm = 0
            , stillbirthsPreTerm = 0
            , abortions = 0
            , liveChildren = 0
            }

        secondPregnancy =
            { firstPregnancy | termPregnancy = 1, liveChildren = 1 }

        step2With signs period =
            { cSections = 0
            , cSectionReason = Nothing
            , previousDelivery = EverySet.singleton NoPreviousDeliverySign
            , previousDeliveryPeriod = EverySet.singleton period
            , signs = EverySet.fromList signs
            }

        withHistory step1 step2 =
            { emptyPrenatalMeasurements
                | obstetricHistory = wrapMeasurement step1
                , obstetricHistoryStep2 = wrapMeasurement step2
            }

        previousPreeclampsia =
            step2With [ ObstetricHistoryPreeclampsiaPreviousPregnancy ] Neither

        moreThan10Years =
            step2With [ NoObstetricHistoryStep2Sign ] MoreThan10Years

        convulsions =
            step2With [ ObstetricHistoryConvulsionsPreviousDelivery ] Neither

        highRisk =
            EverySet.member DiagnosisHighRiskOfPreeclampsiaInitialPhase

        moderateRisk =
            EverySet.member DiagnosisModerateRiskOfPreeclampsia

        convulsionsAlert measurements =
            generateHighRiskAlertData English measurements HighRiskConvulsionsPreviousDelivery
    in
    describe "obstetric history step 2 on a first pregnancy"
        [ test "previous preeclampsia gives high risk when step 1 records an earlier pregnancy" <|
            \_ ->
                diagnoseNurse (withHistory secondPregnancy previousPreeclampsia)
                    |> highRisk
                    |> Expect.equal True
        , test "previous preeclampsia gives no high risk when step 1 says first pregnancy" <|
            \_ ->
                diagnoseNurse (withHistory firstPregnancy previousPreeclampsia)
                    |> highRisk
                    |> Expect.equal False
        , test "the latest step 1 decides: a first pregnancy at the current visit drops step 2 saved at an earlier one" <|
            \_ ->
                diagnoseNurseAfter []
                    (withHistory secondPregnancy previousPreeclampsia)
                    { emptyPrenatalMeasurements | obstetricHistory = wrapMeasurement firstPregnancy }
                    |> highRisk
                    |> Expect.equal False
        , test "a first pregnancy recorded at an earlier visit is read the same way at a later one" <|
            \_ ->
                diagnoseNurseAfter [] (withHistory firstPregnancy previousPreeclampsia) emptyPrenatalMeasurements
                    |> highRisk
                    |> Expect.equal False
        , test "more than 10 years since delivery gives moderate risk when step 1 records an earlier pregnancy" <|
            \_ ->
                diagnoseNurse (withHistory secondPregnancy moreThan10Years)
                    |> moderateRisk
                    |> Expect.equal True
        , test "more than 10 years since delivery gives no moderate risk when step 1 says first pregnancy" <|
            \_ ->
                diagnoseNurse (withHistory firstPregnancy moreThan10Years)
                    |> moderateRisk
                    |> Expect.equal False
        , test "convulsions at a previous delivery raise the high-risk alert when step 1 records an earlier pregnancy" <|
            \_ ->
                convulsionsAlert (withHistory secondPregnancy convulsions)
                    |> Expect.notEqual Nothing
        , test "convulsions at a previous delivery raise no high-risk alert when step 1 says first pregnancy" <|
            \_ ->
                convulsionsAlert (withHistory firstPregnancy convulsions)
                    |> Expect.equal Nothing
        , test "the skip rule is gravida 01 and para 0000 for every combination of counts" <|
            \_ ->
                let
                    counts =
                        [ 0, 1, 2, 10 ]

                    values =
                        List.concatMap
                            (\currentlyPregnant ->
                                List.concatMap
                                    (\term ->
                                        List.concatMap
                                            (\preTerm ->
                                                List.concatMap
                                                    (\atTerm ->
                                                        List.concatMap
                                                            (\stillPreTerm ->
                                                                List.concatMap
                                                                    (\abortions ->
                                                                        List.map
                                                                            (\liveChildren ->
                                                                                { currentlyPregnant = currentlyPregnant
                                                                                , termPregnancy = term
                                                                                , preTermPregnancy = preTerm
                                                                                , stillbirthsAtTerm = atTerm
                                                                                , stillbirthsPreTerm = stillPreTerm
                                                                                , abortions = abortions
                                                                                , liveChildren = liveChildren
                                                                                }
                                                                            )
                                                                            counts
                                                                    )
                                                                    counts
                                                            )
                                                            counts
                                                    )
                                                    counts
                                            )
                                            counts
                                    )
                                    counts
                            )
                            [ True, False ]
                in
                values
                    |> List.filter
                        (\value ->
                            skipObstetricHistorySecondStep (Just value)
                                /= (generateGravida value == "01" && generatePara value == "0000")
                        )
                    |> Expect.equal []
        ]



-- LATE LAB RESULTS: DIAGNOSES FOLLOW THE VISIT'S PREGNANCY WEEK
--
-- A nurse visit sends a test to the lab; its result is entered on a later
-- day, from the encounter's Lab results page (Case Management), by a lab
-- technician, or from a later visit's lab history. Every time a result is
-- saved, the app reassesses the whole encounter with
-- `generatePrenatalDiagnosesForNurse <the visit's assembled data>`
-- and stores the outcome; the diagnoses it adds over the stored set decide
-- the emergency-referral warning and the recurrent Next Steps.
--
-- Oracle (issue "Expected behaviour"): every week-dependent line is graded
-- at the pregnancy week of the VISIT (`assembled.encounter.startDate`), never
-- at the week of the day the result is entered. The week lines are:
--   * chronic (< 20) vs gestational (>= 20) hypertension;
--   * diabetes (<= 20) vs gestational diabetes (> 20);
--   * moderate preeclampsia [20, 37) vs its emergency EGA37+ variant;
--   * hyperemesis gravidum (< 20) vs severe vomiting (>= 20);
--   * the emergency lines at 22 and 37 weeks;
--   * the preeclampsia risk diagnoses, offered from week 12.
--
-- Each scenario is built the way the app builds it: the visit's measurements
-- are first assessed on the visit day (the set the nurse's device stores when
-- the encounter is completed), then the result is entered into the pending
-- test, the visit-day set is stored on the encounter, the encounter is
-- closed on the visit day, and the encounter is assessed again after the
-- entry. Ages are written as (weeks, days) of EGA on the visit day.


{-| The visit day of every late-result scenario.
-}
visitDay : NominalDate
visitDay =
    currentDate


{-| The LMP that puts `visitDay` at the given EGA (weeks, days).
-}
lmpForVisitAt : ( Int, Int ) -> NominalDate
lmpForVisitAt ( weeks, days ) =
    Date.add Date.Days -(weeks * 7 + days) visitDay


{-| A nurse encounter started on `visitDay` at the given EGA, after the given
earlier nurse visits, with the given diagnoses stored on it.
-}
visitAssembled : ( Int, Int ) -> List PreviousEncounterData -> EverySet PrenatalDiagnosis -> PrenatalMeasurements -> AssembledData
visitAssembled ega previousEncounters storedDiagnoses measurements =
    let
        base =
            testAssembled measurements

        encounter =
            base.encounter
    in
    { base
        | encounter = { encounter | startDate = visitDay, diagnoses = storedDiagnoses }
        , globalLmpDate = Just (lmpForVisitAt ega)
        , nursePreviousEncountersData = previousEncounters
    }


{-| `visit` is the visit's assembled data with the visit-day diagnoses stored
on it; `saved` is the encounter after the result is entered, with the
reassessed diagnoses stored on it, the state the Lab Results page reads.
-}
type alias LateResult =
    { visitDayDiagnoses : EverySet PrenatalDiagnosis
    , afterEntry : EverySet PrenatalDiagnosis
    , visit : AssembledData
    , saved : AssembledData
    }


{-| A visit at `ega`, after `previousEncounters`, with `visitMeasurements`
recorded (the lab test still pending). `enterResult` fills in the pending
result, and the encounter is reassessed with the visit-day diagnoses stored on
it. The days-later argument names when the result is entered; the assessment
reads no entry date.
-}
enterResultLaterAfter : List PreviousEncounterData -> ( Int, Int ) -> Int -> (PrenatalMeasurements -> PrenatalMeasurements) -> PrenatalMeasurements -> LateResult
enterResultLaterAfter previousEncounters ega _ enterResult visitMeasurements =
    let
        stored =
            generatePrenatalDiagnosesForNurse
                (visitAssembled ega previousEncounters EverySet.empty visitMeasurements)

        assembled =
            visitAssembled ega previousEncounters stored (enterResult visitMeasurements)

        encounter =
            assembled.encounter

        reassessed =
            { assembled | encounter = { encounter | endDate = Just visitDay } }

        afterEntry =
            generatePrenatalDiagnosesForNurse reassessed

        reassessedEncounter =
            reassessed.encounter
    in
    { visitDayDiagnoses = stored
    , afterEntry = afterEntry
    , visit = visitAssembled ega previousEncounters stored visitMeasurements
    , saved = { reassessed | encounter = { reassessedEncounter | diagnoses = afterEntry } }
    }


{-| `enterResultLaterAfter` for a first visit.
-}
enterResultLater : ( Int, Int ) -> Int -> (PrenatalMeasurements -> PrenatalMeasurements) -> PrenatalMeasurements -> LateResult
enterResultLater =
    enterResultLaterAfter []


{-| The diagnoses the late result added over the stored visit-day set: the
ones that bring up the emergency-referral warning and recurrent Next Steps.
-}
addedByLateResult : LateResult -> List PrenatalDiagnosis
addedByLateResult result =
    EverySet.diff result.afterEntry result.visitDayDiagnoses
        |> EverySet.toList


{-| Membership of each given diagnosis in a diagnosis set.
-}
membership : List PrenatalDiagnosis -> EverySet PrenatalDiagnosis -> List ( PrenatalDiagnosis, Bool )
membership diagnoses set =
    List.map (\diagnosis -> ( diagnosis, EverySet.member diagnosis set )) diagnoses



-- Pending tests and the results entered into them later. A test sent to the
-- lab is "run today" on the visit day, with no result and without the
-- immediate-result prerequisite.


pendingHemoglobinValue : HemoglobinTestValue
pendingHemoglobinValue =
    { executionNote = TestNoteRunToday
    , executionDate = Just visitDay
    , testPrerequisites = Nothing
    , hemoglobinCount = Nothing
    }


withPendingHemoglobin : PrenatalMeasurements -> PrenatalMeasurements
withPendingHemoglobin measurements =
    { measurements | hemoglobinTest = TestFixtures.wrapMeasurement visitDay pendingHemoglobinValue }


{-| A nurse enters the hemoglobin count on the encounter's Lab results page.
-}
enterHemoglobin : Float -> PrenatalMeasurements -> PrenatalMeasurements
enterHemoglobin count measurements =
    { measurements
        | hemoglobinTest =
            TestFixtures.wrapMeasurement visitDay { pendingHemoglobinValue | hemoglobinCount = Just count }
    }


{-| A lab technician enters the hemoglobin count, confirming the test was run.
-}
enterHemoglobinByLabTech : Float -> PrenatalMeasurements -> PrenatalMeasurements
enterHemoglobinByLabTech count measurements =
    { measurements
        | hemoglobinTest =
            TestFixtures.wrapMeasurement visitDay
                { pendingHemoglobinValue
                    | executionNote = TestNoteRunConfirmedByLabTech
                    , hemoglobinCount = Just count
                }
    }


{-| Fasting random blood sugar, sent to the lab: above 126 means diabetes.
-}
pendingRandomBloodSugarValue : RandomBloodSugarTestValue PrenatalEncounterId
pendingRandomBloodSugarValue =
    { executionNote = TestNoteRunToday
    , executionDate = Just visitDay
    , testPrerequisites = Just (EverySet.singleton PrerequisiteFastFor12h)
    , sugarCount = Nothing
    , originatingEncounter = Nothing
    }


withPendingRandomBloodSugar : PrenatalMeasurements -> PrenatalMeasurements
withPendingRandomBloodSugar measurements =
    { measurements | randomBloodSugarTest = TestFixtures.wrapMeasurement visitDay pendingRandomBloodSugarValue }


enterRandomBloodSugar : Float -> PrenatalMeasurements -> PrenatalMeasurements
enterRandomBloodSugar count measurements =
    { measurements
        | randomBloodSugarTest =
            TestFixtures.wrapMeasurement visitDay { pendingRandomBloodSugarValue | sugarCount = Just count }
    }


{-| The result is entered from a later visit's lab history: it is saved on
the visit's own test, naming the later visit as the one it came from.
-}
enterRandomBloodSugarFromLaterVisit : Float -> PrenatalMeasurements -> PrenatalMeasurements
enterRandomBloodSugarFromLaterVisit count measurements =
    { measurements
        | randomBloodSugarTest =
            TestFixtures.wrapMeasurement visitDay
                { pendingRandomBloodSugarValue
                    | sugarCount = Just count
                    , originatingEncounter = Just (toEntityUuid "later-visit")
                }
    }


pendingUrineDipstickValue : UrineDipstickTestValue
pendingUrineDipstickValue =
    let
        immediate =
            urineDipstickValueWith ProteinPlus1
    in
    { immediate | testPrerequisites = Nothing, protein = Nothing }


withPendingUrineDipstick : PrenatalMeasurements -> PrenatalMeasurements
withPendingUrineDipstick measurements =
    { measurements | urineDipstickTest = TestFixtures.wrapMeasurement visitDay pendingUrineDipstickValue }


enterUrineProtein : ProteinValue -> PrenatalMeasurements -> PrenatalMeasurements
enterUrineProtein protein measurements =
    { measurements
        | urineDipstickTest =
            TestFixtures.wrapMeasurement visitDay { pendingUrineDipstickValue | protein = Just protein }
    }


{-| Visit measurements: high blood pressure (165/115) and a hemoglobin test
sent to the lab.
-}
highBloodPressureVisit : PrenatalMeasurements
highBloodPressureVisit =
    emptyPrenatalMeasurements
        |> withVitals 165 115
        |> withPendingHemoglobin


{-| Visit measurements: a danger sign and a hemoglobin test sent to the lab.
-}
dangerSignVisit : DangerSign -> PrenatalMeasurements
dangerSignVisit sign =
    emptyPrenatalMeasurements
        |> withDangerSigns (EverySet.singleton sign)
        |> withPendingHemoglobin


{-| Visit measurements: moderate preeclampsia found at the visit (high blood
pressure with urine protein +1, read at the visit) and a hemoglobin test
sent to the lab.
-}
moderatePreeclampsiaVisit : PrenatalMeasurements
moderatePreeclampsiaVisit =
    emptyPrenatalMeasurements
        |> withVitals 165 115
        |> withUrineProtein ProteinPlus1
        |> withPendingHemoglobin


{-| Obstetric history of a second pregnancy whose step 2 carries the given
sign and delivery period: preeclampsia at a previous pregnancy gives HIGH
risk of preeclampsia, more than 10 years since delivery gives MODERATE risk.
-}
withPreeclampsiaRiskHistory : ObstetricHistoryStep2Sign -> PreviousDeliveryPeriod -> PrenatalMeasurements -> PrenatalMeasurements
withPreeclampsiaRiskHistory sign period measurements =
    { measurements
        | obstetricHistory =
            wrapMeasurement
                { currentlyPregnant = True
                , termPregnancy = 1
                , preTermPregnancy = 0
                , stillbirthsAtTerm = 0
                , stillbirthsPreTerm = 0
                , abortions = 0
                , liveChildren = 1
                }
        , obstetricHistoryStep2 =
            wrapMeasurement
                { cSections = 0
                , cSectionReason = Nothing
                , previousDelivery = EverySet.singleton NoPreviousDeliverySign
                , previousDeliveryPeriod = EverySet.singleton period
                , signs = EverySet.singleton sign
                }
    }


highRiskOfPreeclampsiaVisit : PrenatalMeasurements
highRiskOfPreeclampsiaVisit =
    emptyPrenatalMeasurements
        |> withPreeclampsiaRiskHistory ObstetricHistoryPreeclampsiaPreviousPregnancy Neither
        |> withPendingHemoglobin


moderateRiskOfPreeclampsiaVisit : PrenatalMeasurements
moderateRiskOfPreeclampsiaVisit =
    emptyPrenatalMeasurements
        |> withPreeclampsiaRiskHistory NoObstetricHistoryStep2Sign MoreThan10Years
        |> withPendingHemoglobin


preeclampsiaRiskDiagnoses : List PrenatalDiagnosis
preeclampsiaRiskDiagnoses =
    [ DiagnosisHighRiskOfPreeclampsiaInitialPhase
    , DiagnosisHighRiskOfPreeclampsiaRecurrentPhase
    , DiagnosisModerateRiskOfPreeclampsia
    ]


lateLabResultSameDayTest : Test
lateLabResultSameDayTest =
    describe "late lab result: A lab result entered on the visit day gives the same diagnoses as it does today"
        [ test "high blood pressure at 19 weeks 5 days, result entered the same day: chronic hypertension, not gestational" <|
            \_ ->
                enterResultLater ( 19, 5 ) 0 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> membership [ DiagnosisChronicHypertensionImmediate, DiagnosisGestationalHypertensionImmediate ]
                    |> Expect.equal [ ( DiagnosisChronicHypertensionImmediate, True ), ( DiagnosisGestationalHypertensionImmediate, False ) ]
        , test "high blood pressure at 20 weeks 0 days, result entered the same day: gestational hypertension, not chronic" <|
            \_ ->
                enterResultLater ( 20, 0 ) 0 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> membership [ DiagnosisChronicHypertensionImmediate, DiagnosisGestationalHypertensionImmediate ]
                    |> Expect.equal [ ( DiagnosisChronicHypertensionImmediate, False ), ( DiagnosisGestationalHypertensionImmediate, True ) ]
        , test "high blood sugar from a visit at 20 weeks 6 days, entered the same day: diabetes, not gestational diabetes" <|
            \_ ->
                enterResultLater ( 20, 6 ) 0 (enterRandomBloodSugar 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> membership [ DiagnosisDiabetesRecurrentPhase, DiagnosisGestationalDiabetesRecurrentPhase ]
                    |> Expect.equal [ ( DiagnosisDiabetesRecurrentPhase, True ), ( DiagnosisGestationalDiabetesRecurrentPhase, False ) ]
        , test "high blood sugar from a visit at 21 weeks 0 days, entered the same day: gestational diabetes, not diabetes" <|
            \_ ->
                enterResultLater ( 21, 0 ) 0 (enterRandomBloodSugar 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> membership [ DiagnosisDiabetesRecurrentPhase, DiagnosisGestationalDiabetesRecurrentPhase ]
                    |> Expect.equal [ ( DiagnosisDiabetesRecurrentPhase, False ), ( DiagnosisGestationalDiabetesRecurrentPhase, True ) ]
        , test "moderate preeclampsia at 36 weeks 6 days, result entered the same day: moderate preeclampsia, not the EGA 37+ emergency" <|
            \_ ->
                enterResultLater ( 36, 6 ) 0 (enterHemoglobin 12) moderatePreeclampsiaVisit
                    |> .afterEntry
                    |> membership [ DiagnosisModeratePreeclampsiaInitialPhase, DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                    |> Expect.equal [ ( DiagnosisModeratePreeclampsiaInitialPhase, True ), ( DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus, False ) ]
        , test "moderate preeclampsia at 37 weeks 0 days, result entered the same day: the EGA 37+ emergency" <|
            \_ ->
                enterResultLater ( 37, 0 ) 0 (enterHemoglobin 12) moderatePreeclampsiaVisit
                    |> .afterEntry
                    |> membership [ DiagnosisModeratePreeclampsiaInitialPhase, DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                    |> Expect.equal [ ( DiagnosisModeratePreeclampsiaInitialPhase, False ), ( DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus, True ) ]
        , test "severe vomiting at 19 weeks 6 days, result entered the same day: hyperemesis gravidum" <|
            \_ ->
                enterResultLater ( 19, 6 ) 0 (enterHemoglobin 12) (dangerSignVisit SevereVomiting)
                    |> .afterEntry
                    |> membership [ DiagnosisHyperemesisGravidum, DiagnosisSevereVomiting ]
                    |> Expect.equal [ ( DiagnosisHyperemesisGravidum, True ), ( DiagnosisSevereVomiting, False ) ]
        , test "severe vomiting at 20 weeks 0 days, result entered the same day: severe vomiting" <|
            \_ ->
                enterResultLater ( 20, 0 ) 0 (enterHemoglobin 12) (dangerSignVisit SevereVomiting)
                    |> .afterEntry
                    |> membership [ DiagnosisHyperemesisGravidum, DiagnosisSevereVomiting ]
                    |> Expect.equal [ ( DiagnosisHyperemesisGravidum, False ), ( DiagnosisSevereVomiting, True ) ]
        , test "a normal result entered the same day adds nothing to the stored diagnoses" <|
            \_ ->
                enterResultLater ( 19, 5 ) 0 (enterHemoglobin 12) highBloodPressureVisit
                    |> addedByLateResult
                    |> Expect.equal []
        , test "a low hemoglobin entered the same day adds only moderate anemia" <|
            \_ ->
                enterResultLater ( 19, 5 ) 0 (enterHemoglobin 9) highBloodPressureVisit
                    |> addedByLateResult
                    |> Expect.equal [ DiagnosisModerateAnemiaRecurrentPhase ]
        , test "a pregnancy with no LMP: a high blood pressure gets no week-graded diagnosis on any day" <|
            \_ ->
                let
                    assembled =
                        visitAssembled ( 19, 5 ) [] EverySet.empty (enterHemoglobin 12 highBloodPressureVisit)

                    undated =
                        { assembled | globalLmpDate = Nothing }
                in
                [ visitDay, Date.add Date.Days 3 visitDay ]
                    |> List.map
                        (\_ ->
                            generatePrenatalDiagnosesForNurse undated
                                |> EverySet.toList
                                |> List.filter (\diagnosis -> List.member diagnosis [ DiagnosisChronicHypertensionImmediate, DiagnosisGestationalHypertensionImmediate ])
                        )
                    |> Expect.equal [ [], [] ]
        ]


{-| A random blood sugar test sent to the lab, and nothing else.
-}
withPendingRandomBloodSugar_ : PrenatalMeasurements
withPendingRandomBloodSugar_ =
    withPendingRandomBloodSugar emptyPrenatalMeasurements


lateLabResultHypertensionTest : Test
lateLabResultHypertensionTest =
    let
        chronicNotGestational =
            [ ( DiagnosisChronicHypertensionImmediate, True ), ( DiagnosisGestationalHypertensionImmediate, False ) ]

        hypertension =
            membership [ DiagnosisChronicHypertensionImmediate, DiagnosisGestationalHypertensionImmediate ]
    in
    describe "late lab result: chronic vs gestational hypertension"
        [ test "High blood pressure measured before week 20 stays chronic hypertension when a lab result for that visit is entered after week 20" <|
            -- The issue's own scenario: 19 weeks 5 days, result three days
            -- later at 20 weeks 1 day.
            \_ ->
                enterResultLater ( 19, 5 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> hypertension
                    |> Expect.equal chronicNotGestational
        , test "visit at 19 weeks 6 days, result entered the next day at 20 weeks 0 days: chronic hypertension stays" <|
            \_ ->
                enterResultLater ( 19, 6 ) 1 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> hypertension
                    |> Expect.equal chronicNotGestational
        , test "visit at 16 weeks, result entered ten weeks later: chronic hypertension stays" <|
            \_ ->
                enterResultLater ( 16, 0 ) 70 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> hypertension
                    |> Expect.equal chronicNotGestational
        , test "marginal blood pressure confirmed on recheck at 19 weeks 5 days stays chronic hypertension after recheck when a result is entered at 20 weeks 1 day" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitalsRepeated 145 95
                    |> withPendingHemoglobin
                    |> enterResultLater ( 19, 5 ) 3 (enterHemoglobin 12)
                    |> .afterEntry
                    |> membership [ DiagnosisChronicHypertensionAfterRecheck, DiagnosisGestationalHypertensionAfterRecheck ]
                    |> Expect.equal [ ( DiagnosisChronicHypertensionAfterRecheck, True ), ( DiagnosisGestationalHypertensionAfterRecheck, False ) ]
        , test "a second visit at 19 weeks 5 days (first visit at 15 weeks, no hypertension then): chronic hypertension stays after a result at 20 weeks 1 day" <|
            \_ ->
                let
                    firstVisit =
                        { startDate = Date.add Date.Weeks -4 visitDay
                        , diagnoses = EverySet.empty
                        , pastDiagnoses = EverySet.empty
                        , measurements = emptyPrenatalMeasurements
                        }
                in
                enterResultLaterAfter [ firstVisit ] ( 19, 5 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> hypertension
                    |> Expect.equal chronicNotGestational
        , test "guard: high blood pressure at 20 weeks 1 day is gestational hypertension, also when the result is entered later" <|
            \_ ->
                enterResultLater ( 20, 1 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                    |> .afterEntry
                    |> hypertension
                    |> Expect.equal [ ( DiagnosisChronicHypertensionImmediate, False ), ( DiagnosisGestationalHypertensionImmediate, True ) ]
        ]


lateLabResultDiabetesTest : Test
lateLabResultDiabetesTest =
    let
        diabetes =
            membership [ DiagnosisDiabetesRecurrentPhase, DiagnosisGestationalDiabetesRecurrentPhase ]

        diabetesNotGestational =
            [ ( DiagnosisDiabetesRecurrentPhase, True ), ( DiagnosisGestationalDiabetesRecurrentPhase, False ) ]
    in
    describe "late lab result: diabetes vs gestational diabetes"
        [ test "A high blood sugar result from a visit at week 20 or earlier is diagnosed as diabetes, not gestational diabetes, even when it is entered after week 20" <|
            -- Visit at 20 weeks 6 days (still week 20), result entered at
            -- 21 weeks 2 days.
            \_ ->
                enterResultLater ( 20, 6 ) 3 (enterRandomBloodSugar 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> diabetes
                    |> Expect.equal diabetesNotGestational
        , test "visit at 20 weeks 6 days, result entered the next day at 21 weeks 0 days: diabetes" <|
            \_ ->
                enterResultLater ( 20, 6 ) 1 (enterRandomBloodSugar 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> diabetes
                    |> Expect.equal diabetesNotGestational
        , test "visit at 14 weeks, result entered eight weeks later at 22 weeks: diabetes" <|
            \_ ->
                enterResultLater ( 14, 0 ) 56 (enterRandomBloodSugar 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> diabetes
                    |> Expect.equal diabetesNotGestational
        , test "guard: a high blood sugar from a visit at 21 weeks 0 days is gestational diabetes when entered later" <|
            \_ ->
                enterResultLater ( 21, 0 ) 3 (enterRandomBloodSugar 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> diabetes
                    |> Expect.equal [ ( DiagnosisDiabetesRecurrentPhase, False ), ( DiagnosisGestationalDiabetesRecurrentPhase, True ) ]
        , test "guard: a normal blood sugar from a visit at week 20 entered after week 20 gives neither diabetes" <|
            \_ ->
                enterResultLater ( 20, 6 ) 3 (enterRandomBloodSugar 90) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> diabetes
                    |> Expect.equal [ ( DiagnosisDiabetesRecurrentPhase, False ), ( DiagnosisGestationalDiabetesRecurrentPhase, False ) ]
        ]


lateLabResultModeratePreeclampsiaTest : Test
lateLabResultModeratePreeclampsiaTest =
    describe "late lab result: moderate preeclampsia before week 37"
        [ test "Moderate preeclampsia found at a visit before week 37 is still diagnosed when a lab result for that visit is entered at week 37 or later" <|
            -- Visit at 36 weeks 5 days, result entered at 37 weeks 1 day.
            \_ ->
                enterResultLater ( 36, 5 ) 3 (enterHemoglobin 12) moderatePreeclampsiaVisit
                    |> .afterEntry
                    |> EverySet.member DiagnosisModeratePreeclampsiaInitialPhase
                    |> Expect.equal True
        , test "visit at 36 weeks 6 days, result entered the next day at 37 weeks 0 days: moderate preeclampsia, and not its EGA 37+ emergency variant" <|
            \_ ->
                enterResultLater ( 36, 6 ) 1 (enterHemoglobin 12) moderatePreeclampsiaVisit
                    |> .afterEntry
                    |> membership [ DiagnosisModeratePreeclampsiaInitialPhase, DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                    |> Expect.equal [ ( DiagnosisModeratePreeclampsiaInitialPhase, True ), ( DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus, False ) ]

        -- The visit records high blood pressure and sends urine to the lab;
        -- the protein result entered at 37 weeks 1 day completes moderate
        -- preeclampsia. The visit was at week 36, so it is the [20, 37)
        -- diagnosis, not the EGA 37+ emergency one.
        , test "high blood pressure at 36 weeks 5 days with urine protein +1 entered at 37 weeks 1 day: moderate preeclampsia, not the EGA 37+ emergency" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 36, 5 ) 3 (enterUrineProtein ProteinPlus1)
                    |> .afterEntry
                    |> membership [ DiagnosisModeratePreeclampsiaRecurrentPhase, DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus ]
                    |> Expect.equal [ ( DiagnosisModeratePreeclampsiaRecurrentPhase, True ), ( DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus, False ) ]
        , test "guard: moderate preeclampsia at 37 weeks 0 days stays the EGA 37+ emergency when a result is entered later" <|
            \_ ->
                enterResultLater ( 37, 0 ) 3 (enterHemoglobin 12) moderatePreeclampsiaVisit
                    |> .afterEntry
                    |> membership [ DiagnosisModeratePreeclampsiaInitialPhase, DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                    |> Expect.equal [ ( DiagnosisModeratePreeclampsiaInitialPhase, False ), ( DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus, True ) ]
        ]


lateLabResultHyperemesisTest : Test
lateLabResultHyperemesisTest =
    let
        vomiting =
            membership [ DiagnosisHyperemesisGravidum, DiagnosisSevereVomiting ]
    in
    describe "late lab result: hyperemesis gravidum vs severe vomiting"
        [ test "A severe-vomiting danger sign at a visit before week 20 stays hyperemesis gravidum, not severe vomiting, when a lab result for that visit is entered after week 20" <|
            \_ ->
                enterResultLater ( 19, 5 ) 3 (enterHemoglobin 12) (dangerSignVisit SevereVomiting)
                    |> .afterEntry
                    |> vomiting
                    |> Expect.equal [ ( DiagnosisHyperemesisGravidum, True ), ( DiagnosisSevereVomiting, False ) ]
        , test "visit at 19 weeks 6 days, result entered the next day at 20 weeks 0 days: hyperemesis gravidum stays" <|
            \_ ->
                enterResultLater ( 19, 6 ) 1 (enterHemoglobin 12) (dangerSignVisit SevereVomiting)
                    |> .afterEntry
                    |> vomiting
                    |> Expect.equal [ ( DiagnosisHyperemesisGravidum, True ), ( DiagnosisSevereVomiting, False ) ]
        , test "guard: severe vomiting at 20 weeks 0 days stays severe vomiting when a result is entered later" <|
            \_ ->
                enterResultLater ( 20, 0 ) 3 (enterHemoglobin 12) (dangerSignVisit SevereVomiting)
                    |> .afterEntry
                    |> vomiting
                    |> Expect.equal [ ( DiagnosisHyperemesisGravidum, False ), ( DiagnosisSevereVomiting, True ) ]
        ]


{-| Every scenario here crosses one week line between the visit and the entry
day, and enters a normal hemoglobin (12), which by itself diagnoses nothing.
So whatever the reassessment adds over the stored visit-day set could only
come from the later week, and must be nothing: an added diagnosis is what
brings up the emergency-referral warning and recurrent Next Steps.
-}
lateLabResultAddsNothingTest : Test
lateLabResultAddsNothingTest =
    let
        addsNothing ega daysLater visitMeasurements =
            enterResultLater ega daysLater (enterHemoglobin 12) visitMeasurements
                |> addedByLateResult
                |> Expect.equal []
    in
    describe "late lab result: diagnoses added over the stored set"
        [ test "Entering a late lab result never brings up an emergency-referral warning, or recurrent Next Steps, for a diagnosis that only the later week would produce" <|
            -- Severe vomiting at 19 weeks 5 days, result at 20 weeks 1 day:
            -- the severe-vomiting emergency must not be added.
            \_ ->
                addsNothing ( 19, 5 ) 3 (dangerSignVisit SevereVomiting)
        , test "high blood pressure at 19 weeks 5 days, result at 20 weeks 1 day: no gestational hypertension added" <|
            \_ ->
                addsNothing ( 19, 5 ) 3 highBloodPressureVisit
        , test "moderate preeclampsia at 36 weeks 5 days, result at 37 weeks 1 day: no EGA 37+ emergency added" <|
            \_ ->
                addsNothing ( 36, 5 ) 3 moderatePreeclampsiaVisit
        , test "headache with blurred vision at 36 weeks 5 days, result at 37 weeks 1 day: no EGA 37+ severe preeclampsia emergency added" <|
            \_ ->
                addsNothing ( 36, 5 ) 3 (dangerSignVisit HeadacheBlurredVision)
        , test "vaginal bleeding at 22 weeks 5 days, result at 23 weeks 1 day: no placenta previa, abruption or uterine rupture added" <|
            \_ ->
                addsNothing ( 22, 5 ) 3 (dangerSignVisit VaginalBleeding)
        , test "abdominal pain at 21 weeks 5 days, result at 22 weeks 1 day: no obstructed labor or its follow-ons added" <|
            \_ ->
                addsNothing ( 21, 5 ) 3 (dangerSignVisit AbdominalPain)
        , test "leaking vaginal fluid at 37 weeks 5 days, result at 38 weeks 1 day: no PROM added" <|
            \_ ->
                addsNothing ( 37, 5 ) 3 (dangerSignVisit GushLeakingVaginalFluid)
        , test "a low hemoglobin entered at 20 weeks 1 day for high blood pressure at 19 weeks 5 days adds only moderate anemia" <|
            \_ ->
                enterResultLater ( 19, 5 ) 3 (enterHemoglobin 9) highBloodPressureVisit
                    |> addedByLateResult
                    |> Expect.equal [ DiagnosisModerateAnemiaRecurrentPhase ]
        , test "the reassessment keeps the stored week-graded emergency: severe vomiting at 19 weeks 5 days keeps hyperemesis gravidum at 20 weeks 1 day" <|
            \_ ->
                enterResultLater ( 19, 5 ) 3 (enterHemoglobin 12) (dangerSignVisit SevereVomiting)
                    |> (\result -> EverySet.diff result.visitDayDiagnoses result.afterEntry |> EverySet.toList)
                    |> Expect.equal []
        ]


lateLabResultPreeclampsiaRiskTest : Test
lateLabResultPreeclampsiaRiskTest =
    let
        risks =
            membership preeclampsiaRiskDiagnoses
    in
    describe "late lab result: preeclampsia risk from week 12"
        [ test "The preeclampsia risk diagnoses, which start at week 12, follow the visit's week, not the entry day's" <|
            -- Previous-pregnancy preeclampsia (high risk) at a visit at 11
            -- weeks 5 days; result entered at 12 weeks 1 day.
            \_ ->
                enterResultLater ( 11, 5 ) 3 (enterHemoglobin 12) highRiskOfPreeclampsiaVisit
                    |> .afterEntry
                    |> risks
                    |> List.filter Tuple.second
                    |> Expect.equal []
        , test "moderate risk (more than 10 years since delivery) at 11 weeks 6 days, result at 12 weeks 0 days: no risk diagnosis" <|
            \_ ->
                enterResultLater ( 11, 6 ) 1 (enterHemoglobin 12) moderateRiskOfPreeclampsiaVisit
                    |> .afterEntry
                    |> risks
                    |> List.filter Tuple.second
                    |> Expect.equal []
        , test "high blood pressure at 11 weeks 5 days, result at 12 weeks 1 day: chronic hypertension stays, and no high risk of preeclampsia is added" <|
            \_ ->
                enterResultLater ( 11, 5 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                    |> addedByLateResult
                    |> Expect.equal []
        , test "guard: previous-pregnancy preeclampsia at 12 weeks 0 days gives high risk, also when the result is entered later" <|
            \_ ->
                enterResultLater ( 12, 0 ) 3 (enterHemoglobin 12) highRiskOfPreeclampsiaVisit
                    |> .afterEntry
                    |> EverySet.member DiagnosisHighRiskOfPreeclampsiaInitialPhase
                    |> Expect.equal True
        , test "guard: more than 10 years since delivery at 12 weeks 0 days gives moderate risk, also when the result is entered later" <|
            \_ ->
                enterResultLater ( 12, 0 ) 3 (enterHemoglobin 12) moderateRiskOfPreeclampsiaVisit
                    |> .afterEntry
                    |> EverySet.member DiagnosisModerateRiskOfPreeclampsia
                    |> Expect.equal True
        ]


{-| The lab technician's device and a later visit's lab history run the same
reassessment on the visit's encounter; only the stored result differs in
shape (a lab technician's confirmation note, or the later visit named as the
result's origin).
-}
lateLabResultLabTechAndHistoryTest : Test
lateLabResultLabTechAndHistoryTest =
    describe "late lab result: lab technician and later visit's lab history"
        [ test "The same holds when the result is entered by a lab technician, and when it is entered from a later visit's lab history" <|
            -- Lab technician: hemoglobin for high blood pressure at 19 weeks
            -- 5 days, entered at 20 weeks 1 day.
            \_ ->
                enterResultLater ( 19, 5 ) 3 (enterHemoglobinByLabTech 12) highBloodPressureVisit
                    |> .afterEntry
                    |> membership [ DiagnosisChronicHypertensionImmediate, DiagnosisGestationalHypertensionImmediate ]
                    |> Expect.equal [ ( DiagnosisChronicHypertensionImmediate, True ), ( DiagnosisGestationalHypertensionImmediate, False ) ]
        , test "lab technician: severe vomiting at 19 weeks 5 days with a result at 20 weeks 1 day adds nothing" <|
            \_ ->
                enterResultLater ( 19, 5 ) 3 (enterHemoglobinByLabTech 12) (dangerSignVisit SevereVomiting)
                    |> addedByLateResult
                    |> Expect.equal []
        , test "lab technician: moderate preeclampsia at 36 weeks 5 days stays after a result at 37 weeks 1 day" <|
            \_ ->
                enterResultLater ( 36, 5 ) 3 (enterHemoglobinByLabTech 12) moderatePreeclampsiaVisit
                    |> .afterEntry
                    |> membership [ DiagnosisModeratePreeclampsiaInitialPhase, DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                    |> Expect.equal [ ( DiagnosisModeratePreeclampsiaInitialPhase, True ), ( DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus, False ) ]
        , test "lab history: a high blood sugar from a visit at 18 weeks entered at the next visit at 22 weeks is diabetes, not gestational diabetes" <|
            \_ ->
                enterResultLater ( 18, 0 ) 28 (enterRandomBloodSugarFromLaterVisit 130) withPendingRandomBloodSugar_
                    |> .afterEntry
                    |> membership [ DiagnosisDiabetesRecurrentPhase, DiagnosisGestationalDiabetesRecurrentPhase ]
                    |> Expect.equal [ ( DiagnosisDiabetesRecurrentPhase, True ), ( DiagnosisGestationalDiabetesRecurrentPhase, False ) ]
        , test "lab history: a normal blood sugar for high blood pressure at 19 weeks 5 days, entered at the next visit at 23 weeks 5 days, keeps chronic hypertension and adds nothing" <|
            \_ ->
                let
                    result =
                        emptyPrenatalMeasurements
                            |> withVitals 165 115
                            |> withPendingRandomBloodSugar
                            |> enterResultLater ( 19, 5 ) 28 (enterRandomBloodSugarFromLaterVisit 90)
                in
                ( EverySet.member DiagnosisChronicHypertensionImmediate result.afterEntry
                , addedByLateResult result
                )
                    |> Expect.equal ( True, [] )
        ]



-- LATE URINE PROTEIN: SEVERE PREECLAMPSIA FOUND IN LAB RESULTS
--
-- Severe preeclampsia is blood pressure of 160/110 or more, a severe sign
-- from the physical exam (wheezes, crackles or right upper quadrant
-- tenderness), and urine protein +1 or more; or headache with blurred vision.
--
-- The scenario under test: the nurse records the blood pressure and the sign
-- at the visit, and sends the urine dipstick to the lab (no immediate
-- result). The protein result is entered later on the encounter's Lab Results
-- page. Saving it reassesses the encounter; the diagnoses it adds over the
-- stored set decide the emergency warning on Lab Results
-- (`Pages.Prenatal.RecurrentActivity.Utils.diagnosisRequiresEmergencyReferral`),
-- and the stored set decides whether Lab Results' Next Steps asks for a
-- hospital referral (`diagnosesCausingHospitalReferralByPhase
-- PrenatalEncounterPhaseRecurrent`).
--
-- Oracle (issue "Expected behaviour"): the later protein result gives severe
-- preeclampsia, Lab Results' Next Steps asks to refer to hospital, and from 37
-- weeks saving the result shows the emergency warning. When the protein is
-- read at the visit, everything stays as it is today.
--
-- The tests name the disease (any of the four severe preeclampsia variants),
-- not a variant, except where "as today" pins today's variant.


severePreeclampsiaVariants : List PrenatalDiagnosis
severePreeclampsiaVariants =
    [ DiagnosisSeverePreeclampsiaInitialPhase
    , DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus
    , DiagnosisSeverePreeclampsiaRecurrentPhase
    , DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus
    ]


{-| The severe preeclampsia variants among the given diagnoses.
-}
severePreeclampsiaAmong : List PrenatalDiagnosis -> List PrenatalDiagnosis
severePreeclampsiaAmong diagnoses =
    List.filter (\diagnosis -> List.member diagnosis diagnoses) severePreeclampsiaVariants


{-| How the urine dipstick form stores "no immediate result".
-}
notImmediatePrerequisites : Maybe (EverySet TestPrerequisite)
notImmediatePrerequisites =
    Just (EverySet.singleton NoTestPrerequisites)


urineDipstickSentToLabValue : UrineDipstickTestValue
urineDipstickSentToLabValue =
    { pendingUrineDipstickValue | testPrerequisites = notImmediatePrerequisites }


{-| The urine dipstick sent to the lab at the visit, stored as the form stores
it when the nurse answers that there is no immediate result.
-}
withUrineDipstickSentToLab : PrenatalMeasurements -> PrenatalMeasurements
withUrineDipstickSentToLab measurements =
    { measurements | urineDipstickTest = TestFixtures.wrapMeasurement visitDay urineDipstickSentToLabValue }


{-| The nurse enters the protein result on the encounter's Lab Results page.
-}
enterProteinInLabResults : ProteinValue -> PrenatalMeasurements -> PrenatalMeasurements
enterProteinInLabResults protein measurements =
    { measurements
        | urineDipstickTest =
            TestFixtures.wrapMeasurement visitDay { urineDipstickSentToLabValue | protein = Just protein }
    }


{-| A lab technician enters the protein result, confirming the test was run.
-}
enterProteinByLabTech : ProteinValue -> PrenatalMeasurements -> PrenatalMeasurements
enterProteinByLabTech protein measurements =
    { measurements
        | urineDipstickTest =
            TestFixtures.wrapMeasurement visitDay
                { urineDipstickSentToLabValue
                    | executionNote = TestNoteRunConfirmedByLabTech
                    , protein = Just protein
                }
    }


{-| Visit measurements: the given blood pressure (sys, dia), a physical exam
with the given lungs and abdomen findings, and the urine dipstick sent to the
lab.
-}
awaitingProteinVisit : ( Float, Float ) -> EverySet LungsCPESign -> EverySet AbdomenCPESign -> PrenatalMeasurements
awaitingProteinVisit ( sys, dia ) lungs abdomen =
    { emptyPrenatalMeasurements | corePhysicalExam = wrapMeasurement (corePhysicalExamValueWith lungs abdomen) }
        |> withVitals sys dia
        |> withUrineDipstickSentToLab


{-| The issue's scenario: blood pressure 165/115, right upper quadrant
tenderness, and the urine dipstick sent to the lab.
-}
severeSignsAwaitingProteinVisit : PrenatalMeasurements
severeSignsAwaitingProteinVisit =
    awaitingProteinVisit ( 165, 115 ) (EverySet.singleton NormalLungs) (EverySet.singleton TPRightUpper)


{-| Visit measurements: blood pressure 165/115, right upper quadrant
tenderness, and urine protein +1 read at the visit (immediate result); a
hemoglobin test goes to the lab, so a result can still be entered later.
-}
severePreeclampsiaAtVisit : PrenatalMeasurements
severePreeclampsiaAtVisit =
    emptyPrenatalMeasurements
        |> withVitals 165 115
        |> withSeverePreeclampsiaSigns
        |> withUrineProtein ProteinPlus1
        |> withPendingHemoglobin


{-| Visit measurements: headache with blurred vision, normal blood pressure,
and the given urine dipstick step.
-}
headacheBlurredVisionVisit : (PrenatalMeasurements -> PrenatalMeasurements) -> PrenatalMeasurements
headacheBlurredVisionVisit withUrine =
    emptyPrenatalMeasurements
        |> withDangerSigns (EverySet.singleton HeadacheBlurredVision)
        |> withVitals 120 80
        |> withPendingHemoglobin
        |> withUrine


{-| Severe preeclampsia in the reassessed set the late result stores.
-}
severePreeclampsiaAfterEntry : LateResult -> List PrenatalDiagnosis
severePreeclampsiaAfterEntry result =
    severePreeclampsiaAmong (EverySet.toList result.afterEntry)


{-| Severe preeclampsia among the diagnoses for which Lab Results' Next Steps
asks to refer to hospital.
-}
labResultsHospitalReferral : LateResult -> List PrenatalDiagnosis
labResultsHospitalReferral result =
    diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseRecurrent result.saved
        |> EverySet.toList
        |> severePreeclampsiaAmong


{-| The added diagnoses that show the emergency warning on Lab Results and
jump to its Next Steps.
-}
labResultsWarning : LateResult -> List PrenatalDiagnosis
labResultsWarning result =
    addedByLateResult result
        |> List.filter Pages.Prenatal.RecurrentActivity.Utils.diagnosisRequiresEmergencyReferral


{-| Severe preeclampsia among the diagnoses for which the visit's own Next
Steps asks to refer to hospital.
-}
visitHospitalReferral : LateResult -> List PrenatalDiagnosis
visitHospitalReferral result =
    diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial result.visit
        |> EverySet.toList
        |> severePreeclampsiaAmong


{-| The visit-day diagnoses that show the emergency warning at the visit.
-}
visitWarning : LateResult -> List PrenatalDiagnosis
visitWarning result =
    EverySet.toList result.visitDayDiagnoses
        |> List.filter Pages.Prenatal.Encounter.Utils.diagnosisRequiresEmergencyReferral


{-| Today's progress report wording for severe preeclampsia, per language.
-}
progressReportWording : PrenatalDiagnosis -> ( String, String )
progressReportWording diagnosis =
    ( Translate.translate English (Translate.PrenatalDiagnosisForProgressReport diagnosis)
    , Translate.translate Kinyarwanda (Translate.PrenatalDiagnosisForProgressReport diagnosis)
    )


lateUrineProteinSeverePreeclampsiaTest : Test
lateUrineProteinSeverePreeclampsiaTest =
    describe "late urine protein: severe preeclampsia found in Lab Results"
        [ lateProteinBefore37WeeksTest
        , lateProteinFrom37WeeksTest
        , immediateProteinAtVisitTest
        , headacheBlurredVisionAtVisitTest
        , lateProteinTraceOrNegativeTest
        , lateProteinByLabTechTest
        , severePreeclampsiaProgressReportTest
        ]


lateProteinBefore37WeeksTest : Test
lateProteinBefore37WeeksTest =
    let
        referredInLabResults result =
            ( not (List.isEmpty (severePreeclampsiaAfterEntry result)), not (List.isEmpty (labResultsHospitalReferral result)) )
    in
    describe "before 37 weeks"
        [ test "Before 37 weeks: blood pressure of 160/110 or more, a severe sign (wheezes, crackles or right upper quadrant tenderness), and urine protein +1 or more entered later in Lab Results gives severe preeclampsia. Lab Results' Next Steps asks to refer to hospital." <|
            -- The issue's reproduction: 28 weeks, 165/115, right upper
            -- quadrant tenderness, protein +1 entered in Lab Results.
            \_ ->
                enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> referredInLabResults
                    |> Expect.equal ( True, True )
        , test "guard: the visit itself, with the protein still pending, finds no severe preeclampsia" <|
            \_ ->
                enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> .visitDayDiagnoses
                    |> EverySet.toList
                    |> severePreeclampsiaAmong
                    |> Expect.equal []
        , test "wheezes as the severe sign: severe preeclampsia, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                awaitingProteinVisit ( 165, 115 ) (EverySet.singleton Wheezes) (EverySet.singleton NormalAbdomen)
                    |> enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> referredInLabResults
                    |> Expect.equal ( True, True )
        , test "crackles as the severe sign: severe preeclampsia, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                awaitingProteinVisit ( 165, 115 ) (EverySet.singleton Crackles) (EverySet.singleton NormalAbdomen)
                    |> enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> referredInLabResults
                    |> Expect.equal ( True, True )
        , test "protein +2, +3 and +4 entered later each give severe preeclampsia with the Lab Results hospital referral" <|
            \_ ->
                [ ProteinPlus2, ProteinPlus3, ProteinPlus4 ]
                    |> List.map
                        (\protein ->
                            enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults protein) severeSignsAwaitingProteinVisit
                                |> referredInLabResults
                        )
                    |> Expect.equal [ ( True, True ), ( True, True ), ( True, True ) ]
        , test "blood pressure exactly 160/110: severe preeclampsia, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                awaitingProteinVisit ( 160, 110 ) (EverySet.singleton NormalLungs) (EverySet.singleton TPRightUpper)
                    |> enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> referredInLabResults
                    |> Expect.equal ( True, True )

        -- The other stored shape of "not an immediate result": no
        -- prerequisites recorded at all.
        , test "urine dipstick stored with no prerequisites at all, protein +1 entered later: severe preeclampsia, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withSeverePreeclampsiaSigns
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 28, 0 ) 3 (enterUrineProtein ProteinPlus1)
                    |> referredInLabResults
                    |> Expect.equal ( True, True )

        -- A visit on the last day before week 37, the result entered at 37
        -- weeks 2 days: the visit's week decides, so this is the before-37
        -- case.
        , test "visit at 36 weeks 6 days, protein +1 entered after week 37: severe preeclampsia, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                enterResultLater ( 36, 6 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> referredInLabResults
                    |> Expect.equal ( True, True )

        -- Inferred boundary: the expected behaviour names the emergency
        -- warning only from 37 weeks, and today's visit-time severe
        -- preeclampsia before 37 weeks shows none.
        , test "before 37 weeks, saving the protein result shows no emergency warning (28 weeks, and a visit at 36 weeks 6 days)" <|
            \_ ->
                [ ( 28, 0 ), ( 36, 6 ) ]
                    |> List.map
                        (\ega ->
                            enterResultLater ega 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                                |> labResultsWarning
                        )
                    |> Expect.equal [ [], [] ]

        -- A subsequent visit: an earlier nurse visit four weeks back already
        -- diagnosed gestational hypertension.
        , test "subsequent visit after gestational hypertension was diagnosed: protein +1 entered later gives severe preeclampsia, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                let
                    previousVisit =
                        { startDate = Date.add Date.Weeks -4 visitDay
                        , diagnoses = EverySet.singleton DiagnosisGestationalHypertensionImmediate
                        , pastDiagnoses = EverySet.empty
                        , measurements = emptyPrenatalMeasurements |> withVitals 150 95
                        }
                in
                enterResultLaterAfter [ previousVisit ] ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> referredInLabResults
                    |> Expect.equal ( True, True )
        , test "guard: no severe sign in the physical exam (normal lungs and abdomen), protein +1 entered later: no severe preeclampsia" <|
            \_ ->
                awaitingProteinVisit ( 165, 115 ) (EverySet.singleton NormalLungs) (EverySet.singleton NormalAbdomen)
                    |> enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> severePreeclampsiaAfterEntry
                    |> Expect.equal []
        , test "guard: blood pressure 150/100 (below 160/110) with a severe sign, protein +1 entered later: no severe preeclampsia" <|
            \_ ->
                awaitingProteinVisit ( 150, 100 ) (EverySet.singleton NormalLungs) (EverySet.singleton TPRightUpper)
                    |> enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> severePreeclampsiaAfterEntry
                    |> Expect.equal []
        ]


lateProteinFrom37WeeksTest : Test
lateProteinFrom37WeeksTest =
    let
        warnedAndReferred result =
            ( not (List.isEmpty (severePreeclampsiaAmong (labResultsWarning result))), not (List.isEmpty (labResultsHospitalReferral result)) )
    in
    describe "37 weeks or later"
        [ test "The same at 37 weeks or later: saving the protein result takes the nurse to Lab Results' Next Steps with the emergency warning, and Next Steps asks to refer to hospital." <|
            -- 38 weeks, 165/115, right upper quadrant tenderness, protein +1
            -- entered in Lab Results.
            \_ ->
                enterResultLater ( 38, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> warnedAndReferred
                    |> Expect.equal ( True, True )
        , test "at exactly 37 weeks 0 days: emergency warning on saving the protein result, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                enterResultLater ( 37, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> warnedAndReferred
                    |> Expect.equal ( True, True )

        -- The warning's content is the one the nurse gets today when the
        -- protein is read at a 38-week visit: it names severe preeclampsia
        -- and gives the same referral instruction.
        , test "the Lab Results warning reads like today's warning for severe preeclampsia found at a visit at 38 weeks" <|
            \_ ->
                let
                    atVisit =
                        enterResultLater ( 38, 0 ) 3 (enterHemoglobin 12) severePreeclampsiaAtVisit
                            |> visitWarning
                            |> resolveWarningPopupContentForUrgentDiagnoses English
                in
                enterResultLater ( 38, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> labResultsWarning
                    |> resolveWarningPopupContentForUrgentDiagnoses English
                    |> Expect.equal atVisit
        , test "urine dipstick stored with no prerequisites at all, protein +1 entered later at 38 weeks: emergency warning, and Lab Results' Next Steps refers to hospital" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withSeverePreeclampsiaSigns
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 38, 0 ) 3 (enterUrineProtein ProteinPlus1)
                    |> warnedAndReferred
                    |> Expect.equal ( True, True )
        ]


immediateProteinAtVisitTest : Test
immediateProteinAtVisitTest =
    describe "protein read at the visit"
        [ test "When the urine dipstick has an immediate result at the visit, severe preeclampsia is found at the visit, with the same referral and warning as today." <|
            -- Before 37 weeks today: the initial-phase diagnosis, a hospital
            -- referral in the visit's Next Steps, and no emergency warning.
            \_ ->
                let
                    result =
                        enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12) severePreeclampsiaAtVisit
                in
                ( severePreeclampsiaAmong (EverySet.toList result.visitDayDiagnoses)
                , visitHospitalReferral result
                , visitWarning result
                )
                    |> Expect.equal
                        ( [ DiagnosisSeverePreeclampsiaInitialPhase ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhase ]
                        , []
                        )
        , test "guard: immediate result at a visit at 38 weeks: the EGA 37+ severe preeclampsia, referred to hospital, with the emergency warning, as today" <|
            \_ ->
                let
                    result =
                        enterResultLater ( 38, 0 ) 3 (enterHemoglobin 12) severePreeclampsiaAtVisit
                in
                ( severePreeclampsiaAmong (EverySet.toList result.visitDayDiagnoses)
                , visitHospitalReferral result
                , severePreeclampsiaAmong (visitWarning result)
                )
                    |> Expect.equal
                        ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ]
                        )

        -- Once found at the visit, a later unrelated result (a normal
        -- hemoglobin) must not raise severe preeclampsia a second time on Lab
        -- Results.
        , test "guard: severe preeclampsia found at the visit, a later normal hemoglobin adds nothing (28 and 38 weeks)" <|
            \_ ->
                [ ( 28, 0 ), ( 38, 0 ) ]
                    |> List.map
                        (\ega ->
                            enterResultLater ega 3 (enterHemoglobin 12) severePreeclampsiaAtVisit
                                |> addedByLateResult
                        )
                    |> Expect.equal [ [], [] ]
        ]


headacheBlurredVisionAtVisitTest : Test
headacheBlurredVisionAtVisitTest =
    let
        foundAtVisit result =
            severePreeclampsiaAmong (EverySet.toList result.visitDayDiagnoses)
    in
    describe "headache with blurred vision at the visit"
        [ test "Headache with blurred vision at the visit still gives severe preeclampsia at the visit, whatever the urine result." <|
            -- The urine dipstick read at the visit as negative, as +1, not
            -- done at all, and sent to the lab: each gives the initial-phase
            -- severe preeclampsia at the visit, as today.
            \_ ->
                [ withUrineProtein Protein0
                , withUrineProtein ProteinPlus1
                , identity
                , withUrineDipstickSentToLab
                ]
                    |> List.map
                        (\withUrine ->
                            headacheBlurredVisionVisit withUrine
                                |> enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12)
                                |> foundAtVisit
                        )
                    |> Expect.equal
                        [ [ DiagnosisSeverePreeclampsiaInitialPhase ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhase ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhase ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhase ]
                        ]
        , test "guard: headache with blurred vision at a visit at 38 weeks gives the EGA 37+ severe preeclampsia with the emergency warning at the visit" <|
            \_ ->
                headacheBlurredVisionVisit withUrineDipstickSentToLab
                    |> enterResultLater ( 38, 0 ) 3 (enterHemoglobin 12)
                    |> visitWarning
                    |> severePreeclampsiaAmong
                    |> Expect.equal [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ]

        -- Inferred: severe preeclampsia was already found, referred and (from
        -- 37 weeks) warned about at the visit, so a later protein result keeps
        -- it and adds no second severe preeclampsia on Lab Results.
        , test "headache with blurred vision at the visit, then a later protein result of negative or +1: severe preeclampsia stays, and no severe preeclampsia is added on Lab Results (28 and 38 weeks)" <|
            \_ ->
                [ ( ( 28, 0 ), Protein0 ), ( ( 28, 0 ), ProteinPlus1 ), ( ( 38, 0 ), Protein0 ), ( ( 38, 0 ), ProteinPlus1 ) ]
                    |> List.map
                        (\( ega, protein ) ->
                            let
                                result =
                                    headacheBlurredVisionVisit withUrineDipstickSentToLab
                                        |> enterResultLater ega 3 (enterProteinInLabResults protein)
                            in
                            ( not (List.isEmpty (severePreeclampsiaAfterEntry result))
                            , severePreeclampsiaAmong (addedByLateResult result)
                            )
                        )
                    |> Expect.equal [ ( True, [] ), ( True, [] ), ( True, [] ), ( True, [] ) ]
        ]


lateProteinTraceOrNegativeTest : Test
lateProteinTraceOrNegativeTest =
    describe "later protein result of trace or negative"
        [ test "A later urine protein result of trace or negative does not give severe preeclampsia." <|
            -- The protein scale has no separate trace value; "0" is the
            -- lowest result. Before 37 weeks and from 37 weeks.
            \_ ->
                [ ( 28, 0 ), ( 38, 0 ) ]
                    |> List.map
                        (\ega ->
                            enterResultLater ega 3 (enterProteinInLabResults Protein0) severeSignsAwaitingProteinVisit
                                |> severePreeclampsiaAfterEntry
                        )
                    |> Expect.equal [ [], [] ]
        , test "guard: a later negative protein result raises no severe preeclampsia warning and no severe preeclampsia hospital referral in Lab Results (28 and 38 weeks)" <|
            \_ ->
                [ ( 28, 0 ), ( 38, 0 ) ]
                    |> List.map
                        (\ega ->
                            let
                                result =
                                    enterResultLater ega 3 (enterProteinInLabResults Protein0) severeSignsAwaitingProteinVisit
                            in
                            ( severePreeclampsiaAmong (labResultsWarning result), labResultsHospitalReferral result )
                        )
                    |> Expect.equal [ ( [], [] ), ( [], [] ) ]

        -- The "no answer" shape: another result is entered while the protein
        -- is still pending.
        , test "guard: a normal hemoglobin entered while the protein is still pending gives no severe preeclampsia (28 and 38 weeks)" <|
            \_ ->
                [ ( 28, 0 ), ( 38, 0 ) ]
                    |> List.map
                        (\ega ->
                            severeSignsAwaitingProteinVisit
                                |> withPendingHemoglobin
                                |> enterResultLater ega 3 (enterHemoglobin 12)
                                |> severePreeclampsiaAfterEntry
                        )
                    |> Expect.equal [ [], [] ]
        ]


{-| Only the nurse's half of the criterion is reachable here: the lab
technician's device runs the same reassessment, and stores the same diagnoses
on the encounter. Whether the technician's screen shows a warning is decided
in `Backend.Update` (the `isLabTech` check), which tests cannot import.
-}
lateProteinByLabTechTest : Test
lateProteinByLabTechTest =
    describe "protein result entered by a lab technician"
        [ test "When a lab technician enters the protein result, there is no warning on the technician's screen. The nurse finds the hospital referral in Lab Results' Next Steps." <|
            \_ ->
                enterResultLater ( 28, 0 ) 3 (enterProteinByLabTech ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> labResultsHospitalReferral
                    |> List.isEmpty
                    |> Expect.equal False
        , test "lab technician enters protein +1 for a visit at 38 weeks: the nurse finds the hospital referral in Lab Results' Next Steps" <|
            \_ ->
                enterResultLater ( 38, 0 ) 3 (enterProteinByLabTech ProteinPlus1) severeSignsAwaitingProteinVisit
                    |> labResultsHospitalReferral
                    |> List.isEmpty
                    |> Expect.equal False
        ]


{-| The progress report lists the encounter's stored diagnoses that are in
`obstetricalDiagnoses`, labelled with `PrenatalDiagnosisForProgressReport`.
Today's label is "Severe Preeclampsia" (Kinyarwanda "Preklampusi Ikabije").
-}
severePreeclampsiaProgressReportTest : Test
severePreeclampsiaProgressReportTest =
    describe "progress report"
        [ test "The progress report shows severe preeclampsia in all these cases, with the same wording as today." <|
            -- Late protein before and from 37 weeks, protein read at the
            -- visit before and from 37 weeks, headache with blurred vision,
            -- and protein entered by a lab technician.
            \_ ->
                [ enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                , enterResultLater ( 38, 0 ) 3 (enterProteinInLabResults ProteinPlus1) severeSignsAwaitingProteinVisit
                , enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12) severePreeclampsiaAtVisit
                , enterResultLater ( 38, 0 ) 3 (enterHemoglobin 12) severePreeclampsiaAtVisit
                , enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12) (headacheBlurredVisionVisit withUrineDipstickSentToLab)
                , enterResultLater ( 28, 0 ) 3 (enterProteinByLabTech ProteinPlus1) severeSignsAwaitingProteinVisit
                ]
                    |> List.map
                        (severePreeclampsiaAfterEntry
                            >> List.filter (\diagnosis -> List.member diagnosis obstetricalDiagnoses)
                            >> List.map progressReportWording
                        )
                    |> Expect.equal
                        (List.repeat 6 [ ( "Severe Preeclampsia", "Preklampusi Ikabije" ) ])
        ]



-- PREECLAMPSIA RISK FOUND AFTER THE VISIT: ASPIRIN
--
-- High risk of preeclampsia is diagnosed once per pregnancy, and Aspirin is
-- offered in the Next Steps of the phase where it is diagnosed. Hypertension
-- or diabetes found during the encounter gives the risk from week 12.
--
-- Two of those findings arrive after the visit's own activities are done:
--   * the blood pressure recheck: a borderline reading (140-159 / 90-109) at
--     the visit asks for a second reading, recorded in the encounter's
--     Examination after the visit is finished; when it is borderline again,
--     it is hypertension (chronic before week 20, gestational from week 20);
--   * a blood sugar test sent to the lab (or urine glucose, when no blood
--     sugar test was done), whose result is entered later in Lab Results.
--
-- Every save reassesses the whole encounter with
-- `generatePrenatalDiagnosesForNurse` and stores the outcome. The Next Steps
-- that follow the recheck or the result ask for the medications that
-- `resolveRequiredMedicationsSet English _ PrenatalEncounterPhaseRecurrent`
-- returns on the encounter carrying the stored outcome (`result.saved`); the
-- visit's own Next Steps ask for what `PrenatalEncounterPhaseInitial` returns
-- on the encounter carrying the visit-day set (`result.visit`).
--
-- Each scenario reuses `enterResultLater`: the visit measurements are assessed
-- on the visit day, the recheck or result is entered, the encounter (closed on
-- the visit day) is assessed again. A recheck is entered on the visit day.
--
-- Oracle: issue #2508, "Expected behaviour". A test named after a criterion
-- carries the criterion's words; the others are boundary cases around it.


{-| The two high risk of preeclampsia diagnoses the app knows today.
-}
highRiskOfPreeclampsiaVariants : List PrenatalDiagnosis
highRiskOfPreeclampsiaVariants =
    [ DiagnosisHighRiskOfPreeclampsiaInitialPhase
    , DiagnosisHighRiskOfPreeclampsiaRecurrentPhase
    ]


highRiskOfPreeclampsiaIn : EverySet PrenatalDiagnosis -> Bool
highRiskOfPreeclampsiaIn diagnoses =
    List.any (\diagnosis -> EverySet.member diagnosis diagnoses) highRiskOfPreeclampsiaVariants


{-| Any preeclampsia risk (high or moderate) in a diagnosis set.
-}
preeclampsiaRiskIn : EverySet PrenatalDiagnosis -> Bool
preeclampsiaRiskIn diagnoses =
    List.any (\diagnosis -> EverySet.member diagnosis diagnoses) preeclampsiaRiskDiagnoses


{-| Whether the Next Steps of the given phase offer Aspirin.
-}
aspirinOffered : PrenatalEncounterPhase -> AssembledData -> Bool
aspirinOffered phase assembled =
    resolveRequiredMedicationsSet English visitDay phase assembled
        |> List.any (\( _, medications, _ ) -> List.member Aspirin medications)


{-| Aspirin in the visit's own Next Steps, read with the visit-day diagnoses.
-}
aspirinAtVisit : LateResult -> Bool
aspirinAtVisit result =
    aspirinOffered PrenatalEncounterPhaseInitial result.visit


{-| Aspirin in the Next Steps that follow the recheck or Lab Results, read
with the diagnoses stored after the reassessment.
-}
aspirinAfterRecheckOrResult : LateResult -> Bool
aspirinAfterRecheckOrResult result =
    aspirinOffered PrenatalEncounterPhaseRecurrent result.saved


{-| Vitals holding the visit's blood pressure (sys, dia) and, once taken, the
recheck's.
-}
withBloodPressures : ( Float, Float ) -> Maybe ( Float, Float ) -> PrenatalMeasurements -> PrenatalMeasurements
withBloodPressures ( sys, dia ) recheck measurements =
    let
        visitReading =
            TestFixtures.vitalsValueWith sys dia
    in
    { measurements
        | vitals =
            TestFixtures.wrapMeasurement visitDay
                { visitReading
                    | sysRepeated = Maybe.map Tuple.first recheck
                    , diaRepeated = Maybe.map Tuple.second recheck
                }
    }


{-| A visit at `ega` with the borderline blood pressure `visitReading` (and
the other given measurements); after the visit, the recheck reads
`recheckReading`.
-}
recheckReadsAt : ( Int, Int ) -> ( Float, Float ) -> ( Float, Float ) -> PrenatalMeasurements -> LateResult
recheckReadsAt ega visitReading recheckReading visitMeasurements =
    enterResultLater ega
        0
        (withBloodPressures visitReading (Just recheckReading))
        (withBloodPressures visitReading Nothing visitMeasurements)


{-| The recheck confirms the visit's borderline reading.
-}
recheckConfirmsAt : ( Int, Int ) -> ( Float, Float ) -> PrenatalMeasurements -> LateResult
recheckConfirmsAt ega reading =
    recheckReadsAt ega reading reading


{-| The issue's reading: 145/95 at the visit and again at the recheck.
-}
recheckConfirms145Over95At : ( Int, Int ) -> LateResult
recheckConfirms145Over95At ega =
    recheckConfirmsAt ega ( 145, 95 ) emptyPrenatalMeasurements


{-| A visit at `ega` that sent a fasting blood sugar test to the lab; the
given count is entered later in Lab Results (above 126 is diabetes).
-}
bloodSugarResultLaterAt : ( Int, Int ) -> Float -> PrenatalMeasurements -> LateResult
bloodSugarResultLaterAt ega count visitMeasurements =
    enterResultLater ega 3 (enterRandomBloodSugar count) (withPendingRandomBloodSugar visitMeasurements)


{-| A blood sugar test that was not done, stored with the reason.
-}
randomBloodSugarNotDoneValue : RandomBloodSugarTestValue PrenatalEncounterId
randomBloodSugarNotDoneValue =
    { executionNote = TestNoteLackOfReagents
    , executionDate = Nothing
    , testPrerequisites = Nothing
    , sugarCount = Nothing
    , originatingEncounter = Nothing
    }


withRandomBloodSugarNotDone : PrenatalMeasurements -> PrenatalMeasurements
withRandomBloodSugarNotDone measurements =
    { measurements | randomBloodSugarTest = TestFixtures.wrapMeasurement visitDay randomBloodSugarNotDoneValue }


{-| The nurse enters the urine glucose on the encounter's Lab Results page.
-}
enterUrineGlucoseInLabResults : GlucoseValue -> PrenatalMeasurements -> PrenatalMeasurements
enterUrineGlucoseInLabResults glucose measurements =
    { measurements
        | urineDipstickTest =
            TestFixtures.wrapMeasurement visitDay { urineDipstickSentToLabValue | glucose = Just glucose }
    }


{-| A visit at `ega` that sent the urine dipstick to the lab, with the blood
sugar test step given; the urine glucose is entered later in Lab Results.
-}
urineGlucoseResultLaterAt : ( Int, Int ) -> (PrenatalMeasurements -> PrenatalMeasurements) -> GlucoseValue -> LateResult
urineGlucoseResultLaterAt ega withBloodSugarStep glucose =
    emptyPrenatalMeasurements
        |> withBloodSugarStep
        |> withUrineDipstickSentToLab
        |> enterResultLater ega 3 (enterUrineGlucoseInLabResults glucose)


{-| A fasting blood sugar read at the visit (immediate result).
-}
withImmediateRandomBloodSugar : Float -> PrenatalMeasurements -> PrenatalMeasurements
withImmediateRandomBloodSugar count measurements =
    { measurements
        | randomBloodSugarTest =
            TestFixtures.wrapMeasurement visitDay
                { pendingRandomBloodSugarValue
                    | testPrerequisites = Just (EverySet.fromList [ PrerequisiteFastFor12h, PrerequisiteImmediateResult ])
                    , sugarCount = Just count
                }
    }


{-| An obstetrical exam finding twins.
-}
withTwins : PrenatalMeasurements -> PrenatalMeasurements
withTwins measurements =
    { measurements
        | obstetricalExam =
            wrapMeasurement
                { fundalPalpable = True
                , fundalHeight = Just (HeightInCm 30)
                , fetalPresentation = Twins
                , fetalMovement = True
                , fetalHeartRate = 140
                , cSectionScar = NoScar
                }
    }


{-| A medical history carrying the given sign.
-}
withMedicalHistorySign : MedicalHistorySign -> PrenatalMeasurements -> PrenatalMeasurements
withMedicalHistorySign sign measurements =
    { measurements
        | medicalHistory =
            wrapMeasurement
                { signs = EverySet.singleton sign
                , physicalConditions = EverySet.singleton NoMedicalHistoryPhysicalCondition
                , infectiousDiseases = EverySet.singleton NoMedicalHistoryInfectiousDisease
                , mentalHealthIssues = EverySet.singleton NoMedicalHistoryMentalHealthIssue
                , preeclampsiaInFamily = DoesNotOccur
                }
    }


{-| The histories that give high risk of preeclampsia at the visit, by name.
-}
highRiskHistories : List ( String, PrenatalMeasurements -> PrenatalMeasurements )
highRiskHistories =
    [ ( "preeclampsia in a previous pregnancy", withPreeclampsiaRiskHistory ObstetricHistoryPreeclampsiaPreviousPregnancy Neither )
    , ( "twins", withTwins )
    , ( "hypertension before pregnancy", withMedicalHistorySign HypertensionBeforePregnancy )
    , ( "diabetes before pregnancy", withMedicalHistorySign Diabetes )
    ]


{-| The names of the expected findings that are absent.
-}
missing : List ( String, Bool ) -> List String
missing =
    List.filter (Tuple.second >> not) >> List.map Tuple.first


{-| The names of the findings that are present.
-}
present : List ( String, Bool ) -> List String
present =
    List.filter Tuple.second >> List.map Tuple.first


preeclampsiaRiskAfterTheVisitTest : Test
preeclampsiaRiskAfterTheVisitTest =
    describe "preeclampsia risk found at the recheck or from a later result"
        [ riskAtRecheckFrom20WeeksTest
        , riskAtRecheckFrom12To19WeeksTest
        , riskFromLaterResultTest
        , noRiskBefore12WeeksTest
        , riskAtVisitAsTodayTest
        , riskFromHistoryStaysAtVisitTest
        , preeclampsiaFoundAfterVisitTest
        , preeclampsiaRiskProgressReportTest
        ]


riskAtRecheckFrom20WeeksTest : Test
riskAtRecheckFrom20WeeksTest =
    let
        -- What the recheck should bring, each named, so a failure lists the
        -- missing ones.
        hypertension result =
            [ ( "gestational hypertension", EverySet.member DiagnosisGestationalHypertensionAfterRecheck result.afterEntry )
            , ( "hypertension treatment after the recheck", diagnosedHypertension PrenatalEncounterPhaseRecurrent result.saved )
            ]

        -- What the recheck should not bring, each named, so a failure lists
        -- the ones that showed up.
        risk result =
            [ ( "high risk of preeclampsia", highRiskOfPreeclampsiaIn result.afterEntry )
            , ( "moderate risk of preeclampsia", EverySet.member DiagnosisModerateRiskOfPreeclampsia result.afterEntry )
            , ( "Aspirin after the recheck", aspirinAfterRecheckOrResult result )
            ]

        -- (expected findings that are missing, unexpected findings present)
        outcome result =
            ( missing (hypertension result), present (risk result) )
    in
    describe "recheck from week 20"
        [ test "Gestational hypertension found at the blood-pressure recheck gives no \"high risk of preeclampsia\" and no Aspirin." <|
            -- The issue's reading: 145/95 at a visit at 28 weeks, and again
            -- at the recheck. Nothing else is recorded. The hypertension
            -- itself is still diagnosed and treated.
            \_ ->
                recheckConfirms145Over95At ( 28, 0 )
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "recheck at 20 weeks 0 days: gestational hypertension, no risk, no Aspirin after the recheck" <|
            \_ ->
                recheckConfirms145Over95At ( 20, 0 )
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "recheck at 38 weeks: gestational hypertension, no risk, no Aspirin after the recheck" <|
            \_ ->
                recheckConfirms145Over95At ( 38, 0 )
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "lowest borderline systolic (140/85 at visit and recheck) at 28 weeks: no risk, no Aspirin after the recheck" <|
            \_ ->
                recheckConfirmsAt ( 28, 0 ) ( 140, 85 ) emptyPrenatalMeasurements
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "lowest borderline diastolic (130/90 at visit and recheck) at 28 weeks: no risk, no Aspirin after the recheck" <|
            \_ ->
                recheckConfirmsAt ( 28, 0 ) ( 130, 90 ) emptyPrenatalMeasurements
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "highest borderline reading (159/109 at visit and recheck) at 28 weeks: no risk, no Aspirin after the recheck" <|
            \_ ->
                recheckConfirmsAt ( 28, 0 ) ( 159, 109 ) emptyPrenatalMeasurements
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "a normal visit reading (120/80) and 145/80 at the recheck at 28 weeks: gestational hypertension, no risk, no Aspirin after the recheck" <|
            \_ ->
                recheckReadsAt ( 28, 0 ) ( 120, 80 ) ( 145, 80 ) emptyPrenatalMeasurements
                    |> outcome
                    |> Expect.equal ( [], [] )
        , test "the borderline visit reading alone gives no risk and no Aspirin at the visit: the recheck is still to come" <|
            \_ ->
                let
                    result =
                        recheckConfirms145Over95At ( 28, 0 )
                in
                ( preeclampsiaRiskIn result.visitDayDiagnoses, aspirinAtVisit result )
                    |> Expect.equal ( False, False )
        , test "guard: a normal recheck (135/85) after 145/95 at 28 weeks gives no hypertension, no risk and no Aspirin" <|
            \_ ->
                let
                    result =
                        recheckReadsAt ( 28, 0 ) ( 145, 95 ) ( 135, 85 ) emptyPrenatalMeasurements
                in
                ( present (hypertension result), present (risk result) )
                    |> Expect.equal ( [], [] )
        ]


riskAtRecheckFrom12To19WeeksTest : Test
riskAtRecheckFrom12To19WeeksTest =
    let
        -- What the recheck should bring, each named, so a failure lists the
        -- missing ones.
        outcome result =
            [ ( "chronic hypertension", EverySet.member DiagnosisChronicHypertensionAfterRecheck result.afterEntry )
            , ( "high risk of preeclampsia", highRiskOfPreeclampsiaIn result.afterEntry )
            , ( "Aspirin after the recheck", aspirinAfterRecheckOrResult result )
            , ( "hypertension treatment after the recheck", diagnosedHypertension PrenatalEncounterPhaseRecurrent result.saved )
            ]
    in
    describe "recheck between weeks 12 and 19"
        [ test "Between 12 and 19 weeks, the same recheck gives chronic hypertension and high risk of preeclampsia, and Aspirin is offered in the same place." <|
            \_ ->
                recheckConfirms145Over95At ( 16, 0 )
                    |> outcome
                    |> missing
                    |> Expect.equal []
        , test "recheck at 12 weeks 0 days: chronic hypertension, high risk, Aspirin after the recheck" <|
            \_ ->
                recheckConfirms145Over95At ( 12, 0 )
                    |> outcome
                    |> missing
                    |> Expect.equal []
        , test "recheck at 19 weeks 6 days: chronic hypertension, high risk, Aspirin after the recheck" <|
            \_ ->
                recheckConfirms145Over95At ( 19, 6 )
                    |> outcome
                    |> missing
                    |> Expect.equal []
        ]


riskFromLaterResultTest : Test
riskFromLaterResultTest =
    let
        -- (high risk of preeclampsia, Aspirin in Lab Results' Next Steps)
        outcome result =
            ( highRiskOfPreeclampsiaIn result.afterEntry
            , aspirinAfterRecheckOrResult result
            )
    in
    describe "later blood sugar or urine glucose result"
        [ test "At 12 weeks or later, a blood sugar test sent for later results whose result, entered in Lab Results, shows diabetes gives diabetes and high risk of preeclampsia. Lab Results' Next Steps offer Aspirin." <|
            -- Visit at 28 weeks; fasting blood sugar 130 entered later.
            \_ ->
                let
                    result =
                        bloodSugarResultLaterAt ( 28, 0 ) 130 emptyPrenatalMeasurements
                in
                ( EverySet.member DiagnosisGestationalDiabetesRecurrentPhase result.afterEntry
                , outcome result
                )
                    |> Expect.equal ( True, ( True, True ) )
        , test "The same applies to urine glucose +2 or more when no blood sugar test was done." <|
            -- Visit at 28 weeks; the blood sugar test was not done (lack of
            -- reagents); the urine dipstick went to the lab and urine glucose
            -- +2 is entered later.
            \_ ->
                let
                    result =
                        urineGlucoseResultLaterAt ( 28, 0 ) withRandomBloodSugarNotDone GlucosePlus2
                in
                ( EverySet.member DiagnosisGestationalDiabetesRecurrentPhase result.afterEntry
                , outcome result
                )
                    |> Expect.equal ( True, ( True, True ) )
        , test "Lab Results' Next Steps show the medication task for the Aspirin a later blood sugar result calls for" <|
            \_ ->
                bloodSugarResultLaterAt ( 28, 0 ) 130 emptyPrenatalMeasurements
                    |> .saved
                    |> Pages.Prenatal.RecurrentActivity.Utils.resolveNextStepsTasks visitDay False
                    |> List.member Pages.Prenatal.RecurrentActivity.Types.NextStepsMedicationDistribution
                    |> Expect.equal True
        , test "blood sugar from a visit at 14 weeks, entered later: diabetes, high risk, Aspirin in Lab Results' Next Steps" <|
            \_ ->
                let
                    result =
                        bloodSugarResultLaterAt ( 14, 0 ) 130 emptyPrenatalMeasurements
                in
                ( EverySet.member DiagnosisDiabetesRecurrentPhase result.afterEntry
                , outcome result
                )
                    |> Expect.equal ( True, ( True, True ) )
        , test "blood sugar from a visit at 12 weeks 0 days, entered later: high risk, Aspirin in Lab Results' Next Steps" <|
            \_ ->
                bloodSugarResultLaterAt ( 12, 0 ) 130 emptyPrenatalMeasurements
                    |> outcome
                    |> Expect.equal ( True, True )
        , test "urine glucose +4 entered later at 28 weeks, no blood sugar test done: high risk, Aspirin in Lab Results' Next Steps" <|
            \_ ->
                urineGlucoseResultLaterAt ( 28, 0 ) withRandomBloodSugarNotDone GlucosePlus4
                    |> outcome
                    |> Expect.equal ( True, True )
        , test "guard: urine glucose +1 entered later, no blood sugar test done: no diabetes, no risk, no Aspirin" <|
            \_ ->
                let
                    result =
                        urineGlucoseResultLaterAt ( 28, 0 ) withRandomBloodSugarNotDone GlucosePlus1
                in
                ( EverySet.member DiagnosisGestationalDiabetesRecurrentPhase result.afterEntry
                , outcome result
                )
                    |> Expect.equal ( False, ( False, False ) )
        , test "guard: urine glucose +2 entered later when the blood sugar test was done and normal: the blood sugar decides, no risk, no Aspirin" <|
            \_ ->
                urineGlucoseResultLaterAt ( 28, 0 ) (enterRandomBloodSugar 90) GlucosePlus2
                    |> outcome
                    |> Expect.equal ( False, False )
        , test "guard: a normal blood sugar entered later at 28 weeks: no risk, no Aspirin" <|
            \_ ->
                bloodSugarResultLaterAt ( 28, 0 ) 90 emptyPrenatalMeasurements
                    |> outcome
                    |> Expect.equal ( False, False )
        ]


noRiskBefore12WeeksTest : Test
noRiskBefore12WeeksTest =
    let
        -- (any preeclampsia risk, Aspirin after the recheck or result)
        outcome result =
            ( preeclampsiaRiskIn result.afterEntry
            , aspirinAfterRecheckOrResult result
            )
    in
    describe "before week 12"
        [ test "Before 12 weeks, neither the recheck nor a later result gives a preeclampsia risk." <|
            -- Recheck at 11 weeks 6 days; blood sugar and urine glucose from
            -- a visit at 11 weeks 6 days, entered later.
            \_ ->
                [ recheckConfirms145Over95At ( 11, 6 )
                , bloodSugarResultLaterAt ( 11, 6 ) 130 emptyPrenatalMeasurements
                , urineGlucoseResultLaterAt ( 11, 6 ) withRandomBloodSugarNotDone GlucosePlus2
                ]
                    |> List.map outcome
                    |> Expect.equal (List.repeat 3 ( False, False ))
        , test "guard: recheck at 11 weeks 6 days still gives chronic hypertension" <|
            \_ ->
                recheckConfirms145Over95At ( 11, 6 )
                    |> .afterEntry
                    |> EverySet.member DiagnosisChronicHypertensionAfterRecheck
                    |> Expect.equal True
        , test "guard: blood sugar from a visit at 8 weeks, entered later, still gives diabetes" <|
            \_ ->
                let
                    result =
                        bloodSugarResultLaterAt ( 8, 0 ) 130 emptyPrenatalMeasurements
                in
                ( EverySet.member DiagnosisDiabetesRecurrentPhase result.afterEntry, outcome result )
                    |> Expect.equal ( True, ( False, False ) )
        ]


riskAtVisitAsTodayTest : Test
riskAtVisitAsTodayTest =
    let
        -- (high risk among the visit-day diagnoses, Aspirin at the visit)
        atVisit result =
            ( highRiskOfPreeclampsiaIn result.visitDayDiagnoses
            , aspirinAtVisit result
            )
    in
    describe "risk found at the visit"
        [ test "A blood pressure of 160/110 or more at a visit before 20 weeks (chronic hypertension), or a blood sugar result read at the visit that shows diabetes, still gives high risk of preeclampsia at the visit, with Aspirin in the visit's Next Steps, as today." <|
            -- 165/115 at 16 weeks; fasting blood sugar 130 read at the visit
            -- at 28 weeks. A hemoglobin test goes to the lab so a result can
            -- be entered later. The same blood pressure from 20 weeks on is
            -- gestational hypertension, covered by
            -- `gestationalHypertensionAndPreeclampsiaRiskTest`.
            \_ ->
                [ enterResultLater ( 16, 0 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                , enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12) (withImmediateRandomBloodSugar 130 (withPendingHemoglobin emptyPrenatalMeasurements))
                ]
                    |> List.map atVisit
                    |> Expect.equal (List.repeat 2 ( True, True ))
        , test "160/110 at the visit at 16 weeks, a later hemoglobin result: Lab Results' Next Steps do not offer Aspirin a second time" <|
            \_ ->
                enterResultLater ( 16, 0 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                    |> aspirinAfterRecheckOrResult
                    |> Expect.equal False
        , test "blood sugar read at the visit at 28 weeks shows diabetes, a later hemoglobin result: Lab Results' Next Steps do not offer Aspirin a second time" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withPendingHemoglobin
                    |> withImmediateRandomBloodSugar 130
                    |> enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12)
                    |> aspirinAfterRecheckOrResult
                    |> Expect.equal False
        ]


riskFromHistoryStaysAtVisitTest : Test
riskFromHistoryStaysAtVisitTest =
    let
        -- Each history at a visit at 28 weeks, followed by a borderline
        -- reading confirmed at the recheck, or by a blood sugar result
        -- showing diabetes entered later.
        scenarios =
            List.concatMap
                (\( name, withHistory ) ->
                    [ ( name ++ ", then the recheck", recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (withHistory emptyPrenatalMeasurements) )
                    , ( name ++ ", then a later blood sugar result", bloodSugarResultLaterAt ( 28, 0 ) 130 (withHistory emptyPrenatalMeasurements) )
                    ]
                )
                highRiskHistories

        firstVisitWith diagnosis =
            { startDate = Date.add Date.Weeks -8 visitDay
            , diagnoses = EverySet.singleton diagnosis
            , pastDiagnoses = EverySet.empty
            , measurements = emptyPrenatalMeasurements
            }

        recheckAfterRiskAtFirstVisit diagnosis =
            emptyPrenatalMeasurements
                |> withBloodPressures ( 145, 95 ) Nothing
                |> enterResultLaterAfter [ firstVisitWith diagnosis ] ( 28, 0 ) 0 (withBloodPressures ( 145, 95 ) (Just ( 145, 95 )))
    in
    describe "risk found at the visit from history"
        [ test "A risk found at the visit from history (preeclampsia in a previous pregnancy, twins, hypertension or diabetes before pregnancy) stays a visit diagnosis. A recheck or a later result on the same day does not offer Aspirin a second time." <|
            \_ ->
                scenarios
                    |> List.map (\( name, result ) -> ( name, aspirinAtVisit result, aspirinAfterRecheckOrResult result ))
                    |> Expect.equal (List.map (\( name, _ ) -> ( name, True, False )) scenarios)
        , test "the risk from history is still the visit's diagnosis after the recheck or the later result" <|
            \_ ->
                scenarios
                    |> List.map
                        (\( name, result ) ->
                            ( name
                            , EverySet.member DiagnosisHighRiskOfPreeclampsiaInitialPhase result.afterEntry
                            , EverySet.member DiagnosisHighRiskOfPreeclampsiaRecurrentPhase result.afterEntry
                            )
                        )
                    |> Expect.equal (List.map (\( name, _ ) -> ( name, True, False )) scenarios)
        , test "guard: high risk found at an earlier visit: this visit's recheck gives no risk again and no Aspirin" <|
            -- The earlier visit may hold either high risk diagnosis.
            \_ ->
                highRiskOfPreeclampsiaVariants
                    |> List.map
                        (recheckAfterRiskAtFirstVisit
                            >> (\result -> ( highRiskOfPreeclampsiaIn result.afterEntry, aspirinAfterRecheckOrResult result ))
                        )
                    |> Expect.equal [ ( False, False ), ( False, False ) ]
        ]


preeclampsiaFoundAfterVisitTest : Test
preeclampsiaFoundAfterVisitTest =
    let
        moderatePreeclampsiaVariants =
            [ DiagnosisModeratePreeclampsiaInitialPhase
            , DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus
            , DiagnosisModeratePreeclampsiaRecurrentPhase
            , DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus
            ]

        -- (moderate preeclampsia, any preeclampsia risk, Aspirin after the
        -- recheck or result)
        outcome result =
            ( List.any (\diagnosis -> EverySet.member diagnosis result.afterEntry) moderatePreeclampsiaVariants
            , preeclampsiaRiskIn result.afterEntry
            , aspirinAfterRecheckOrResult result
            )
    in
    describe "preeclampsia found at the recheck or from the later result"
        [ test "When preeclampsia is found at the recheck or from the later result, no preeclampsia risk is given, as today." <|
            -- At 28 weeks, 145/95 at the visit:
            --   * urine protein +1 read at the visit, the recheck confirms;
            --   * urine protein +1 entered in Lab Results first, the recheck
            --     confirms afterwards;
            --   * the recheck confirms first (its reassessment stored), then
            --     urine protein +1 is entered in Lab Results.
            \_ ->
                [ recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (withUrineProtein ProteinPlus1 emptyPrenatalMeasurements)
                , recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (enterProteinInLabResults ProteinPlus1 (withUrineDipstickSentToLab emptyPrenatalMeasurements))
                , emptyPrenatalMeasurements
                    |> withBloodPressures ( 145, 95 ) (Just ( 145, 95 ))
                    |> withUrineDipstickSentToLab
                    |> enterResultLater ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                ]
                    |> List.map outcome
                    |> Expect.equal (List.repeat 3 ( True, False, False ))
        ]


{-| The progress report lists the encounter's diagnoses found in
`obstetricalDiagnoses`, labelled with `PrenatalDiagnosisForProgressReport`.
Today's label is "High Risk of Preeclampsia" (Kinyarwanda "Afite ibyago
byinshi byo kugira Preklampusi"). The wording is matched, not the variant, so
the test reads the label whichever diagnosis carries it.
-}
preeclampsiaRiskProgressReportTest : Test
preeclampsiaRiskProgressReportTest =
    let
        label =
            ( "High Risk of Preeclampsia", "Afite ibyago byinshi byo kugira Preklampusi" )

        labelsShown result =
            EverySet.toList result.afterEntry
                |> List.filter (\diagnosis -> List.member diagnosis obstetricalDiagnoses)
                |> List.map progressReportWording
                |> List.filter ((==) label)
    in
    describe "progress report"
        [ test "The progress report shows \"High Risk of Preeclampsia\" with the same wording in all these cases." <|
            -- Recheck at 16 weeks; blood sugar and urine glucose entered
            -- later; 160/110 at 16 weeks and blood sugar read at the visit;
            -- history at the visit followed by the recheck.
            \_ ->
                [ recheckConfirms145Over95At ( 16, 0 )
                , bloodSugarResultLaterAt ( 28, 0 ) 130 emptyPrenatalMeasurements
                , urineGlucoseResultLaterAt ( 28, 0 ) withRandomBloodSugarNotDone GlucosePlus2
                , enterResultLater ( 16, 0 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                , enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12) (withImmediateRandomBloodSugar 130 (withPendingHemoglobin emptyPrenatalMeasurements))
                , recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (withTwins emptyPrenatalMeasurements)
                ]
                    |> List.map labelsShown
                    |> Expect.equal (List.repeat 6 [ label ])
        , test "gestational hypertension alone, at the visit or at the recheck, shows no \"High Risk of Preeclampsia\" on the progress report" <|
            -- 165/115 at a visit at 28 weeks; 145/95 confirmed at the recheck
            -- at 28 weeks.
            \_ ->
                [ enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12) highBloodPressureVisit
                , recheckConfirms145Over95At ( 28, 0 )
                ]
                    |> List.map labelsShown
                    |> Expect.equal [ [], [] ]
        ]



-- GESTATIONAL HYPERTENSION AND THE RISK OF PREECLAMPSIA
--
-- High risk of preeclampsia comes from chronic hypertension only:
-- "Hypertension before pregnancy" in Medical History, or high blood pressure
-- found before 20 weeks. High blood pressure first found at 20 weeks or later
-- is gestational hypertension, which is no high-risk condition by itself.
--
-- A blood pressure of 160/110 or more is hypertension at the visit; a
-- borderline one (140-159 / 90-109) is hypertension once the recheck confirms
-- it. Ages are (weeks, days) of EGA on the visit day. The risk diagnoses start
-- at week 12.
--
-- Each scenario reads the risk twice: among the visit-day diagnoses, with the
-- Aspirin of the visit's Next Steps, and among the diagnoses after the recheck
-- or the later result, with the Aspirin of the Next Steps that follow it.


{-| The preeclampsia risk a diagnosis set holds: "high", "moderate", "none",
or "high and moderate" (which the app never shows together).
-}
preeclampsiaRiskLevel : EverySet PrenatalDiagnosis -> String
preeclampsiaRiskLevel diagnoses =
    let
        moderate =
            EverySet.member DiagnosisModerateRiskOfPreeclampsia diagnoses
    in
    if highRiskOfPreeclampsiaIn diagnoses then
        if moderate then
            "high and moderate"

        else
            "high"

    else if moderate then
        "moderate"

    else
        "none"


{-| (risk among the visit-day diagnoses, Aspirin in the visit's Next Steps)
-}
riskAtVisit : LateResult -> ( String, Bool )
riskAtVisit result =
    ( preeclampsiaRiskLevel result.visitDayDiagnoses, aspirinAtVisit result )


{-| (risk after the recheck or the later result, Aspirin in the Next Steps
that follow it). A risk found at the visit stays the visit's diagnosis, so
its Aspirin is not offered here a second time.
-}
riskAfterwards : LateResult -> ( String, Bool )
riskAfterwards result =
    ( preeclampsiaRiskLevel result.afterEntry, aspirinAfterRecheckOrResult result )


{-| A visit at `ega` reading 165/115, with the other given findings; a
hemoglobin result is entered later.
-}
highBloodPressureAt : ( Int, Int ) -> (PrenatalMeasurements -> PrenatalMeasurements) -> LateResult
highBloodPressureAt ega withOtherFindings =
    enterResultLater ega 3 (enterHemoglobin 12) (withOtherFindings highBloodPressureVisit)


{-| An earlier nurse visit of the pregnancy, the given number of weeks before
`visitDay`, that stored the given diagnoses and recorded the given
measurements.
-}
earlierVisit : Int -> List PrenatalDiagnosis -> PrenatalMeasurements -> PreviousEncounterData
earlierVisit weeksEarlier diagnoses measurements =
    { startDate = Date.add Date.Weeks -weeksEarlier visitDay
    , diagnoses = EverySet.fromList diagnoses
    , pastDiagnoses = EverySet.empty
    , measurements = measurements
    }


{-| A visit at `ega` with the given findings, eight weeks after an earlier
visit that stored the given diagnoses. A hemoglobin result is entered later.
-}
laterVisitAt : ( Int, Int ) -> List PrenatalDiagnosis -> (PrenatalMeasurements -> PrenatalMeasurements) -> LateResult
laterVisitAt ega earlierDiagnoses withFindings =
    emptyPrenatalMeasurements
        |> withFindings
        |> withPendingHemoglobin
        |> enterResultLaterAfter [ earlierVisit 8 earlierDiagnoses emptyPrenatalMeasurements ] ega 3 (enterHemoglobin 12)


{-| A visit at `ega`, eight weeks after an earlier visit that stored the given
diagnoses, reading 145/95 at the visit and again at the recheck.
-}
laterVisitRecheckAt : ( Int, Int ) -> List PrenatalDiagnosis -> (PrenatalMeasurements -> PrenatalMeasurements) -> LateResult
laterVisitRecheckAt ega earlierDiagnoses withFindings =
    emptyPrenatalMeasurements
        |> withFindings
        |> withBloodPressures ( 145, 95 ) Nothing
        |> enterResultLaterAfter [ earlierVisit 8 earlierDiagnoses emptyPrenatalMeasurements ] ega 0 (withBloodPressures ( 145, 95 ) (Just ( 145, 95 )))


gestationalHypertensionDiagnoses : List PrenatalDiagnosis
gestationalHypertensionDiagnoses =
    [ DiagnosisGestationalHypertensionImmediate
    , DiagnosisGestationalHypertensionAfterRecheck
    ]


chronicHypertensionDiagnoses : List PrenatalDiagnosis
chronicHypertensionDiagnoses =
    [ DiagnosisChronicHypertensionImmediate
    , DiagnosisChronicHypertensionAfterRecheck
    ]


{-| A medical history with no sign of its own and preeclampsia in the family:
a moderate-risk condition.
-}
withPreeclampsiaInFamily : PrenatalMeasurements -> PrenatalMeasurements
withPreeclampsiaInFamily measurements =
    { measurements
        | medicalHistory =
            wrapMeasurement
                { signs = EverySet.singleton NoMedicalHistorySigns
                , physicalConditions = EverySet.singleton NoMedicalHistoryPhysicalCondition
                , infectiousDiseases = EverySet.singleton NoMedicalHistoryInfectiousDisease
                , mentalHealthIssues = EverySet.singleton NoMedicalHistoryMentalHealthIssue
                , preeclampsiaInFamily = DoesOccur
                }
    }


{-| The high-risk conditions other than hypertension that a history or an exam
records, by name.
-}
otherHighRiskConditions : List ( String, PrenatalMeasurements -> PrenatalMeasurements )
otherHighRiskConditions =
    [ ( "preeclampsia in a previous pregnancy", withPreeclampsiaRiskHistory ObstetricHistoryPreeclampsiaPreviousPregnancy Neither )
    , ( "twins", withTwins )
    , ( "diabetes before pregnancy", withMedicalHistorySign Diabetes )
    , ( "renal disease", withMedicalHistorySign RenalDisease )
    , ( "autoimmune disease", withMedicalHistorySign AutoimmuneDisease )
    ]


{-| The conditions that give only moderate risk of preeclampsia, by name.
-}
moderateRiskConditions : List ( String, PrenatalMeasurements -> PrenatalMeasurements )
moderateRiskConditions =
    [ ( "more than 10 years since the previous delivery", withPreeclampsiaRiskHistory NoObstetricHistoryStep2Sign MoreThan10Years )
    , ( "low birth weight child at the previous delivery", withPreeclampsiaRiskHistory ObstetricHistoryChildWithLowBirthweightPreviousDelivery Neither )
    , ( "preeclampsia in the family", withPreeclampsiaInFamily )
    ]


{-| Runs each forEachNamed scenario and pairs the name with what it gives.
-}
forEachNamed : (a -> b) -> List ( String, a ) -> List ( String, b )
forEachNamed func =
    List.map (Tuple.mapSecond func)


{-| The same forEachNamed scenarios, each expected to give `expected`.
-}
allGive : b -> List ( String, a ) -> List ( String, b )
allGive expected =
    List.map (Tuple.mapSecond (always expected))


gestationalHypertensionAndPreeclampsiaRiskTest : Test
gestationalHypertensionAndPreeclampsiaRiskTest =
    describe "gestational hypertension and the risk of preeclampsia"
        [ gestationalHypertensionAloneTest
        , gestationalHypertensionAtEarlierVisitTest
        , chronicHypertensionStillHighRiskTest
        , chronicHypertensionAtEarlierVisitTest
        , hypertensionBeforePregnancyTest
        , gestationalHypertensionWithHighRiskConditionTest
        , gestationalHypertensionWithModerateRiskConditionTest
        , diabetesCountsAsBeforeTest
        ]


gestationalHypertensionAloneTest : Test
gestationalHypertensionAloneTest =
    let
        -- (gestational hypertension diagnosed at the visit, risk and Aspirin
        -- at the visit, risk and Aspirin after the later result)
        outcome result =
            ( EverySet.member DiagnosisGestationalHypertensionImmediate result.visitDayDiagnoses
            , riskAtVisit result
            , riskAfterwards result
            )

        noRisk =
            ( True, ( "none", False ), ( "none", False ) )
    in
    describe "gestational hypertension alone"
        [ test "High blood pressure first found at 20 weeks or later (gestational hypertension), with no other high-risk condition, gives no \"high risk of preeclampsia\" and no Aspirin." <|
            -- 165/115 at a first visit at 28 weeks, nothing in the histories.
            \_ ->
                highBloodPressureAt ( 28, 0 ) identity
                    |> outcome
                    |> Expect.equal noRisk
        , test "165/115 at 20 weeks 0 days, the first day of gestational hypertension: no risk, no Aspirin" <|
            \_ ->
                highBloodPressureAt ( 20, 0 ) identity
                    |> outcome
                    |> Expect.equal noRisk
        , test "165/115 at 38 weeks: no risk, no Aspirin" <|
            \_ ->
                highBloodPressureAt ( 38, 0 ) identity
                    |> outcome
                    |> Expect.equal noRisk
        , test "the lowest reading that is hypertension at the visit (160/110) at 28 weeks: no risk, no Aspirin" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 160 110
                    |> withPendingHemoglobin
                    |> enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12)
                    |> outcome
                    |> Expect.equal noRisk
        , test "165/115 at 28 weeks with histories filled in and holding no risk condition: no risk, no Aspirin" <|
            -- The other shape of "nothing in the histories": a medical
            -- history answered with no sign, and a second pregnancy whose
            -- obstetric history carries no sign.
            \_ ->
                highBloodPressureAt ( 28, 0 )
                    (withMedicalHistorySign NoMedicalHistorySigns
                        >> withPreeclampsiaRiskHistory NoObstetricHistoryStep2Sign Neither
                    )
                    |> outcome
                    |> Expect.equal noRisk
        , test "165/115 at a second visit at 28 weeks, after a visit that diagnosed nothing: no risk, no Aspirin" <|
            \_ ->
                laterVisitAt ( 28, 0 ) [] (withVitals 165 115)
                    |> outcome
                    |> Expect.equal noRisk
        , test "guard: gestational hypertension found at the visit at 28 weeks is still treated as hypertension" <|
            \_ ->
                highBloodPressureAt ( 28, 0 ) identity
                    |> .visit
                    |> diagnosedHypertension PrenatalEncounterPhaseInitial
                    |> Expect.equal True
        ]


gestationalHypertensionAtEarlierVisitTest : Test
gestationalHypertensionAtEarlierVisitTest =
    let
        -- Each gestational hypertension diagnosis, stored at a visit eight
        -- weeks before this one.
        afterEach scenario =
            List.map (\diagnosis -> scenario [ diagnosis ]) gestationalHypertensionDiagnoses

        -- (risk and Aspirin at the visit, risk and Aspirin afterwards)
        outcome result =
            ( riskAtVisit result, riskAfterwards result )

        noRisk =
            ( ( "none", False ), ( "none", False ) )
    in
    describe "gestational hypertension diagnosed at an earlier visit"
        [ test "Gestational hypertension diagnosed at an earlier visit, with nothing else, gives no high risk at later visits." <|
            -- Diagnosed at 20 weeks (at the visit, or at its recheck); this
            -- visit at 28 weeks records nothing but a pending lab test.
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 28, 0 ) earlier identity)
                    |> List.map outcome
                    |> Expect.equal [ noRisk, noRisk ]
        , test "diagnosed at 30 weeks, a later visit at 38 weeks: no risk, no Aspirin" <|
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 38, 0 ) earlier identity)
                    |> List.map outcome
                    |> Expect.equal [ noRisk, noRisk ]
        , test "the blood pressure is high again (165/115) at the later visit: no risk, no Aspirin" <|
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 28, 0 ) earlier (withVitals 165 115))
                    |> List.map outcome
                    |> Expect.equal [ noRisk, noRisk ]
        , test "the later visit's recheck confirms 145/95: no risk, no Aspirin after the recheck" <|
            \_ ->
                afterEach (\earlier -> laterVisitRecheckAt ( 28, 0 ) earlier identity)
                    |> List.map outcome
                    |> Expect.equal [ noRisk, noRisk ]
        , test "two earlier visits, gestational hypertension at the first and nothing at the second: no risk at the third" <|
            \_ ->
                afterEach
                    (\earlier ->
                        emptyPrenatalMeasurements
                            |> withPendingHemoglobin
                            |> enterResultLaterAfter
                                [ earlierVisit 8 earlier emptyPrenatalMeasurements
                                , earlierVisit 4 [] emptyPrenatalMeasurements
                                ]
                                ( 30, 0 )
                                3
                                (enterHemoglobin 12)
                    )
                    |> List.map outcome
                    |> Expect.equal [ noRisk, noRisk ]
        , test "guard: an earlier visit that stored gestational hypertension together with high risk: the stored risk is not diagnosed again" <|
            -- Diagnoses already stored stay as they are; the later visit adds
            -- no second risk diagnosis, whichever high risk variant is stored.
            \_ ->
                List.concatMap
                    (\highRisk ->
                        afterEach (\earlier -> laterVisitAt ( 28, 0 ) (highRisk :: earlier) identity)
                    )
                    highRiskOfPreeclampsiaVariants
                    |> List.map outcome
                    |> Expect.equal (List.repeat 4 noRisk)
        ]


chronicHypertensionStillHighRiskTest : Test
chronicHypertensionStillHighRiskTest =
    describe "chronic hypertension found at this visit"
        [ test "High blood pressure found before 20 weeks (chronic hypertension), at the visit or at the recheck, still gives high risk and Aspirin." <|
            -- At 16 weeks: 165/115 at the visit gives the risk and Aspirin at
            -- the visit; 145/95 confirmed at the recheck gives them after the
            -- recheck.
            \_ ->
                let
                    atVisit =
                        highBloodPressureAt ( 16, 0 ) identity

                    atRecheck =
                        recheckConfirms145Over95At ( 16, 0 )
                in
                ( ( EverySet.member DiagnosisChronicHypertensionImmediate atVisit.visitDayDiagnoses, riskAtVisit atVisit )
                , ( EverySet.member DiagnosisChronicHypertensionAfterRecheck atRecheck.afterEntry, riskAfterwards atRecheck )
                )
                    |> Expect.equal ( ( True, ( "high", True ) ), ( True, ( "high", True ) ) )
        , test "19 weeks 6 days, the last day of chronic hypertension: high risk and Aspirin at the visit and at the recheck" <|
            \_ ->
                ( riskAtVisit (highBloodPressureAt ( 19, 6 ) identity)
                , riskAfterwards (recheckConfirms145Over95At ( 19, 6 ))
                )
                    |> Expect.equal ( ( "high", True ), ( "high", True ) )
        , test "one day later, at 20 weeks 0 days, the same readings are gestational hypertension: no risk and no Aspirin at the visit or at the recheck" <|
            \_ ->
                ( riskAtVisit (highBloodPressureAt ( 20, 0 ) identity)
                , riskAfterwards (recheckConfirms145Over95At ( 20, 0 ))
                )
                    |> Expect.equal ( ( "none", False ), ( "none", False ) )
        , test "12 weeks 0 days, the first day a risk is diagnosed: high risk and Aspirin at the visit and at the recheck" <|
            \_ ->
                ( riskAtVisit (highBloodPressureAt ( 12, 0 ) identity)
                , riskAfterwards (recheckConfirms145Over95At ( 12, 0 ))
                )
                    |> Expect.equal ( ( "high", True ), ( "high", True ) )
        , test "chronic hypertension found at the visit at 16 weeks: the later result does not offer Aspirin a second time, and the risk stays" <|
            \_ ->
                highBloodPressureAt ( 16, 0 ) identity
                    |> riskAfterwards
                    |> Expect.equal ( "high", False )
        , test "chronic hypertension at 16 weeks together with a moderate-risk condition: high risk, not moderate" <|
            \_ ->
                moderateRiskConditions
                    |> forEachNamed (highBloodPressureAt ( 16, 0 ) >> riskAtVisit)
                    |> Expect.equal (allGive ( "high", True ) moderateRiskConditions)
        ]


chronicHypertensionAtEarlierVisitTest : Test
chronicHypertensionAtEarlierVisitTest =
    let
        afterEach scenario =
            List.map (\diagnosis -> scenario [ diagnosis ]) chronicHypertensionDiagnoses
    in
    describe "chronic hypertension diagnosed at an earlier visit"
        [ test "Chronic hypertension diagnosed at an earlier visit still gives high risk at a later visit that has none yet." <|
            -- Diagnosed at 10 weeks (at the visit, or at its recheck), before
            -- any risk is diagnosed; this visit, at 18 weeks, is the first
            -- from week 12 on.
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 18, 0 ) earlier identity)
                    |> List.map riskAtVisit
                    |> Expect.equal [ ( "high", True ), ( "high", True ) ]
        , test "the later visit is past 20 weeks (28 weeks): the earlier chronic hypertension still gives high risk and Aspirin" <|
            -- The week that matters is the one hypertension was found in, not
            -- this visit's.
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 28, 0 ) earlier identity)
                    |> List.map riskAtVisit
                    |> Expect.equal [ ( "high", True ), ( "high", True ) ]
        , test "the blood pressure is high again (165/115) at the later visit at 28 weeks: still high risk and Aspirin" <|
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 28, 0 ) earlier (withVitals 165 115))
                    |> List.map riskAtVisit
                    |> Expect.equal [ ( "high", True ), ( "high", True ) ]
        , test "the risk found at the later visit stays its diagnosis after the later result, with no second Aspirin" <|
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 28, 0 ) earlier identity)
                    |> List.map riskAfterwards
                    |> Expect.equal [ ( "high", False ), ( "high", False ) ]
        , test "the later visit is before 12 weeks (11 weeks 6 days): no risk yet" <|
            \_ ->
                afterEach (\earlier -> laterVisitAt ( 11, 6 ) earlier identity)
                    |> List.map riskAtVisit
                    |> Expect.equal [ ( "none", False ), ( "none", False ) ]
        , test "guard: an earlier visit that stored chronic hypertension together with high risk: the risk is not diagnosed again" <|
            \_ ->
                List.concatMap
                    (\highRisk ->
                        afterEach (\earlier -> laterVisitAt ( 28, 0 ) (highRisk :: earlier) identity)
                    )
                    highRiskOfPreeclampsiaVariants
                    |> List.map riskAtVisit
                    |> Expect.equal (List.repeat 4 ( "none", False ))
        ]


hypertensionBeforePregnancyTest : Test
hypertensionBeforePregnancyTest =
    let
        withHistory =
            withMedicalHistorySign HypertensionBeforePregnancy

        visitAt ega =
            laterResultAt ega withHistory

        laterResultAt ega withFindings =
            emptyPrenatalMeasurements
                |> withFindings
                |> withPendingHemoglobin
                |> enterResultLater ega 3 (enterHemoglobin 12)
    in
    describe "hypertension before pregnancy in Medical History"
        [ test "\"Hypertension before pregnancy\" in Medical History still gives high risk at any week." <|
            -- Normal blood pressure throughout; visits from the first week a
            -- risk is diagnosed to term, on both sides of week 20.
            \_ ->
                [ ( 12, 0 ), ( 16, 0 ), ( 19, 6 ), ( 20, 0 ), ( 28, 0 ), ( 38, 0 ) ]
                    |> List.map (\ega -> ( ega, riskAtVisit (visitAt ega) ))
                    |> Expect.equal
                        [ ( ( 12, 0 ), ( "high", True ) )
                        , ( ( 16, 0 ), ( "high", True ) )
                        , ( ( 19, 6 ), ( "high", True ) )
                        , ( ( 20, 0 ), ( "high", True ) )
                        , ( ( 28, 0 ), ( "high", True ) )
                        , ( ( 38, 0 ), ( "high", True ) )
                        ]
        , test "with 165/115 at the visit at 28 weeks (gestational hypertension by the week): still high risk and Aspirin" <|
            \_ ->
                highBloodPressureAt ( 28, 0 ) withHistory
                    |> riskAtVisit
                    |> Expect.equal ( "high", True )
        , test "with 145/95 confirmed at the recheck at 28 weeks: the risk is the visit's, and stays after the recheck" <|
            \_ ->
                let
                    result =
                        recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (withHistory emptyPrenatalMeasurements)
                in
                ( riskAtVisit result, riskAfterwards result )
                    |> Expect.equal ( ( "high", True ), ( "high", False ) )
        , test "recorded at an earlier visit before 12 weeks: a later visit at 28 weeks, with no medical history of its own, gives high risk" <|
            -- The medical history is taken once; later visits read the
            -- earlier one.
            \_ ->
                emptyPrenatalMeasurements
                    |> withPendingHemoglobin
                    |> enterResultLaterAfter [ earlierVisit 18 [] (withHistory emptyPrenatalMeasurements) ] ( 28, 0 ) 3 (enterHemoglobin 12)
                    |> riskAtVisit
                    |> Expect.equal ( "high", True )
        , test "recorded at this visit at 28 weeks, after an earlier visit that diagnosed gestational hypertension: high risk and Aspirin" <|
            \_ ->
                gestationalHypertensionDiagnoses
                    |> List.map (\diagnosis -> riskAtVisit (laterVisitAt ( 28, 0 ) [ diagnosis ] withHistory))
                    |> Expect.equal [ ( "high", True ), ( "high", True ) ]
        , test "before 12 weeks (11 weeks 6 days) it gives no risk yet" <|
            \_ ->
                visitAt ( 11, 6 )
                    |> riskAtVisit
                    |> Expect.equal ( "none", False )
        ]


gestationalHypertensionWithHighRiskConditionTest : Test
gestationalHypertensionWithHighRiskConditionTest =
    let
        -- A visit reading 145/95 that also sent a fasting blood sugar test to
        -- the lab. The recheck confirms 145/95, and the blood sugar result
        -- (130, diabetes) is entered.
        recheckAndDiabetesFromLaterResult ega =
            emptyPrenatalMeasurements
                |> withPendingRandomBloodSugar
                |> withBloodPressures ( 145, 95 ) Nothing
                |> enterResultLater ega 3 (withBloodPressures ( 145, 95 ) (Just ( 145, 95 )) >> enterRandomBloodSugar 130)
    in
    describe "gestational hypertension with another high-risk condition"
        [ test "Gestational hypertension together with another high-risk condition (twins, diabetes, renal disease, and so on) still gives high risk." <|
            -- 165/115 at a visit at 28 weeks that also records the condition.
            \_ ->
                otherHighRiskConditions
                    |> forEachNamed (highBloodPressureAt ( 28, 0 ) >> riskAtVisit)
                    |> Expect.equal (allGive ( "high", True ) otherHighRiskConditions)
        , test "gestational hypertension found at the recheck at 28 weeks, the condition recorded at the visit: the visit's high risk stays after the recheck" <|
            \_ ->
                otherHighRiskConditions
                    |> forEachNamed
                        (\withCondition ->
                            let
                                result =
                                    recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (withCondition emptyPrenatalMeasurements)
                            in
                            ( riskAtVisit result, riskAfterwards result )
                        )
                    |> Expect.equal (allGive ( ( "high", True ), ( "high", False ) ) otherHighRiskConditions)
        , test "gestational hypertension diagnosed at an earlier visit, the condition recorded at this one at 28 weeks: high risk and Aspirin" <|
            \_ ->
                List.concatMap
                    (\diagnosis ->
                        forEachNamed (laterVisitAt ( 28, 0 ) [ diagnosis ] >> riskAtVisit) otherHighRiskConditions
                    )
                    gestationalHypertensionDiagnoses
                    |> Expect.equal (allGive ( "high", True ) (otherHighRiskConditions ++ otherHighRiskConditions))
        , test "165/115 at 28 weeks with a blood sugar read at the visit that shows diabetes: high risk and Aspirin at the visit" <|
            \_ ->
                let
                    result =
                        highBloodPressureAt ( 28, 0 ) (withImmediateRandomBloodSugar 130)
                in
                ( EverySet.member DiagnosisGestationalHypertensionImmediate result.visitDayDiagnoses
                , EverySet.member DiagnosisGestationalDiabetesInitialPhase result.visitDayDiagnoses
                , riskAtVisit result
                )
                    |> Expect.equal ( True, True, ( "high", True ) )
        , test "gestational hypertension at the recheck and diabetes from a later blood sugar result at 28 weeks: high risk and Aspirin afterwards" <|
            \_ ->
                let
                    result =
                        recheckAndDiabetesFromLaterResult ( 28, 0 )
                in
                ( EverySet.member DiagnosisGestationalHypertensionAfterRecheck result.afterEntry
                , EverySet.member DiagnosisGestationalDiabetesRecurrentPhase result.afterEntry
                , riskAfterwards result
                )
                    |> Expect.equal ( True, True, ( "high", True ) )
        , test "165/115 at the visit at 28 weeks, diabetes from a later blood sugar result: no risk at the visit, high risk and Aspirin after the result" <|
            \_ ->
                let
                    result =
                        emptyPrenatalMeasurements
                            |> withVitals 165 115
                            |> withPendingRandomBloodSugar
                            |> enterResultLater ( 28, 0 ) 3 (enterRandomBloodSugar 130)
                in
                ( riskAtVisit result, riskAfterwards result )
                    |> Expect.equal ( ( "none", False ), ( "high", True ) )
        , test "gestational hypertension and diabetes both diagnosed at an earlier visit that gave no risk: this visit at 28 weeks gives high risk" <|
            -- Every pairing of a gestational hypertension diagnosis with a
            -- diabetes diagnosis.
            \_ ->
                List.concatMap
                    (\hypertension ->
                        List.map
                            (\diabetes -> riskAtVisit (laterVisitAt ( 28, 0 ) [ hypertension, diabetes ] identity))
                            diabetesDiagnoses
                    )
                    gestationalHypertensionDiagnoses
                    |> Expect.equal (List.repeat 8 ( "high", True ))
        ]


gestationalHypertensionWithModerateRiskConditionTest : Test
gestationalHypertensionWithModerateRiskConditionTest =
    describe "gestational hypertension with only a moderate-risk condition"
        [ test "Gestational hypertension together with only a moderate-risk condition gives moderate risk." <|
            -- 165/115 at a visit at 28 weeks that also records the condition.
            \_ ->
                moderateRiskConditions
                    |> forEachNamed (highBloodPressureAt ( 28, 0 ) >> .visitDayDiagnoses >> preeclampsiaRiskLevel)
                    |> Expect.equal (allGive "moderate" moderateRiskConditions)
        , test "the moderate risk is still the diagnosis after a later result" <|
            \_ ->
                moderateRiskConditions
                    |> forEachNamed (highBloodPressureAt ( 28, 0 ) >> riskAfterwards)
                    |> Expect.equal (allGive ( "moderate", False ) moderateRiskConditions)
        , test "gestational hypertension found at the recheck at 28 weeks, the moderate-risk condition recorded at the visit: moderate risk before and after the recheck, and no Aspirin for high risk after it" <|
            \_ ->
                moderateRiskConditions
                    |> forEachNamed
                        (\withCondition ->
                            let
                                result =
                                    recheckConfirmsAt ( 28, 0 ) ( 145, 95 ) (withCondition emptyPrenatalMeasurements)
                            in
                            ( preeclampsiaRiskLevel result.visitDayDiagnoses, riskAfterwards result )
                        )
                    |> Expect.equal (allGive ( "moderate", ( "moderate", False ) ) moderateRiskConditions)
        , test "gestational hypertension diagnosed at an earlier visit, the moderate-risk condition recorded at this one at 28 weeks: moderate risk" <|
            \_ ->
                List.concatMap
                    (\diagnosis ->
                        forEachNamed (laterVisitAt ( 28, 0 ) [ diagnosis ] >> .visitDayDiagnoses >> preeclampsiaRiskLevel) moderateRiskConditions
                    )
                    gestationalHypertensionDiagnoses
                    |> Expect.equal (allGive "moderate" (moderateRiskConditions ++ moderateRiskConditions))
        , test "an earlier visit stored gestational hypertension and moderate risk: a later visit with nothing new gives no risk again, and no high risk" <|
            \_ ->
                gestationalHypertensionDiagnoses
                    |> List.map
                        (\diagnosis ->
                            laterVisitAt ( 28, 0 ) [ diagnosis, DiagnosisModerateRiskOfPreeclampsia ] identity
                                |> .visitDayDiagnoses
                                |> preeclampsiaRiskLevel
                        )
                    |> Expect.equal [ "none", "none" ]
        , test "an earlier visit stored gestational hypertension and moderate risk, twins are found at this visit: high risk and Aspirin" <|
            \_ ->
                gestationalHypertensionDiagnoses
                    |> List.map
                        (\diagnosis ->
                            riskAtVisit (laterVisitAt ( 28, 0 ) [ diagnosis, DiagnosisModerateRiskOfPreeclampsia ] withTwins)
                        )
                    |> Expect.equal [ ( "high", True ), ( "high", True ) ]
        , test "gestational hypertension with a moderate-risk condition and twins: high risk, not moderate" <|
            \_ ->
                moderateRiskConditions
                    |> forEachNamed (\withCondition -> riskAtVisit (highBloodPressureAt ( 28, 0 ) (withCondition >> withTwins)))
                    |> Expect.equal (allGive ( "high", True ) moderateRiskConditions)
        , test "guard: the moderate-risk condition alone, with normal blood pressure, gives moderate risk at 28 weeks" <|
            \_ ->
                moderateRiskConditions
                    |> forEachNamed
                        (\withCondition ->
                            emptyPrenatalMeasurements
                                |> withCondition
                                |> withPendingHemoglobin
                                |> enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12)
                                |> .visitDayDiagnoses
                                |> preeclampsiaRiskLevel
                        )
                    |> Expect.equal (allGive "moderate" moderateRiskConditions)
        ]


diabetesCountsAsBeforeTest : Test
diabetesCountsAsBeforeTest =
    let
        diabetesIn diagnoses =
            List.filter (\diagnosis -> EverySet.member diagnosis diagnoses) diabetesDiagnoses
    in
    describe "diabetes"
        [ test "Diabetes, including gestational diabetes, counts as before." <|
            -- Normal blood pressure. A fasting blood sugar of 130:
            --   * read at the visit at 16 weeks (diabetes) and at 28 weeks
            --     (gestational diabetes): high risk and Aspirin at the visit;
            --   * entered later for a visit at 16 and at 28 weeks: high risk
            --     and Aspirin after the result.
            \_ ->
                let
                    readAtVisit ega =
                        emptyPrenatalMeasurements
                            |> withPendingHemoglobin
                            |> withImmediateRandomBloodSugar 130
                            |> enterResultLater ega 3 (enterHemoglobin 12)
                            |> (\result -> ( diabetesIn result.visitDayDiagnoses, riskAtVisit result ))

                    enteredLater ega =
                        bloodSugarResultLaterAt ega 130 emptyPrenatalMeasurements
                            |> (\result -> ( diabetesIn result.afterEntry, riskAfterwards result ))
                in
                [ readAtVisit ( 16, 0 ), readAtVisit ( 28, 0 ), enteredLater ( 16, 0 ), enteredLater ( 28, 0 ) ]
                    |> Expect.equal
                        [ ( [ DiagnosisDiabetesInitialPhase ], ( "high", True ) )
                        , ( [ DiagnosisGestationalDiabetesInitialPhase ], ( "high", True ) )
                        , ( [ DiagnosisDiabetesRecurrentPhase ], ( "high", True ) )
                        , ( [ DiagnosisGestationalDiabetesRecurrentPhase ], ( "high", True ) )
                        ]
        , test "diabetes or gestational diabetes diagnosed at an earlier visit that gave no risk: a later visit at 28 weeks gives high risk and Aspirin" <|
            \_ ->
                diabetesDiagnoses
                    |> List.map (\diagnosis -> ( diagnosis, riskAtVisit (laterVisitAt ( 28, 0 ) [ diagnosis ] identity) ))
                    |> Expect.equal (List.map (\diagnosis -> ( diagnosis, ( "high", True ) )) diabetesDiagnoses)
        , test "\"Diabetes\" in Medical History gives high risk and Aspirin at 16 and at 28 weeks" <|
            \_ ->
                [ ( 16, 0 ), ( 28, 0 ) ]
                    |> List.map
                        (\ega ->
                            emptyPrenatalMeasurements
                                |> withMedicalHistorySign Diabetes
                                |> withPendingHemoglobin
                                |> enterResultLater ega 3 (enterHemoglobin 12)
                                |> riskAtVisit
                        )
                    |> Expect.equal [ ( "high", True ), ( "high", True ) ]
        , test "a normal blood sugar (90) read at the visit at 28 weeks: no diabetes, no risk, no Aspirin" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withPendingHemoglobin
                    |> withImmediateRandomBloodSugar 90
                    |> enterResultLater ( 28, 0 ) 3 (enterHemoglobin 12)
                    |> (\result -> ( diabetesIn result.visitDayDiagnoses, riskAtVisit result ))
                    |> Expect.equal ( [], ( "none", False ) )
        ]



-- ULTRASOUND FORM
--
-- The Estimated Delivery Date (EDD) is the ultrasound day plus what remains of
-- a 280-day pregnancy, given how far along the ultrasound found it (weeks and
-- days). That formula is the independent oracle used below.
--
-- The nurse can fill the date, the weeks and the days in any order, and can
-- set the date two ways: tap a day in the calendar and then Close, or open the
-- calendar and Close it without tapping a day, which fills in today (the
-- calendar's default day when no date is set yet).
--
-- Save is enabled when every task of the form is completed. What Save stores
-- is `toUltrasoundValueWithDefault`; when it stores something the activity is
-- left, and the stored EDD becomes the pregnancy's EDD.
--
-- With an ultrasound already saved, the form held by the page starts empty and
-- the screen shows it merged with the saved ultrasound. Each nurse action is
-- applied to the form held by the page, which is how the page's update applies
-- them; the screen and Save then merge it with the saved ultrasound.


{-| The form as it is before the nurse touches it.
-}
emptyUltrasoundFormForTest : UltrasoundForm
emptyUltrasoundFormForTest =
    emptyModel.ultrasoundData.form


ultrasoundFormTest : Test
ultrasoundFormTest =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 3

        -- A day picked in the calendar, two weeks before today.
        earlierDay =
            Date.fromCalendarDate 2026 Time.Oct 20

        -- Another day picked later, to replace the first pick.
        otherDay =
            Date.fromCalendarDate 2026 Time.Oct 1

        expectedEdd executionDate weeks days =
            Date.add Date.Days (280 - (weeks * 7 + days)) executionDate

        -- The calendar as the date field opens it: the day it starts on is
        -- the date already set, or today when none is set.
        openCalendar startDay =
            setUltrasoundExecutionDateSelectorState
                (Just
                    { select = always NoOp
                    , close = NoOp
                    , dateFrom = Date.add Date.Months -9 today
                    , dateTo = today
                    , dateDefault = Just startDay
                    }
                )

        closeCalendar =
            setUltrasoundExecutionDateSelectorState Nothing

        -- Open the calendar, tap a day, then Close.
        pickDay startDay day =
            openCalendar startDay >> setUltrasoundExecutionDate day >> closeCalendar

        -- Open the calendar and Close it without tapping a day.
        closeWithoutPicking startDay =
            openCalendar startDay >> closeCalendar

        answerSigns form =
            { form
                | pregnancyNotViable = Just False
                , pregnancyEctopic = Just False
                , pregnancyMultipleFetuses = Just False
            }

        noSigns =
            EverySet.singleton NoPregnancySigns

        apply steps form =
            List.foldl (\step acc -> step acc) form steps

        -- Nurse actions on a form with nothing saved, after the three
        -- pregnancy-sign questions are answered.
        fill steps =
            apply steps (answerSigns emptyUltrasoundFormForTest)

        saveEnabled shown =
            List.all ((/=) Nothing) (ultrasoundTasks shown)

        completedTasks shown =
            ultrasoundTasks shown
                |> List.filterMap identity
                |> List.length

        stored =
            toUltrasoundValueWithDefault Nothing

        -- The ultrasound recorded earlier: done 1 September at 10 weeks.
        savedDate =
            Date.fromCalendarDate 2026 Time.Sep 1

        saved =
            { signs = noSigns
            , executionDate = savedDate
            , eddWeeks = 10
            , eddDays = 0
            , eddDate = expectedEdd savedDate 10 0
            }

        -- Nurse actions on the form when an ultrasound is already saved.
        editSaved steps =
            apply steps emptyUltrasoundFormForTest

        shownWithSaved form =
            ultrasoundFormWithDefault form (Just saved)

        storedWithSaved =
            toUltrasoundValueWithDefault (Just saved)

        weeks12 =
            setUltrasoundEDDWeeks "12"

        days3 =
            setUltrasoundEDDDays "3"

        -- The three ways of filling the date, weeks and days in each order,
        -- for each way of setting the date, with the day it sets.
        orderings =
            [ ( "a day picked", pickDay today earlierDay, earlierDay )
            , ( "the calendar closed without picking", closeWithoutPicking today, today )
            ]
                |> List.concatMap
                    (\( dateName, dateStep, date ) ->
                        [ ( [ dateName, "weeks", "days" ], [ dateStep, weeks12, days3 ] )
                        , ( [ dateName, "days", "weeks" ], [ dateStep, days3, weeks12 ] )
                        , ( [ "weeks", dateName, "days" ], [ weeks12, dateStep, days3 ] )
                        , ( [ "weeks", "days", dateName ], [ weeks12, days3, dateStep ] )
                        , ( [ "days", dateName, "weeks" ], [ days3, dateStep, weeks12 ] )
                        , ( [ "days", "weeks", dateName ], [ days3, weeks12, dateStep ] )
                        ]
                            |> List.map
                                (\( names, steps ) ->
                                    { name = String.join ", then " names
                                    , steps = steps
                                    , date = date
                                    }
                                )
                    )

        -- Every way to a complete form, with what the screen and Save are
        -- expected to give. `shown` and `store` are how the screen and Save
        -- see the form: on their own, or merged with a saved ultrasound.
        completePaths =
            List.map
                (\ordering ->
                    { name = "nothing saved, " ++ ordering.name
                    , form = fill ordering.steps
                    , shown = identity
                    , store = stored
                    , expected =
                        { signs = noSigns
                        , executionDate = ordering.date
                        , eddWeeks = 12
                        , eddDays = 3
                        , eddDate = expectedEdd ordering.date 12 3
                        }
                    }
                )
                orderings
                ++ [ { name = "nothing saved, the issue's steps: signs, weeks, days, then the calendar closed without picking"
                     , form = fill [ weeks12, days3, closeWithoutPicking today ]
                     , shown = identity
                     , store = stored
                     , expected =
                        { signs = noSigns
                        , executionDate = today
                        , eddWeeks = 12
                        , eddDays = 3
                        , eddDate = expectedEdd today 12 3
                        }
                     }
                   , { name = "nothing saved, weeks, days, the calendar closed without picking, then the signs answered"
                     , form =
                        apply [ weeks12, days3, closeWithoutPicking today, answerSigns ]
                            emptyUltrasoundFormForTest
                     , shown = identity
                     , store = stored
                     , expected =
                        { signs = noSigns
                        , executionDate = today
                        , eddWeeks = 12
                        , eddDays = 3
                        , eddDate = expectedEdd today 12 3
                        }
                     }
                   , { name = "nothing saved, the issue's steps, then the calendar opened and closed again"
                     , form = fill [ weeks12, days3, closeWithoutPicking today, closeWithoutPicking today ]
                     , shown = identity
                     , store = stored
                     , expected =
                        { signs = noSigns
                        , executionDate = today
                        , eddWeeks = 12
                        , eddDays = 3
                        , eddDate = expectedEdd today 12 3
                        }
                     }
                   , { name = "an ultrasound saved, nothing changed"
                     , form = editSaved []
                     , shown = shownWithSaved
                     , store = storedWithSaved
                     , expected = saved
                     }
                   , { name = "an ultrasound saved, the calendar opened and closed without picking"
                     , form = editSaved [ closeWithoutPicking savedDate ]
                     , shown = shownWithSaved
                     , store = storedWithSaved
                     , expected = saved
                     }
                   , { name = "an ultrasound saved, weeks changed to 20"
                     , form = editSaved [ setUltrasoundEDDWeeks "20" ]
                     , shown = shownWithSaved
                     , store = storedWithSaved
                     , expected = { saved | eddWeeks = 20, eddDate = expectedEdd savedDate 20 0 }
                     }
                   , { name = "an ultrasound saved, days changed to 4"
                     , form = editSaved [ setUltrasoundEDDDays "4" ]
                     , shown = shownWithSaved
                     , store = storedWithSaved
                     , expected = { saved | eddDays = 4, eddDate = expectedEdd savedDate 10 4 }
                     }
                   , { name = "an ultrasound saved, a different day picked"
                     , form = editSaved [ pickDay savedDate earlierDay ]
                     , shown = shownWithSaved
                     , store = storedWithSaved
                     , expected = { saved | executionDate = earlierDay, eddDate = expectedEdd earlierDay 10 0 }
                     }
                   ]
    in
    describe "Prenatal Ultrasound form"
        [ describe "Filling the Ultrasound form in any order shows the Estimated Delivery Date as soon as the ultrasound date, weeks and days are all filled in"
            (List.map
                (\ordering ->
                    test ordering.name <|
                        \_ ->
                            -- No EDD before the last of the three is filled,
                            -- the right one straight after it.
                            ( ultrasoundEDDDate (fill (List.take 2 ordering.steps))
                            , ultrasoundEDDDate (fill ordering.steps)
                            )
                                |> Expect.equal ( Nothing, Just (expectedEdd ordering.date 12 3) )
                )
                orderings
            )
        , describe "Opening the \"Date Ultrasound was performed\" calendar and closing it without picking a day fills in today's date. If weeks and days are already filled in, the Estimated Delivery Date appears straight away."
            [ test "closing the calendar without picking a day fills in today's date" <|
                \_ ->
                    fill [ closeWithoutPicking today, weeks12, days3 ]
                        |> stored
                        |> Maybe.map .executionDate
                        |> Expect.equal (Just today)
            , test "on a form with only the signs answered, closing the calendar completes the date task" <|
                \_ ->
                    ( completedTasks (fill []), completedTasks (fill [ closeWithoutPicking today ]) )
                        |> Expect.equal ( 3, 4 )
            , test "weeks and days already filled in: the Estimated Delivery Date appears straight away" <|
                \_ ->
                    fill [ weeks12, days3, closeWithoutPicking today ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd today 12 3))
            , test "weeks and days already filled in: Save stores today's date" <|
                \_ ->
                    fill [ weeks12, days3, closeWithoutPicking today ]
                        |> stored
                        |> Maybe.map .executionDate
                        |> Expect.equal (Just today)
            , test "only weeks filled in: no Estimated Delivery Date until days are filled in too" <|
                \_ ->
                    ( ultrasoundEDDDate (fill [ weeks12, closeWithoutPicking today ])
                    , ultrasoundEDDDate (fill [ weeks12, closeWithoutPicking today, days3 ])
                    )
                        |> Expect.equal ( Nothing, Just (expectedEdd today 12 3) )
            , test "only days filled in: no Estimated Delivery Date until weeks are filled in too" <|
                \_ ->
                    ( ultrasoundEDDDate (fill [ days3, closeWithoutPicking today ])
                    , ultrasoundEDDDate (fill [ days3, closeWithoutPicking today, weeks12 ])
                    )
                        |> Expect.equal ( Nothing, Just (expectedEdd today 12 3) )
            ]
        , describe "The Estimated Delivery Date shown after closing the calendar is the same as the one shown when today is picked in the calendar"
            [ test "weeks and days filled in before the date" <|
                \_ ->
                    let
                        closed =
                            fill [ weeks12, days3, closeWithoutPicking today ]

                        picked =
                            fill [ weeks12, days3, pickDay today today ]
                    in
                    ( ultrasoundEDDDate closed, stored closed )
                        |> Expect.all
                            [ Expect.equal ( ultrasoundEDDDate picked, stored picked )
                            , Tuple.first >> Expect.notEqual Nothing
                            ]
            , test "the date filled in before weeks and days" <|
                \_ ->
                    let
                        closed =
                            fill [ closeWithoutPicking today, weeks12, days3 ]

                        picked =
                            fill [ pickDay today today, weeks12, days3 ]
                    in
                    ( ultrasoundEDDDate closed, stored closed )
                        |> Expect.all
                            [ Expect.equal ( ultrasoundEDDDate picked, stored picked )
                            , Tuple.first >> Expect.notEqual Nothing
                            ]
            ]
        , describe "Picking a different day in the calendar later recalculates the Estimated Delivery Date for that day"
            [ test "after the calendar was closed without picking, once weeks and days were filled in" <|
                \_ ->
                    fill [ weeks12, days3, closeWithoutPicking today, pickDay today earlierDay ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd earlierDay 12 3))
            , test "after a day was picked before weeks and days" <|
                \_ ->
                    fill [ pickDay today today, weeks12, days3, pickDay today earlierDay ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd earlierDay 12 3))
            , test "a second pick replaces the first" <|
                \_ ->
                    fill [ pickDay today earlierDay, weeks12, days3, pickDay earlierDay otherDay ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd otherDay 12 3))
            , test "Save stores the later day and its Estimated Delivery Date" <|
                \_ ->
                    fill [ weeks12, days3, closeWithoutPicking today, pickDay today earlierDay ]
                        |> stored
                        |> Maybe.map (\value -> ( value.executionDate, value.eddDate ))
                        |> Expect.equal (Just ( earlierDay, expectedEdd earlierDay 12 3 ))
            , test "with an ultrasound saved, the EDD is recalculated from the saved weeks and days" <|
                \_ ->
                    editSaved [ pickDay savedDate earlierDay ]
                        |> shownWithSaved
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd earlierDay 10 0))
            ]
        , describe "Opening and closing the calendar when a date is already set leaves the date and the Estimated Delivery Date unchanged"
            [ test "a day picked, then weeks and days, then the calendar opened and closed" <|
                \_ ->
                    fill [ pickDay today earlierDay, weeks12, days3, closeWithoutPicking earlierDay ]
                        |> stored
                        |> Maybe.map (\value -> ( value.executionDate, value.eddDate ))
                        |> Expect.equal (Just ( earlierDay, expectedEdd earlierDay 12 3 ))
            , test "weeks and days, then a day picked, then the calendar opened and closed" <|
                \_ ->
                    let
                        form =
                            fill [ weeks12, days3, pickDay today earlierDay, closeWithoutPicking earlierDay ]
                    in
                    ( ultrasoundEDDDate form, Maybe.map .executionDate (stored form) )
                        |> Expect.equal ( Just (expectedEdd earlierDay 12 3), Just earlierDay )
            , test "a day picked, the calendar opened and closed before weeks and days are filled in" <|
                \_ ->
                    fill [ pickDay today earlierDay, closeWithoutPicking earlierDay, weeks12, days3 ]
                        |> stored
                        |> Maybe.map (\value -> ( value.executionDate, value.eddDate ))
                        |> Expect.equal (Just ( earlierDay, expectedEdd earlierDay 12 3 ))
            , test "today filled in by closing the calendar, then opened and closed again" <|
                \_ ->
                    let
                        form =
                            fill [ weeks12, days3, closeWithoutPicking today, closeWithoutPicking today ]
                    in
                    ( ultrasoundEDDDate form, Maybe.map .executionDate (stored form) )
                        |> Expect.equal ( Just (expectedEdd today 12 3), Just today )
            , test "with an ultrasound saved, its date and EDD stay" <|
                \_ ->
                    let
                        form =
                            editSaved [ closeWithoutPicking savedDate ]
                    in
                    ( ultrasoundEDDDate (shownWithSaved form), storedWithSaved form )
                        |> Expect.equal ( Just saved.eddDate, Just saved )
            ]
        , describe "Changing weeks or days after the date is set still recalculates the Estimated Delivery Date"
            [ test "a day picked, then weeks changed" <|
                \_ ->
                    fill [ pickDay today earlierDay, weeks12, days3, setUltrasoundEDDWeeks "20" ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd earlierDay 20 3))
            , test "a day picked, then days changed" <|
                \_ ->
                    fill [ pickDay today earlierDay, weeks12, days3, setUltrasoundEDDDays "5" ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd earlierDay 12 5))
            , test "today filled in by closing the calendar after weeks and days, then weeks changed" <|
                \_ ->
                    fill [ weeks12, days3, closeWithoutPicking today, setUltrasoundEDDWeeks "20" ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd today 20 3))
            , test "today filled in by closing the calendar after weeks and days, then days changed" <|
                \_ ->
                    fill [ weeks12, days3, closeWithoutPicking today, setUltrasoundEDDDays "5" ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd today 12 5))
            , test "weeks cleared: the Estimated Delivery Date goes and Save is disabled" <|
                \_ ->
                    let
                        form =
                            fill [ pickDay today earlierDay, weeks12, days3, setUltrasoundEDDWeeks "" ]
                    in
                    ( ultrasoundEDDDate form, saveEnabled form )
                        |> Expect.equal ( Nothing, False )
            , test "weeks cleared and typed again: the Estimated Delivery Date comes back" <|
                \_ ->
                    fill [ pickDay today earlierDay, weeks12, days3, setUltrasoundEDDWeeks "", setUltrasoundEDDWeeks "20" ]
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd earlierDay 20 3))
            , test "with an ultrasound saved, weeks changed: recalculated from the saved date and days" <|
                \_ ->
                    editSaved [ setUltrasoundEDDWeeks "20" ]
                        |> shownWithSaved
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd savedDate 20 0))
            , test "with an ultrasound saved, days changed: recalculated from the saved date and weeks" <|
                \_ ->
                    editSaved [ setUltrasoundEDDDays "4" ]
                        |> shownWithSaved
                        |> ultrasoundEDDDate
                        |> Expect.equal (Just (expectedEdd savedDate 10 4))
            ]
        , describe "Whenever Save is enabled, tapping it saves the ultrasound and leaves the activity"
            (List.map
                (\path ->
                    test path.name <|
                        \_ ->
                            ( saveEnabled (path.shown path.form)
                            , path.store path.form /= Nothing
                            )
                                |> Expect.equal ( True, True )
                )
                completePaths
                ++ [ test "the signs not answered: Save is disabled" <|
                        \_ ->
                            apply [ weeks12, days3, closeWithoutPicking today ] emptyUltrasoundFormForTest
                                |> saveEnabled
                                |> Expect.equal False
                   , test "days not filled in: Save is disabled and stores nothing" <|
                        \_ ->
                            let
                                form =
                                    fill [ weeks12, closeWithoutPicking today ]
                            in
                            ( saveEnabled form, stored form )
                                |> Expect.equal ( False, Nothing )
                   , test "no date set: Save is disabled and stores nothing" <|
                        \_ ->
                            let
                                form =
                                    fill [ weeks12, days3 ]
                            in
                            ( saveEnabled form, stored form )
                                |> Expect.equal ( False, Nothing )
                   ]
            )
        , describe "The saved ultrasound carries the Estimated Delivery Date that was shown, and the pregnancy's EDD is updated to it, as it is today"
            (List.map
                (\path ->
                    test path.name <|
                        \_ ->
                            -- What the screen shows, and the whole ultrasound
                            -- Save stores, whose EDD the pregnancy takes.
                            ( ultrasoundEDDDate (path.shown path.form)
                            , path.store path.form
                            )
                                |> Expect.equal ( Just path.expected.eddDate, Just path.expected )
                )
                completePaths
            )
        ]



-- PREECLAMPSIA RISK NEXT TO PREECLAMPSIA AND ECLAMPSIA
--
-- Oracle (issue "Expected behaviour"): "high risk of preeclampsia" and
-- "moderate risk of preeclampsia" are not diagnosed beside preeclampsia found
-- at the same encounter, nor beside eclampsia. At 37 weeks or later the visit
-- grades preeclampsia as its emergency EGA 37+ variants; those, and eclampsia
-- at any week, must keep the risk diagnoses off just as the plain [20, 37)
-- preeclampsia diagnoses already do.
--
-- Each risk diagnosis is reached three ways, so a fix that covers one route
-- and not another shows up:
--   * high risk from high blood pressure (gestational hypertension at the
--     visit, or after the blood pressure recheck);
--   * high risk from history (preeclampsia at a previous pregnancy);
--   * moderate risk from history (more than 10 years since the last delivery),
--     which is only visible when nothing gives high risk, because high risk
--     replaces moderate risk.
--
-- "Found in Lab Results" is modelled the way the app runs it: the visit is
-- assessed on the visit day, the result (a urine protein entered after the
-- visit, or the repeated blood pressure) is then entered, and the encounter is
-- reassessed with the visit-day set stored on it (`enterResultLater`).
-- Visits are written as (weeks, days) of EGA on the visit day.


{-| Run the function under test on a first nurse visit at the given EGA.
-}
diagnoseVisitAt : ( Int, Int ) -> PrenatalMeasurements -> EverySet PrenatalDiagnosis
diagnoseVisitAt ega measurements =
    generatePrenatalDiagnosesForNurse (visitAssembled ega [] EverySet.empty measurements)


{-| Every preeclampsia diagnosis, in the order the tests list them.
-}
allPreeclampsiaDiagnoses : List PrenatalDiagnosis
allPreeclampsiaDiagnoses =
    [ DiagnosisModeratePreeclampsiaInitialPhase
    , DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus
    , DiagnosisModeratePreeclampsiaRecurrentPhase
    , DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus
    , DiagnosisSeverePreeclampsiaInitialPhase
    , DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus
    , DiagnosisSeverePreeclampsiaRecurrentPhase
    , DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus
    ]


{-| The members of a diagnosis set out of the given list, in list order.
-}
presentOf : List PrenatalDiagnosis -> EverySet PrenatalDiagnosis -> List PrenatalDiagnosis
presentOf diagnoses set =
    List.filter (\diagnosis -> EverySet.member diagnosis set) diagnoses


{-| The preeclampsia diagnoses in a set, and its preeclampsia risk diagnoses.
-}
preeclampsiaAndRisks : EverySet PrenatalDiagnosis -> ( List PrenatalDiagnosis, List PrenatalDiagnosis )
preeclampsiaAndRisks set =
    ( presentOf allPreeclampsiaDiagnoses set, presentOf preeclampsiaRiskDiagnoses set )


{-| Whether a set holds any preeclampsia diagnosis, and its preeclampsia risk
diagnoses. Used where the preeclampsia variant is not what is under test.
-}
preeclampsiaFoundAndRisks : EverySet PrenatalDiagnosis -> ( Bool, List PrenatalDiagnosis )
preeclampsiaFoundAndRisks set =
    ( not <| List.isEmpty (presentOf allPreeclampsiaDiagnoses set), presentOf preeclampsiaRiskDiagnoses set )


{-| Preeclampsia at a previous pregnancy: high risk of preeclampsia.
-}
withHighRiskHistory : PrenatalMeasurements -> PrenatalMeasurements
withHighRiskHistory =
    withPreeclampsiaRiskHistory ObstetricHistoryPreeclampsiaPreviousPregnancy Neither


{-| More than 10 years since the last delivery: moderate risk of preeclampsia.
-}
withModerateRiskHistory : PrenatalMeasurements -> PrenatalMeasurements
withModerateRiskHistory =
    withPreeclampsiaRiskHistory NoObstetricHistoryStep2Sign MoreThan10Years


{-| Edema on the hands in the physical exam, with no severe preeclampsia sign.
-}
withHandsEdema : PrenatalMeasurements -> PrenatalMeasurements
withHandsEdema measurements =
    let
        exam =
            corePhysicalExamValueWith EverySet.empty EverySet.empty
    in
    { measurements | corePhysicalExam = wrapMeasurement { exam | hands = EverySet.singleton EdemaHands } }


{-| A marginal blood pressure at the visit (145/95): high enough to ask for the
recheck on the Lab Results page, not high enough for hypertension by itself.
-}
withMarginalVitals : PrenatalMeasurements -> PrenatalMeasurements
withMarginalVitals =
    withVitals 145 95


{-| The repeated blood pressure, entered on the Lab Results page after a
marginal visit reading.
-}
enterRecheck : Float -> Float -> PrenatalMeasurements -> PrenatalMeasurements
enterRecheck sysRepeated diaRepeated measurements =
    let
        marginal =
            TestFixtures.vitalsValueWith 145 95
    in
    { measurements
        | vitals =
            TestFixtures.wrapMeasurement visitDay
                { marginal | sysRepeated = Just sysRepeated, diaRepeated = Just diaRepeated }
    }


{-| The issue's example visit: blood pressure 165/115, right upper quadrant
tenderness, and an immediate urine dipstick with protein +1.
-}
severePreeclampsiaVisit : PrenatalMeasurements
severePreeclampsiaVisit =
    emptyPrenatalMeasurements
        |> withVitals 165 115
        |> withSeverePreeclampsiaSigns
        |> withUrineProtein ProteinPlus1


{-| Blood pressure 165/115 and an immediate urine dipstick with protein +1.
-}
moderatePreeclampsiaByProteinVisit : PrenatalMeasurements
moderatePreeclampsiaByProteinVisit =
    emptyPrenatalMeasurements
        |> withVitals 165 115
        |> withUrineProtein ProteinPlus1


preeclampsiaRiskSevereAt37PlusTest : Test
preeclampsiaRiskSevereAt37PlusTest =
    describe "preeclampsia risk: severe preeclampsia at 37 weeks or later"
        [ test "At 37 weeks or later, a visit that finds severe preeclampsia does not also give high or moderate risk of preeclampsia" <|
            -- The issue's steps: 38 weeks, 165/115, right upper quadrant
            -- tenderness, urine protein +1 with an immediate result.
            \_ ->
                diagnoseVisitAt ( 38, 0 ) severePreeclampsiaVisit
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ], [] )
        , test "severe preeclampsia at exactly 37 weeks 0 days: no risk of preeclampsia" <|
            \_ ->
                diagnoseVisitAt ( 37, 0 ) severePreeclampsiaVisit
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ], [] )
        , test "severe preeclampsia at 38 weeks, with preeclampsia at a previous pregnancy: no high risk of preeclampsia" <|
            \_ ->
                severePreeclampsiaVisit
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ], [] )

        -- Headache with blurred vision alone is severe preeclampsia, with no
        -- blood pressure, so no hypertension: the risk can only come from
        -- history here.
        , test "headache with blurred vision at 38 weeks, with preeclampsia at a previous pregnancy: severe preeclampsia, no high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withDangerSigns (EverySet.singleton HeadacheBlurredVision)
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ], [] )
        , test "headache with blurred vision at 38 weeks, more than 10 years since the last delivery: severe preeclampsia, no moderate risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withDangerSigns (EverySet.singleton HeadacheBlurredVision)
                    |> withModerateRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ], [] )
        ]


preeclampsiaRiskModerateAt37PlusTest : Test
preeclampsiaRiskModerateAt37PlusTest =
    describe "preeclampsia risk: moderate preeclampsia at 37 weeks or later"
        [ test "At 37 weeks or later, a visit that finds moderate preeclampsia does not also give high or moderate risk of preeclampsia" <|
            \_ ->
                diagnoseVisitAt ( 38, 0 ) moderatePreeclampsiaByProteinVisit
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ], [] )
        , test "moderate preeclampsia at exactly 37 weeks 0 days: no risk of preeclampsia" <|
            \_ ->
                diagnoseVisitAt ( 37, 0 ) moderatePreeclampsiaByProteinVisit
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ], [] )
        , test "moderate preeclampsia by edema (165/115 and edema on the hands) at 38 weeks: no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withHandsEdema
                    |> diagnoseVisitAt ( 38, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ], [] )
        , test "moderate preeclampsia at 38 weeks, with preeclampsia at a previous pregnancy: no high risk of preeclampsia" <|
            \_ ->
                moderatePreeclampsiaByProteinVisit
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ], [] )

        -- The 165/115 also gives hypertension, so today high risk shows and
        -- hides the moderate risk from history; neither may be left.
        , test "moderate preeclampsia at 38 weeks, more than 10 years since the last delivery: no moderate risk of preeclampsia" <|
            \_ ->
                moderatePreeclampsiaByProteinVisit
                    |> withModerateRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ], [] )
        ]


preeclampsiaRiskEclampsiaTest : Test
preeclampsiaRiskEclampsiaTest =
    let
        eclampsiaAndRisks set =
            ( EverySet.member DiagnosisEclampsia set, presentOf preeclampsiaRiskDiagnoses set )

        convulsions =
            withDangerSigns (EverySet.singleton Convulsions)
    in
    describe "preeclampsia risk: eclampsia at any week"
        [ test "At any week, a visit that finds eclampsia does not also give high or moderate risk of preeclampsia" <|
            -- Convulsions and 165/115 at 28 weeks: the blood pressure alone
            -- would give gestational hypertension and high risk.
            \_ ->
                emptyPrenatalMeasurements
                    |> convulsions
                    |> withVitals 165 115
                    |> diagnoseVisitAt ( 28, 0 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )
        , test "convulsions at 28 weeks, with preeclampsia at a previous pregnancy: eclampsia, no high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> convulsions
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 28, 0 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )
        , test "convulsions at 28 weeks, more than 10 years since the last delivery: eclampsia, no moderate risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> convulsions
                    |> withModerateRiskHistory
                    |> diagnoseVisitAt ( 28, 0 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )

        -- Before week 20 high blood pressure is chronic hypertension, which
        -- gives high risk just as gestational hypertension does.
        , test "convulsions and 165/115 at 14 weeks (risk diagnoses start at week 12): eclampsia, no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> convulsions
                    |> withVitals 165 115
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 14, 0 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )
        , test "convulsions and 165/115 at 36 weeks 6 days: eclampsia, no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> convulsions
                    |> withVitals 165 115
                    |> diagnoseVisitAt ( 36, 6 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )
        , test "convulsions and 165/115 at 38 weeks, with preeclampsia at a previous pregnancy: eclampsia, no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> convulsions
                    |> withVitals 165 115
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )

        -- Eclampsia together with the measurements of severe preeclampsia:
        -- the blood pressure hierarchy keeps eclampsia alone, and the risk
        -- must not survive it either.
        , test "convulsions on the issue's severe preeclampsia visit at 38 weeks: eclampsia, no risk of preeclampsia" <|
            \_ ->
                severePreeclampsiaVisit
                    |> convulsions
                    |> diagnoseVisitAt ( 38, 0 )
                    |> eclampsiaAndRisks
                    |> Expect.equal ( True, [] )
        ]


preeclampsiaRiskLabResultsAt37PlusTest : Test
preeclampsiaRiskLabResultsAt37PlusTest =
    describe "preeclampsia risk: preeclampsia found in Lab Results at 37 weeks or later"
        [ test "At 37 weeks or later, when preeclampsia is found in Lab Results (a later urine result, or the blood pressure recheck), no high or moderate risk of preeclampsia stays beside it" <|
            -- 165/115 at 38 weeks with the urine sent to the lab: the visit
            -- day gives gestational hypertension and high risk. Protein +1
            -- entered later makes it moderate preeclampsia.
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 38, 0 ) 3 (enterUrineProtein ProteinPlus1)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )
        , test "later urine result at 37 weeks 0 days: preeclampsia, no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 37, 0 ) 3 (enterUrineProtein ProteinPlus1)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )
        , test "later urine result completing severe preeclampsia (165/115 and right upper quadrant tenderness at the visit) at 38 weeks: no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withSeverePreeclampsiaSigns
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 38, 0 ) 3 (enterUrineProtein ProteinPlus1)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )
        , test "later urine result at 38 weeks, with preeclampsia at a previous pregnancy: the visit-day high risk does not stay beside preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> withHighRiskHistory
                    |> enterResultLater ( 38, 0 ) 3 (enterUrineProtein ProteinPlus1)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )

        -- Marginal 145/95 at the visit with protein +1 read immediately; the
        -- recheck 150/95 on the Lab Results page gives hypertension after
        -- recheck, and with the protein, moderate preeclampsia.
        , test "blood pressure recheck at 38 weeks finding moderate preeclampsia: no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMarginalVitals
                    |> withUrineProtein ProteinPlus1
                    |> enterResultLater ( 38, 0 ) 0 (enterRecheck 150 95)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )
        , test "blood pressure recheck at 38 weeks finding severe preeclampsia (recheck 165/115, protein +1, right upper quadrant tenderness): no risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMarginalVitals
                    |> withUrineProtein ProteinPlus1
                    |> withSeverePreeclampsiaSigns
                    |> enterResultLater ( 38, 0 ) 0 (enterRecheck 165 115)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )

        -- The recheck also gives hypertension, so today high risk shows and
        -- hides the moderate risk from history. Taking high risk away must
        -- not let the moderate risk surface in its place.
        , test "blood pressure recheck at 38 weeks finding moderate preeclampsia, more than 10 years since the last delivery: neither high nor moderate risk stays beside preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMarginalVitals
                    |> withUrineProtein ProteinPlus1
                    |> withModerateRiskHistory
                    |> enterResultLater ( 38, 0 ) 0 (enterRecheck 150 95)
                    |> .afterEntry
                    |> preeclampsiaFoundAndRisks
                    |> Expect.equal ( True, [] )
        ]


{-| Today's behaviour before week 37, pinned: the [20, 37) preeclampsia
diagnoses already keep the risk diagnoses off, and hypertension or history
alone still give them.
-}
preeclampsiaRiskBefore37Test : Test
preeclampsiaRiskBefore37Test =
    describe "preeclampsia risk: before 37 weeks"
        [ test "Before 37 weeks, preeclampsia and the risk diagnoses behave as today" <|
            -- Moderate preeclampsia at 36 weeks 6 days, the last day before
            -- the EGA 37+ variants, with preeclampsia at a previous pregnancy.
            \_ ->
                moderatePreeclampsiaByProteinVisit
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 36, 6 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaInitialPhase ], [] )
        , test "guard: the issue's severe preeclampsia visit at 28 weeks gives severe preeclampsia and no risk" <|
            \_ ->
                diagnoseVisitAt ( 28, 0 ) severePreeclampsiaVisit
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhase ], [] )
        , test "guard: headache with blurred vision at 28 weeks, more than 10 years since the last delivery, gives severe preeclampsia and no moderate risk" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withDangerSigns (EverySet.singleton HeadacheBlurredVision)
                    |> withModerateRiskHistory
                    |> diagnoseVisitAt ( 28, 0 )
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisSeverePreeclampsiaInitialPhase ], [] )
        , test "guard: a later urine result completing moderate preeclampsia at 36 weeks 6 days leaves no risk beside it" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 36, 6 ) 0 (enterUrineProtein ProteinPlus1)
                    |> .afterEntry
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaRecurrentPhase ], [] )
        , test "guard: a blood pressure recheck finding moderate preeclampsia at 28 weeks leaves no risk beside it" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMarginalVitals
                    |> withUrineProtein ProteinPlus1
                    |> enterResultLater ( 28, 0 ) 0 (enterRecheck 150 95)
                    |> .afterEntry
                    |> preeclampsiaAndRisks
                    |> Expect.equal ( [ DiagnosisModeratePreeclampsiaRecurrentPhase ], [] )
        , test "guard: 165/115 at 36 weeks 6 days with hypertension before pregnancy gives gestational hypertension and high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withVitals 165 115
                    |> diagnoseVisitAt ( 36, 6 )
                    |> membership [ DiagnosisGestationalHypertensionImmediate, DiagnosisHighRiskOfPreeclampsiaInitialPhase ]
                    |> Expect.equal [ ( DiagnosisGestationalHypertensionImmediate, True ), ( DiagnosisHighRiskOfPreeclampsiaInitialPhase, True ) ]
        , test "guard: more than 10 years since the last delivery at 28 weeks gives moderate risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withModerateRiskHistory
                    |> diagnoseVisitAt ( 28, 0 )
                    |> presentOf preeclampsiaRiskDiagnoses
                    |> Expect.equal [ DiagnosisModerateRiskOfPreeclampsia ]
        ]


preeclampsiaRiskHypertensionAt37PlusTest : Test
preeclampsiaRiskHypertensionAt37PlusTest =
    let
        highRisk set =
            not <|
                List.isEmpty
                    (presentOf [ DiagnosisHighRiskOfPreeclampsiaInitialPhase, DiagnosisHighRiskOfPreeclampsiaRecurrentPhase ] set)
    in
    describe "preeclampsia risk: high blood pressure without preeclampsia at 37 weeks or later"
        [ test "At 37 weeks or later, high blood pressure without preeclampsia or eclampsia, with hypertension before pregnancy, still gives high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withVitals 165 115
                    |> diagnoseVisitAt ( 38, 0 )
                    |> membership [ DiagnosisGestationalHypertensionImmediate, DiagnosisHighRiskOfPreeclampsiaInitialPhase ]
                    |> Expect.equal [ ( DiagnosisGestationalHypertensionImmediate, True ), ( DiagnosisHighRiskOfPreeclampsiaInitialPhase, True ) ]
        , test "165/115 at exactly 37 weeks 0 days, hypertension before pregnancy: high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withVitals 165 115
                    |> diagnoseVisitAt ( 37, 0 )
                    |> highRisk
                    |> Expect.equal True

        -- Protein 0 is a urine result that rules preeclampsia out; it must
        -- not be read as preeclampsia found.
        , test "165/115 at 38 weeks, hypertension before pregnancy, urine protein 0 (immediate result): high risk of preeclampsia, no preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withVitals 165 115
                    |> withUrineProtein Protein0
                    |> diagnoseVisitAt ( 38, 0 )
                    |> (\set -> ( presentOf allPreeclampsiaDiagnoses set, highRisk set ))
                    |> Expect.equal ( [], True )

        -- The urine is sent to the lab and no result is in yet: nothing has
        -- found preeclampsia, so the high risk stands.
        , test "165/115 at 38 weeks, hypertension before pregnancy, urine result still pending: high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> diagnoseVisitAt ( 38, 0 )
                    |> highRisk
                    |> Expect.equal True
        , test "a later urine result of protein 0 at 38 weeks, hypertension before pregnancy: the high risk stays" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withVitals 165 115
                    |> withPendingUrineDipstick
                    |> enterResultLater ( 38, 0 ) 3 (enterUrineProtein Protein0)
                    |> .afterEntry
                    |> highRisk
                    |> Expect.equal True
        , test "a blood pressure recheck of 150/95 at 38 weeks, hypertension before pregnancy, no protein or edema: high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign HypertensionBeforePregnancy
                    |> withMarginalVitals
                    |> enterResultLater ( 38, 0 ) 0 (enterRecheck 150 95)
                    |> .afterEntry
                    |> highRisk
                    |> Expect.equal True
        , test "guard: preeclampsia at a previous pregnancy at 38 weeks, normal blood pressure: high risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 120 80
                    |> withHighRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> highRisk
                    |> Expect.equal True
        , test "guard: more than 10 years since the last delivery at 38 weeks, normal blood pressure: moderate risk of preeclampsia" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 120 80
                    |> withModerateRiskHistory
                    |> diagnoseVisitAt ( 38, 0 )
                    |> presentOf preeclampsiaRiskDiagnoses
                    |> Expect.equal [ DiagnosisModerateRiskOfPreeclampsia ]
        ]


{-| The emergency warning lists the diagnoses a save added that require an
emergency referral: at the visit, `Pages.Prenatal.Encounter.Utils`' list; on
the Lab Results page, `Pages.Prenatal.RecurrentActivity.Utils`'. The hospital
referral reads the diagnoses stored on the encounter. Both are pinned to what
they show today.
-}
preeclampsiaRiskReferralUnchangedTest : Test
preeclampsiaRiskReferralUnchangedTest =
    let
        -- A first visit's save adds its whole diagnosis set.
        riskVisitWarning ega measurements =
            diagnoseVisitAt ega measurements
                |> EverySet.toList
                |> List.filter Pages.Prenatal.Encounter.Utils.diagnosisRequiresEmergencyReferral

        visitReferral ega measurements =
            let
                stored =
                    diagnoseVisitAt ega measurements
            in
            visitAssembled ega [] stored measurements
                |> diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial
                |> EverySet.toList

        riskLabResultsWarning result =
            addedByLateResult result
                |> List.filter Pages.Prenatal.RecurrentActivity.Utils.diagnosisRequiresEmergencyReferral

        labResultsReferral ega measurementsAfterEntry result =
            visitAssembled ega [] result.afterEntry measurementsAfterEntry
                |> diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseRecurrent
                |> EverySet.toList

        laterUrineVisit =
            emptyPrenatalMeasurements
                |> withVitals 165 115
                |> withPendingUrineDipstick

        recheckVisit =
            emptyPrenatalMeasurements
                |> withMarginalVitals
                |> withUrineProtein ProteinPlus1
                |> withSeverePreeclampsiaSigns
    in
    describe "preeclampsia risk: emergency warning and hospital referral"
        [ test "The emergency warning and the hospital referral are the same as today" <|
            -- The issue's visit: the warning names severe preeclampsia only,
            -- and Next Steps refers to hospital for it.
            \_ ->
                ( riskVisitWarning ( 38, 0 ) severePreeclampsiaVisit, visitReferral ( 38, 0 ) severePreeclampsiaVisit )
                    |> Expect.equal
                        ( [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ]
                        , [ DiagnosisSeverePreeclampsiaInitialPhaseEGA37Plus ]
                        )
        , test "moderate preeclampsia at 38 weeks: warning and referral name moderate preeclampsia" <|
            \_ ->
                ( riskVisitWarning ( 38, 0 ) moderatePreeclampsiaByProteinVisit, visitReferral ( 38, 0 ) moderatePreeclampsiaByProteinVisit )
                    |> Expect.equal
                        ( [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                        , [ DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus ]
                        )
        , test "convulsions and 165/115 at 28 weeks: warning and referral name eclampsia" <|
            \_ ->
                let
                    visit =
                        emptyPrenatalMeasurements
                            |> withDangerSigns (EverySet.singleton Convulsions)
                            |> withVitals 165 115
                in
                ( riskVisitWarning ( 28, 0 ) visit, visitReferral ( 28, 0 ) visit )
                    |> Expect.equal ( [ DiagnosisEclampsia ], [ DiagnosisEclampsia ] )
        , test "later urine result at 38 weeks: the Lab Results warning and referral name moderate preeclampsia" <|
            \_ ->
                let
                    result =
                        enterResultLater ( 38, 0 ) 3 (enterUrineProtein ProteinPlus1) laterUrineVisit
                in
                ( riskLabResultsWarning result
                , labResultsReferral ( 38, 0 ) (enterUrineProtein ProteinPlus1 laterUrineVisit) result
                )
                    |> Expect.equal
                        ( [ DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus ]
                        , [ DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus ]
                        )
        , test "blood pressure recheck at 38 weeks finding severe preeclampsia: the Lab Results warning and referral name severe preeclampsia" <|
            \_ ->
                let
                    result =
                        enterResultLater ( 38, 0 ) 0 (enterRecheck 165 115) recheckVisit
                in
                ( riskLabResultsWarning result
                , labResultsReferral ( 38, 0 ) (enterRecheck 165 115 recheckVisit) result
                )
                    |> Expect.equal
                        ( [ DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus ]
                        , [ DiagnosisSeverePreeclampsiaRecurrentPhaseEGA37Plus ]
                        )
        , test "guard: no preeclampsia risk diagnosis brings up the emergency warning, at the visit or on the Lab Results page" <|
            \_ ->
                List.filter
                    (\diagnosis ->
                        Pages.Prenatal.Encounter.Utils.diagnosisRequiresEmergencyReferral diagnosis
                            || Pages.Prenatal.RecurrentActivity.Utils.diagnosisRequiresEmergencyReferral diagnosis
                    )
                    preeclampsiaRiskDiagnoses
                    |> Expect.equal []
        ]


{-| The tetanus immunisation form on the day a dose falls due.

The scenarios drive the form through the page's own `update`, with the
messages a tap sends, and then read it through the same function the page
and the encounter's task count use. Save is enabled when the form's tasks
completed equal its tasks active. The nurse is asked "will receive today?".

  - Dose 1 was given four weeks ago, in an earlier encounter: dose 2 falls
    due today, four weeks later. Dose 3 is due six months after dose 2.
  - Doses 1 and 2 were given before this pregnancy (30 weeks ago, at EGA 20
    weeks): dose 3 falls due today, because a woman who had no dose during
    this pregnancy gets the next one right away. Dose 4 is due a year after
    dose 3.

"Recorded as given previously with today's date" is: "Administered
previously?" Yes, pick today in the date picker (the only day it offers for
a dose that falls due today), save the date.

-}
tetanusDoseFallingDueTodayTest : Test
tetanusDoseFallingDueTodayTest =
    let
        encounterId =
            toEntityUuid "dummy-encounter"

        -- The page model after the given taps, starting from a fresh page.
        afterTaps msgs =
            List.foldl
                (\msg model ->
                    let
                        ( updated, _, _ ) =
                            update currentDate SiteRwanda encounterId emptyModelIndexedDb msg model
                    in
                    updated
                )
                emptyModel
                msgs
                |> .immunisationData
                |> .tetanusForm

        assembledWith history measurements =
            let
                base =
                    testAssembled measurements
            in
            { base | vaccinationHistory = Dict.singleton VaccineTetanus history, vaccinationProgress = Dict.singleton VaccineTetanus history }

        formOf history form =
            Pages.Prenatal.Activity.Utils.vaccinationFormDynamicContentAndTasks English
                currentDate
                SiteRwanda
                (assembledWith history emptyPrenatalMeasurements)
                VaccineTetanus
                form

        inputsOf ( inputs, _, _ ) =
            inputs

        asQuery inputs =
            Query.fromHtml (div [] inputs)

        notAskedAbout inputs =
            asQuery inputs
                |> Expect.all
                    [ Query.hasNot [ text TestFixtures.vaccinationQuestionPrevious ]
                    , Query.hasNot [ text TestFixtures.vaccinationQuestionToday ]
                    ]

        askedAbout question inputs =
            asQuery inputs
                |> Query.has [ text question ]

        -- What the page saves for the form, as Save does on a new measurement.
        savedValue form =
            toVaccinationValueWithDefault Nothing form

        recordedPreviouslyOn date dose =
            afterTaps
                [ SetUpdatePreviousVaccines VaccineTetanus dose True
                , SetVaccinationUpdateDate VaccineTetanus date
                , SaveVaccinationUpdateDate VaccineTetanus dose
                ]

        -- Dose 1 four weeks ago: dose 2 due today.
        firstDoseDate =
            Date.add Date.Weeks -4 currentDate

        dose2DueToday =
            Dict.singleton VaccineDoseFirst firstDoseDate

        dose2RecordedPreviouslyToday =
            recordedPreviouslyOn currentDate VaccineDoseSecond

        dose2GivenToday =
            afterTaps
                [ SetUpdatePreviousVaccines VaccineTetanus VaccineDoseSecond False
                , SetWillReceiveVaccineToday VaccineTetanus VaccineDoseSecond True
                ]

        -- Doses 1 and 2 before this pregnancy: dose 3 due today.
        dose3DueToday =
            Dict.fromList
                [ ( VaccineDoseFirst, Date.add Date.Weeks -34 currentDate )
                , ( VaccineDoseSecond, Date.add Date.Weeks -30 currentDate )
                ]
    in
    describe "Tetanus immunisation form, a dose that falls due today"
        [ describe "A dose that falls due today, recorded as given previously with today's date, shows in the dose history and is not asked about again"
            [ test "on the form, once the date is saved" <|
                \_ ->
                    formOf dose2DueToday dose2RecordedPreviouslyToday
                        |> inputsOf
                        |> Expect.all
                            [ TestFixtures.expectDoseInHistory 1 firstDoseDate
                            , TestFixtures.expectDoseInHistory 2 currentDate
                            , notAskedAbout
                            ]
            , test "once the measurement is saved and the form is opened again" <|
                \_ ->
                    vaccinationFormWithDefault emptyVaccinationForm (savedValue dose2RecordedPreviouslyToday)
                        |> formOf dose2DueToday
                        |> inputsOf
                        |> Expect.all
                            [ TestFixtures.expectDoseInHistory 2 currentDate
                            , notAskedAbout
                            ]
            , test "once the measurement is saved and the form is revisited in the same session" <|
                \_ ->
                    vaccinationFormWithDefault dose2RecordedPreviouslyToday (savedValue dose2RecordedPreviouslyToday)
                        |> formOf dose2DueToday
                        |> Expect.all
                            [ inputsOf >> TestFixtures.expectDoseInHistory 2 currentDate
                            , inputsOf >> notAskedAbout
                            , TestFixtures.expectSaveEnabled
                            ]
            , test "for a dose due today because the last one was before this pregnancy" <|
                \_ ->
                    recordedPreviouslyOn currentDate VaccineDoseThird
                        |> formOf dose3DueToday
                        |> inputsOf
                        |> Expect.all
                            [ TestFixtures.expectDoseInHistory 3 currentDate
                            , notAskedAbout
                            ]
            , test "the encounter counts the saved immunisation task as completed" <|
                \_ ->
                    let
                        measurements =
                            { emptyPrenatalMeasurements
                                | tetanusImmunisation =
                                    savedValue dose2RecordedPreviouslyToday
                                        |> Maybe.andThen wrapMeasurement
                            }

                        ( completed, active ) =
                            immunisationTasksCompletedFromTotal English
                                currentDate
                                SiteRwanda
                                (assembledWith dose2DueToday measurements)
                                emptyModel.immunisationData
                                TaskTetanus
                    in
                    Expect.equal active completed
            ]
        , describe "After saving that date, the next dose is not asked about (it is not due yet), and Save is enabled"
            [ test "dose 3 is due six months after dose 2" <|
                \_ ->
                    formOf dose2DueToday dose2RecordedPreviouslyToday
                        |> Expect.all
                            [ inputsOf >> notAskedAbout
                            , TestFixtures.expectSaveEnabled
                            ]
            , test "dose 4 is due a year after dose 3, recorded on a day it fell due because of the pregnancy" <|
                \_ ->
                    recordedPreviouslyOn currentDate VaccineDoseThird
                        |> formOf dose3DueToday
                        |> Expect.all
                            [ inputsOf >> notAskedAbout
                            , TestFixtures.expectSaveEnabled
                            ]
            , test "once the measurement is saved and the form is opened again" <|
                \_ ->
                    vaccinationFormWithDefault emptyVaccinationForm (savedValue dose2RecordedPreviouslyToday)
                        |> formOf dose2DueToday
                        |> Expect.all
                            [ inputsOf >> notAskedAbout
                            , TestFixtures.expectSaveEnabled
                            ]
            ]
        , describe "A dose given today (\"will receive today: Yes\") keeps its questions on the form, answered, and Save is enabled, as today"
            [ test "on the form, the question is about the dose given today" <|
                \_ ->
                    formOf dose2DueToday dose2GivenToday
                        |> Expect.all
                            [ inputsOf >> TestFixtures.expectDoseInHistory 2 currentDate
                            , inputsOf >> askedAbout TestFixtures.vaccinationQuestionToday
                            , inputsOf >> TestFixtures.expectYesAnswerSends 0 (SetWillReceiveVaccineToday VaccineTetanus VaccineDoseSecond True)
                            , TestFixtures.expectSaveEnabled
                            , \( _, _, active ) -> Expect.atLeast 1 active
                            ]
            , test "once the measurement is saved and the form is opened again" <|
                \_ ->
                    vaccinationFormWithDefault emptyVaccinationForm (savedValue dose2GivenToday)
                        |> formOf dose2DueToday
                        |> Expect.all
                            [ inputsOf >> TestFixtures.expectDoseInHistory 2 currentDate
                            , inputsOf >> askedAbout TestFixtures.vaccinationQuestionToday
                            , TestFixtures.expectSaveEnabled
                            , \( _, _, active ) -> Expect.atLeast 1 active
                            ]
            ]
        , describe "A dose that falls due today and has not been recorded is still asked about"
            [ test "\"administered previously?\", about that dose, with Save disabled until it is answered" <|
                \_ ->
                    formOf dose2DueToday emptyVaccinationForm
                        |> Expect.all
                            [ inputsOf >> askedAbout TestFixtures.vaccinationQuestionPrevious
                            , inputsOf >> TestFixtures.expectYesAnswerSends 0 (SetUpdatePreviousVaccines VaccineTetanus VaccineDoseSecond True)
                            , \( _, completed, active ) -> Expect.notEqual active completed
                            ]
            , test "for a nurse, \"will receive today?\" once \"administered previously?\" is answered No" <|
                \_ ->
                    afterTaps [ SetUpdatePreviousVaccines VaccineTetanus VaccineDoseSecond False ]
                        |> formOf dose2DueToday
                        |> inputsOf
                        |> Expect.all
                            [ askedAbout TestFixtures.vaccinationQuestionToday
                            , TestFixtures.expectYesAnswerSends 1 (SetWillReceiveVaccineToday VaccineTetanus VaccineDoseSecond True)
                            ]
            , test "\"administered previously?\", for a dose due today because the last one was before this pregnancy" <|
                \_ ->
                    formOf dose3DueToday emptyVaccinationForm
                        |> inputsOf
                        |> Expect.all
                            [ askedAbout TestFixtures.vaccinationQuestionPrevious
                            , TestFixtures.expectYesAnswerSends 0 (SetUpdatePreviousVaccines VaccineTetanus VaccineDoseThird True)
                            ]
            ]
        , describe "A dose given previously on an earlier day behaves as today"
            [ test "dose 2 recorded five weeks ago: in the history, deletable, the next dose not asked about, Save enabled" <|
                \_ ->
                    let
                        history =
                            Dict.singleton VaccineDoseFirst (Date.add Date.Weeks -10 currentDate)

                        secondDoseDate =
                            Date.add Date.Weeks -5 currentDate
                    in
                    recordedPreviouslyOn secondDoseDate VaccineDoseSecond
                        |> formOf history
                        |> Expect.all
                            [ inputsOf >> TestFixtures.expectDoseInHistory 2 secondDoseDate
                            , inputsOf >> asQuery >> Query.find [ class "history" ] >> Query.has [ class "delete" ]
                            , inputsOf >> notAskedAbout
                            , TestFixtures.expectSaveEnabled
                            ]
            ]
        ]



-- SUPPLEMENTS AT NURSE FOLLOW-UP VISITS
--
-- The Medication activity hands out pregnancy supplements: MMS, Fefol, iron,
-- folate, calcium (from 14 weeks) and Mebendazole (from 24 weeks). Each one is
-- offered at every nurse visit until it has been given, so a supplement that
-- was not yet due, out of stock or declined at the first visit comes back at
-- the next. Mebendazole can also be handed out from Next Steps, after
-- Treatment Review's "received Mebendazole?" question; the two routes must
-- see each other.
--
-- All scenarios happen on `currentDate`. The pregnancy's EGA is set through
-- the LMP, and every earlier visit is dated a number of weeks before the
-- current one, with its measurements saved on that same day.


{-| The supplement measurement of `task`, saved on `date` with `note`.
-}
withSupplement : NominalDate -> ( MedicationTask, AdministrationNote ) -> PrenatalMeasurements -> PrenatalMeasurements
withSupplement date ( task, note ) measurements =
    case task of
        TaskCalcium ->
            { measurements | calcium = TestFixtures.wrapMeasurement date note }

        TaskFefol ->
            { measurements | fefol = TestFixtures.wrapMeasurement date note }

        TaskFolate ->
            { measurements | folate = TestFixtures.wrapMeasurement date note }

        TaskIron ->
            { measurements | iron = TestFixtures.wrapMeasurement date note }

        TaskMMS ->
            { measurements | mms = TestFixtures.wrapMeasurement date note }

        TaskMebendazole ->
            { measurements | mebendazole = TestFixtures.wrapMeasurement date note }


{-| The supplements recorded on `date`, each with its note.
-}
withSupplements : List ( MedicationTask, AdministrationNote ) -> NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
withSupplements records date measurements =
    List.foldl (withSupplement date) measurements records


{-| The supplements recorded as given on `date`.
-}
givenSupplements : List MedicationTask -> NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
givenSupplements tasks =
    withSupplements (List.map (\task -> ( task, AdministeredToday )) tasks)


{-| Next Steps' medication distribution, saved on `date`, handing out
Mebendazole.
-}
mebendazoleFromNextSteps : NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
mebendazoleFromNextSteps date measurements =
    { measurements
        | medicationDistribution =
            TestFixtures.wrapMeasurement date
                { distributionSigns = EverySet.singleton Mebendezole
                , nonAdministrationSigns = EverySet.empty
                , recommendedTreatmentSigns = Nothing
                , avoidingGuidanceReason = Nothing
                , reinforceTreatmentSigns = Nothing
                }
    }


{-| Next Steps' medication distribution, saved on `date`, where Mebendazole was
prescribed but not handed out, because it was out of stock.
-}
mebendazoleNotGivenFromNextSteps : NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
mebendazoleNotGivenFromNextSteps date measurements =
    { measurements
        | medicationDistribution =
            TestFixtures.wrapMeasurement date
                { distributionSigns = EverySet.singleton NoMedicationDistributionSigns
                , nonAdministrationSigns = EverySet.singleton (Backend.Measurement.Model.MedicationMebendezole NonAdministrationLackOfStock)
                , recommendedTreatmentSigns = Nothing
                , avoidingGuidanceReason = Nothing
                , reinforceTreatmentSigns = Nothing
                }
    }


{-| Treatment Review's answer to the prenatal medication questions: `signs`
holds what the woman says she received, `NoMedication` for "No" to all.
-}
withTreatmentReviewAnswer : EverySet MedicationSign -> NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
withTreatmentReviewAnswer signs date measurements =
    { measurements
        | medication =
            TestFixtures.wrapMeasurement date
                { signs = Just signs
                , hivTreatment = Nothing
                , hypertensionTreatment = Nothing
                , malariaTreatment = Nothing
                , anemiaTreatment = Nothing
                , syphilisTreatment = Nothing
                }
    }


{-| An earlier nurse visit held `weeksAgo` weeks before `currentDate`, with the
measurements `record` saves on that day.
-}
supplementsEarlierVisit : Int -> List (NominalDate -> PrenatalMeasurements -> PrenatalMeasurements) -> PreviousEncounterData
supplementsEarlierVisit weeksAgo records =
    let
        date =
            Date.add Date.Weeks (negate weeksAgo) currentDate
    in
    { startDate = date
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , measurements = List.foldl (\record measurements -> record date measurements) emptyPrenatalMeasurements records
    }


{-| The nurse visit on `currentDate` at `egaWeeks` weeks, after the earlier
nurse visits (oldest first), with the current visit's measurements.
-}
supplementsVisit : Int -> List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
supplementsVisit egaWeeks earlierVisits measurements =
    let
        base =
            testAssembled measurements
    in
    { base
        | nursePreviousEncountersData = earlierVisits
        , globalLmpDate = Just (Date.add Date.Weeks (negate egaWeeks) currentDate)
    }


{-| The activities the encounter page lists, as it builds them.
-}
shownActivities : AssembledData -> List Backend.PrenatalActivity.Model.PrenatalActivity
shownActivities assembled =
    getAllActivities EverySet.empty assembled
        |> List.filter (expectActivity currentDate SiteRwanda EverySet.empty assembled)


medicationActivityShown : AssembledData -> Bool
medicationActivityShown =
    shownActivities >> List.member Backend.PrenatalActivity.Model.Medication


{-| A supplement is offered when the Medication activity is listed and holds
the supplement's task.
-}
expectOffered : MedicationTask -> AssembledData -> Expect.Expectation
expectOffered task assembled =
    ( medicationActivityShown assembled, List.member task (resolveMedicationTasks currentDate assembled) )
        |> Expect.equal ( True, True )


{-| A supplement is not offered when the Medication activity holds no task for
it, whether the activity is listed or not.
-}
expectNotOffered : MedicationTask -> AssembledData -> Expect.Expectation
expectNotOffered task assembled =
    resolveMedicationTasks currentDate assembled
        |> List.member task
        |> Expect.equal False


{-| Each supplement task paired with whether `tasks` holds it, so that two
task lists compare regardless of their order.
-}
taskMembership : List MedicationTask -> List ( MedicationTask, Bool )
taskMembership tasks =
    List.map (\task -> ( task, List.member task tasks ))
        [ TaskCalcium, TaskFefol, TaskFolate, TaskIron, TaskMebendazole, TaskMMS ]


{-| The Medication activity is listed, holding exactly these tasks.
-}
expectOfferedExactly : List MedicationTask -> AssembledData -> Expect.Expectation
expectOfferedExactly tasks assembled =
    ( medicationActivityShown assembled, taskMembership (resolveMedicationTasks currentDate assembled) )
        |> Expect.equal ( True, taskMembership tasks )


{-| Whether Next Steps offers Mebendazole in its medication distribution.
-}
nextStepsOffersMebendazole : AssembledData -> Bool
nextStepsOffersMebendazole assembled =
    resolveRequiredMedicationsSet English currentDate PrenatalEncounterPhaseInitial assembled
        |> List.concatMap (\( _, signs, _ ) -> signs)
        |> List.member Mebendezole


medicationAtFollowUpVisitTest : Test
medicationAtFollowUpVisitTest =
    describe "At a nurse follow-up visit, the Medication activity appears when a supplement is due and has not been given at an earlier nurse visit"
        [ test "a follow-up visit after a first visit that recorded no supplements lists Medication" <|
            \_ ->
                supplementsVisit 20 [ supplementsEarlierVisit 4 [] ] emptyPrenatalMeasurements
                    |> medicationActivityShown
                    |> Expect.equal True
        , test "a follow-up visit after a first visit where every supplement was out of stock lists Medication" <|
            \_ ->
                supplementsVisit 20
                    [ supplementsEarlierVisit 4
                        [ withSupplements
                            (List.map (\task -> ( task, NonAdministrationLackOfStock ))
                                [ TaskCalcium, TaskFefol, TaskMMS ]
                            )
                        ]
                    ]
                    emptyPrenatalMeasurements
                    |> medicationActivityShown
                    |> Expect.equal True
        , test "a third visit lists Medication while a supplement is still missing after two earlier visits" <|
            \_ ->
                supplementsVisit 20
                    [ supplementsEarlierVisit 10 [ givenSupplements [ TaskFefol ] ]
                    , supplementsEarlierVisit 4 [ withSupplements [ ( TaskMMS, NonAdministrationPatientDeclined ) ] ]
                    ]
                    emptyPrenatalMeasurements
                    |> expectOffered TaskMMS
        , test "the activity also appears on a follow-up visit at 30 weeks, past the week-28 mental health gate" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol, TaskMMS, TaskMebendazole ] ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskCalcium ]
        ]


calciumAtFollowUpVisitTest : Test
calciumAtFollowUpVisitTest =
    let
        -- MMS and Fefol were handed out at the first visit, so calcium is
        -- the only supplement that can be due before 24 weeks.
        firstVisitBefore14Weeks =
            supplementsEarlierVisit 6 [ givenSupplements [ TaskFefol, TaskMMS ] ]
    in
    describe "Calcium is offered at any nurse visit from 14 weeks until it has been given"
        [ test "first seen at 10 weeks, calcium is offered at a follow-up visit at 16 weeks" <|
            \_ ->
                supplementsVisit 16 [ firstVisitBefore14Weeks ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskCalcium ]
        , test "calcium is offered at a follow-up visit exactly at 14 weeks" <|
            \_ ->
                supplementsVisit 14 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskCalcium ]
        , test "guard: calcium is not offered at a follow-up visit at 13 weeks, and with nothing else due there is no Medication" <|
            \_ ->
                supplementsVisit 13 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> Expect.all
                        [ expectNotOffered TaskCalcium
                        , medicationActivityShown >> Expect.equal False
                        ]
        , test "calcium declined at the first visit is offered again at the follow-up visit" <|
            \_ ->
                supplementsVisit 20
                    [ supplementsEarlierVisit 4
                        [ givenSupplements [ TaskFefol, TaskMMS ]
                        , withSupplements [ ( TaskCalcium, NonAdministrationPatientDeclined ) ]
                        ]
                    ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskCalcium ]
        , test "calcium out of stock at two earlier visits is offered at the third" <|
            \_ ->
                supplementsVisit 22
                    [ supplementsEarlierVisit 6 [ givenSupplements [ TaskFefol, TaskMMS ], withSupplements [ ( TaskCalcium, NonAdministrationLackOfStock ) ] ]
                    , supplementsEarlierVisit 2 [ withSupplements [ ( TaskCalcium, NonAdministrationLackOfStock ) ] ]
                    ]
                    emptyPrenatalMeasurements
                    |> expectOffered TaskCalcium
        , test "guard: calcium given at an earlier visit is not offered again" <|
            \_ ->
                supplementsVisit 20 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskCalcium ] ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskCalcium
        , test "guard: calcium given at the first of two earlier visits is not offered at the third" <|
            \_ ->
                supplementsVisit 22 [ supplementsEarlierVisit 6 [ givenSupplements [ TaskCalcium ] ], supplementsEarlierVisit 2 [] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskCalcium
        ]


mmsAtFollowUpVisitTest : Test
mmsAtFollowUpVisitTest =
    describe "MMS is offered at every nurse visit until it has been given"
        [ test "MMS out of stock at the first visit is offered at the follow-up visit" <|
            \_ ->
                supplementsVisit 12
                    [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol ], withSupplements [ ( TaskMMS, NonAdministrationLackOfStock ) ] ] ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMMS ]
        , test "MMS never recorded at the first visit is offered at the follow-up visit" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol ] ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMMS ]
        , test "guard: MMS given at an earlier visit is not offered again" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMMS
        , test "guard: MMS given two visits ago, and not recorded at the last visit, is not offered" <|
            \_ ->
                supplementsVisit 20 [ supplementsEarlierVisit 10 [ givenSupplements [ TaskMMS ] ], supplementsEarlierVisit 4 [] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMMS
        ]


fefolIronFolateAtFollowUpVisitTest : Test
fefolIronFolateAtFollowUpVisitTest =
    -- At 12 weeks neither calcium nor Mebendazole is due, so the tasks listed
    -- come from MMS, Fefol, iron and folate alone.
    describe "Fefol is offered until Fefol, iron or folate has been given. Iron and folate are each offered until that supplement or Fefol has been given. MMS does not count as either"
        [ test "after only MMS was given, Fefol, iron and folate are all offered at the follow-up visit" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron ]
        , test "after iron was given, folate is offered and neither Fefol nor iron is" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskIron, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskFolate ]
        , test "after folate was given, iron is offered and neither Fefol nor folate is" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFolate, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskIron ]
        , test "Fefol out of stock at the first visit is offered at the follow-up visit, with iron and folate" <|
            \_ ->
                supplementsVisit 12
                    [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMMS ], withSupplements [ ( TaskFefol, NonAdministrationLackOfStock ) ] ] ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron ]
        , test "guard: after Fefol was given, none of Fefol, iron and folate is offered" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol ] ] ] emptyPrenatalMeasurements
                    |> Expect.all
                        [ expectNotOffered TaskFefol
                        , expectNotOffered TaskIron
                        , expectNotOffered TaskFolate
                        ]
        , test "guard: after iron and folate were given at two different visits, none of Fefol, iron and folate is offered" <|
            \_ ->
                supplementsVisit 20 [ supplementsEarlierVisit 10 [ givenSupplements [ TaskIron ] ], supplementsEarlierVisit 4 [ givenSupplements [ TaskFolate ] ] ] emptyPrenatalMeasurements
                    |> Expect.all
                        [ expectNotOffered TaskFefol
                        , expectNotOffered TaskIron
                        , expectNotOffered TaskFolate
                        ]
        ]


mebendazoleInMedicationAtFollowUpVisitTest : Test
mebendazoleInMedicationAtFollowUpVisitTest =
    let
        -- Everything but Mebendazole was handed out at an earlier visit.
        otherSupplementsGiven =
            givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ]
    in
    describe "Mebendazole is offered in Medication at any nurse visit from 24 weeks until it has been given, either through Medication or from Next Steps, at an earlier visit"
        [ test "first seen at 20 weeks, Mebendazole is offered in Medication at a follow-up visit exactly at 24 weeks" <|
            \_ ->
                supplementsVisit 24 [ supplementsEarlierVisit 4 [ otherSupplementsGiven ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "guard: Mebendazole is not offered at a follow-up visit at 23 weeks, and with nothing else due there is no Medication" <|
            \_ ->
                supplementsVisit 23 [ supplementsEarlierVisit 4 [ otherSupplementsGiven ] ] emptyPrenatalMeasurements
                    |> Expect.all
                        [ expectNotOffered TaskMebendazole
                        , medicationActivityShown >> Expect.equal False
                        ]
        , test "Mebendazole declined in Medication at an earlier visit is offered again" <|
            \_ ->
                supplementsVisit 30
                    [ supplementsEarlierVisit 4 [ otherSupplementsGiven, withSupplements [ ( TaskMebendazole, NonAdministrationPatientDeclined ) ] ] ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "Mebendazole prescribed but out of stock in Next Steps at an earlier visit is offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ otherSupplementsGiven, mebendazoleNotGivenFromNextSteps ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "guard: Mebendazole given in Medication at an earlier visit is not offered again" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMebendazole ] ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        , test "Mebendazole given from Next Steps at an earlier visit is not offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ mebendazoleFromNextSteps ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        , test "Mebendazole given from Next Steps two visits ago is not offered in Medication at the third" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 8 [ mebendazoleFromNextSteps ], supplementsEarlierVisit 4 [] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        ]


mebendazoleNotInMedicationWhenGivenFromNextStepsTodayTest : Test
mebendazoleNotInMedicationWhenGivenFromNextStepsTodayTest =
    describe "Mebendazole handed out from Next Steps at the current visit is not offered in Medication"
        [ test "an emergency referral opened Next Steps first, and it handed out Mebendazole" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [] ] (mebendazoleFromNextSteps currentDate emptyPrenatalMeasurements)
                    |> expectNotOffered TaskMebendazole
        , test "guard: Mebendazole out of stock in Next Steps at the current visit is still offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [] ] (mebendazoleNotGivenFromNextSteps currentDate emptyPrenatalMeasurements)
                    |> expectOffered TaskMebendazole
        ]


mebendazoleQuestionInTreatmentReviewTest : Test
mebendazoleQuestionInTreatmentReviewTest =
    describe "Treatment Review asks \"received Mebendazole?\" from 24 weeks only while Mebendazole has not been given at an earlier visit, through Medication or from Next Steps"
        [ test "Mebendazole given in Medication at an earlier visit: the question is not asked" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMebendazole ] ] ] emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal False
        , test "Mebendazole given in Medication two visits ago: the question is not asked at the third" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 8 [ givenSupplements [ TaskMebendazole ] ], supplementsEarlierVisit 4 [] ] emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal False
        , test "guard: Mebendazole given from Next Steps at an earlier visit: the question is not asked" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ mebendazoleFromNextSteps ] ] emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal False
        , test "guard: Mebendazole declined in Medication at an earlier visit: the question is asked" <|
            \_ ->
                supplementsVisit 30
                    [ supplementsEarlierVisit 4 [ withSupplements [ ( TaskMebendazole, NonAdministrationPatientDeclined ) ] ] ]
                    emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal True
        , test "guard: Mebendazole out of stock in Next Steps at an earlier visit: the question is asked" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ mebendazoleNotGivenFromNextSteps ] ] emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal True
        , test "guard: no Mebendazole at an earlier visit, at 24 weeks: the question is asked" <|
            \_ ->
                supplementsVisit 24 [ supplementsEarlierVisit 4 [] ] emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal True
        , test "guard: no Mebendazole at an earlier visit, at 23 weeks: the question is not asked" <|
            \_ ->
                supplementsVisit 23 [ supplementsEarlierVisit 4 [] ] emptyPrenatalMeasurements
                    |> showMebendazoleQuestion currentDate
                    |> Expect.equal False
        ]


mebendazoleNotInNextStepsWhenGivenInMedicationTest : Test
mebendazoleNotInNextStepsWhenGivenInMedicationTest =
    let
        -- A follow-up visit at 26 weeks, with no Mebendazole at the earlier
        -- visit: Medication offers it, and Treatment Review asks about it.
        -- The woman answers "No" to every prenatal medication question.
        visitWith currentRecords =
            supplementsVisit 26
                [ supplementsEarlierVisit 6 [ givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ] ] ]
                (List.foldl (\record measurements -> record currentDate measurements)
                    emptyPrenatalMeasurements
                    (withTreatmentReviewAnswer (EverySet.singleton NoMedication) :: currentRecords)
                )
    in
    describe "When Mebendazole is recorded as given in Medication at the current visit, Next Steps does not offer it"
        [ test "Mebendazole given in Medication today, \"received Mebendazole?\" answered No: Next Steps does not offer Mebendazole" <|
            \_ ->
                visitWith [ givenSupplements [ TaskMebendazole ] ]
                    |> nextStepsOffersMebendazole
                    |> Expect.equal False
        , test "guard: \"received Mebendazole?\" answered Yes: Next Steps does not offer Mebendazole" <|
            \_ ->
                supplementsVisit 26
                    [ supplementsEarlierVisit 6 [ givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ] ] ]
                    (withTreatmentReviewAnswer (EverySet.singleton Mebendazole) currentDate emptyPrenatalMeasurements)
                    |> nextStepsOffersMebendazole
                    |> Expect.equal False
        ]


noMedicationWhenEverySupplementGivenTest : Test
noMedicationWhenEverySupplementGivenTest =
    describe "A woman who has already been given every supplement due sees no Medication activity at a follow-up visit"
        [ test "guard: every supplement given at one earlier visit: no Medication at 30 weeks" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskCalcium, TaskFefol, TaskMebendazole, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> medicationActivityShown
                    |> Expect.equal False
        , test "guard: supplements given across two earlier visits: no Medication at 30 weeks" <|
            \_ ->
                supplementsVisit 30
                    [ supplementsEarlierVisit 18 [ givenSupplements [ TaskFefol, TaskMMS ] ]
                    , supplementsEarlierVisit 4 [ givenSupplements [ TaskCalcium, TaskMebendazole ] ]
                    ]
                    emptyPrenatalMeasurements
                    |> medicationActivityShown
                    |> Expect.equal False
        , test "guard: iron and folate given instead of Fefol: no Medication at 12 weeks" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFolate, TaskIron, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> medicationActivityShown
                    |> Expect.equal False
        , test "guard: MMS and Fefol given, calcium not yet due: no Medication at 13 weeks" <|
            \_ ->
                supplementsVisit 13 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskFefol, TaskMMS ] ] ] emptyPrenatalMeasurements
                    |> medicationActivityShown
                    |> Expect.equal False
        , test "Mebendazole given from Next Steps and the rest through Medication: no Medication task left at 30 weeks" <|
            \_ ->
                supplementsVisit 30
                    [ supplementsEarlierVisit 4 [ givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ], mebendazoleFromNextSteps ] ]
                    emptyPrenatalMeasurements
                    |> Expect.all
                        [ medicationActivityShown >> Expect.equal False
                        , resolveMedicationTasks currentDate >> Expect.equal []
                        ]
        ]


{-| Every activity of a nurse visit recorded on `currentDate`, except the
supplements: danger signs, symptom review, examination, family planning, every
laboratory test, and both histories. Treatment Review is answered "No" to
everything. Immunisation is not due (five tetanus doses on record) and, below
28 weeks, Maternal Mental Health is not asked.
-}
everyActivityButSupplements : PrenatalMeasurements
everyActivityButSupplements =
    { emptyPrenatalMeasurements
        | breastExam = wrapMeasurement { exam = EverySet.singleton Backend.Measurement.Model.NormalBreast, dischargeType = Nothing, selfGuidance = True }
        , corePhysicalExam = wrapMeasurement (corePhysicalExamValueWith (EverySet.singleton NormalLungs) (EverySet.singleton NormalAbdomen))
        , familyPlanning = wrapMeasurement (EverySet.singleton Backend.Measurement.Model.NoFamilyPlanning)
        , lastMenstrualPeriod =
            wrapMeasurement
                { date = Date.add Date.Weeks -20 currentDate
                , prePregnancyWeight = Nothing
                , confident = True
                , notConfidentReason = Nothing
                , lateFirstVisitReason = Nothing
                , confirmation = True
                }
        , nutrition = wrapMeasurement { height = HeightInCm 160, weight = WeightInKg 60, muac = MuacInCm 25 }
        , obstetricalExam =
            wrapMeasurement
                { fundalPalpable = True
                , fundalHeight = Just (HeightInCm 20)
                , fetalPresentation = Cephalic
                , fetalMovement = True
                , fetalHeartRate = 140
                , cSectionScar = NoScar
                }
        , obstetricHistory =
            wrapMeasurement
                { currentlyPregnant = True
                , termPregnancy = 0
                , preTermPregnancy = 0
                , stillbirthsAtTerm = 0
                , stillbirthsPreTerm = 0
                , abortions = 0
                , liveChildren = 0
                }
        , outsideCare = wrapMeasurement { signs = EverySet.singleton Backend.Measurement.Model.NoOutsideCareSigns, diagnoses = Nothing, medications = Nothing }
        , symptomReview = wrapMeasurement { symptoms = EverySet.singleton NoPrenatalSymptoms, symptomQuestions = EverySet.empty, flankPainSign = Nothing }
    }
        |> withDangerSigns (EverySet.singleton NoDangerSign)
        |> withVitals 120 80
        |> withMedicalHistorySign NoMedicalHistorySigns
        |> withTreatmentReviewAnswer (EverySet.singleton NoMedication) currentDate
        |> withHIVTest TestNegative
        |> withSyphilisTest TestNegative
        |> withHepatitisBTest TestNegative
        |> withMalariaTest TestNegative
        |> withBloodGpRsNonImmediate RhesusPositive
        |> withUrineProtein Protein0
        |> withHemoglobin 12
        |> withRandomBloodSugarNonImmediate 90
        |> withHIVPCRNonImmediate 20
        |> withPartnerHIVTestByLabTech TestNegative EverySet.empty


{-| `supplementsVisit` with five tetanus doses on record, so that Immunisation
is not due.
-}
supplementsVisitTetanusDone : Int -> List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
supplementsVisitTetanusDone egaWeeks earlierVisits measurements =
    let
        base =
            supplementsVisit egaWeeks earlierVisits measurements

        tetanusDone =
            Dict.singleton VaccineTetanus
                (Dict.fromList
                    [ ( VaccineDoseFirst, Date.fromCalendarDate 2010 Time.Jan 1 )
                    , ( VaccineDoseSecond, Date.fromCalendarDate 2010 Time.Feb 1 )
                    , ( VaccineDoseThird, Date.fromCalendarDate 2010 Time.Aug 1 )
                    , ( VaccineDoseFourth, Date.fromCalendarDate 2011 Time.Aug 1 )
                    , ( VaccineDoseFifth, Date.fromCalendarDate 2012 Time.Aug 1 )
                    ]
                )
    in
    { base | vaccinationHistory = tetanusDone, vaccinationProgress = tetanusDone }


nextStepsAfterMedicationAtFollowUpVisitTest : Test
nextStepsAfterMedicationAtFollowUpVisitTest =
    let
        -- A follow-up visit at 20 weeks where every activity is done. MMS and
        -- Fefol were given at the first visit, so calcium is the only
        -- supplement due, and Medication appears for it.
        followUp currentSupplements =
            supplementsVisitTetanusDone 20
                [ supplementsEarlierVisit 8 [ givenSupplements [ TaskFefol, TaskMMS ] ] ]
                (withSupplements currentSupplements currentDate everyActivityButSupplements)

        nextStepsOpens =
            mandatoryActivitiesForNextStepsCompleted currentDate SiteRwanda EverySet.empty
    in
    describe "When Medication appears at a follow-up visit, Next Steps opens only after it is completed, as at the first visit. An emergency referral still opens Next Steps straight away"
        [ test "every other activity done, calcium not yet recorded: Next Steps does not open" <|
            \_ ->
                followUp []
                    |> nextStepsOpens
                    |> Expect.equal False
        , test "guard: calcium recorded as given: Next Steps opens" <|
            \_ ->
                followUp [ ( TaskCalcium, AdministeredToday ) ]
                    |> nextStepsOpens
                    |> Expect.equal True
        , test "guard: calcium recorded as out of stock: Medication is completed and Next Steps opens" <|
            \_ ->
                followUp [ ( TaskCalcium, NonAdministrationLackOfStock ) ]
                    |> nextStepsOpens
                    |> Expect.equal True
        , test "guard: an emergency referral diagnosis opens Next Steps with calcium not recorded" <|
            \_ ->
                let
                    assembled =
                        followUp []
                in
                { assembled | encounter = { testEncounter | diagnoses = EverySet.singleton DiagnosisEclampsia } }
                    |> nextStepsOpens
                    |> Expect.equal True
        , test "guard: no supplement due: Next Steps opens without Medication" <|
            \_ ->
                supplementsVisitTetanusDone 20
                    [ supplementsEarlierVisit 8 [ givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ] ] ]
                    everyActivityButSupplements
                    |> nextStepsOpens
                    |> Expect.equal True
        ]


firstNurseVisitUnchangedTest : Test
firstNurseVisitUnchangedTest =
    let
        firstVisit egaWeeks =
            supplementsVisit egaWeeks [] emptyPrenatalMeasurements
    in
    describe "The first nurse visit is unchanged"
        [ test "guard: at 10 weeks, Medication offers MMS, Fefol, iron and folate" <|
            \_ ->
                firstVisit 10
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron, TaskMMS ]
        , test "guard: at 14 weeks, Medication adds calcium" <|
            \_ ->
                firstVisit 14
                    |> expectOfferedExactly [ TaskCalcium, TaskFefol, TaskFolate, TaskIron, TaskMMS ]
        , test "guard: at 24 weeks, Medication adds Mebendazole" <|
            \_ ->
                firstVisit 24
                    |> expectOfferedExactly [ TaskCalcium, TaskFefol, TaskFolate, TaskIron, TaskMebendazole, TaskMMS ]
        , test "guard: Fefol given today removes iron and folate, and iron given today removes Fefol" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        supplementsVisit 10 [] (givenSupplements [ TaskFefol ] currentDate emptyPrenatalMeasurements)
                            |> resolveMedicationTasks currentDate
                            |> taskMembership
                            |> Expect.equal (taskMembership [ TaskFefol, TaskMMS ])
                    , \_ ->
                        supplementsVisit 10 [] (givenSupplements [ TaskIron ] currentDate emptyPrenatalMeasurements)
                            |> resolveMedicationTasks currentDate
                            |> taskMembership
                            |> Expect.equal (taskMembership [ TaskFolate, TaskIron, TaskMMS ])
                    ]
                    ()
        , test "guard: Treatment Review does not appear, and Next Steps does not offer Mebendazole" <|
            \_ ->
                firstVisit 26
                    |> Expect.all
                        [ shownActivities >> List.member Backend.PrenatalActivity.Model.PrenatalTreatmentReview >> Expect.equal False
                        , nextStepsOffersMebendazole >> Expect.equal False
                        ]
        , test "guard: every other activity done, supplements not recorded: Next Steps does not open" <|
            \_ ->
                supplementsVisitTetanusDone 20 [] { everyActivityButSupplements | medication = Nothing, outsideCare = Nothing }
                    |> mandatoryActivitiesForNextStepsCompleted currentDate SiteRwanda EverySet.empty
                    |> Expect.equal False
        , test "guard: every activity done, supplements recorded: Next Steps opens" <|
            \_ ->
                supplementsVisitTetanusDone 20
                    []
                    ({ everyActivityButSupplements | medication = Nothing, outsideCare = Nothing }
                        |> givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ] currentDate
                    )
                    |> mandatoryActivitiesForNextStepsCompleted currentDate SiteRwanda EverySet.empty
                    |> Expect.equal True
        ]


{-| Treatment Review's answer that she received Mebendazole, recorded on `date`.
-}
saidReceivedMebendazole : NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
saidReceivedMebendazole =
    withTreatmentReviewAnswer (EverySet.singleton Mebendazole)


{-| Treatment Review's answer, from the earlier variation of the question,
that she received a deworming pill, recorded on `date`.
-}
saidReceivedDewormingPill : NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
saidReceivedDewormingPill =
    withTreatmentReviewAnswer (EverySet.singleton DewormingPill)


{-| Treatment Review answered "No" to every prenatal medication question.
-}
saidReceivedNothing : NominalDate -> PrenatalMeasurements -> PrenatalMeasurements
saidReceivedNothing =
    withTreatmentReviewAnswer (EverySet.singleton NoMedication)


{-| The current visit's measurements, recorded on `currentDate`.
-}
recordedToday : List (NominalDate -> PrenatalMeasurements -> PrenatalMeasurements) -> PrenatalMeasurements
recordedToday =
    List.foldl (\record measurements -> record currentDate measurements) emptyPrenatalMeasurements


mebendazoleInMedicationUntilGivenOrReceivedTest : Test
mebendazoleInMedicationUntilGivenOrReceivedTest =
    let
        -- Everything but Mebendazole was handed out at an earlier visit, so
        -- at 30 weeks Mebendazole is the only supplement that can be due.
        otherSupplementsGiven =
            givenSupplements [ TaskCalcium, TaskFefol, TaskMMS ]
    in
    describe "Mebendazole is offered in Medication from 24 weeks until it is given through Medication or from Next Steps, or the woman says in Treatment Review that she received it or a deworming pill. Next Steps or her answer at the current visit counts too"
        [ test "she said at an earlier visit that she received Mebendazole: Mebendazole is not offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ saidReceivedMebendazole ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        , test "she said at an earlier visit that she received a deworming pill: Mebendazole is not offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ saidReceivedDewormingPill ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        , test "she said two visits ago that she received Mebendazole, and answered No at the last visit: Mebendazole is not offered at the third" <|
            \_ ->
                -- The "No" at the last visit answers a question about that
                -- visit's interval; it does not undo the earlier Mebendazole.
                supplementsVisit 30
                    [ supplementsEarlierVisit 8 [ saidReceivedMebendazole ]
                    , supplementsEarlierVisit 4 [ saidReceivedNothing ]
                    ]
                    emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        , test "she says at the current visit that she received Mebendazole: Mebendazole is not offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [] ] (recordedToday [ saidReceivedMebendazole ])
                    |> expectNotOffered TaskMebendazole
        , test "every other supplement given, and she said at an earlier visit that she received Mebendazole: no Medication activity at 30 weeks" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ otherSupplementsGiven, saidReceivedMebendazole ] ] emptyPrenatalMeasurements
                    |> Expect.all
                        [ medicationActivityShown >> Expect.equal False
                        , resolveMedicationTasks currentDate >> Expect.equal []
                        ]
        , test "every other supplement given, and she says at the current visit that she received Mebendazole: no Medication activity at 30 weeks" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ otherSupplementsGiven ] ] (recordedToday [ saidReceivedMebendazole ])
                    |> Expect.all
                        [ medicationActivityShown >> Expect.equal False
                        , resolveMedicationTasks currentDate >> Expect.equal []
                        ]
        , test "guard: she answered No at an earlier visit: Mebendazole is offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ otherSupplementsGiven, saidReceivedNothing ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "guard: she said at an earlier visit that she takes iron / folic acid only: Mebendazole is offered in Medication" <|
            \_ ->
                supplementsVisit 30
                    [ supplementsEarlierVisit 4 [ otherSupplementsGiven, withTreatmentReviewAnswer (EverySet.singleton IronAndFolicAcidSupplement) ] ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "guard: she answers No at the current visit: Mebendazole is offered in Medication" <|
            \_ ->
                supplementsVisit 30 [ supplementsEarlierVisit 4 [ otherSupplementsGiven ] ] (recordedToday [ saidReceivedNothing ])
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "guard: Treatment Review not yet answered at the current visit: Mebendazole is offered in Medication" <|
            \_ ->
                -- The stored shape for "no answer yet" is a missing record.
                supplementsVisit 24 [ supplementsEarlierVisit 4 [ otherSupplementsGiven ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskMebendazole ]
        , test "guard: she said at an earlier visit that she received Mebendazole, at 23 weeks: Mebendazole is not offered" <|
            \_ ->
                supplementsVisit 23 [ supplementsEarlierVisit 4 [ saidReceivedMebendazole ] ] emptyPrenatalMeasurements
                    |> expectNotOffered TaskMebendazole
        ]


mebendazoleQuestionWhileNotGivenOrReceivedTest : Test
mebendazoleQuestionWhileNotGivenOrReceivedTest =
    let
        askedAt egaWeeks earlierVisits measurements =
            supplementsVisit egaWeeks earlierVisits measurements
                |> showMebendazoleQuestion currentDate
    in
    describe "Treatment Review asks \"received Mebendazole?\" from 24 weeks only while, at earlier visits, Mebendazole was not given through Medication or from Next Steps and she did not say she received it or a deworming pill"
        [ test "she said at an earlier visit that she received Mebendazole: the question is not asked" <|
            \_ ->
                askedAt 30 [ supplementsEarlierVisit 4 [ saidReceivedMebendazole ] ] emptyPrenatalMeasurements
                    |> Expect.equal False
        , test "she said two visits ago that she received Mebendazole, and answered No at the last visit: the question is not asked at the third" <|
            \_ ->
                askedAt 30
                    [ supplementsEarlierVisit 8 [ saidReceivedMebendazole ]
                    , supplementsEarlierVisit 4 [ saidReceivedNothing ]
                    ]
                    emptyPrenatalMeasurements
                    |> Expect.equal False
        , test "she said at an earlier visit that she received Mebendazole, at exactly 24 weeks: the question is not asked" <|
            \_ ->
                askedAt 24 [ supplementsEarlierVisit 2 [ saidReceivedMebendazole ] ] emptyPrenatalMeasurements
                    |> Expect.equal False
        , test "guard: she said at an earlier visit that she received a deworming pill: the question is not asked" <|
            \_ ->
                askedAt 30 [ supplementsEarlierVisit 4 [ saidReceivedDewormingPill ] ] emptyPrenatalMeasurements
                    |> Expect.equal False
        , test "guard: she answered No at an earlier visit: the question is asked" <|
            \_ ->
                askedAt 30 [ supplementsEarlierVisit 4 [ saidReceivedNothing ] ] emptyPrenatalMeasurements
                    |> Expect.equal True
        , test "guard: she said at an earlier visit that she takes iron / folic acid only: the question is asked" <|
            \_ ->
                askedAt 30 [ supplementsEarlierVisit 4 [ withTreatmentReviewAnswer (EverySet.singleton IronAndFolicAcidSupplement) ] ] emptyPrenatalMeasurements
                    |> Expect.equal True
        , test "guard: her answer \"received Mebendazole\" at the current visit does not hide the question she is answering" <|
            \_ ->
                -- Only earlier visits decide whether the question is asked;
                -- otherwise saving "Yes" would remove the question from the form.
                askedAt 30 [ supplementsEarlierVisit 4 [] ] (recordedToday [ saidReceivedMebendazole ])
                    |> Expect.equal True
        ]


ironFolicAcidAnswerDoesNotStopFefolIronFolateTest : Test
ironFolicAcidAnswerDoesNotStopFefolIronFolateTest =
    let
        ironFolicAcid =
            withTreatmentReviewAnswer (EverySet.singleton IronAndFolicAcidSupplement)
    in
    -- At 12 weeks neither calcium nor Mebendazole is due, and MMS was given at
    -- the earlier visit, so the tasks listed come from Fefol, iron and folate.
    describe "Saying in Treatment Review that she takes iron / folic acid does not stop Fefol, iron or folate being offered"
        [ test "guard: she said at an earlier visit that she takes iron / folic acid: Fefol, iron and folate are offered" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMMS ], ironFolicAcid ] ] emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron ]
        , test "guard: she says at the current visit that she takes iron / folic acid: Fefol, iron and folate are offered" <|
            \_ ->
                supplementsVisit 12 [ supplementsEarlierVisit 4 [ givenSupplements [ TaskMMS ] ] ] (recordedToday [ ironFolicAcid ])
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron ]
        , test "guard: she said iron / folic acid together with Mebendazole at an earlier visit: Fefol, iron and folate are offered" <|
            \_ ->
                supplementsVisit 12
                    [ supplementsEarlierVisit 4
                        [ givenSupplements [ TaskMMS ]
                        , withTreatmentReviewAnswer (EverySet.fromList [ IronAndFolicAcidSupplement, Mebendazole ])
                        ]
                    ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron ]
        , test "guard: she said at two earlier visits that she takes iron / folic acid: Fefol, iron and folate are offered at the third" <|
            \_ ->
                supplementsVisit 20
                    [ supplementsEarlierVisit 10 [ givenSupplements [ TaskCalcium, TaskMMS ], ironFolicAcid ]
                    , supplementsEarlierVisit 4 [ ironFolicAcid ]
                    ]
                    emptyPrenatalMeasurements
                    |> expectOfferedExactly [ TaskFefol, TaskFolate, TaskIron ]
        ]



-- MODERATE PREECLAMPSIA FROM A BORDERLINE READING, ONCE HYPERTENSION IS KNOWN
--
-- Scenario: a nurse visit, after an earlier nurse visit of the pregnancy that
-- diagnosed hypertension (chronic or gestational, immediate or after the
-- two-hour recheck). Once hypertension is known the app takes no recheck, so
-- the visit's single reading is all there is: the vitals carry no repeated
-- values.
--
-- Oracle (the issue's "Expected behaviour", from the preeclampsia spec): for
-- her, the first borderline reading (systolic 140-159 or diastolic 90-109)
-- counts as confirmed high blood pressure. With edema on the hands or legs,
-- or urine protein +1 or more, it is Moderate Preeclampsia:
--   * at 20 to 36 weeks it is diagnosed at the visit, and the visit refers
--     her to hospital (`diagnosesCausingHospitalReferralByPhase
--     PrenatalEncounterPhaseInitial` over the stored visit diagnoses);
--   * with the protein entered later through the lab, it is diagnosed when
--     the result is entered, and Lab Results' Next Steps refer her to
--     hospital (`diagnosesCausingHospitalReferralByPhase
--     PrenatalEncounterPhaseRecurrent` over the reassessed diagnoses);
--   * at 37 weeks or more it is diagnosed as one of the
--     `emergencyReferralDiagnoses`.
-- Unchanged: a borderline reading with no protein and no edema (her
-- hypertension treatment is updated), a normal reading, a woman with no
-- earlier hypertension (the recheck is still needed), Moderate Preeclampsia
-- diagnosed at an earlier visit (never diagnosed twice), and before 20 weeks.
--
-- The tests name the disease (any of the four Moderate Preeclampsia
-- variants), split only by whether it is an emergency referral.


moderatePreeclampsiaAllVariants : List PrenatalDiagnosis
moderatePreeclampsiaAllVariants =
    [ DiagnosisModeratePreeclampsiaInitialPhase
    , DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus
    , DiagnosisModeratePreeclampsiaRecurrentPhase
    , DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus
    ]


{-| The Moderate Preeclampsia variants in a diagnosis set, as
( the non-emergency ones, the emergency-referral ones ).
-}
moderatePreeclampsiaIn : EverySet PrenatalDiagnosis -> ( List PrenatalDiagnosis, List PrenatalDiagnosis )
moderatePreeclampsiaIn diagnoses =
    List.filter (\diagnosis -> EverySet.member diagnosis diagnoses) moderatePreeclampsiaAllVariants
        |> List.partition (\diagnosis -> not (List.member diagnosis emergencyReferralDiagnoses))


{-| What a visit concludes about Moderate Preeclampsia: diagnosed as a
non-emergency, diagnosed as an emergency referral, and whether the visit's
Next Steps refer her to hospital for it.
-}
type alias ModeratePreeclampsiaVerdict =
    { diagnosed : Bool
    , emergency : Bool
    , referred : Bool
    }


moderatePreeclampsiaReferred : ModeratePreeclampsiaVerdict
moderatePreeclampsiaReferred =
    { diagnosed = True, emergency = False, referred = True }


moderatePreeclampsiaEmergency : ModeratePreeclampsiaVerdict
moderatePreeclampsiaEmergency =
    { diagnosed = False, emergency = True, referred = True }


noModeratePreeclampsia : ModeratePreeclampsiaVerdict
noModeratePreeclampsia =
    { diagnosed = False, emergency = False, referred = False }


{-| A nurse visit on `visitDay` at `ega`, after the given earlier nurse
visits, with the given measurements. The visit's diagnoses are generated and
stored on the encounter, as the device stores them, before the visit's
hospital referral is read.
-}
knownHypertensionVisit : ( Int, Int ) -> List PreviousEncounterData -> PrenatalMeasurements -> ModeratePreeclampsiaVerdict
knownHypertensionVisit ega earlierVisits measurements =
    let
        diagnoses =
            generatePrenatalDiagnosesForNurse (visitAssembled ega earlierVisits EverySet.empty measurements)

        ( nonEmergency, emergency ) =
            moderatePreeclampsiaIn diagnoses

        ( referredNonEmergency, referredEmergency ) =
            visitAssembled ega earlierVisits diagnoses measurements
                |> diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial
                |> moderatePreeclampsiaIn
    in
    { diagnosed = not (List.isEmpty nonEmergency)
    , emergency = not (List.isEmpty emergency)
    , referred = not (List.isEmpty (referredNonEmergency ++ referredEmergency))
    }


{-| An earlier nurse visit, four weeks back, that stored the given diagnosis.
-}
earlierVisitWith : PrenatalDiagnosis -> PreviousEncounterData
earlierVisitWith diagnosis =
    earlierVisit 4 [ diagnosis ] emptyPrenatalMeasurements


{-| The issue's woman: gestational hypertension diagnosed at her first visit,
four weeks back.
-}
earlierGestationalHypertension : List PreviousEncounterData
earlierGestationalHypertension =
    [ earlierVisitWith DiagnosisGestationalHypertensionImmediate ]


{-| Hypertension diagnosed before 20 weeks is chronic.
-}
earlierChronicHypertension : List PreviousEncounterData
earlierChronicHypertension =
    [ earlierVisitWith DiagnosisChronicHypertensionImmediate ]


{-| The four hypertension diagnoses an earlier visit can store.
-}
earlierHypertensionDiagnoses : List PrenatalDiagnosis
earlierHypertensionDiagnoses =
    [ DiagnosisChronicHypertensionAfterRecheck
    , DiagnosisChronicHypertensionImmediate
    , DiagnosisGestationalHypertensionAfterRecheck
    , DiagnosisGestationalHypertensionImmediate
    ]


{-| Visit measurements: the single blood pressure reading (sys, dia), no
recheck, and the other given findings.
-}
readingWith : ( Float, Float ) -> (PrenatalMeasurements -> PrenatalMeasurements) -> PrenatalMeasurements
readingWith ( sys, dia ) withFindings =
    emptyPrenatalMeasurements
        |> withVitals sys dia
        |> withFindings


{-| Edema on the legs in the physical exam, with no severe preeclampsia sign.
-}
withLegsEdema : PrenatalMeasurements -> PrenatalMeasurements
withLegsEdema measurements =
    let
        exam =
            corePhysicalExamValueWith EverySet.empty EverySet.empty
    in
    { measurements | corePhysicalExam = wrapMeasurement { exam | legs = EverySet.singleton EdemaLegs } }


{-| A physical exam with normal hands and legs: no edema, no severe sign.
-}
withNormalExam : PrenatalMeasurements -> PrenatalMeasurements
withNormalExam measurements =
    let
        exam =
            corePhysicalExamValueWith EverySet.empty EverySet.empty
    in
    { measurements
        | corePhysicalExam =
            wrapMeasurement
                { exam
                    | hands = EverySet.singleton NormalHands
                    , legs = EverySet.singleton NormalLegs
                }
    }


{-| Methyldopa twice a day, recommended for hypertension at a visit.
-}
withMethyldopa2 : PrenatalMeasurements -> PrenatalMeasurements
withMethyldopa2 measurements =
    { measurements
        | medicationDistribution =
            wrapMeasurement
                { distributionSigns = EverySet.empty
                , nonAdministrationSigns = EverySet.empty
                , recommendedTreatmentSigns = Just (EverySet.singleton TreatmentMethyldopa2)
                , avoidingGuidanceReason = Nothing
                , reinforceTreatmentSigns = Nothing
                }
    }


{-| A visit at `ega`, after the issue's earlier gestational hypertension,
reading 150/95 with the urine dipstick still pending (`withPending`); the
protein is entered later by `enterResult`.
-}
knownHypertensionLateProtein : ( Int, Int ) -> (PrenatalMeasurements -> PrenatalMeasurements) -> (PrenatalMeasurements -> PrenatalMeasurements) -> LateResult
knownHypertensionLateProtein ega withPending enterResult =
    readingWith ( 150, 95 ) withPending
        |> enterResultLaterAfter earlierGestationalHypertension ega 3 enterResult


{-| What the late protein result changes about Moderate Preeclampsia.
-}
type alias LateProteinVerdict =
    { atVisit : Bool
    , addedAtEntry : Bool
    , emergencyAtEntry : Bool
    , referredInLabResults : Bool
    }


lateProteinVerdict : LateResult -> LateProteinVerdict
lateProteinVerdict result =
    let
        ( visitNonEmergency, visitEmergency ) =
            moderatePreeclampsiaIn result.visitDayDiagnoses

        ( addedNonEmergency, addedEmergency ) =
            addedByLateResult result
                |> EverySet.fromList
                |> moderatePreeclampsiaIn

        ( referredNonEmergency, referredEmergency ) =
            diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseRecurrent result.saved
                |> moderatePreeclampsiaIn
    in
    { atVisit = not (List.isEmpty (visitNonEmergency ++ visitEmergency))
    , addedAtEntry = not (List.isEmpty addedNonEmergency)
    , emergencyAtEntry = not (List.isEmpty addedEmergency)
    , referredInLabResults = not (List.isEmpty (referredNonEmergency ++ referredEmergency))
    }


knownHypertensionModeratePreeclampsiaTest : Test
knownHypertensionModeratePreeclampsiaTest =
    describe "moderate preeclampsia from a borderline reading, once hypertension is known"
        [ knownHypertensionEdemaTest
        , knownHypertensionImmediateProteinTest
        , knownHypertensionLateProteinTest
        , knownHypertensionFrom37WeeksTest
        , knownHypertensionNoProteinNoEdemaTest
        , knownHypertensionNormalReadingTest
        , noEarlierHypertensionTest
        , earlierModeratePreeclampsiaTest
        , knownHypertensionBefore20WeeksTest
        ]


knownHypertensionEdemaTest : Test
knownHypertensionEdemaTest =
    describe "borderline reading with edema, 20 to 36 weeks"
        [ test "A woman diagnosed with hypertension at an earlier nurse visit, now at 20 to 36 weeks, with a borderline reading (systolic 140-159 or diastolic 90-109) and edema on the hands or legs, is diagnosed with Moderate Preeclampsia at that visit, without a recheck, and referred to hospital." <|
            -- The issue's reproduction: 28 weeks, 150/95, edema on the legs.
            \_ ->
                readingWith ( 150, 95 ) withLegsEdema
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal moderatePreeclampsiaReferred
        , test "edema on the hands instead of the legs: Moderate Preeclampsia, referred to hospital" <|
            \_ ->
                readingWith ( 150, 95 ) withHandsEdema
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal moderatePreeclampsiaReferred
        , test "whichever hypertension the earlier visit diagnosed (chronic or gestational, immediate or after the recheck): Moderate Preeclampsia" <|
            \_ ->
                earlierHypertensionDiagnoses
                    |> List.map
                        (\diagnosis ->
                            ( diagnosis
                            , readingWith ( 150, 95 ) withLegsEdema
                                |> knownHypertensionVisit ( 28, 0 ) [ earlierVisitWith diagnosis ]
                            )
                        )
                    |> Expect.equal (List.map (\diagnosis -> ( diagnosis, moderatePreeclampsiaReferred )) earlierHypertensionDiagnoses)
        , test "the borderline edges: 140/80 (systolic only), 120/90 (diastolic only) and 159/109 each give Moderate Preeclampsia with edema" <|
            \_ ->
                [ ( 140, 80 ), ( 120, 90 ), ( 159, 109 ) ]
                    |> List.map
                        (\bloodPressure ->
                            readingWith bloodPressure withLegsEdema
                                |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                        )
                    |> Expect.equal [ moderatePreeclampsiaReferred, moderatePreeclampsiaReferred, moderatePreeclampsiaReferred ]
        , test "the week edges: at exactly 20 weeks 0 days and at 36 weeks 6 days, Moderate Preeclampsia, not as an emergency" <|
            -- Hypertension known before 20 weeks is chronic.
            \_ ->
                [ ( ( 20, 0 ), earlierChronicHypertension ), ( ( 36, 6 ), earlierGestationalHypertension ) ]
                    |> List.map
                        (\( ega, earlierVisits ) ->
                            readingWith ( 150, 95 ) withLegsEdema
                                |> knownHypertensionVisit ega earlierVisits
                        )
                    |> Expect.equal [ moderatePreeclampsiaReferred, moderatePreeclampsiaReferred ]
        , test "hypertension diagnosed two visits back, with a visit since that diagnosed nothing: Moderate Preeclampsia" <|
            \_ ->
                readingWith ( 150, 95 ) withLegsEdema
                    |> knownHypertensionVisit ( 28, 0 )
                        [ earlierVisit 8 [ DiagnosisGestationalHypertensionImmediate ] emptyPrenatalMeasurements
                        , earlierVisit 4 [] emptyPrenatalMeasurements
                        ]
                    |> Expect.equal moderatePreeclampsiaReferred
        , test "guard: a reading of 160/110 or more with edema already gives Moderate Preeclampsia for her" <|
            \_ ->
                readingWith ( 165, 115 ) withLegsEdema
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal moderatePreeclampsiaReferred
        ]


knownHypertensionImmediateProteinTest : Test
knownHypertensionImmediateProteinTest =
    describe "borderline reading with protein read at the visit, 20 to 36 weeks"
        [ test "The same, with urine protein +1 or more as an immediate result instead of edema, also diagnoses Moderate Preeclampsia at that visit." <|
            -- The issue's reproduction: 28 weeks, 150/95, protein read at the
            -- visit, physical exam with no edema.
            \_ ->
                readingWith ( 150, 95 ) (withNormalExam >> withUrineProtein ProteinPlus2)
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal moderatePreeclampsiaReferred
        , test "each protein level from +1 to +4, read at the visit: Moderate Preeclampsia" <|
            \_ ->
                [ ProteinPlus1, ProteinPlus2, ProteinPlus3, ProteinPlus4 ]
                    |> List.map
                        (\protein ->
                            readingWith ( 150, 95 ) (withUrineProtein protein)
                                |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                        )
                    |> Expect.equal (List.repeat 4 moderatePreeclampsiaReferred)
        , test "guard: protein 0 read at the visit, no edema: no Moderate Preeclampsia" <|
            \_ ->
                readingWith ( 150, 95 ) (withNormalExam >> withUrineProtein Protein0)
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal noModeratePreeclampsia
        ]


knownHypertensionLateProteinTest : Test
knownHypertensionLateProteinTest =
    describe "borderline reading with protein entered later through the lab"
        [ test "The same, with the protein result entered later through the lab, diagnoses Moderate Preeclampsia when the result is entered." <|
            \_ ->
                knownHypertensionLateProtein ( 28, 0 ) withUrineDipstickSentToLab (enterProteinInLabResults ProteinPlus1)
                    |> lateProteinVerdict
                    |> (\verdict -> ( verdict.atVisit, verdict.addedAtEntry, verdict.emergencyAtEntry ))
                    |> Expect.equal ( False, True, False )
        , test "the protein entered later: Lab Results' Next Steps refer her to hospital" <|
            \_ ->
                knownHypertensionLateProtein ( 28, 0 ) withUrineDipstickSentToLab (enterProteinInLabResults ProteinPlus1)
                    |> lateProteinVerdict
                    |> .referredInLabResults
                    |> Expect.equal True
        , test "the protein entered later by a lab technician: Moderate Preeclampsia when it is entered" <|
            \_ ->
                knownHypertensionLateProtein ( 28, 0 ) withUrineDipstickSentToLab (enterProteinByLabTech ProteinPlus3)
                    |> lateProteinVerdict
                    |> .addedAtEntry
                    |> Expect.equal True
        , test "a pending dipstick stored with no prerequisites answer at all (Nothing), protein +1 entered later: Moderate Preeclampsia when it is entered" <|
            \_ ->
                knownHypertensionLateProtein ( 28, 0 ) withPendingUrineDipstick (enterUrineProtein ProteinPlus1)
                    |> lateProteinVerdict
                    |> .addedAtEntry
                    |> Expect.equal True
        , test "guard: protein 0 entered later: no Moderate Preeclampsia and no referral for it" <|
            \_ ->
                knownHypertensionLateProtein ( 28, 0 ) withUrineDipstickSentToLab (enterProteinInLabResults Protein0)
                    |> lateProteinVerdict
                    |> Expect.equal { atVisit = False, addedAtEntry = False, emergencyAtEntry = False, referredInLabResults = False }
        ]


knownHypertensionFrom37WeeksTest : Test
knownHypertensionFrom37WeeksTest =
    describe "borderline reading with protein or edema, 37 weeks or more"
        [ test "At 37 weeks or more, the same findings diagnose Moderate Preeclampsia as an emergency referral, as a confirmed reading does today." <|
            \_ ->
                [ readingWith ( 150, 95 ) withLegsEdema
                , readingWith ( 150, 95 ) (withUrineProtein ProteinPlus1)
                ]
                    |> List.map (knownHypertensionVisit ( 38, 0 ) earlierGestationalHypertension)
                    |> Expect.equal [ moderatePreeclampsiaEmergency, moderatePreeclampsiaEmergency ]
        , test "at exactly 37 weeks 0 days, edema: Moderate Preeclampsia as an emergency referral" <|
            \_ ->
                readingWith ( 150, 95 ) withLegsEdema
                    |> knownHypertensionVisit ( 37, 0 ) earlierGestationalHypertension
                    |> Expect.equal moderatePreeclampsiaEmergency
        , test "at 38 weeks, the protein entered later through the lab: Moderate Preeclampsia as an emergency referral when it is entered" <|
            \_ ->
                knownHypertensionLateProtein ( 38, 0 ) withUrineDipstickSentToLab (enterProteinInLabResults ProteinPlus1)
                    |> lateProteinVerdict
                    |> (\verdict -> ( verdict.atVisit, verdict.addedAtEntry, verdict.emergencyAtEntry ))
                    |> Expect.equal ( False, False, True )
        , test "guard: today, a confirmed reading (165/115) with protein at 38 weeks, no earlier hypertension, is an emergency referral" <|
            \_ ->
                readingWith ( 165, 115 ) (withUrineProtein ProteinPlus1)
                    |> knownHypertensionVisit ( 38, 0 ) []
                    |> Expect.equal moderatePreeclampsiaEmergency
        ]


knownHypertensionNoProteinNoEdemaTest : Test
knownHypertensionNoProteinNoEdemaTest =
    describe "borderline reading with neither protein nor edema"
        [ test "A borderline reading with neither protein nor edema diagnoses no Moderate Preeclampsia; her hypertension treatment is updated as today." <|
            -- The earlier visit diagnosed gestational hypertension and
            -- recommended Methyldopa twice a day; 150/95 today raises it.
            \_ ->
                let
                    earlierVisits =
                        [ earlierVisit 4 [ DiagnosisGestationalHypertensionImmediate ] (withMethyldopa2 emptyPrenatalMeasurements) ]

                    measurements =
                        readingWith ( 150, 95 ) (withNormalExam >> withUrineProtein Protein0)
                in
                ( knownHypertensionVisit ( 28, 0 ) earlierVisits measurements
                , updateHypertensionTreatmentWithMedication (visitAssembled ( 28, 0 ) earlierVisits EverySet.empty measurements)
                )
                    |> Expect.equal ( noModeratePreeclampsia, True )
        , test "no physical exam and no urine dipstick recorded: no Moderate Preeclampsia" <|
            \_ ->
                readingWith ( 150, 95 ) identity
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal noModeratePreeclampsia
        , test "the urine dipstick sent to the lab, its protein still pending, no edema: no Moderate Preeclampsia at the visit" <|
            \_ ->
                readingWith ( 150, 95 ) (withNormalExam >> withUrineDipstickSentToLab)
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal noModeratePreeclampsia
        , test "at 38 weeks, neither protein nor edema: no Moderate Preeclampsia, emergency or not" <|
            \_ ->
                readingWith ( 150, 95 ) (withNormalExam >> withUrineProtein Protein0)
                    |> knownHypertensionVisit ( 38, 0 ) earlierGestationalHypertension
                    |> Expect.equal noModeratePreeclampsia
        ]


knownHypertensionNormalReadingTest : Test
knownHypertensionNormalReadingTest =
    describe "normal reading with protein or edema"
        [ test "A normal reading (below 140 / 90) with protein or edema diagnoses no Moderate Preeclampsia." <|
            \_ ->
                [ readingWith ( 139, 89 ) withLegsEdema
                , readingWith ( 139, 89 ) (withUrineProtein ProteinPlus1)
                , readingWith ( 120, 80 ) (withHandsEdema >> withUrineProtein ProteinPlus4)
                ]
                    |> List.map (knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension)
                    |> Expect.equal (List.repeat 3 noModeratePreeclampsia)
        , test "a normal reading with protein entered later through the lab: no Moderate Preeclampsia when it is entered" <|
            \_ ->
                readingWith ( 130, 85 ) withUrineDipstickSentToLab
                    |> enterResultLaterAfter earlierGestationalHypertension ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus2)
                    |> lateProteinVerdict
                    |> Expect.equal { atVisit = False, addedAtEntry = False, emergencyAtEntry = False, referredInLabResults = False }
        , test "at 38 weeks, a normal reading with edema: no Moderate Preeclampsia, emergency or not" <|
            \_ ->
                readingWith ( 139, 89 ) withLegsEdema
                    |> knownHypertensionVisit ( 38, 0 ) earlierGestationalHypertension
                    |> Expect.equal noModeratePreeclampsia
        ]


noEarlierHypertensionTest : Test
noEarlierHypertensionTest =
    let
        borderlineWithFindings =
            [ readingWith ( 150, 95 ) withLegsEdema
            , readingWith ( 150, 95 ) (withUrineProtein ProteinPlus1)
            ]
    in
    describe "no earlier hypertension diagnosis"
        [ test "A woman with no earlier hypertension diagnosis is unchanged: a borderline reading still needs the two-hour recheck before Moderate Preeclampsia can be diagnosed." <|
            -- Her first visit: no earlier visits at all.
            \_ ->
                borderlineWithFindings
                    |> List.map (knownHypertensionVisit ( 28, 0 ) [])
                    |> Expect.equal [ noModeratePreeclampsia, noModeratePreeclampsia ]
        , test "a later visit, after an earlier visit that diagnosed nothing: a borderline reading with edema or protein gives no Moderate Preeclampsia before the recheck" <|
            \_ ->
                borderlineWithFindings
                    |> List.map (knownHypertensionVisit ( 28, 0 ) [ earlierVisit 4 [] emptyPrenatalMeasurements ])
                    |> Expect.equal [ noModeratePreeclampsia, noModeratePreeclampsia ]
        , test "a later visit, after an earlier visit that diagnosed only a high risk of preeclampsia: no Moderate Preeclampsia before the recheck" <|
            \_ ->
                borderlineWithFindings
                    |> List.map (knownHypertensionVisit ( 28, 0 ) [ earlierVisitWith DiagnosisHighRiskOfPreeclampsiaInitialPhase ])
                    |> Expect.equal [ noModeratePreeclampsia, noModeratePreeclampsia ]
        , test "at 38 weeks, her first visit: a borderline reading with edema or protein gives no emergency Moderate Preeclampsia before the recheck" <|
            \_ ->
                borderlineWithFindings
                    |> List.map (knownHypertensionVisit ( 38, 0 ) [])
                    |> Expect.equal [ noModeratePreeclampsia, noModeratePreeclampsia ]
        , test "guard: her first visit, the recheck reads borderline again, with edema or protein: Moderate Preeclampsia" <|
            \_ ->
                [ emptyPrenatalMeasurements |> withBloodPressures ( 150, 95 ) (Just ( 150, 95 )) |> withLegsEdema
                , emptyPrenatalMeasurements |> withBloodPressures ( 150, 95 ) (Just ( 150, 95 )) |> withUrineProtein ProteinPlus1
                ]
                    |> List.map (knownHypertensionVisit ( 28, 0 ) [] >> .diagnosed)
                    |> Expect.equal [ True, True ]
        ]


earlierModeratePreeclampsiaTest : Test
earlierModeratePreeclampsiaTest =
    let
        diagnosedOrEmergency verdict =
            ( verdict.diagnosed, verdict.emergency )
    in
    describe "Moderate Preeclampsia diagnosed at an earlier visit"
        [ test "A woman diagnosed with Moderate Preeclampsia at an earlier visit is not diagnosed with it again." <|
            -- Each of the four variants an earlier visit can store, then a
            -- borderline reading with edema at 28 weeks.
            \_ ->
                moderatePreeclampsiaAllVariants
                    |> List.map
                        (\diagnosis ->
                            readingWith ( 150, 95 ) withLegsEdema
                                |> knownHypertensionVisit ( 28, 0 ) [ earlierVisitWith diagnosis ]
                                |> diagnosedOrEmergency
                        )
                    |> Expect.equal (List.repeat 4 ( False, False ))
        , test "hypertension at one earlier visit and Moderate Preeclampsia at a later one, then a borderline reading with protein: not diagnosed again" <|
            \_ ->
                readingWith ( 150, 95 ) (withUrineProtein ProteinPlus1)
                    |> knownHypertensionVisit ( 28, 0 )
                        [ earlierVisit 8 [ DiagnosisGestationalHypertensionImmediate ] emptyPrenatalMeasurements
                        , earlierVisit 4 [ DiagnosisModeratePreeclampsiaInitialPhase ] emptyPrenatalMeasurements
                        ]
                    |> diagnosedOrEmergency
                    |> Expect.equal ( False, False )
        , test "at 38 weeks, after Moderate Preeclampsia at an earlier visit, a borderline reading with edema: not diagnosed again as an emergency" <|
            \_ ->
                readingWith ( 150, 95 ) withLegsEdema
                    |> knownHypertensionVisit ( 38, 0 ) [ earlierVisitWith DiagnosisModeratePreeclampsiaInitialPhase ]
                    |> diagnosedOrEmergency
                    |> Expect.equal ( False, False )
        , test "guard: after Moderate Preeclampsia at an earlier visit, a reading of 165/115 with protein: not diagnosed again" <|
            \_ ->
                readingWith ( 165, 115 ) (withUrineProtein ProteinPlus1)
                    |> knownHypertensionVisit ( 28, 0 ) [ earlierVisitWith DiagnosisModeratePreeclampsiaInitialPhase ]
                    |> diagnosedOrEmergency
                    |> Expect.equal ( False, False )
        ]


knownHypertensionBefore20WeeksTest : Test
knownHypertensionBefore20WeeksTest =
    describe "before 20 weeks"
        [ test "Before 20 weeks, no Moderate Preeclampsia is diagnosed, as today." <|
            -- Hypertension known before 20 weeks is chronic.
            \_ ->
                [ readingWith ( 150, 95 ) withLegsEdema
                , readingWith ( 150, 95 ) (withUrineProtein ProteinPlus1)
                ]
                    |> List.map (knownHypertensionVisit ( 16, 0 ) earlierChronicHypertension)
                    |> Expect.equal [ noModeratePreeclampsia, noModeratePreeclampsia ]
        , test "at 19 weeks 6 days, a borderline reading with edema: no Moderate Preeclampsia" <|
            \_ ->
                readingWith ( 150, 95 ) withLegsEdema
                    |> knownHypertensionVisit ( 19, 6 ) earlierChronicHypertension
                    |> Expect.equal noModeratePreeclampsia
        , test "at 16 weeks, the protein entered later through the lab: no Moderate Preeclampsia when it is entered" <|
            \_ ->
                readingWith ( 150, 95 ) withUrineDipstickSentToLab
                    |> enterResultLaterAfter earlierChronicHypertension ( 16, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> lateProteinVerdict
                    |> Expect.equal { atVisit = False, addedAtEntry = False, emergencyAtEntry = False, referredInLabResults = False }
        , test "guard: at 16 weeks, a reading of 165/115 with protein: no Moderate Preeclampsia" <|
            \_ ->
                readingWith ( 165, 115 ) (withUrineProtein ProteinPlus1)
                    |> knownHypertensionVisit ( 16, 0 ) earlierChronicHypertension
                    |> Expect.equal noModeratePreeclampsia
        ]


{-| The first reading (sys, dia) with a recorded recheck (sys, dia). An older app could
schedule a recheck for a woman with known hypertension.
-}
withReadingAndRecheck : ( Float, Float ) -> ( Float, Float ) -> PrenatalMeasurements -> PrenatalMeasurements
withReadingAndRecheck ( sys, dia ) ( sysRepeated, diaRepeated ) measurements =
    let
        value =
            TestFixtures.vitalsValueWith sys dia
    in
    { measurements | vitals = wrapMeasurement { value | sysRepeated = Just sysRepeated, diaRepeated = Just diaRepeated } }


knownHypertensionRecordedRecheckTest : Test
knownHypertensionRecordedRecheckTest =
    describe "known hypertension, a recheck recorded at a normal reading"
        [ test "edema at the visit: no Moderate Preeclampsia, the normal recheck decides" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withReadingAndRecheck ( 150, 95 ) ( 125, 80 )
                    |> withLegsEdema
                    |> knownHypertensionVisit ( 28, 0 ) earlierGestationalHypertension
                    |> Expect.equal noModeratePreeclampsia
        , test "protein entered later through the lab: no Moderate Preeclampsia when it is entered" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withReadingAndRecheck ( 150, 95 ) ( 125, 80 )
                    |> withUrineDipstickSentToLab
                    |> enterResultLaterAfter earlierGestationalHypertension ( 28, 0 ) 3 (enterProteinInLabResults ProteinPlus1)
                    |> lateProteinVerdict
                    |> .addedAtEntry
                    |> Expect.equal False
        ]



-- DIABETES REPORTED FROM LAB HISTORY: HIGH RISK OF PREECLAMPSIA
--
-- The scenario: a nurse visit (the "first visit") sends a fasting blood sugar
-- test to the lab. At a later nurse visit, the nurse enters the result from
-- Case Management lab history. The result is saved on the first visit's own
-- test, naming the later visit as its origin. Reassessing the first visit
-- finds diabetes (gestational diabetes after 20 weeks), and the app records
-- it on the later visit as a REPORTED diagnosis: the later visit's
-- `pastDiagnoses`. The first visit's stored diagnoses stay as they were on
-- its visit day.
--
-- The later visit (the "reporting visit") behaves as today: the reported
-- diabetes refers the woman to hospital there
-- (`diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial`),
-- and the report gives no preeclampsia risk diagnosis there. Once the
-- reporting visit ends, the NEXT nurse visit sees it as an earlier encounter
-- whose `pastDiagnoses` carries the reported diabetes; from 12 weeks, that
-- next visit diagnoses high risk of preeclampsia and offers Aspirin.
--
-- Medication Distribution at a nurse visit is the visit's own Next Steps:
-- `resolveRequiredMedicationsSet English _ PrenatalEncounterPhaseInitial` on
-- the visit carrying the diagnoses it was assessed with.
--
-- Every visit of a scenario shares one LMP; each visit's pregnancy week is
-- carried by its start date, so the week travels with the data the function
-- reads. Weeks are written as (weeks, days) of EGA at the visit's start.
--
-- Oracle: issue #2542, "Expected behaviour". A test named after a criterion
-- carries the criterion's words; the others are boundary cases around it.
-- "Diagnoses high risk of preeclampsia" accepts either high risk variant:
-- the issue names the risk, not a variant.


{-| The LMP shared by every visit of a reported-diabetes scenario.
-}
reportedDiabetesLmp : NominalDate
reportedDiabetesLmp =
    Date.fromCalendarDate 2020 Time.Jan 6


{-| The day the pregnancy is at the given EGA (weeks, days).
-}
dayAtEga : ( Int, Int ) -> NominalDate
dayAtEga ( weeks, days ) =
    Date.add Date.Days (weeks * 7 + days) reportedDiabetesLmp


{-| An earlier nurse visit at the given EGA, with its stored diagnoses, the
diagnoses reported to it, and its measurements.
-}
earlierNurseVisitAt : ( Int, Int ) -> List PrenatalDiagnosis -> List PrenatalDiagnosis -> PrenatalMeasurements -> PreviousEncounterData
earlierNurseVisitAt ega diagnoses reported measurements =
    { startDate = dayAtEga ega
    , diagnoses = EverySet.fromList diagnoses
    , pastDiagnoses = EverySet.fromList reported
    , measurements = measurements
    }


{-| The visit that sent the fasting blood sugar test to the lab, at the given
EGA, with nothing diagnosed on its visit day. Its test now holds a diabetic
result (130, above 126), entered from the later visit's lab history.
-}
bloodSugarSentAt : ( Int, Int ) -> PreviousEncounterData
bloodSugarSentAt ega =
    emptyPrenatalMeasurements
        |> withBloodSugarFromLabHistory ega 130
        |> earlierNurseVisitAt ega [] []


{-| A fasting blood sugar test sent to the lab at a visit at the given EGA,
with the given result entered from a later visit's lab history.
-}
withBloodSugarFromLabHistory : ( Int, Int ) -> Float -> PrenatalMeasurements -> PrenatalMeasurements
withBloodSugarFromLabHistory ega count measurements =
    { measurements
        | randomBloodSugarTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = Just (EverySet.singleton PrerequisiteFastFor12h)
                , sugarCount = Just count
                , originatingEncounter = Just (toEntityUuid "later-visit")
                }
    }


{-| The nurse visit under assessment, at the given EGA, after the given
earlier visits, with the given diagnoses reported to it, and its own
measurements. Nothing is stored on it yet.
-}
nurseVisitAt : ( Int, Int ) -> List PreviousEncounterData -> List PrenatalDiagnosis -> PrenatalMeasurements -> AssembledData
nurseVisitAt ega earlierVisits reported measurements =
    let
        base =
            testAssembled measurements

        encounter =
            base.encounter
    in
    { base
        | encounter =
            { encounter
                | startDate = dayAtEga ega
                , diagnoses = EverySet.empty
                , pastDiagnoses = EverySet.fromList reported
            }
        , globalLmpDate = Just reportedDiabetesLmp
        , nursePreviousEncountersData = earlierVisits
    }


{-| A nurse visit with no activity recorded beyond the one being saved.
-}
nurseVisitWithReported : ( Int, Int ) -> List PreviousEncounterData -> List PrenatalDiagnosis -> AssembledData
nurseVisitWithReported ega earlierVisits reported =
    nurseVisitAt ega earlierVisits reported emptyPrenatalMeasurements


{-| A visit assessed, and the assessment stored on it: (diagnoses, the visit
carrying them).
-}
assessedVisit : AssembledData -> ( EverySet PrenatalDiagnosis, AssembledData )
assessedVisit assembled =
    let
        diagnoses =
            generatePrenatalDiagnosesForNurse assembled

        encounter =
            assembled.encounter
    in
    ( diagnoses, { assembled | encounter = { encounter | diagnoses = diagnoses } } )


{-| (high risk of preeclampsia diagnosed, Aspirin offered by the visit's own
Medication Distribution).
-}
highRiskAndAspirinAtVisit : AssembledData -> ( Bool, Bool )
highRiskAndAspirinAtVisit assembled =
    let
        ( diagnoses, stored ) =
            assessedVisit assembled
    in
    ( highRiskOfPreeclampsiaIn diagnoses, aspirinOffered PrenatalEncounterPhaseInitial stored )


{-| (any preeclampsia risk diagnosed, Aspirin offered by the visit's own
Medication Distribution).
-}
anyRiskAndAspirinAtVisit : AssembledData -> ( Bool, Bool )
anyRiskAndAspirinAtVisit assembled =
    let
        ( diagnoses, stored ) =
            assessedVisit assembled
    in
    ( preeclampsiaRiskIn diagnoses, aspirinOffered PrenatalEncounterPhaseInitial stored )


highRiskDiagnosedAt : AssembledData -> Bool
highRiskDiagnosedAt =
    generatePrenatalDiagnosesForNurse >> highRiskOfPreeclampsiaIn


{-| The diagnoses lab history can report from a blood sugar result: diabetes
up to 20 weeks at the first visit, gestational diabetes after.
-}
reportedDiabetes : PrenatalDiagnosis
reportedDiabetes =
    DiagnosisDiabetesRecurrentPhase


reportedGestationalDiabetes : PrenatalDiagnosis
reportedGestationalDiabetes =
    DiagnosisGestationalDiabetesRecurrentPhase


{-| The other diagnoses lab history reports, which bring a hospital referral
but are no preeclampsia risk sign.
-}
reportedNonRiskDiagnoses : List PrenatalDiagnosis
reportedNonRiskDiagnoses =
    [ DiagnosisHepatitisBRecurrentPhase
    , DiagnosisNeurosyphilisRecurrentPhase
    , DiagnosisRhesusNegativeRecurrentPhase
    , DiagnosisSyphilisRecurrentPhase
    , DiagnosisSyphilisWithComplicationsRecurrentPhase
    ]


{-| Preeclampsia of any kind, and eclampsia.
-}
preeclampsiaOrEclampsiaDiagnoses : List PrenatalDiagnosis
preeclampsiaOrEclampsiaDiagnoses =
    DiagnosisEclampsia :: allPreeclampsiaDiagnoses


{-| Every diabetes diagnosis the app knows.
-}
allDiabetesDiagnoses : List PrenatalDiagnosis
allDiabetesDiagnoses =
    [ DiagnosisDiabetesInitialPhase
    , DiagnosisDiabetesRecurrentPhase
    , DiagnosisGestationalDiabetesInitialPhase
    , DiagnosisGestationalDiabetesRecurrentPhase
    ]


{-| What the reporting visit shows, as today: (the visit's Next Steps refer
the woman to hospital for diabetes, any preeclampsia risk diagnosed, Aspirin
offered by the visit's own Medication Distribution).
-}
reportingVisitOutcome : AssembledData -> ( Bool, Bool, Bool )
reportingVisitOutcome assembled =
    let
        ( diagnoses, stored ) =
            assessedVisit assembled

        referredForDiabetes =
            diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial stored
                |> EverySet.toList
                |> List.any (\diagnosis -> List.member diagnosis allDiabetesDiagnoses)
    in
    ( referredForDiabetes, preeclampsiaRiskIn diagnoses, aspirinOffered PrenatalEncounterPhaseInitial stored )


{-| The reporting visit as today: referred to hospital for diabetes, no
preeclampsia risk, no Aspirin.
-}
asToday : ( Bool, Bool, Bool )
asToday =
    ( True, False, False )


{-| The visits before the next one: the visit at `sentAt` that sent the blood
sugar test, and the reporting visit at `reportedAt`, which ended with the given
diagnoses stored and the given diabetes reported to it.
-}
sentAndReported : ( Int, Int ) -> ( Int, Int ) -> List PrenatalDiagnosis -> PrenatalDiagnosis -> List PreviousEncounterData
sentAndReported sentAt reportedAt storedAtReporting reported =
    [ bloodSugarSentAt sentAt
    , earlierNurseVisitAt reportedAt storedAtReporting [ reported ] emptyPrenatalMeasurements
    ]


reportedDiabetesPreeclampsiaRiskTest : Test
reportedDiabetesPreeclampsiaRiskTest =
    describe "diabetes reported from lab history: high risk of preeclampsia"
        [ reportedDiabetesAtNextVisitTest
        , reportingVisitAsTodayTest
        , reportedGestationalDiabetesTest
        , reportedDiabetesNextVisitBefore12WeeksTest
        , reportedDiabetesRiskOnceTest
        , reportedDiabetesAfterPreeclampsiaTest
        , reportedNonDiabetesTest
        , diabetesOnOwnLabResultsTest
        , noDiabetesNoRiskTest
        ]


reportedDiabetesAtNextVisitTest : Test
reportedDiabetesAtNextVisitTest =
    describe "at the next visit after the one diabetes was reported to"
        [ test "After a diabetes result is entered from lab history at a later nurse visit, the next nurse visit (12 weeks or later) diagnoses high risk of preeclampsia, and Medication Distribution offers Aspirin." <|
            -- Blood sugar sent at 14 weeks; the result (130) is entered from
            -- lab history at the visit at 18 weeks, which gets diabetes
            -- reported and ends with nothing diagnosed. Next visit at 22
            -- weeks.
            \_ ->
                nurseVisitWithReported ( 22, 0 ) (sentAndReported ( 14, 0 ) ( 18, 0 ) [] reportedDiabetes) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "diabetes reported to a visit at 10 weeks, next visit at 12 weeks 0 days: high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 12, 0 ) (sentAndReported ( 6, 0 ) ( 10, 0 ) [] reportedDiabetes) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "diabetes reported to a visit at 18 weeks, next visit at 30 weeks: high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 30, 0 ) (sentAndReported ( 14, 0 ) ( 18, 0 ) [] reportedDiabetes) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "the reporting visit ended with another diagnosis stored (rhesus negative): next visit has high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 22, 0 ) (sentAndReported ( 14, 0 ) ( 18, 0 ) [ DiagnosisRhesusNegativeInitialPhase ] reportedDiabetes) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "diabetes reported together with rhesus negative: next visit has high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 22, 0 )
                    [ bloodSugarSentAt ( 14, 0 )
                    , earlierNurseVisitAt ( 18, 0 ) [] [ DiagnosisRhesusNegativeRecurrentPhase, reportedDiabetes ] emptyPrenatalMeasurements
                    ]
                    []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "the next visit records something unrelated (a normal blood pressure): still high risk and Aspirin" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 115 75
                    |> nurseVisitAt ( 22, 0 ) (sentAndReported ( 14, 0 ) ( 18, 0 ) [] reportedDiabetes) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "two visits after the report, the one between them before 12 weeks: the latest visit has high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 26, 0 )
                    (sentAndReported ( 8, 0 ) ( 10, 0 ) [] reportedDiabetes
                        ++ [ earlierNurseVisitAt ( 11, 0 ) [] [] emptyPrenatalMeasurements ]
                    )
                    []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "only one high risk diagnosis at the next visit, never both variants" <|
            \_ ->
                nurseVisitWithReported ( 22, 0 ) (sentAndReported ( 14, 0 ) ( 18, 0 ) [] reportedDiabetes) []
                    |> generatePrenatalDiagnosesForNurse
                    |> presentOf highRiskOfPreeclampsiaVariants
                    |> List.length
                    |> Expect.equal 1
        ]


reportingVisitAsTodayTest : Test
reportingVisitAsTodayTest =
    describe "at the visit the result was entered at"
        [ test "The visit where the result was entered behaves as today: it refers the woman to hospital for diabetes, and the reported result gives no preeclampsia risk diagnosis there." <|
            -- Blood sugar sent at 14 weeks; the result (130) is entered from
            -- lab history at the visit at 18 weeks, which gets diabetes
            -- reported. Another activity is then saved at 18 weeks.
            \_ ->
                nurseVisitWithReported ( 18, 0 ) [ bloodSugarSentAt ( 14, 0 ) ] [ reportedDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        , test "reporting visit at exactly 12 weeks 0 days, test sent at 8 weeks: as today" <|
            \_ ->
                nurseVisitWithReported ( 12, 0 ) [ bloodSugarSentAt ( 8, 0 ) ] [ reportedDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        , test "reporting visit at 11 weeks 6 days, test sent at 6 weeks: as today" <|
            \_ ->
                nurseVisitWithReported ( 11, 6 ) [ bloodSugarSentAt ( 6, 0 ) ] [ reportedDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        , test "reporting visit at 30 weeks, diabetes from a test sent at 16 weeks: as today" <|
            \_ ->
                nurseVisitWithReported ( 30, 0 ) [ bloodSugarSentAt ( 16, 0 ) ] [ reportedDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        , test "reporting visit records something unrelated (a normal blood pressure): as today" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withVitals 115 75
                    |> nurseVisitAt ( 18, 0 ) [ bloodSugarSentAt ( 14, 0 ) ] [ reportedDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        , test "diabetes reported together with rhesus negative: as today" <|
            \_ ->
                nurseVisitWithReported ( 18, 0 ) [ bloodSugarSentAt ( 14, 0 ) ] [ DiagnosisRhesusNegativeRecurrentPhase, reportedDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        ]


reportedGestationalDiabetesTest : Test
reportedGestationalDiabetesTest =
    describe "gestational diabetes reported from lab history"
        [ test "The same holds for a gestational diabetes result." <|
            -- Blood sugar sent at 24 weeks (gestational diabetes after 20
            -- weeks); the result is entered from lab history at the visit at
            -- 28 weeks. That visit behaves as today; the next visit, at 32
            -- weeks, diagnoses high risk and offers Aspirin.
            \_ ->
                ( nurseVisitWithReported ( 28, 0 ) [ bloodSugarSentAt ( 24, 0 ) ] [ reportedGestationalDiabetes ]
                    |> reportingVisitOutcome
                , nurseVisitWithReported ( 32, 0 ) (sentAndReported ( 24, 0 ) ( 28, 0 ) [] reportedGestationalDiabetes) []
                    |> highRiskAndAspirinAtVisit
                )
                    |> Expect.equal ( asToday, ( True, True ) )
        , test "gestational diabetes reported at 34 weeks, next visit at 38 weeks: high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 38, 0 ) (sentAndReported ( 30, 0 ) ( 34, 0 ) [] reportedGestationalDiabetes) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "gestational diabetes reported at 38 weeks: that visit as today" <|
            \_ ->
                nurseVisitWithReported ( 38, 0 ) [ bloodSugarSentAt ( 34, 0 ) ] [ reportedGestationalDiabetes ]
                    |> reportingVisitOutcome
                    |> Expect.equal asToday
        ]


reportedDiabetesNextVisitBefore12WeeksTest : Test
reportedDiabetesNextVisitBefore12WeeksTest =
    describe "next visit before week 12"
        [ test "At a next visit before 12 weeks, the reported diabetes gives no preeclampsia risk diagnosis." <|
            -- Blood sugar sent at 4 weeks; diabetes reported to the visit at
            -- 8 weeks. Next visit at 11 weeks 6 days.
            \_ ->
                nurseVisitWithReported ( 11, 6 ) (sentAndReported ( 4, 0 ) ( 8, 0 ) [] reportedDiabetes) []
                    |> anyRiskAndAspirinAtVisit
                    |> Expect.equal ( False, False )
        , test "next visit at 11 weeks 6 days, the diabetes reported to a visit at 11 weeks 0 days: no preeclampsia risk, no Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 11, 6 ) (sentAndReported ( 6, 0 ) ( 11, 0 ) [] reportedDiabetes) []
                    |> anyRiskAndAspirinAtVisit
                    |> Expect.equal ( False, False )
        ]


reportedDiabetesRiskOnceTest : Test
reportedDiabetesRiskOnceTest =
    let
        -- The visit at 14 weeks sent the blood sugar test and diagnosed
        -- the given diagnoses; diabetes was reported to the visit at 18
        -- weeks, which ended with the given diagnoses stored.
        visitsBefore atSending atReporting =
            [ earlierNurseVisitAt ( 14, 0 ) atSending [] (withBloodSugarFromLabHistory ( 14, 0 ) 130 emptyPrenatalMeasurements)
            , earlierNurseVisitAt ( 18, 0 ) atReporting [ reportedDiabetes ] emptyPrenatalMeasurements
            ]
    in
    describe "high risk of preeclampsia is diagnosed once"
        [ test "Once high risk of preeclampsia was diagnosed at an earlier visit, it is not diagnosed again." <|
            -- The next visit at 22 weeks, with the risk (either variant)
            -- already diagnosed at the visit that sent the test, or at the
            -- reporting visit from another sign; and a visit at 26 weeks
            -- after the next visit at 22 weeks diagnosed the risk from the
            -- report.
            \_ ->
                [ nurseVisitWithReported ( 22, 0 ) (visitsBefore [ DiagnosisHighRiskOfPreeclampsiaInitialPhase ] []) []
                , nurseVisitWithReported ( 22, 0 ) (visitsBefore [ DiagnosisHighRiskOfPreeclampsiaRecurrentPhase ] []) []
                , nurseVisitWithReported ( 22, 0 ) (visitsBefore [] [ DiagnosisHighRiskOfPreeclampsiaInitialPhase ]) []
                , nurseVisitWithReported ( 22, 0 ) (visitsBefore [] [ DiagnosisHighRiskOfPreeclampsiaRecurrentPhase ]) []
                , nurseVisitWithReported ( 26, 0 )
                    (visitsBefore [] [] ++ [ earlierNurseVisitAt ( 22, 0 ) [ DiagnosisHighRiskOfPreeclampsiaInitialPhase ] [] emptyPrenatalMeasurements ])
                    []
                , nurseVisitWithReported ( 26, 0 )
                    (visitsBefore [] [] ++ [ earlierNurseVisitAt ( 22, 0 ) [ DiagnosisHighRiskOfPreeclampsiaRecurrentPhase ] [] emptyPrenatalMeasurements ])
                    []
                ]
                    |> List.map highRiskDiagnosedAt
                    |> Expect.equal (List.repeat 6 False)
        , test "high risk diagnosed at the visit that sent the test: the next visit does not offer Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 22, 0 ) (visitsBefore [ DiagnosisHighRiskOfPreeclampsiaInitialPhase ] []) []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( False, False )
        ]


reportedDiabetesAfterPreeclampsiaTest : Test
reportedDiabetesAfterPreeclampsiaTest =
    let
        -- The names of the earlier diagnoses after which the next visit
        -- still diagnosed high risk.
        riskStillAfter visitsWith =
            List.filter
                (\diagnosis ->
                    nurseVisitWithReported ( 22, 0 ) (visitsWith diagnosis) []
                        |> highRiskDiagnosedAt
                )
                preeclampsiaOrEclampsiaDiagnoses
    in
    describe "preeclampsia or eclampsia diagnosed earlier"
        [ test "If preeclampsia of any kind, or eclampsia, was diagnosed at an earlier visit, high risk of preeclampsia is not diagnosed." <|
            -- Each of the eight preeclampsia diagnoses and eclampsia, at the
            -- visit at 14 weeks that sent the blood sugar test; diabetes
            -- reported to the visit at 18 weeks; next visit at 22 weeks.
            \_ ->
                riskStillAfter
                    (\diagnosis ->
                        [ earlierNurseVisitAt ( 14, 0 ) [ diagnosis ] [] (withBloodSugarFromLabHistory ( 14, 0 ) 130 emptyPrenatalMeasurements)
                        , earlierNurseVisitAt ( 18, 0 ) [] [ reportedDiabetes ] emptyPrenatalMeasurements
                        ]
                    )
                    |> Expect.equal []
        , test "preeclampsia or eclampsia at the visit diabetes was reported to: the next visit diagnoses no high risk" <|
            \_ ->
                riskStillAfter (\diagnosis -> sentAndReported ( 14, 0 ) ( 18, 0 ) [ diagnosis ] reportedDiabetes)
                    |> Expect.equal []
        , test "preeclampsia or eclampsia at a visit before the one that sent the test: the next visit diagnoses no high risk" <|
            \_ ->
                riskStillAfter
                    (\diagnosis ->
                        earlierNurseVisitAt ( 12, 0 ) [ diagnosis ] [] emptyPrenatalMeasurements
                            :: sentAndReported ( 14, 0 ) ( 18, 0 ) [] reportedDiabetes
                    )
                    |> Expect.equal []
        ]


reportedNonDiabetesTest : Test
reportedNonDiabetesTest =
    describe "other diagnoses reported from lab history"
        [ test "A hepatitis B, syphilis or rhesus negative result reported from lab history gives no preeclampsia risk diagnosis." <|
            -- Each reported to the visit at 18 weeks, from a test sent at 14
            -- weeks. The list names the reported diagnoses that brought a
            -- risk.
            \_ ->
                reportedNonRiskDiagnoses
                    |> List.filter
                        (\diagnosis ->
                            nurseVisitWithReported ( 18, 0 ) [ earlierNurseVisitAt ( 14, 0 ) [] [] emptyPrenatalMeasurements ] [ diagnosis ]
                                |> generatePrenatalDiagnosesForNurse
                                |> preeclampsiaRiskIn
                        )
                    |> Expect.equal []
        , test "the same reports, seen by the next visit: no preeclampsia risk" <|
            \_ ->
                reportedNonRiskDiagnoses
                    |> List.filter
                        (\diagnosis ->
                            nurseVisitWithReported ( 22, 0 )
                                [ earlierNurseVisitAt ( 14, 0 ) [] [] emptyPrenatalMeasurements
                                , earlierNurseVisitAt ( 18, 0 ) [] [ diagnosis ] emptyPrenatalMeasurements
                                ]
                                []
                                |> generatePrenatalDiagnosesForNurse
                                |> preeclampsiaRiskIn
                        )
                    |> Expect.equal []
        , test "a non-diabetic blood sugar (90) entered from lab history, nothing reported: no preeclampsia risk at the later visit" <|
            \_ ->
                nurseVisitWithReported ( 18, 0 )
                    [ earlierNurseVisitAt ( 14, 0 ) [] [] (withBloodSugarFromLabHistory ( 14, 0 ) 90 emptyPrenatalMeasurements) ]
                    []
                    |> anyRiskAndAspirinAtVisit
                    |> Expect.equal ( False, False )
        ]


diabetesOnOwnLabResultsTest : Test
diabetesOnOwnLabResultsTest =
    describe "diabetes entered on the visit's own Lab Results page"
        [ test "Diabetes entered on the first visit's own Lab Results page still diagnoses high risk of preeclampsia at that visit, as today." <|
            -- Blood sugar sent at 14 weeks (diabetes) and at 28 weeks
            -- (gestational diabetes); the result, 130, is entered on that
            -- visit's own Lab Results page. Lab Results' Next Steps offer
            -- Aspirin.
            \_ ->
                [ bloodSugarResultLaterAt ( 14, 0 ) 130 emptyPrenatalMeasurements
                , bloodSugarResultLaterAt ( 28, 0 ) 130 emptyPrenatalMeasurements
                ]
                    |> List.map (\result -> ( highRiskOfPreeclampsiaIn result.afterEntry, aspirinAfterRecheckOrResult result ))
                    |> Expect.equal (List.repeat 2 ( True, True ))
        , test "own Lab Results at exactly 12 weeks 0 days: high risk and Aspirin in Lab Results' Next Steps" <|
            \_ ->
                bloodSugarResultLaterAt ( 12, 0 ) 130 emptyPrenatalMeasurements
                    |> (\result -> ( highRiskOfPreeclampsiaIn result.afterEntry, aspirinAfterRecheckOrResult result ))
                    |> Expect.equal ( True, True )
        ]


noDiabetesNoRiskTest : Test
noDiabetesNoRiskTest =
    describe "no diabetes anywhere"
        [ test "A visit with no diabetes diagnosed, reported, or in the medical history, and no other risk sign, gets no high risk of preeclampsia." <|
            -- A first visit at 18 weeks; and a visit at 22 weeks after a
            -- visit at 14 weeks whose blood sugar result (90) is normal and
            -- a visit at 18 weeks with nothing diagnosed or reported.
            \_ ->
                [ nurseVisitWithReported ( 18, 0 ) [] []
                , nurseVisitWithReported ( 22, 0 )
                    [ earlierNurseVisitAt ( 14, 0 ) [] [] (withBloodSugarFromLabHistory ( 14, 0 ) 90 emptyPrenatalMeasurements)
                    , earlierNurseVisitAt ( 18, 0 ) [] [] emptyPrenatalMeasurements
                    ]
                    []
                ]
                    |> List.map highRiskAndAspirinAtVisit
                    |> Expect.equal (List.repeat 2 ( False, False ))
        , test "guard: diabetes in the medical history gives high risk and Aspirin" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withMedicalHistorySign Diabetes
                    |> nurseVisitAt ( 18, 0 ) [] []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "guard: diabetes diagnosed at an earlier visit gives high risk and Aspirin" <|
            \_ ->
                nurseVisitWithReported ( 22, 0 )
                    [ earlierNurseVisitAt ( 18, 0 ) [ DiagnosisDiabetesRecurrentPhase ] [] emptyPrenatalMeasurements ]
                    []
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        ]



-- DIABETES FOUND FROM LAB HISTORY: KNOWN AT LATER VISITS
--
-- The scenario: a nurse visit (the "first visit") sends a fasting blood sugar
-- test to the lab. At a later nurse visit (the "reporting visit"), the nurse
-- enters a diabetic result for it from Case Management lab history. The app
-- records diabetes (gestational diabetes when the first visit was after 20
-- weeks) on the reporting visit as a REPORTED diagnosis, its `pastDiagnoses`,
-- and refers her to hospital there. The first visit's stored diagnoses stay as
-- they were on its visit day. This is the stored shape built by
-- `sentAndReported` above.
--
-- At a nurse visit after the reporting visit, the diabetes is already known:
--   * a diabetic blood sugar there, read at the visit or entered on that
--     visit's own Lab Results page, diagnoses no diabetes of either kind and
--     brings no hospital referral for diabetes
--     (`diagnosesCausingHospitalReferralByPhase`, initial phase for the visit's
--     Next Steps, recurrent phase for Lab Results' Next Steps);
--   * the NCD services question in Specialty Care (offered at the postpartum
--     nurse visit), the postpartum referral to NCD services and the progress
--     report's program referrals name diabetes. All three are built from
--     `resolveNCDReferralDiagnoses <the earlier nurse visits>`.
--
-- Diabetes diagnosed at an earlier visit, on the visit day or on its own Lab
-- Results page, is stored in that visit's `diagnoses` and already behaves this
-- way; those tests are guards. So is a visit with no earlier diabetes, which
-- still diagnoses diabetes and refers her to hospital.
--
-- Every visit shares `reportedDiabetesLmp`; each visit's pregnancy week is
-- carried by its start date. Weeks are written as (weeks, days) of EGA.
--
-- Oracle: issue #2550, "Expected behaviour". A test named after a criterion
-- carries the criterion's words; the others are boundary cases around it.


{-| A fasting blood sugar test taken at a visit at the given EGA, with the
given prerequisites and count. With `PrerequisiteImmediateResult` it is read
at the visit; without it, it was sent to the lab, and a count is the result
entered on the visit's own Lab Results page.
-}
withBloodSugarAtVisit : ( Int, Int ) -> List TestPrerequisite -> Maybe Float -> PrenatalMeasurements -> PrenatalMeasurements
withBloodSugarAtVisit ega prerequisites count measurements =
    { measurements
        | randomBloodSugarTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = Just (EverySet.fromList prerequisites)
                , sugarCount = count
                , originatingEncounter = Nothing
                }
    }


{-| The diabetes diagnoses among the given ones.
-}
diabetesAmong : EverySet PrenatalDiagnosis -> List PrenatalDiagnosis
diabetesAmong =
    presentOf allDiabetesDiagnoses


{-| A nurse visit at `ega` after `earlierVisits`, with the given measurements,
assessed: (diabetes diagnoses made, diabetes among the reasons the visit's
Next Steps refer her to hospital).
-}
diabetesOutcomeAtVisit : ( Int, Int ) -> List PreviousEncounterData -> PrenatalMeasurements -> ( List PrenatalDiagnosis, List PrenatalDiagnosis )
diabetesOutcomeAtVisit ega earlierVisits measurements =
    let
        ( diagnoses, stored ) =
            nurseVisitAt ega earlierVisits [] measurements
                |> assessedVisit
    in
    ( diabetesAmong diagnoses
    , diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial stored
        |> diabetesAmong
    )


{-| `diabetesOutcomeAtVisit` with a fasting blood sugar of the given count read
at the visit.
-}
bloodSugarReadAtVisit : ( Int, Int ) -> List PreviousEncounterData -> Float -> ( List PrenatalDiagnosis, List PrenatalDiagnosis )
bloodSugarReadAtVisit ega earlierVisits count =
    emptyPrenatalMeasurements
        |> withBloodSugarAtVisit ega [ PrerequisiteFastFor12h, PrerequisiteImmediateResult ] (Just count)
        |> diabetesOutcomeAtVisit ega earlierVisits


{-| A nurse visit at `ega` after `earlierVisits` sends a fasting blood sugar
test to the lab; the visit-day assessment is stored on it, and the given
count is then entered on the visit's own Lab Results page and the visit
reassessed: (diabetes diagnoses the entry adds, diabetes among the reasons
Lab Results' Next Steps refer her to hospital).
-}
bloodSugarOnOwnLabResults : ( Int, Int ) -> List PreviousEncounterData -> Float -> ( List PrenatalDiagnosis, List PrenatalDiagnosis )
bloodSugarOnOwnLabResults ega earlierVisits count =
    let
        prerequisites =
            [ PrerequisiteFastFor12h ]

        ( visitDayDiagnoses, _ ) =
            emptyPrenatalMeasurements
                |> withBloodSugarAtVisit ega prerequisites Nothing
                |> nurseVisitAt ega earlierVisits []
                |> assessedVisit

        afterEntryVisit =
            emptyPrenatalMeasurements
                |> withBloodSugarAtVisit ega prerequisites (Just count)
                |> nurseVisitAt ega earlierVisits []

        visitEncounter =
            afterEntryVisit.encounter

        reassessed =
            { afterEntryVisit
                | encounter =
                    { visitEncounter
                        | diagnoses = visitDayDiagnoses
                        , endDate = Just (dayAtEga ega)
                    }
            }

        afterEntry =
            generatePrenatalDiagnosesForNurse reassessed

        reassessedEncounter =
            reassessed.encounter
    in
    ( EverySet.diff afterEntry visitDayDiagnoses
        |> diabetesAmong
    , diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseRecurrent
        { reassessed | encounter = { reassessedEncounter | diagnoses = afterEntry } }
        |> diabetesAmong
    )


{-| No diabetes diagnosed, and no hospital referral for diabetes.
-}
noDiabetesNoReferral : ( List PrenatalDiagnosis, List PrenatalDiagnosis )
noDiabetesNoReferral =
    ( [], [] )


{-| Diabetes found from a lab-history result: blood sugar sent at 14 weeks,
the diabetic result (130) entered from lab history at the visit at 18 weeks.
-}
diabetesFoundFromLabHistory : List PreviousEncounterData
diabetesFoundFromLabHistory =
    sentAndReported ( 14, 0 ) ( 18, 0 ) [] reportedDiabetes


{-| Gestational diabetes found from a lab-history result: blood sugar sent at
24 weeks, the diabetic result entered from lab history at the visit at 28
weeks.
-}
gestationalDiabetesFoundFromLabHistory : List PreviousEncounterData
gestationalDiabetesFoundFromLabHistory =
    sentAndReported ( 24, 0 ) ( 28, 0 ) [] reportedGestationalDiabetes


{-| The diabetes diagnoses the NCD services question and referral name, after
the given earlier nurse visits.
-}
ncdDiabetesNamed : List PreviousEncounterData -> List PrenatalDiagnosis
ncdDiabetesNamed earlierVisits =
    resolveNCDReferralDiagnoses earlierVisits
        |> List.filter (\diagnosis -> List.member diagnosis allDiabetesDiagnoses)


{-| A postpartum nurse visit at 42 weeks after the given earlier nurse visits,
with the given measurements.
-}
postpartumVisitAfter : List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
postpartumVisitAfter earlierVisits measurements =
    let
        visit =
            nurseVisitAt ( 42, 0 ) earlierVisits [] measurements

        encounter =
            visit.encounter
    in
    { visit | encounter = { encounter | encounterType = NursePostpartumEncounter } }


{-| The postpartum visit lists Specialty Care. With no HIV anywhere, its only
section is the NCD services question.
-}
specialtyCareShownAt : Site -> AssembledData -> Bool
specialtyCareShownAt site assembled =
    expectActivity (dayAtEga ( 42, 0 )) site EverySet.empty assembled Backend.PrenatalActivity.Model.SpecialityCare


{-| Specialty Care at the postpartum visit answered: enrolled in neither the
ARV nor the NCD program.
-}
withNotEnrolledInSpecialityCare : PrenatalMeasurements -> PrenatalMeasurements
withNotEnrolledInSpecialityCare measurements =
    { measurements
        | specialityCare =
            TestFixtures.wrapMeasurement (dayAtEga ( 42, 0 )) (EverySet.singleton NoSpecialityCareSigns)
    }


{-| The postpartum visit, after Specialty Care says she is not enrolled, has
the referral step (Send to HC). With no other reason to refer, that step is
the referral to NCD services.
-}
postpartumReferralAfter : List PreviousEncounterData -> Bool
postpartumReferralAfter earlierVisits =
    emptyPrenatalMeasurements
        |> withNotEnrolledInSpecialityCare
        |> postpartumVisitAfter earlierVisits
        |> resolveNextStepsTasks (dayAtEga ( 42, 0 ))
        |> List.member NextStepsSendToHC


reportedDiabetesKnownAtLaterVisitTest : Test
reportedDiabetesKnownAtLaterVisitTest =
    describe "diabetes found from a lab-history result: known at later nurse visits"
        [ reportedDiabetesNotDiagnosedAgainTest
        , reportedGestationalDiabetesNotDiagnosedAgainTest
        , reportedDiabetesSpecialtyCareTest
        , reportedDiabetesNCDReferralTest
        , noEarlierDiabetesStillDiagnosedTest
        , diabetesOnEarlierOwnLabResultsTest
        ]


reportedDiabetesNotDiagnosedAgainTest : Test
reportedDiabetesNotDiagnosedAgainTest =
    describe "diabetes found from lab history, then a diabetic blood sugar at a later visit"
        [ test "After diabetes is found from a lab-history result, a diabetic blood sugar result at a later nurse visit does not diagnose diabetes again and does not refer her to hospital again." <|
            -- Diabetes reported to the visit at 18 weeks; the next visit, at
            -- 20 weeks, reads a fasting blood sugar of 130 at the visit.
            \_ ->
                bloodSugarReadAtVisit ( 20, 0 ) diabetesFoundFromLabHistory 130
                    |> Expect.equal noDiabetesNoReferral
        , test "the later visit's blood sugar sent to the lab, 130 entered on its own Lab Results page: no diabetes, no hospital referral in Lab Results' Next Steps" <|
            \_ ->
                bloodSugarOnOwnLabResults ( 20, 0 ) diabetesFoundFromLabHistory 130
                    |> Expect.equal noDiabetesNoReferral
        , test "later visit at 24 weeks, past the diabetes window: no gestational diabetes either, no hospital referral" <|
            \_ ->
                bloodSugarReadAtVisit ( 24, 0 ) diabetesFoundFromLabHistory 130
                    |> Expect.equal noDiabetesNoReferral
        , test "later visit at 24 weeks, 130 entered on its own Lab Results page: no gestational diabetes, no hospital referral" <|
            \_ ->
                bloodSugarOnOwnLabResults ( 24, 0 ) diabetesFoundFromLabHistory 130
                    |> Expect.equal noDiabetesNoReferral
        , test "blood sugar not done at the later visit, urine glucose +3 read at the visit: no diabetes, no hospital referral" <|
            \_ ->
                let
                    urineDipstick =
                        urineDipstickValueWith Protein0
                in
                { emptyPrenatalMeasurements
                    | urineDipstickTest = wrapMeasurement { urineDipstick | glucose = Just GlucosePlus3 }
                }
                    |> withRandomBloodSugarNotDone
                    |> diabetesOutcomeAtVisit ( 20, 0 ) diabetesFoundFromLabHistory
                    |> Expect.equal noDiabetesNoReferral
        , test "a visit with nothing diabetic between the reporting visit and the later one: no diabetes, no hospital referral" <|
            -- Sent at 8 weeks, reported to the visit at 10 weeks, a visit at
            -- 12 weeks with nothing, then 130 read at 16 weeks.
            \_ ->
                bloodSugarReadAtVisit ( 16, 0 )
                    (sentAndReported ( 8, 0 ) ( 10, 0 ) [] reportedDiabetes
                        ++ [ earlierNurseVisitAt ( 12, 0 ) [] [] emptyPrenatalMeasurements ]
                    )
                    130
                    |> Expect.equal noDiabetesNoReferral
        , test "diabetes reported together with rhesus negative: no diabetes, no hospital referral at the later visit" <|
            \_ ->
                bloodSugarReadAtVisit ( 20, 0 )
                    [ bloodSugarSentAt ( 14, 0 )
                    , earlierNurseVisitAt ( 18, 0 ) [] [ DiagnosisRhesusNegativeRecurrentPhase, reportedDiabetes ] emptyPrenatalMeasurements
                    ]
                    130
                    |> Expect.equal noDiabetesNoReferral
        , test "the reporting visit ended with another diagnosis stored (rhesus negative): no diabetes, no hospital referral at the later visit" <|
            \_ ->
                bloodSugarReadAtVisit ( 20, 0 ) (sentAndReported ( 14, 0 ) ( 18, 0 ) [ DiagnosisRhesusNegativeInitialPhase ] reportedDiabetes) 130
                    |> Expect.equal noDiabetesNoReferral
        , test "guard: a normal blood sugar (90) at a later visit after diabetes found from lab history: no diabetes, no hospital referral" <|
            \_ ->
                bloodSugarReadAtVisit ( 20, 0 ) diabetesFoundFromLabHistory 90
                    |> Expect.equal noDiabetesNoReferral
        ]


reportedGestationalDiabetesNotDiagnosedAgainTest : Test
reportedGestationalDiabetesNotDiagnosedAgainTest =
    describe "gestational diabetes found from lab history, then a diabetic blood sugar at a later visit"
        [ test "The same holds after gestational diabetes is found from a lab-history result." <|
            -- Gestational diabetes reported to the visit at 28 weeks; the
            -- next visit, at 32 weeks, reads a fasting blood sugar of 130.
            \_ ->
                bloodSugarReadAtVisit ( 32, 0 ) gestationalDiabetesFoundFromLabHistory 130
                    |> Expect.equal noDiabetesNoReferral
        , test "gestational diabetes reported at 28 weeks, 130 entered on the 32-week visit's own Lab Results page: no diabetes, no hospital referral" <|
            \_ ->
                bloodSugarOnOwnLabResults ( 32, 0 ) gestationalDiabetesFoundFromLabHistory 130
                    |> Expect.equal noDiabetesNoReferral
        , test "gestational diabetes reported at 28 weeks, a visit at 32 weeks with nothing, 130 read at 36 weeks: no diabetes, no hospital referral" <|
            \_ ->
                bloodSugarReadAtVisit ( 36, 0 )
                    (gestationalDiabetesFoundFromLabHistory ++ [ earlierNurseVisitAt ( 32, 0 ) [] [] emptyPrenatalMeasurements ])
                    130
                    |> Expect.equal noDiabetesNoReferral
        ]


reportedDiabetesSpecialtyCareTest : Test
reportedDiabetesSpecialtyCareTest =
    describe "diabetes found from lab history: Specialty Care at a later visit"
        [ test "After diabetes is found from a lab-history result, Specialty Care at a later nurse visit asks whether she is enrolled in NCD services, naming diabetes." <|
            -- Diabetes reported to the visit at 18 weeks; the postpartum
            -- nurse visit at 42 weeks. (Specialty Care listed, the diabetes
            -- diagnoses the NCD services question names.)
            \_ ->
                ( postpartumVisitAfter diabetesFoundFromLabHistory emptyPrenatalMeasurements
                    |> specialtyCareShownAt SiteRwanda
                , ncdDiabetesNamed diabetesFoundFromLabHistory
                    |> List.isEmpty
                    |> not
                )
                    |> Expect.equal ( True, True )
        , test "the same at a Burundi postpartum visit: Specialty Care is listed" <|
            \_ ->
                postpartumVisitAfter diabetesFoundFromLabHistory emptyPrenatalMeasurements
                    |> specialtyCareShownAt SiteBurundi
                    |> Expect.equal True
        , test "diabetes reported together with rhesus negative: Specialty Care is listed at the postpartum visit" <|
            \_ ->
                postpartumVisitAfter
                    [ bloodSugarSentAt ( 14, 0 )
                    , earlierNurseVisitAt ( 18, 0 ) [] [ DiagnosisRhesusNegativeRecurrentPhase, reportedDiabetes ] emptyPrenatalMeasurements
                    ]
                    emptyPrenatalMeasurements
                    |> specialtyCareShownAt SiteRwanda
                    |> Expect.equal True
        , test "guard: a hepatitis B, syphilis or rhesus negative result reported from lab history alone does not list Specialty Care" <|
            -- The list names the reported diagnoses after which the
            -- postpartum visit listed Specialty Care.
            \_ ->
                reportedNonRiskDiagnoses
                    |> List.filter
                        (\diagnosis ->
                            postpartumVisitAfter
                                [ earlierNurseVisitAt ( 14, 0 ) [] [] emptyPrenatalMeasurements
                                , earlierNurseVisitAt ( 18, 0 ) [] [ diagnosis ] emptyPrenatalMeasurements
                                ]
                                emptyPrenatalMeasurements
                                |> specialtyCareShownAt SiteRwanda
                        )
                    |> Expect.equal []
        ]


reportedDiabetesNCDReferralTest : Test
reportedDiabetesNCDReferralTest =
    describe "diabetes found from lab history: the NCD services referral and the progress report"
        [ test "After diabetes is found from a lab-history result, the postpartum referral to NCD services and the progress report's program referrals list diabetes." <|
            -- Diabetes reported to the visit at 18 weeks. (The NCD referral
            -- list names diabetes; the postpartum visit whose Specialty Care
            -- says she is not enrolled has the referral step.)
            \_ ->
                ( ncdDiabetesNamed diabetesFoundFromLabHistory
                    |> List.isEmpty
                    |> not
                , postpartumReferralAfter diabetesFoundFromLabHistory
                )
                    |> Expect.equal ( True, True )
        , test "diabetes reported to an earlier visit with a later visit after it that found nothing: the NCD referral list names diabetes" <|
            \_ ->
                (diabetesFoundFromLabHistory ++ [ earlierNurseVisitAt ( 22, 0 ) [] [] emptyPrenatalMeasurements ])
                    |> ncdDiabetesNamed
                    |> List.isEmpty
                    |> not
                    |> Expect.equal True
        , test "hypertension diagnosed at an earlier visit, then diabetes found from lab history: the NCD referral list names both" <|
            \_ ->
                (earlierNurseVisitAt ( 12, 0 ) [ DiagnosisChronicHypertensionImmediate ] [] emptyPrenatalMeasurements
                    :: diabetesFoundFromLabHistory
                )
                    |> resolveNCDReferralDiagnoses
                    |> (\diagnoses ->
                            ( List.member DiagnosisChronicHypertensionImmediate diagnoses
                            , List.any (\diagnosis -> List.member diagnosis allDiabetesDiagnoses) diagnoses
                            )
                       )
                    |> Expect.equal ( True, True )
        , test "diabetes diagnosed at an earlier visit and found again from lab history: the NCD referral list names diabetes once" <|
            \_ ->
                (earlierNurseVisitAt ( 12, 0 ) [ DiagnosisDiabetesInitialPhase ] [] emptyPrenatalMeasurements
                    :: diabetesFoundFromLabHistory
                )
                    |> ncdDiabetesNamed
                    |> List.length
                    |> Expect.equal 1
        , test "guard: a hepatitis B, syphilis or rhesus negative result reported from lab history alone gives an empty NCD referral list" <|
            \_ ->
                reportedNonRiskDiagnoses
                    |> List.filter
                        (\diagnosis ->
                            [ earlierNurseVisitAt ( 14, 0 ) [] [] emptyPrenatalMeasurements
                            , earlierNurseVisitAt ( 18, 0 ) [] [ diagnosis ] emptyPrenatalMeasurements
                            ]
                                |> resolveNCDReferralDiagnoses
                                |> List.isEmpty
                                |> not
                        )
                    |> Expect.equal []
        ]


noEarlierDiabetesStillDiagnosedTest : Test
noEarlierDiabetesStillDiagnosedTest =
    describe "no earlier diabetes"
        [ test "With no earlier diabetes diagnosed or found from a lab-history result, a diabetic blood sugar result at a nurse visit still diagnoses diabetes and refers her to hospital." <|
            -- A first nurse visit at 20 weeks, and a visit at 20 weeks after
            -- a visit at 14 weeks whose lab-history result (90) is normal and
            -- a visit at 18 weeks with nothing diagnosed or reported. Each
            -- reads a fasting blood sugar of 130.
            \_ ->
                [ bloodSugarReadAtVisit ( 20, 0 ) [] 130
                , bloodSugarReadAtVisit ( 20, 0 )
                    [ earlierNurseVisitAt ( 14, 0 ) [] [] (withBloodSugarFromLabHistory ( 14, 0 ) 90 emptyPrenatalMeasurements)
                    , earlierNurseVisitAt ( 18, 0 ) [] [] emptyPrenatalMeasurements
                    ]
                    130
                ]
                    |> Expect.equal (List.repeat 2 ( [ DiagnosisDiabetesInitialPhase ], [ DiagnosisDiabetesInitialPhase ] ))
        , test "first nurse visit at 24 weeks, 130 read at the visit: gestational diabetes and a hospital referral" <|
            \_ ->
                bloodSugarReadAtVisit ( 24, 0 ) [] 130
                    |> Expect.equal ( [ DiagnosisGestationalDiabetesInitialPhase ], [ DiagnosisGestationalDiabetesInitialPhase ] )
        , test "first nurse visit at 20 weeks, 130 entered on its own Lab Results page: diabetes and a hospital referral in Lab Results' Next Steps" <|
            \_ ->
                bloodSugarOnOwnLabResults ( 20, 0 ) [] 130
                    |> Expect.equal ( [ DiagnosisDiabetesRecurrentPhase ], [ DiagnosisDiabetesRecurrentPhase ] )
        , test "only rhesus negative reported to an earlier visit from lab history: 130 read at the next visit diagnoses diabetes and refers her to hospital" <|
            \_ ->
                bloodSugarReadAtVisit ( 20, 0 )
                    [ earlierNurseVisitAt ( 14, 0 ) [] [] emptyPrenatalMeasurements
                    , earlierNurseVisitAt ( 18, 0 ) [] [ DiagnosisRhesusNegativeRecurrentPhase ] emptyPrenatalMeasurements
                    ]
                    130
                    |> Expect.equal ( [ DiagnosisDiabetesInitialPhase ], [ DiagnosisDiabetesInitialPhase ] )
        , test "no diabetes at earlier visits: no Specialty Care at the postpartum visit, an empty NCD referral list, and no referral step" <|
            \_ ->
                let
                    earlierVisits =
                        [ earlierNurseVisitAt ( 14, 0 ) [] [] (withBloodSugarFromLabHistory ( 14, 0 ) 90 emptyPrenatalMeasurements)
                        , earlierNurseVisitAt ( 18, 0 ) [] [] emptyPrenatalMeasurements
                        ]
                in
                ( postpartumVisitAfter earlierVisits emptyPrenatalMeasurements
                    |> specialtyCareShownAt SiteRwanda
                , resolveNCDReferralDiagnoses earlierVisits
                , postpartumReferralAfter earlierVisits
                )
                    |> Expect.equal ( False, [], False )
        ]


diabetesOnEarlierOwnLabResultsTest : Test
diabetesOnEarlierOwnLabResultsTest =
    let
        -- Diabetes stored in the diagnoses of the visit at 14 weeks: on its
        -- own Lab Results page (recurrent variant), or on its visit day
        -- (initial variant); gestational diabetes likewise at 24 weeks.
        diagnosedAt ega diagnosis =
            [ earlierNurseVisitAt ega [ diagnosis ] [] emptyPrenatalMeasurements ]

        onOwnLabResults =
            diagnosedAt ( 14, 0 ) DiagnosisDiabetesRecurrentPhase
    in
    describe "diabetes diagnosed at an earlier visit's own Lab Results"
        [ test "Diabetes diagnosed at an earlier visit's own Lab Results behaves as today: no second diagnosis, and the NCD services question and referral name diabetes." <|
            -- 130 read at the next visit at 18 weeks; the postpartum visit
            -- at 42 weeks.
            \_ ->
                ( bloodSugarReadAtVisit ( 18, 0 ) onOwnLabResults 130
                , ( postpartumVisitAfter onOwnLabResults emptyPrenatalMeasurements
                        |> specialtyCareShownAt SiteRwanda
                  , ncdDiabetesNamed onOwnLabResults
                  , postpartumReferralAfter onOwnLabResults
                  )
                )
                    |> Expect.equal ( noDiabetesNoReferral, ( True, [ DiagnosisDiabetesRecurrentPhase ], True ) )
        , test "guard: diabetes on the earlier visit's own Lab Results, 130 entered on the next visit's own Lab Results page: no second diagnosis" <|
            \_ ->
                bloodSugarOnOwnLabResults ( 18, 0 ) onOwnLabResults 130
                    |> Expect.equal noDiabetesNoReferral
        , test "guard: diabetes diagnosed on an earlier visit day: no second diagnosis, and the NCD referral list names it" <|
            \_ ->
                ( bloodSugarReadAtVisit ( 18, 0 ) (diagnosedAt ( 14, 0 ) DiagnosisDiabetesInitialPhase) 130
                , ncdDiabetesNamed (diagnosedAt ( 14, 0 ) DiagnosisDiabetesInitialPhase)
                )
                    |> Expect.equal ( noDiabetesNoReferral, [ DiagnosisDiabetesInitialPhase ] )
        , test "guard: gestational diabetes on an earlier visit's own Lab Results: no second diagnosis at 28 weeks, and the NCD referral list names it" <|
            \_ ->
                ( bloodSugarReadAtVisit ( 28, 0 ) (diagnosedAt ( 24, 0 ) DiagnosisGestationalDiabetesRecurrentPhase) 130
                , ncdDiabetesNamed (diagnosedAt ( 24, 0 ) DiagnosisGestationalDiabetesRecurrentPhase)
                )
                    |> Expect.equal ( noDiabetesNoReferral, [ DiagnosisGestationalDiabetesRecurrentPhase ] )
        ]


{-| The reporting visit sent its own blood sugar test to the lab before
diabetes was reported to it; its own diabetic result is then entered on its
Lab Results page.
-}
reportedDiabetesKnownAtReportingVisitTest : Test
reportedDiabetesKnownAtReportingVisitTest =
    describe "diabetes found from a lab-history result: known at the visit it was reported to"
        [ test "the visit's own diabetic result diagnoses no second diabetes" <|
            \_ ->
                let
                    ega =
                        ( 18, 0 )

                    earlierVisits =
                        [ bloodSugarSentAt ( 14, 0 ) ]

                    reported =
                        [ DiagnosisDiabetesRecurrentPhase ]

                    visitAfterEntry count =
                        emptyPrenatalMeasurements
                            |> withBloodSugarAtVisit ega [ PrerequisiteFastFor12h ] count
                            |> nurseVisitAt ega earlierVisits reported

                    ( visitDayDiagnoses, _ ) =
                        assessedVisit (visitAfterEntry Nothing)

                    afterEntryVisit =
                        visitAfterEntry (Just 130)

                    encounter =
                        afterEntryVisit.encounter
                in
                generatePrenatalDiagnosesForNurse
                    { afterEntryVisit | encounter = { encounter | diagnoses = visitDayDiagnoses } }
                    |> diabetesAmong
                    |> Expect.equal []
        , test "without the reported diabetes, the same result diagnoses diabetes" <|
            \_ ->
                bloodSugarOnOwnLabResults ( 18, 0 ) [ bloodSugarSentAt ( 14, 0 ) ] 130
                    |> Tuple.first
                    |> Expect.equal [ DiagnosisDiabetesRecurrentPhase ]
        ]



-- SEND TO HEALTH CENTRE TASK
--
-- On a CHW antenatal or postpartum visit, the Send to health centre task is
-- asked when there is a danger sign. The CHW form asks only one question --
-- "referred to the health centre?" -- with "hand referral form" and
-- "accompany" follow-ups on Yes, and a reason on No. These tests check when
-- the task counts as done.
--
-- The saved values are produced from a filled form with
-- `toPrenatalReferralValueWithDefaultInitialPhase`, the same conversion the Save button
-- runs, so each test asserts on the shape the app really stores.
--
-- On nurse visits the same task lists one question per facility the nurse
-- must refer to (hospital, ultrasound, ...), and is done when all of them are
-- answered. Those tests guard that this stays the same.


{-| The value the app stores when the given referral form is saved.
-}
savedReferral : ReferralForm -> PrenatalMeasurements -> PrenatalMeasurements
savedReferral form measurements =
    { measurements
        | sendToHC =
            toPrenatalReferralValueWithDefaultInitialPhase Nothing form
                |> Maybe.andThen wrapMeasurement
    }


{-| CHW form: "referred to the health centre: Yes", with the two follow-up
questions answered as given.
-}
chwReferredYes : Bool -> Bool -> ReferralForm
chwReferredYes handReferralForm accompany =
    { emptyReferralForm
        | referToHealthCenter = Just True
        , handReferralForm = Just handReferralForm
        , accompanyToHealthCenter = Just accompany
    }


{-| CHW form: "referred to the health centre: No", with the given reason.
-}
chwReferredNo : ReasonForNonReferral -> ReferralForm
chwReferredNo reason =
    { emptyReferralForm
        | referToHealthCenter = Just False
        , reasonForNotSendingToHC = Just reason
    }


{-| Every reason the CHW form offers for not referring to the health centre.
-}
chwNonReferralReasons : List ReasonForNonReferral
chwNonReferralReasons =
    [ ClientRefused
    , NoAmbulance
    , ClientUnableToAffordFees
    , ReasonForNonReferralNotIndicated
    , ReasonForNonReferralOther
    ]


{-| The CHW antenatal visit types: first, second and third-plus.
-}
chwAntenatalEncounterTypes : List PrenatalEncounterType
chwAntenatalEncounterTypes =
    [ ChwFirstEncounter, ChwSecondEncounter, ChwThirdPlusEncounter ]


{-| The shared visit fixture with the given encounter type and diagnoses.
-}
visitOfType : PrenatalEncounterType -> List PrenatalDiagnosis -> PrenatalMeasurements -> AssembledData
visitOfType encounterType diagnoses measurements =
    let
        base =
            testAssembled measurements

        encounter =
            base.encounter
    in
    { base | encounter = { encounter | encounterType = encounterType, diagnoses = EverySet.fromList diagnoses } }


{-| Pregnancy Dating answered: confident or not, with an optional reason.
-}
withPregnancyDating : Bool -> Maybe LmpDateNotConfidentReason -> PrenatalMeasurements -> PrenatalMeasurements
withPregnancyDating confident notConfidentReason measurements =
    { measurements
        | lastMenstrualPeriod =
            wrapMeasurement
                { date = lmpDate
                , prePregnancyWeight = Nothing
                , confident = confident
                , notConfidentReason = notConfidentReason
                , lateFirstVisitReason = Nothing
                , confirmation = True
                }
    }


{-| Pregnancy Dating answered "not confident" with a reason. On a nurse visit
this requires a referral to ultrasound.
-}
withNotConfidentDating : PrenatalMeasurements -> PrenatalMeasurements
withNotConfidentDating =
    withPregnancyDating False (Just ReasonIrregularMenses)


withVaginalBleeding : PrenatalMeasurements -> PrenatalMeasurements
withVaginalBleeding =
    withDangerSigns (EverySet.singleton VaginalBleeding)


{-| Postpartum danger signs: the mother's set and the child's set.
-}
withPostpartumDangerSigns : List PostpartumMotherDangerSign -> List PostpartumChildDangerSign -> PrenatalMeasurements -> PrenatalMeasurements
withPostpartumDangerSigns motherSigns childSigns measurements =
    { measurements
        | dangerSigns =
            wrapMeasurement
                { signs = EverySet.empty
                , postpartumMother = EverySet.fromList motherSigns
                , postpartumChild = EverySet.fromList childSigns
                }
    }


sendToHCDone : AssembledData -> Bool
sendToHCDone assembled =
    nextStepsTaskCompleted currentDate assembled NextStepsSendToHC


sendToHCExpected : AssembledData -> Bool
sendToHCExpected assembled =
    resolveNextStepsTasks currentDate assembled
        |> List.member NextStepsSendToHC


chwReferralToHealthCentreTest : Test
chwReferralToHealthCentreTest =
    let
        chwAntenatalWithDangerSign encounterType measurements =
            visitOfType encounterType [] (withVaginalBleeding measurements)

        chwPostpartum motherSigns childSigns measurements =
            visitOfType ChwPostpartumEncounter [] (withPostpartumDangerSigns motherSigns childSigns measurements)

        -- CHW first visit: Pregnancy Dating "not confident" with a reason,
        -- and vaginal bleeding as the danger sign.
        notConfidentFirstVisit measurements =
            emptyPrenatalMeasurements
                |> withNotConfidentDating
                |> withVaginalBleeding
                |> measurements
                |> visitOfType ChwFirstEncounter []

        -- Every other Next Steps task of that visit done: the follow-up is
        -- saved and the next visit date is set.
        withOtherNextStepsDone assembled =
            let
                encounter =
                    assembled.encounter

                measurements =
                    assembled.measurements
            in
            { assembled
                | encounter = { encounter | nextVisitDate = Just (Date.add Date.Weeks 4 currentDate) }
                , measurements =
                    { measurements
                        | followUp =
                            wrapMeasurement
                                { options = EverySet.singleton OneDay
                                , resolutionDate = Nothing
                                , assesment = AssesmentNormalPregnancy
                                }
                    }
            }

        nextStepsCompleted site assembled =
            activityCompleted currentDate site EverySet.empty assembled Backend.PrenatalActivity.Model.NextSteps
    in
    describe "CHW visit: Send to health centre task"
        [ describe "CHW antenatal visit with a danger sign"
            [ test "On a CHW antenatal visit with a danger sign, the Send to health centre task stays not done until the referral form is saved" <|
                \_ ->
                    chwAntenatalEncounterTypes
                        |> List.map (\encounterType -> chwAntenatalWithDangerSign encounterType emptyPrenatalMeasurements |> sendToHCDone)
                        |> Expect.equal [ False, False, False ]
            , test "Saving \"referred to the health centre: Yes\" marks the task done" <|
                \_ ->
                    chwAntenatalEncounterTypes
                        |> List.map
                            (\encounterType ->
                                emptyPrenatalMeasurements
                                    |> savedReferral (chwReferredYes True True)
                                    |> chwAntenatalWithDangerSign encounterType
                                    |> sendToHCDone
                            )
                        |> Expect.equal [ True, True, True ]
            , test "Yes, with no referral form handed and nobody accompanying: the task is done" <|
                -- Both follow-ups answered No: the stored signs hold only
                -- "referred to the health centre".
                \_ ->
                    emptyPrenatalMeasurements
                        |> savedReferral (chwReferredYes False False)
                        |> chwAntenatalWithDangerSign ChwFirstEncounter
                        |> sendToHCDone
                        |> Expect.equal True
            , test "Saving \"No\" with a reason marks the task done" <|
                \_ ->
                    chwNonReferralReasons
                        |> List.map
                            (\reason ->
                                emptyPrenatalMeasurements
                                    |> savedReferral (chwReferredNo reason)
                                    |> chwAntenatalWithDangerSign ChwFirstEncounter
                                    |> sendToHCDone
                            )
                        |> Expect.equal (List.map (always True) chwNonReferralReasons)
            , test "No with a reason on a subsequent CHW visit: the task is done" <|
                \_ ->
                    [ ChwSecondEncounter, ChwThirdPlusEncounter ]
                        |> List.map
                            (\encounterType ->
                                emptyPrenatalMeasurements
                                    |> savedReferral (chwReferredNo ClientRefused)
                                    |> chwAntenatalWithDangerSign encounterType
                                    |> sendToHCDone
                            )
                        |> Expect.equal [ True, True ]
            , test "Pregnancy Dating confident, or not confident without a reason: not done until saved, done once saved" <|
                -- Neither of these shapes requires an ultrasound referral on a
                -- nurse visit, so the CHW task is decided by the form alone.
                \_ ->
                    [ withPregnancyDating True Nothing, withPregnancyDating False Nothing ]
                        |> List.map
                            (\dating ->
                                ( emptyPrenatalMeasurements
                                    |> dating
                                    |> chwAntenatalWithDangerSign ChwFirstEncounter
                                    |> sendToHCDone
                                , emptyPrenatalMeasurements
                                    |> dating
                                    |> savedReferral (chwReferredYes True False)
                                    |> chwAntenatalWithDangerSign ChwFirstEncounter
                                    |> sendToHCDone
                                )
                            )
                        |> Expect.equal [ ( False, True ), ( False, True ) ]
            , test "guard: the task is asked on every CHW antenatal visit with a danger sign" <|
                \_ ->
                    chwAntenatalEncounterTypes
                        |> List.map (\encounterType -> chwAntenatalWithDangerSign encounterType emptyPrenatalMeasurements |> sendToHCExpected)
                        |> Expect.equal [ True, True, True ]
            , test "guard: with no danger sign, or danger signs answered \"none\", the task is not asked" <|
                \_ ->
                    [ visitOfType ChwFirstEncounter [] emptyPrenatalMeasurements
                    , visitOfType ChwFirstEncounter [] (withDangerSigns (EverySet.singleton NoDangerSign) emptyPrenatalMeasurements)
                    , visitOfType ChwSecondEncounter [] (withDangerSigns EverySet.empty emptyPrenatalMeasurements)
                    ]
                        |> List.map sendToHCExpected
                        |> Expect.equal [ False, False, False ]
            ]
        , describe "CHW first visit, Pregnancy Dating not confident with a reason"
            [ test "On a CHW first visit where Pregnancy Dating was answered \"not confident\" with a reason, saving the health-centre referral marks the task done" <|
                \_ ->
                    [ chwReferredYes True True, chwReferredYes False False, chwReferredNo ClientRefused ]
                        |> List.map (\form -> notConfidentFirstVisit (savedReferral form) |> sendToHCDone)
                        |> Expect.equal [ True, True, True ]
            , test "not confident with a reason, nothing saved: the task is not done" <|
                \_ ->
                    notConfidentFirstVisit identity
                        |> sendToHCDone
                        |> Expect.equal False
            , test "not confident with a reason: Next Steps can complete once the health-centre referral is saved, so the visit can be ended" <|
                -- With a danger sign the visit's Next Steps are the referral,
                -- the follow-up and the next visit date. The Site argument is
                -- varied to show the result does not depend on it.
                \_ ->
                    [ SiteRwanda, SiteBurundi ]
                        |> List.map
                            (\site ->
                                ( notConfidentFirstVisit identity |> withOtherNextStepsDone |> nextStepsCompleted site
                                , notConfidentFirstVisit (savedReferral (chwReferredYes True True)) |> withOtherNextStepsDone |> nextStepsCompleted site
                                )
                            )
                        |> Expect.equal [ ( False, True ), ( False, True ) ]
            , test "guard: in that visit, with the follow-up saved and the next visit date set, only the referral is left" <|
                -- Shows the Next Steps tests above and below turn on the
                -- referral alone.
                \_ ->
                    let
                        visit =
                            notConfidentFirstVisit identity |> withOtherNextStepsDone
                    in
                    resolveNextStepsTasks currentDate visit
                        |> List.filter (nextStepsTaskCompleted currentDate visit >> not)
                        |> Expect.equal [ NextStepsSendToHC ]
            , test "not confident with a reason, No with a reason saved: Next Steps completes" <|
                \_ ->
                    notConfidentFirstVisit (savedReferral (chwReferredNo NoAmbulance))
                        |> withOtherNextStepsDone
                        |> nextStepsCompleted SiteRwanda
                        |> Expect.equal True
            ]
        , describe "CHW postpartum visit"
            [ test "A CHW postpartum visit with a danger sign in the mother or the child behaves the same way: not done until the referral form is saved" <|
                \_ ->
                    [ chwPostpartum [ PostpartumMotheUterineBleeding ] [ NoPostpartumChildDangerSigns ] emptyPrenatalMeasurements
                    , chwPostpartum [ NoPostpartumMotherDangerSigns ] [ PostpartumChildInabilityToSuckle ] emptyPrenatalMeasurements
                    , chwPostpartum [ PostpartumMotherFever ] [ PostpartumChildLabouredBreathing ] emptyPrenatalMeasurements
                    ]
                        |> List.map sendToHCDone
                        |> Expect.equal [ False, False, False ]
            , test "A CHW postpartum visit with a danger sign in the mother or the child behaves the same way: Yes marks the task done" <|
                \_ ->
                    [ chwPostpartum [ PostpartumMotheUterineBleeding ] [ NoPostpartumChildDangerSigns ]
                    , chwPostpartum [ NoPostpartumMotherDangerSigns ] [ PostpartumChildInabilityToSuckle ]
                    ]
                        |> List.map (\visit -> savedReferral (chwReferredYes True True) emptyPrenatalMeasurements |> visit |> sendToHCDone)
                        |> Expect.equal [ True, True ]
            , test "A CHW postpartum visit with a danger sign in the mother or the child behaves the same way: No with a reason marks the task done" <|
                \_ ->
                    [ chwPostpartum [ PostpartumMotheUterineBleeding ] [ NoPostpartumChildDangerSigns ]
                    , chwPostpartum [ NoPostpartumMotherDangerSigns ] [ PostpartumChildInabilityToSuckle ]
                    ]
                        |> List.map (\visit -> savedReferral (chwReferredNo ClientUnableToAffordFees) emptyPrenatalMeasurements |> visit |> sendToHCDone)
                        |> Expect.equal [ True, True ]
            , test "guard: the postpartum task is asked for a danger sign in the mother or the child, not when both answered \"none\"" <|
                \_ ->
                    [ chwPostpartum [ PostpartumMotheUterineBleeding ] [ NoPostpartumChildDangerSigns ] emptyPrenatalMeasurements
                    , chwPostpartum [ NoPostpartumMotherDangerSigns ] [ PostpartumChildInabilityToSuckle ] emptyPrenatalMeasurements
                    , chwPostpartum [ NoPostpartumMotherDangerSigns ] [ NoPostpartumChildDangerSigns ] emptyPrenatalMeasurements
                    ]
                        |> List.map sendToHCExpected
                        |> Expect.equal [ True, True, False ]
            ]
        ]


nurseReferralToFacilitiesTest : Test
nurseReferralToFacilitiesTest =
    let
        -- Nurse first visit with Pregnancy Dating "not confident" with a
        -- reason: the nurse must refer to ultrasound.
        nurseUltrasound measurements =
            emptyPrenatalMeasurements
                |> withNotConfidentDating
                |> measurements
                |> visitOfType NurseEncounter []

        -- Nurse visit needing both a hospital referral (severe anemia) and an
        -- ultrasound referral.
        nurseHospitalAndUltrasound measurements =
            emptyPrenatalMeasurements
                |> withNotConfidentDating
                |> measurements
                |> visitOfType NurseEncounter [ DiagnosisSevereAnemiaInitialPhase ]

        -- Nurse postpartum visit with excessive bleeding: the nurse must refer
        -- to hospital.
        nursePostpartumHospital measurements =
            visitOfType NursePostpartumEncounter [ DiagnosisPostpartumExcessiveBleeding ] (measurements emptyPrenatalMeasurements)

        ultrasoundReferred =
            { emptyReferralForm | referToUltrasound = Just True, referralFormUltrasound = Just True }

        ultrasoundNotReferred =
            { emptyReferralForm | referToUltrasound = Just False, facilityNonReferralReasons = Just (EverySet.singleton (NonReferralReasonUltrasound ClientRefused)) }

        hospitalReferred =
            { emptyReferralForm | referToHospital = Just True, referralFormHospital = Just True }

        hospitalNotReferred =
            { emptyReferralForm | referToHospital = Just False, facilityNonReferralReasons = Just (EverySet.singleton (NonReferralReasonHospital NoAmbulance)) }

        hospitalAndUltrasoundReferred =
            { emptyReferralForm
                | referToHospital = Just True
                , referralFormHospital = Just True
                , referToUltrasound = Just True
                , referralFormUltrasound = Just True
            }
    in
    describe "nurse visit: Send to health centre task"
        [ test "On nurse antenatal and postpartum visits nothing changes: the task is done when every facility the nurse must refer to has been answered" <|
            \_ ->
                [ nurseUltrasound (savedReferral ultrasoundReferred)
                , nurseUltrasound (savedReferral ultrasoundNotReferred)
                , nurseHospitalAndUltrasound (savedReferral hospitalAndUltrasoundReferred)
                , nursePostpartumHospital (savedReferral hospitalReferred)
                , nursePostpartumHospital (savedReferral hospitalNotReferred)
                ]
                    |> List.map sendToHCDone
                    |> Expect.equal [ True, True, True, True, True ]
        , test "guard: nurse antenatal, a facility to refer to and nothing saved: not done" <|
            \_ ->
                [ nurseUltrasound identity, nurseHospitalAndUltrasound identity ]
                    |> List.map (\visit -> ( sendToHCExpected visit, sendToHCDone visit ))
                    |> Expect.equal [ ( True, False ), ( True, False ) ]
        , test "guard: nurse antenatal, only one of two facilities answered: not done" <|
            \_ ->
                [ nurseHospitalAndUltrasound (savedReferral ultrasoundReferred)
                , nurseHospitalAndUltrasound (savedReferral hospitalReferred)
                ]
                    |> List.map sendToHCDone
                    |> Expect.equal [ False, False ]
        , test "guard: nurse antenatal, a health-centre answer does not stand for the ultrasound referral" <|
            -- A saved "referred to the health centre: Yes" or "No" with a
            -- reason answers the CHW question, not the nurse's facility.
            \_ ->
                [ nurseUltrasound (savedReferral (chwReferredYes True True))
                , nurseUltrasound (savedReferral (chwReferredNo ClientRefused))
                ]
                    |> List.map sendToHCDone
                    |> Expect.equal [ False, False ]
        , test "guard: nurse antenatal with a danger sign but no facility to refer to: the task is not asked" <|
            \_ ->
                visitOfType NurseEncounter [] (withVaginalBleeding emptyPrenatalMeasurements)
                    |> sendToHCExpected
                    |> Expect.equal False
        , test "guard: nurse postpartum, hospital referral and nothing saved: not done" <|
            \_ ->
                nursePostpartumHospital identity
                    |> (\visit -> ( sendToHCExpected visit, sendToHCDone visit ))
                    |> Expect.equal ( True, False )
        , test "guard: nurse postpartum, a health-centre answer does not stand for the hospital referral" <|
            \_ ->
                [ nursePostpartumHospital (savedReferral (chwReferredYes True True))
                , nursePostpartumHospital (savedReferral (chwReferredNo ClientRefused))
                ]
                    |> List.map sendToHCDone
                    |> Expect.equal [ False, False ]
        ]



-- A SECOND LAB HISTORY RESULT FOR THE SAME EARLIER VISIT
--
-- The scenario: a nurse visit (the "earlier visit") sends a fasting blood
-- sugar test and another test to the lab, and ends. At a later nurse visit,
-- the nurse opens lab history for the earlier visit and enters a diabetic
-- blood sugar result. Blood sugar is a result type that names the visit it
-- reports to (its `originatingEncounter`), so that save stores nothing on the
-- earlier visit: diabetes is reported to the later visit (its
-- `pastDiagnoses`).
--
-- The nurse then enters the other pending result for the same earlier visit:
-- urine dipstick, hemoglobin, HIV PCR, HIV, partner HIV or malaria. None of
-- these name a reporting visit, so the save is the earlier visit's own: the
-- set `generatePrenatalDiagnosesFromOwnResults` returns for the earlier visit,
-- with its measurements as they are after the save and its stored diagnoses
-- as they were before it, is what gets stored on it.
--
-- The next nurse visit, from 12 weeks, sees the earlier visit (with what its
-- own saves stored) and the later visit (with the reported diabetes). It must
-- diagnose high risk of preeclampsia and offer Aspirin in Medication
-- Distribution (`highRiskAndAspirinAtVisit`).
--
-- Syphilis, hepatitis B and blood group / rhesus also name the visit they
-- report to when entered from lab history. Entered on the visit's own Lab
-- Results page, no result type names one (`originatingEncounter = Nothing`).
--
-- The seam reads no entry date, so "the same sitting or another day" is
-- carried by the visits around it: on another day, the second result is
-- entered at a third nurse visit, between the later visit and the next one,
-- which the next visit also sees. A further result entered for the earlier
-- visit after the second one reassesses it again, carrying what the second
-- save stored.
--
-- Every visit shares `reportedDiabetesLmp`; weeks are (weeks, days) of EGA at
-- each visit's start. Tests sent to the lab answer the immediate-result
-- question No (`deferredResultPrerequisites`); blood sugar is fasting.
--
-- Oracle: issue #2566, "Expected behaviour". A test named after a criterion
-- carries the criterion's words; the others are boundary cases around it.
-- "High risk of preeclampsia" accepts either high risk variant.


{-| A lab test of the earlier visit: how it is stored when sent to the lab,
how it is stored once its result is entered, and whether its result type
names a later visit to report to (a result entered from lab history whose
type carries `originatingEncounter`).
-}
type alias LabResultEntry =
    { name : String
    , pending : ( Int, Int ) -> PrenatalMeasurements -> PrenatalMeasurements
    , entered : ( Int, Int ) -> PrenatalMeasurements -> PrenatalMeasurements
    , reportsToLaterVisit : Bool
    }


{-| The later visit a lab history result is entered at.
-}
laterVisitId : PrenatalEncounterId
laterVisitId =
    toEntityUuid "later-visit"


withUrineDipstickAt : ( Int, Int ) -> Maybe ProteinValue -> PrenatalMeasurements -> PrenatalMeasurements
withUrineDipstickAt ega protein measurements =
    { measurements
        | urineDipstickTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { testVariant = Nothing
                , executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = deferredResultPrerequisites
                , protein = protein
                , ph = Nothing
                , glucose = Maybe.map (always Glucose0) protein
                , leukocytes = Nothing
                , nitrite = Nothing
                , urobilinogen = Nothing
                , haemoglobin = Nothing
                , ketone = Nothing
                , bilirubin = Nothing
                }
    }


{-| Urine dipstick: no protein, no glucose.
-}
urineDipstickEntry : LabResultEntry
urineDipstickEntry =
    { name = "urine dipstick"
    , pending = \ega -> withUrineDipstickAt ega Nothing
    , entered = \ega -> withUrineDipstickAt ega (Just Protein0)
    , reportsToLaterVisit = False
    }


withHemoglobinAt : ( Int, Int ) -> Maybe Float -> PrenatalMeasurements -> PrenatalMeasurements
withHemoglobinAt ega count measurements =
    { measurements
        | hemoglobinTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = deferredResultPrerequisites
                , hemoglobinCount = count
                }
    }


hemoglobinEntry : Float -> LabResultEntry
hemoglobinEntry count =
    { name = "hemoglobin " ++ String.fromFloat count
    , pending = \ega -> withHemoglobinAt ega Nothing
    , entered = \ega -> withHemoglobinAt ega (Just count)
    , reportsToLaterVisit = False
    }


withHIVPCRAt : ( Int, Int ) -> Maybe ViralLoadStatus -> PrenatalMeasurements -> PrenatalMeasurements
withHIVPCRAt ega status measurements =
    { measurements
        | hivPCRTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = deferredResultPrerequisites
                , hivViralLoadStatus = status
                , hivViralLoad = Nothing
                }
    }


{-| HIV PCR: viral load undetectable.
-}
hivPCREntry : LabResultEntry
hivPCREntry =
    { name = "HIV PCR"
    , pending = \ega -> withHIVPCRAt ega Nothing
    , entered = \ega -> withHIVPCRAt ega (Just ViralLoadUndetectable)
    , reportsToLaterVisit = False
    }


{-| An HIV test value, sent to the lab at `ega`. Once the result is entered,
the follow up question about the partner is answered: none of the signs.
-}
hivTestValueSentAt : ( Int, Int ) -> Maybe TestResult -> HIVTestValue
hivTestValueSentAt ega result =
    { executionNote = TestNoteRunToday
    , executionDate = Just (dayAtEga ega)
    , testPrerequisites = deferredResultPrerequisites
    , testResult = result
    , hivSigns = Maybe.map (always (EverySet.singleton NoPrenatalHIVSign)) result
    }


hivEntry : TestResult -> LabResultEntry
hivEntry result =
    let
        withHIVAt ega testResult measurements =
            { measurements | hivTest = TestFixtures.wrapMeasurement (dayAtEga ega) (hivTestValueSentAt ega testResult) }
    in
    { name =
        if result == TestPositive then
            "HIV positive"

        else
            "HIV"
    , pending = \ega -> withHIVAt ega Nothing
    , entered = \ega -> withHIVAt ega (Just result)
    , reportsToLaterVisit = False
    }


{-| Partner HIV: negative.
-}
partnerHIVEntry : LabResultEntry
partnerHIVEntry =
    let
        withPartnerHIVAt ega testResult measurements =
            { measurements | partnerHIVTest = TestFixtures.wrapMeasurement (dayAtEga ega) (hivTestValueSentAt ega testResult) }
    in
    { name = "partner HIV"
    , pending = \ega -> withPartnerHIVAt ega Nothing
    , entered = \ega -> withPartnerHIVAt ega (Just TestNegative)
    , reportsToLaterVisit = False
    }


withMalariaAt : ( Int, Int ) -> Maybe TestResult -> PrenatalMeasurements -> PrenatalMeasurements
withMalariaAt ega result measurements =
    { measurements
        | malariaTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = deferredResultPrerequisites
                , testResult = result
                , bloodSmearResult = BloodSmearNotTaken
                , bloodSmearOrdered = False
                }
    }


malariaEntry : TestResult -> LabResultEntry
malariaEntry result =
    { name =
        if result == TestPositive then
            "malaria positive"

        else
            "malaria"
    , pending = \ega -> withMalariaAt ega Nothing
    , entered = \ega -> withMalariaAt ega (Just result)
    , reportsToLaterVisit = False
    }


{-| The six result types the issue names as the second result, each with a
result that diagnoses nothing by itself.
-}
secondResults : List LabResultEntry
secondResults =
    [ urineDipstickEntry
    , hemoglobinEntry 12
    , hivPCREntry
    , hivEntry TestNegative
    , partnerHIVEntry
    , malariaEntry TestNegative
    ]


withBloodSugarAt : ( Int, Int ) -> Maybe PrenatalEncounterId -> Maybe Float -> PrenatalMeasurements -> PrenatalMeasurements
withBloodSugarAt ega origin count measurements =
    { measurements
        | randomBloodSugarTest =
            TestFixtures.wrapMeasurement (dayAtEga ega)
                { executionNote = TestNoteRunToday
                , executionDate = Just (dayAtEga ega)
                , testPrerequisites = Just (EverySet.singleton PrerequisiteFastFor12h)
                , sugarCount = count
                , originatingEncounter = origin
                }
    }


{-| A fasting blood sugar result entered from lab history at the later visit
(above 126 is diabetes).
-}
bloodSugarFromLabHistory : Float -> LabResultEntry
bloodSugarFromLabHistory count =
    { name = "blood sugar " ++ String.fromFloat count ++ " from lab history"
    , pending = \ega -> withBloodSugarAt ega Nothing Nothing
    , entered = \ega -> withBloodSugarAt ega (Just laterVisitId) (Just count)
    , reportsToLaterVisit = True
    }


{-| A fasting blood sugar result entered on the visit's own Lab Results page.
-}
bloodSugarEnteredOnOwnPage : Float -> LabResultEntry
bloodSugarEnteredOnOwnPage count =
    { name = "blood sugar " ++ String.fromFloat count ++ " on own Lab Results"
    , pending = \ega -> withBloodSugarAt ega Nothing Nothing
    , entered = \ega -> withBloodSugarAt ega Nothing (Just count)
    , reportsToLaterVisit = False
    }


{-| A positive syphilis result with the given symptoms, entered from lab
history at the later visit (`Just laterVisitId`) or on the visit's own Lab
Results page (`Nothing`).
-}
syphilisEntry : Maybe PrenatalEncounterId -> EverySet IllnessSymptom -> LabResultEntry
syphilisEntry origin symptoms =
    let
        withSyphilisAt ega result measurements =
            { measurements
                | syphilisTest =
                    TestFixtures.wrapMeasurement (dayAtEga ega)
                        { executionNote = TestNoteRunToday
                        , executionDate = Just (dayAtEga ega)
                        , testPrerequisites = deferredResultPrerequisites
                        , testResult = result
                        , symptoms = Maybe.map (always symptoms) result
                        , originatingEncounter = Maybe.andThen (always origin) result
                        }
            }
    in
    { name = "syphilis" ++ entryPlace origin
    , pending = \ega -> withSyphilisAt ega Nothing
    , entered = \ega -> withSyphilisAt ega (Just TestPositive)
    , reportsToLaterVisit = origin /= Nothing
    }


hepatitisBEntry : Maybe PrenatalEncounterId -> LabResultEntry
hepatitisBEntry origin =
    let
        withHepatitisBAt ega result measurements =
            { measurements
                | hepatitisBTest =
                    TestFixtures.wrapMeasurement (dayAtEga ega)
                        { executionNote = TestNoteRunToday
                        , executionDate = Just (dayAtEga ega)
                        , testPrerequisites = deferredResultPrerequisites
                        , testResult = result
                        , originatingEncounter = Maybe.andThen (always origin) result
                        }
            }
    in
    { name = "hepatitis B" ++ entryPlace origin
    , pending = \ega -> withHepatitisBAt ega Nothing
    , entered = \ega -> withHepatitisBAt ega (Just TestPositive)
    , reportsToLaterVisit = origin /= Nothing
    }


{-| Blood group O, rhesus negative.
-}
rhesusNegativeEntry : Maybe PrenatalEncounterId -> LabResultEntry
rhesusNegativeEntry origin =
    let
        withBloodGpRsAt ega rhesus measurements =
            { measurements
                | bloodGpRsTest =
                    TestFixtures.wrapMeasurement (dayAtEga ega)
                        { executionNote = TestNoteRunToday
                        , executionDate = Just (dayAtEga ega)
                        , testPrerequisites = deferredResultPrerequisites
                        , bloodGroup = Maybe.map (always BloodGroupO) rhesus
                        , rhesus = rhesus
                        , originatingEncounter = Maybe.andThen (always origin) rhesus
                        }
            }
    in
    { name = "rhesus negative" ++ entryPlace origin
    , pending = \ega -> withBloodGpRsAt ega Nothing
    , entered = \ega -> withBloodGpRsAt ega (Just RhesusNegative)
    , reportsToLaterVisit = origin /= Nothing
    }


entryPlace : Maybe PrenatalEncounterId -> String
entryPlace origin =
    if origin == Nothing then
        " on own Lab Results"

    else
        " from lab history"


{-| Syphilis (plain, and with symptoms), hepatitis B and rhesus negative
results entered from lab history.
-}
reportedNonDiabetesResults : List LabResultEntry
reportedNonDiabetesResults =
    [ syphilisEntry (Just laterVisitId) (EverySet.singleton NoIllnessSymptoms)
    , syphilisEntry (Just laterVisitId) (EverySet.singleton IllnessSymptomRash)
    , hepatitisBEntry (Just laterVisitId)
    , rhesusNegativeEntry (Just laterVisitId)
    ]


syphilisHepatitisBRhesusDiagnoses : List PrenatalDiagnosis
syphilisHepatitisBRhesusDiagnoses =
    [ DiagnosisHepatitisBInitialPhase
    , DiagnosisHepatitisBRecurrentPhase
    , DiagnosisNeurosyphilisInitialPhase
    , DiagnosisNeurosyphilisRecurrentPhase
    , DiagnosisRhesusNegativeInitialPhase
    , DiagnosisRhesusNegativeRecurrentPhase
    , DiagnosisSyphilisInitialPhase
    , DiagnosisSyphilisRecurrentPhase
    , DiagnosisSyphilisWithComplicationsInitialPhase
    , DiagnosisSyphilisWithComplicationsRecurrentPhase
    ]


diabetesAndHighRiskDiagnoses : List PrenatalDiagnosis
diabetesAndHighRiskDiagnoses =
    allDiabetesDiagnoses ++ highRiskOfPreeclampsiaVariants


{-| The earlier visit at `ega`, after the visits `before`, ended on its visit
day, carrying `stored` as its diagnoses and `measurements`.
-}
earlierVisitStoring : ( Int, Int ) -> List PreviousEncounterData -> EverySet PrenatalDiagnosis -> PrenatalMeasurements -> AssembledData
earlierVisitStoring ega before stored measurements =
    let
        assembled =
            nurseVisitAt ega before [] measurements

        encounter =
            assembled.encounter
    in
    { assembled | encounter = { encounter | diagnoses = stored, endDate = Just (dayAtEga ega) } }


{-| The earlier visit once its results are entered: its measurements, and the
diagnoses stored on it.
-}
type alias EarlierVisitAfter =
    { measurements : PrenatalMeasurements
    , stored : EverySet PrenatalDiagnosis
    }


{-| The earlier visit at `ega`, after the visits `before`, recorded `findings`
and sent every test of `entries` to the lab. Its visit-day diagnoses (every
test pending) are stored on it. The results are then entered in the order
given. A result that reports to the later visit stores nothing on the earlier
visit; any other result stores what the seam returns for the visit as that
save leaves it.
-}
afterEntries : ( Int, Int ) -> List PreviousEncounterData -> List LabResultEntry -> PrenatalMeasurements -> EarlierVisitAfter
afterEntries ega before entries findings =
    let
        sent =
            List.foldl (\entry -> entry.pending ega) findings entries

        visitDayDiagnoses =
            generatePrenatalDiagnosesForNurse (nurseVisitAt ega before [] sent)
    in
    List.foldl
        (\entry earlier ->
            let
                measurements =
                    entry.entered ega earlier.measurements
            in
            { measurements = measurements
            , stored =
                if entry.reportsToLaterVisit then
                    earlier.stored

                else
                    generatePrenatalDiagnosesFromOwnResults (earlierVisitStoring ega before earlier.stored measurements)
            }
        )
        { measurements = sent, stored = visitDayDiagnoses }
        entries


{-| `afterEntries` for a first visit that recorded nothing else.
-}
storedAfter : ( Int, Int ) -> List LabResultEntry -> EverySet PrenatalDiagnosis
storedAfter ega entries =
    (afterEntries ega [] entries emptyPrenatalMeasurements).stored


{-| A nurse visit after the earlier one, with nothing stored, the given
diagnoses reported to it from lab history, and nothing recorded.
-}
laterNurseVisitAt : ( Int, Int ) -> List PrenatalDiagnosis -> PreviousEncounterData
laterNurseVisitAt ega reported =
    earlierNurseVisitAt ega [] reported emptyPrenatalMeasurements


{-| The next nurse visit at `nextAt`: before it, `before`, the earlier visit at
`earlierAt` as its entries left it, and the visits `after` it.
-}
nextVisitAfter : ( Int, Int ) -> List PreviousEncounterData -> ( Int, Int ) -> EarlierVisitAfter -> List PreviousEncounterData -> AssembledData
nextVisitAfter nextAt before earlierAt earlier after =
    nurseVisitWithReported nextAt
        (before ++ earlierNurseVisitAt earlierAt (EverySet.toList earlier.stored) [] earlier.measurements :: after)
        []


{-| The issue's timeline: the earlier visit at `earlierAt` (a first visit)
with `entries` entered; the later visit two weeks after it, which got
`reported`; on another day, a third visit two weeks after that, where the
second result was entered. The next visit at `nextAt`, read for (high risk
of preeclampsia, Aspirin).
-}
nextVisitOutcome : ( Int, Int ) -> ( Int, Int ) -> PrenatalDiagnosis -> Bool -> List LabResultEntry -> ( Bool, Bool )
nextVisitOutcome earlierAt nextAt reported anotherDay entries =
    let
        ( weeks, days ) =
            earlierAt

        visitsAfter =
            laterNurseVisitAt ( weeks + 2, days ) [ reported ]
                :: (if anotherDay then
                        [ laterNurseVisitAt ( weeks + 4, days ) [] ]

                    else
                        []
                   )
    in
    nextVisitAfter nextAt [] earlierAt (afterEntries earlierAt [] entries emptyPrenatalMeasurements) visitsAfter
        |> highRiskAndAspirinAtVisit


{-| Each second result, named, after the given first entries.
-}
afterEachSecondResult : List LabResultEntry -> List ( String, List LabResultEntry )
afterEachSecondResult firstEntries =
    List.map (\second -> ( second.name, firstEntries ++ [ second ] )) secondResults


{-| Both timings of each second result after the given first entries:
(name and timing, (entries, entered on another day)).
-}
eachSecondResultEitherDay : List LabResultEntry -> List ( String, ( List LabResultEntry, Bool ) )
eachSecondResultEitherDay firstEntries =
    afterEachSecondResult firstEntries
        |> List.concatMap
            (\( name, entries ) ->
                [ ( name ++ ", same sitting", ( entries, False ) )
                , ( name ++ ", another day", ( entries, True ) )
                ]
            )


secondLabHistoryResultTest : Test
secondLabHistoryResultTest =
    describe "a second lab history result for the same earlier visit"
        [ secondResultNextVisitTest
        , secondResultWhicheverAndWheneverTest
        , secondResultGestationalDiabetesTest
        , earlierVisitGainsNoDiabetesTest
        , reportedSyphilisHepatitisBRhesusNotStoredTest
        , secondResultOwnDiagnosisTest
        , otherResultFirstTest
        , diabetesOnOwnLabResultsStillDiagnosedTest
        ]


secondResultNextVisitTest : Test
secondResultNextVisitTest =
    describe "the next nurse visit after a second result"
        [ test "After a diabetic blood sugar result is entered from lab history at a later nurse visit, entering another pending result for the same earlier visit still gives high risk of preeclampsia and Aspirin at the next nurse visit (12 weeks or later)." <|
            -- The issue's steps: the earlier visit at 14 weeks sent blood
            -- sugar and malaria to the lab. At the later visit, at 16 weeks,
            -- the nurse enters 130 for the blood sugar from lab history
            -- (diabetes reported to the later visit), then the malaria
            -- result, positive as in the issue. Next nurse visit at 28 weeks.
            \_ ->
                [ bloodSugarFromLabHistory 130, malariaEntry TestPositive ]
                    |> nextVisitOutcome ( 14, 0 ) ( 28, 0 ) reportedDiabetes False
                    |> Expect.equal ( True, True )
        , test "negative malaria as the second result, next visit at 22 weeks: high risk and Aspirin" <|
            \_ ->
                [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                    |> nextVisitOutcome ( 14, 0 ) ( 22, 0 ) reportedDiabetes False
                    |> Expect.equal ( True, True )
        , test "earlier visit at 12 weeks 0 days, next visit at 16 weeks: high risk and Aspirin" <|
            \_ ->
                [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                    |> nextVisitOutcome ( 12, 0 ) ( 16, 0 ) reportedDiabetes False
                    |> Expect.equal ( True, True )
        , test "guard: earlier visit at 8 weeks, next visit at exactly 12 weeks 0 days: high risk and Aspirin" <|
            -- Before 12 weeks no high risk is diagnosed at the earlier visit
            -- itself, so this already holds today; a fix must keep it.
            \_ ->
                [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                    |> nextVisitOutcome ( 8, 0 ) ( 12, 0 ) reportedDiabetes False
                    |> Expect.equal ( True, True )
        , test "the earlier visit is not the first (a visit at 10 weeks before it): high risk and Aspirin" <|
            \_ ->
                let
                    before =
                        [ earlierNurseVisitAt ( 10, 0 ) [] [] emptyPrenatalMeasurements ]

                    earlier =
                        afterEntries ( 14, 0 ) before [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ] emptyPrenatalMeasurements
                in
                nextVisitAfter ( 22, 0 ) before ( 14, 0 ) earlier [ laterNurseVisitAt ( 16, 0 ) [ reportedDiabetes ] ]
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "the earlier visit also recorded a normal blood pressure: high risk and Aspirin" <|
            \_ ->
                let
                    earlier =
                        afterEntries ( 14, 0 ) [] [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ] (withVitals 115 75 emptyPrenatalMeasurements)
                in
                nextVisitAfter ( 22, 0 ) [] ( 14, 0 ) earlier [ laterNurseVisitAt ( 16, 0 ) [ reportedDiabetes ] ]
                    |> highRiskAndAspirinAtVisit
                    |> Expect.equal ( True, True )
        , test "guard: next visit at 11 weeks 6 days: no preeclampsia risk, no Aspirin" <|
            \_ ->
                let
                    earlier =
                        afterEntries ( 6, 0 ) [] [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ] emptyPrenatalMeasurements
                in
                nextVisitAfter ( 11, 6 ) [] ( 6, 0 ) earlier [ laterNurseVisitAt ( 8, 0 ) [ reportedDiabetes ] ]
                    |> anyRiskAndAspirinAtVisit
                    |> Expect.equal ( False, False )
        ]


secondResultWhicheverAndWheneverTest : Test
secondResultWhicheverAndWheneverTest =
    let
        outcomes earlierAt nextAt reported firstEntries =
            eachSecondResultEitherDay firstEntries
                |> forEachNamed (\( entries, anotherDay ) -> nextVisitOutcome earlierAt nextAt reported anotherDay entries)
    in
    describe "whichever result comes second, whenever"
        [ test "This holds whichever result comes second (urine dipstick, hemoglobin, HIV PCR, HIV, partner HIV or malaria), and whether it is entered in the same sitting or on another day." <|
            -- Earlier visit at 14 weeks; blood sugar 130 entered from lab
            -- history at the visit at 16 weeks; the second result entered in
            -- the same sitting, or at a visit at 18 weeks. Next visit at 22
            -- weeks.
            \_ ->
                let
                    scenarios =
                        outcomes ( 14, 0 ) ( 22, 0 ) reportedDiabetes [ bloodSugarFromLabHistory 130 ]
                in
                scenarios
                    |> Expect.equal (allGive ( True, True ) scenarios)
        , test "two more results after the blood sugar, the last one on another day: high risk and Aspirin" <|
            -- Blood sugar, then malaria in the same sitting, then hemoglobin
            -- at the visit at 18 weeks.
            \_ ->
                [ bloodSugarFromLabHistory 130, malariaEntry TestNegative, hemoglobinEntry 12 ]
                    |> nextVisitOutcome ( 14, 0 ) ( 22, 0 ) reportedDiabetes True
                    |> Expect.equal ( True, True )
        , test "every second result, then all the others too: high risk and Aspirin" <|
            \_ ->
                (bloodSugarFromLabHistory 130 :: secondResults)
                    |> nextVisitOutcome ( 14, 0 ) ( 22, 0 ) reportedDiabetes True
                    |> Expect.equal ( True, True )
        ]


secondResultGestationalDiabetesTest : Test
secondResultGestationalDiabetesTest =
    describe "gestational diabetes reported from lab history"
        [ test "The same holds for a gestational diabetes result." <|
            -- Earlier visit at 24 weeks (gestational diabetes after 20
            -- weeks); blood sugar 130 entered from lab history at the visit
            -- at 26 weeks; each second result in the same sitting or at a
            -- visit at 28 weeks. Next visit at 30 weeks.
            \_ ->
                let
                    scenarios =
                        eachSecondResultEitherDay [ bloodSugarFromLabHistory 130 ]
                            |> forEachNamed (\( entries, anotherDay ) -> nextVisitOutcome ( 24, 0 ) ( 30, 0 ) reportedGestationalDiabetes anotherDay entries)
                in
                scenarios
                    |> Expect.equal (allGive ( True, True ) scenarios)
        , test "earlier visit at 21 weeks 0 days, next visit at 38 weeks: high risk and Aspirin" <|
            \_ ->
                [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                    |> nextVisitOutcome ( 21, 0 ) ( 38, 0 ) reportedGestationalDiabetes False
                    |> Expect.equal ( True, True )
        ]


earlierVisitGainsNoDiabetesTest : Test
earlierVisitGainsNoDiabetesTest =
    let
        -- The diabetes and high risk diagnoses stored on the earlier visit
        -- at `ega` after each second result follows the blood sugar.
        gainedAt ega firstEntries =
            afterEachSecondResult firstEntries
                |> forEachNamed (storedAfter ega >> presentOf diabetesAndHighRiskDiagnoses)
    in
    describe "the earlier visit's own diagnoses"
        [ test "The earlier visit does not gain a diabetes or high risk of preeclampsia diagnosis of its own from the reported blood sugar result." <|
            -- Earlier visit at 14 weeks (diabetes) and at 24 weeks
            -- (gestational diabetes), each second result after blood sugar
            -- 130 from lab history. The list names what was stored.
            \_ ->
                let
                    scenarios =
                        List.concatMap (\ega -> gainedAt ega [ bloodSugarFromLabHistory 130 ]) [ ( 14, 0 ), ( 24, 0 ) ]
                in
                scenarios
                    |> Expect.equal (allGive [] scenarios)
        , test "earlier visit at 12 weeks 0 days, and at 8 weeks (before the risk opens): nothing stored" <|
            \_ ->
                let
                    scenarios =
                        List.concatMap (\ega -> gainedAt ega [ bloodSugarFromLabHistory 130 ]) [ ( 12, 0 ), ( 8, 0 ) ]
                in
                scenarios
                    |> Expect.equal (allGive [] scenarios)
        , test "earlier visit at 20 weeks 6 days (diabetes) and 21 weeks 0 days (gestational diabetes): nothing stored" <|
            \_ ->
                let
                    scenarios =
                        List.concatMap (\ega -> gainedAt ega [ bloodSugarFromLabHistory 130 ]) [ ( 20, 6 ), ( 21, 0 ) ]
                in
                scenarios
                    |> Expect.equal (allGive [] scenarios)
        , test "two more results after the blood sugar: neither save stores diabetes or high risk" <|
            \_ ->
                [ storedAfter ( 14, 0 ) [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                , storedAfter ( 14, 0 ) [ bloodSugarFromLabHistory 130, malariaEntry TestNegative, hemoglobinEntry 12 ]
                ]
                    |> List.map (presentOf diabetesAndHighRiskDiagnoses)
                    |> Expect.equal [ [], [] ]
        , test "the earlier visit is not the first (a visit at 10 weeks before it): nothing stored" <|
            \_ ->
                (afterEntries ( 14, 0 )
                    [ earlierNurseVisitAt ( 10, 0 ) [] [] emptyPrenatalMeasurements ]
                    [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                    emptyPrenatalMeasurements
                ).stored
                    |> presentOf diabetesAndHighRiskDiagnoses
                    |> Expect.equal []
        , test "guard: a high risk of preeclampsia the earlier visit found itself (preeclampsia in a previous pregnancy) stays stored" <|
            \_ ->
                (afterEntries ( 14, 0 )
                    []
                    [ bloodSugarFromLabHistory 130, malariaEntry TestNegative ]
                    (withPreeclampsiaRiskHistory ObstetricHistoryPreeclampsiaPreviousPregnancy Neither emptyPrenatalMeasurements)
                ).stored
                    |> highRiskOfPreeclampsiaIn
                    |> Expect.equal True
        , test "guard: a normal blood sugar (90) from lab history, then each second result: nothing stored" <|
            \_ ->
                let
                    scenarios =
                        gainedAt ( 14, 0 ) [ bloodSugarFromLabHistory 90 ]
                in
                scenarios
                    |> Expect.equal (allGive [] scenarios)
        ]


reportedSyphilisHepatitisBRhesusNotStoredTest : Test
reportedSyphilisHepatitisBRhesusNotStoredTest =
    let
        -- The syphilis, hepatitis B and rhesus diagnoses stored on the
        -- earlier visit at 14 weeks after each second result follows each
        -- of the given entries.
        storedAfterEach firstEntriesList =
            firstEntriesList
                |> List.concatMap
                    (\firstEntries ->
                        afterEachSecondResult firstEntries
                            |> List.map
                                (\( name, entries ) ->
                                    ( String.join ", " (List.map .name firstEntries) ++ ", then " ++ name
                                    , storedAfter ( 14, 0 ) entries
                                        |> presentOf syphilisHepatitisBRhesusDiagnoses
                                    )
                                )
                    )
    in
    describe "syphilis, hepatitis B and rhesus negative reported from lab history"
        [ test "A syphilis, hepatitis B or rhesus negative result reported from lab history is not added to the earlier visit's own diagnoses when a later result is entered for that visit." <|
            -- Each reported result (syphilis with no symptoms and with a
            -- rash, hepatitis B, rhesus negative) entered from lab history
            -- for the earlier visit at 14 weeks, then each second result.
            -- The list names what was stored.
            \_ ->
                let
                    scenarios =
                        storedAfterEach (List.map List.singleton reportedNonDiabetesResults)
                in
                scenarios
                    |> Expect.equal (allGive [] scenarios)
        , test "reported together with the diabetic blood sugar: not stored" <|
            \_ ->
                let
                    scenarios =
                        storedAfterEach (List.map (\reported -> [ bloodSugarFromLabHistory 130, reported ]) reportedNonDiabetesResults)
                in
                scenarios
                    |> Expect.equal (allGive [] scenarios)
        , test "all three reported, then malaria, then hemoglobin on another day: not stored by either save" <|
            \_ ->
                [ storedAfter ( 14, 0 ) (reportedNonDiabetesResults ++ [ malariaEntry TestNegative ])
                , storedAfter ( 14, 0 ) (reportedNonDiabetesResults ++ [ malariaEntry TestNegative, hemoglobinEntry 12 ])
                ]
                    |> List.map (presentOf syphilisHepatitisBRhesusDiagnoses)
                    |> Expect.equal [ [], [] ]
        , test "guard: the same results entered on the earlier visit's own Lab Results page are stored, and stay stored after a second result" <|
            \_ ->
                [ ( syphilisEntry Nothing (EverySet.singleton NoIllnessSymptoms), DiagnosisSyphilisRecurrentPhase )
                , ( hepatitisBEntry Nothing, DiagnosisHepatitisBRecurrentPhase )
                , ( rhesusNegativeEntry Nothing, DiagnosisRhesusNegativeRecurrentPhase )
                ]
                    |> List.map
                        (\( own, diagnosis ) ->
                            ( own.name
                            , ( EverySet.member diagnosis (storedAfter ( 14, 0 ) [ own ])
                              , EverySet.member diagnosis (storedAfter ( 14, 0 ) [ own, malariaEntry TestNegative ])
                              )
                            )
                        )
                    |> Expect.equal
                        [ ( "syphilis on own Lab Results", ( True, True ) )
                        , ( "hepatitis B on own Lab Results", ( True, True ) )
                        , ( "rhesus negative on own Lab Results", ( True, True ) )
                        ]
        ]


secondResultOwnDiagnosisTest : Test
secondResultOwnDiagnosisTest =
    describe "the second result's own diagnosis"
        [ test "The second result's own diagnosis is still recorded on the earlier visit, as today. For example, a positive malaria result gives malaria." <|
            -- Earlier visit at 14 weeks; blood sugar 130 entered from lab
            -- history, then a positive malaria result.
            \_ ->
                storedAfter ( 14, 0 ) [ bloodSugarFromLabHistory 130, malariaEntry TestPositive ]
                    |> EverySet.member DiagnosisMalariaRecurrentPhase
                    |> Expect.equal True
        , test "hemoglobin 9 gives moderate anemia; a positive HIV result gives HIV" <|
            \_ ->
                [ ( hemoglobinEntry 9, DiagnosisModerateAnemiaRecurrentPhase )
                , ( hivEntry TestPositive, DiagnosisHIVRecurrentPhase )
                ]
                    |> List.map (\( second, diagnosis ) -> EverySet.member diagnosis (storedAfter ( 14, 0 ) [ bloodSugarFromLabHistory 130, second ]))
                    |> Expect.equal [ True, True ]
        , test "positive malaria at an earlier visit at 24 weeks (gestational diabetes reported): malaria" <|
            \_ ->
                storedAfter ( 24, 0 ) [ bloodSugarFromLabHistory 130, malariaEntry TestPositive ]
                    |> EverySet.member DiagnosisMalariaRecurrentPhase
                    |> Expect.equal True
        , test "positive malaria after a reported syphilis result: malaria" <|
            \_ ->
                storedAfter ( 14, 0 ) [ syphilisEntry (Just laterVisitId) (EverySet.singleton NoIllnessSymptoms), malariaEntry TestPositive ]
                    |> EverySet.member DiagnosisMalariaRecurrentPhase
                    |> Expect.equal True
        , test "positive malaria, then a positive HIV result on another day: both stay stored" <|
            \_ ->
                storedAfter ( 14, 0 ) [ bloodSugarFromLabHistory 130, malariaEntry TestPositive, hivEntry TestPositive ]
                    |> presentOf [ DiagnosisHIVRecurrentPhase, DiagnosisMalariaRecurrentPhase ]
                    |> Expect.equal [ DiagnosisHIVRecurrentPhase, DiagnosisMalariaRecurrentPhase ]
        ]


otherResultFirstTest : Test
otherResultFirstTest =
    describe "the other result first, the blood sugar second"
        [ test "Entering the other result first and the diabetic blood sugar second behaves as today: high risk of preeclampsia and Aspirin at the next visit." <|
            -- Earlier visit at 14 weeks; each other result entered first,
            -- then blood sugar 130 from lab history at the visit at 16
            -- weeks, in the same sitting or on another day. Next visit at 22
            -- weeks.
            \_ ->
                let
                    scenarios =
                        secondResults
                            |> List.concatMap
                                (\first ->
                                    [ ( first.name ++ ", same sitting", nextVisitOutcome ( 14, 0 ) ( 22, 0 ) reportedDiabetes False [ first, bloodSugarFromLabHistory 130 ] )
                                    , ( first.name ++ ", another day", nextVisitOutcome ( 14, 0 ) ( 22, 0 ) reportedDiabetes True [ first, bloodSugarFromLabHistory 130 ] )
                                    ]
                                )
                in
                scenarios
                    |> Expect.equal (allGive ( True, True ) scenarios)
        , test "gestational diabetes: an earlier visit at 24 weeks, malaria first: high risk and Aspirin at 30 weeks" <|
            \_ ->
                [ malariaEntry TestNegative, bloodSugarFromLabHistory 130 ]
                    |> nextVisitOutcome ( 24, 0 ) ( 30, 0 ) reportedGestationalDiabetes False
                    |> Expect.equal ( True, True )
        , test "positive malaria first: the earlier visit stores malaria and no diabetes or high risk" <|
            \_ ->
                storedAfter ( 14, 0 ) [ malariaEntry TestPositive, bloodSugarFromLabHistory 130 ]
                    |> (\stored -> ( EverySet.member DiagnosisMalariaRecurrentPhase stored, presentOf diabetesAndHighRiskDiagnoses stored ))
                    |> Expect.equal ( True, [] )
        ]


diabetesOnOwnLabResultsStillDiagnosedTest : Test
diabetesOnOwnLabResultsStillDiagnosedTest =
    let
        -- (the given diabetes stored, high risk of preeclampsia stored)
        diabetesAndRisk diabetes stored =
            ( EverySet.member diabetes stored, highRiskOfPreeclampsiaIn stored )
    in
    describe "diabetes entered on the visit's own Lab Results page"
        [ test "Diabetes entered on a visit's own Lab Results page still diagnoses diabetes and high risk of preeclampsia at that visit, as today." <|
            -- Blood sugar 130 entered on the visit's own Lab Results page,
            -- at 14 weeks (diabetes) and at 24 weeks (gestational diabetes).
            \_ ->
                [ diabetesAndRisk DiagnosisDiabetesRecurrentPhase (storedAfter ( 14, 0 ) [ bloodSugarEnteredOnOwnPage 130 ])
                , diabetesAndRisk DiagnosisGestationalDiabetesRecurrentPhase (storedAfter ( 24, 0 ) [ bloodSugarEnteredOnOwnPage 130 ])
                ]
                    |> Expect.equal [ ( True, True ), ( True, True ) ]
        , test "own Lab Results at exactly 12 weeks 0 days: diabetes and high risk" <|
            \_ ->
                storedAfter ( 12, 0 ) [ bloodSugarEnteredOnOwnPage 130 ]
                    |> diabetesAndRisk DiagnosisDiabetesRecurrentPhase
                    |> Expect.equal ( True, True )
        , test "own Lab Results blood sugar, then each second result: diabetes and high risk stay stored" <|
            \_ ->
                let
                    scenarios =
                        afterEachSecondResult [ bloodSugarEnteredOnOwnPage 130 ]
                            |> forEachNamed (storedAfter ( 14, 0 ) >> diabetesAndRisk DiagnosisDiabetesRecurrentPhase)
                in
                scenarios
                    |> Expect.equal (allGive ( True, True ) scenarios)
        , test "a second result first, then the blood sugar on own Lab Results: diabetes and high risk" <|
            \_ ->
                storedAfter ( 14, 0 ) [ malariaEntry TestNegative, bloodSugarEnteredOnOwnPage 130 ]
                    |> diabetesAndRisk DiagnosisDiabetesRecurrentPhase
                    |> Expect.equal ( True, True )
        , test "guard: own Lab Results at 8 weeks: diabetes, and no high risk before 12 weeks" <|
            \_ ->
                storedAfter ( 8, 0 ) [ bloodSugarEnteredOnOwnPage 130 ]
                    |> diabetesAndRisk DiagnosisDiabetesRecurrentPhase
                    |> Expect.equal ( True, False )
        ]


{-| Outside Care on a reopened record, driven through the Prenatal page's own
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
            toEntityUuid "encounter"

        save =
            toOutsideCareValueWithDefault NoPrenatalDiagnosis

        -- Saved with "seen at another facility" No.
        savedNotSeen =
            save Nothing { emptyOutsideCareForm | seenAtAnotherFacility = Just False }

        -- Saved with new diagnosis Yes (malaria and chronic hypertension),
        -- medicine given Yes with Coartem and Methyldopa, follow-up Yes.
        savedGivenMedicine =
            save Nothing
                { emptyOutsideCareForm
                    | seenAtAnotherFacility = Just True
                    , givenNewDiagnosis = Just True
                    , givenMedicine = Just True
                    , plannedFollowUp = Just True
                    , diagnoses = Just [ DiagnosisMalariaInitialPhase, DiagnosisChronicHypertensionImmediate ]
                    , malariaMedications = Just [ OutsideCareMedicationCoartem ]
                    , hypertensionMedications = Just [ OutsideCareMedicationMethyldopa2 ]
                }

        outsideCareFormAfter saved msgs =
            let
                db =
                    { emptyModelIndexedDb
                        | prenatalMeasurements =
                            Dict.singleton encounterId
                                (RemoteData.Success { emptyPrenatalMeasurements | outsideCare = Maybe.andThen wrapMeasurement saved })
                    }
            in
            List.foldl
                (\msg model ->
                    update dummyDate SiteRwanda encounterId db msg model
                        |> (\( updated, _, _ ) -> updated)
                )
                emptyModel
                msgs
                |> .historyData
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
            ( form.diagnoses, ( form.givenMedicine, form.plannedFollowUp ), ( form.malariaMedications, form.hypertensionMedications ) )

        unanswered =
            ( Nothing, ( Nothing, Nothing ), ( Nothing, Nothing ) )
    in
    describe "Outside Care (Prenatal page): a reopened record asks what was never answered"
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
                outsideCareShownAfter savedGivenMedicine (newDiagnosisNoThenYes ++ [ SetOutsideCareDiagnosis DiagnosisChronicHypertensionImmediate ])
                    |> belowNewDiagnosis
                    |> Expect.equal ( Just [ DiagnosisChronicHypertensionImmediate ], ( Nothing, Nothing ), ( Nothing, Nothing ) )
        , test "the same record, No then Yes on \"seen at another facility\", then Yes on \"new diagnosis\": diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered" <|
            \_ ->
                outsideCareShownAfter savedGivenMedicine (seenNoThenYes ++ [ tap setOutsideCareGivenNewDiagnosis True ])
                    |> belowNewDiagnosis
                    |> Expect.equal unanswered
        , test "the same record, No then Yes on \"new diagnosis\", a hypertension diagnosis, follow-up No, medicine given Yes and Carvedilol picked, then saved: stores Carvedilol only, and no follow-up" <|
            \_ ->
                outsideCareStoredAfter savedGivenMedicine
                    (newDiagnosisNoThenYes
                        ++ [ SetOutsideCareDiagnosis DiagnosisChronicHypertensionImmediate
                           , tap setOutsideCarePlannedFollowUp False
                           , tap setOutsideCareGivenMedicine True
                           , SetOutsideCareHypertensionMedication OutsideCareMedicationCarvedilol
                           ]
                    )
                    |> (\stored ->
                            ( TestFixtures.outsideCareMembers .medications stored
                            , TestFixtures.outsideCareMembers .diagnoses stored
                            , TestFixtures.sameListMembers (TestFixtures.outsideCareMembers (.signs >> Just) stored) [ SeenAtAnotherFacility, GivenNewDiagnoses, GivenMedicine ]
                            )
                       )
                    |> Expect.equal ( [ OutsideCareMedicationCarvedilol ], [ DiagnosisChronicHypertensionImmediate ], True )
        , test "reopen a record saved with only the \"other\" diagnosis, so \"medicine given\" was never asked, and tick a diagnosis that asks for medicine: \"medicine given\" is unanswered" <|
            \_ ->
                let
                    savedOther =
                        save Nothing
                            { emptyOutsideCareForm
                                | seenAtAnotherFacility = Just True
                                , givenNewDiagnosis = Just True
                                , plannedFollowUp = Just True
                                , diagnoses = Just [ DiagnosisOther ]
                            }
                in
                (outsideCareShownAfter savedOther [ SetOutsideCareDiagnosis DiagnosisChronicHypertensionImmediate ]).givenMedicine
                    |> Expect.equal Nothing
        , test "the same record with medicine given and follow-up Yes, every saved diagnosis unticked: no diagnosis is shown" <|
            \_ ->
                (outsideCareShownAfter savedGivenMedicine [ SetOutsideCareDiagnosis DiagnosisMalariaInitialPhase, SetOutsideCareDiagnosis DiagnosisChronicHypertensionImmediate ]).diagnoses
                    |> Expect.equal Nothing
        , test "the same record, every diagnosis that asks for medicine unticked and the \"other\" diagnosis ticked, then saved: no medicine given and no medicines are stored" <|
            \_ ->
                outsideCareStoredAfter savedGivenMedicine
                    [ SetOutsideCareDiagnosis DiagnosisMalariaInitialPhase, SetOutsideCareDiagnosis DiagnosisChronicHypertensionImmediate, SetOutsideCareDiagnosis DiagnosisOther ]
                    |> (\stored -> ( TestFixtures.outsideCareMembers .diagnoses stored, TestFixtures.outsideCareMembers .medications stored, TestFixtures.sameListMembers (TestFixtures.outsideCareMembers (.signs >> Just) stored) [ SeenAtAnotherFacility, GivenNewDiagnoses, PlannedFollowUpCareWithSpecialist ] ))
                    |> Expect.equal ( [ DiagnosisOther ], [ NoOutsideCareMedications ], True )
        , test "reopening a saved record and saving without changes keeps every saved answer" <|
            \_ ->
                [ savedNotSeen, savedGivenMedicine ]
                    |> List.map (\saved -> TestFixtures.sameOutsideCare saved (outsideCareStoredAfter saved []))
                    |> Expect.equal [ True, True ]
        ]



-- MATERNAL MENTAL HEALTH: WHERE A NURSE'S VISIT REFERS THE WOMAN
--
-- The oracle is the requirement: a result that shows depression or a suicide
-- risk refers to the mental health specialist, and to the hospital when there
-- is none at the health centre. It is the same at postpartum and antenatal
-- visits.
--
-- Each visit is built from the answers, and stores the diagnoses the app makes
-- of them. Questions score 0 to 3: 9-11 is Depression Possible, 12-13 Fairly
-- High Possibility, 14 and up Probable. Any answer but "Never" to question 10
-- (self-harm) is Suicide Risk, whatever the score.


{-| Maternal Mental Health answered, with the answer to "is there a mental
health specialist at the health centre?".
-}
withMentalHealth : Bool -> List ( PrenatalMentalHealthQuestion, PrenatalMentalHealthQuestionOption ) -> PrenatalMeasurements -> PrenatalMeasurements
withMentalHealth specialistAtHC answers measurements =
    { measurements
        | mentalHealth =
            wrapMeasurement
                { signs = Dict.fromList (( MentalHealthQuestion10, MentalHealthQuestionOption0 ) :: answers)
                , specialistAtHC = specialistAtHC
                }
    }


{-| Answers scoring 8, the highest score that is still Depression Not Likely.
-}
depressionNotLikelyAnswers : List ( PrenatalMentalHealthQuestion, PrenatalMentalHealthQuestionOption )
depressionNotLikelyAnswers =
    [ ( MentalHealthQuestion1, MentalHealthQuestionOption3 )
    , ( MentalHealthQuestion2, MentalHealthQuestionOption3 )
    , ( MentalHealthQuestion3, MentalHealthQuestionOption2 )
    ]


{-| Answers scoring 9, the lowest score of Depression Possible.
-}
depressionPossibleAnswers : List ( PrenatalMentalHealthQuestion, PrenatalMentalHealthQuestionOption )
depressionPossibleAnswers =
    [ ( MentalHealthQuestion1, MentalHealthQuestionOption3 )
    , ( MentalHealthQuestion2, MentalHealthQuestionOption3 )
    , ( MentalHealthQuestion3, MentalHealthQuestionOption3 )
    ]


{-| Each result that needs a referral: its name, the answers that give it, and
its diagnosis.
-}
resultsNeedingReferral : List ( String, List ( PrenatalMentalHealthQuestion, PrenatalMentalHealthQuestionOption ), PrenatalDiagnosis )
resultsNeedingReferral =
    [ ( "Depression Possible", depressionPossibleAnswers, DiagnosisDepressionPossible )
    , ( "Fairly High Possibility of Depression"
      , ( MentalHealthQuestion4, MentalHealthQuestionOption3 ) :: depressionPossibleAnswers
      , DiagnosisDepressionHighlyPossible
      )
    , ( "Probable Depression"
      , [ ( MentalHealthQuestion4, MentalHealthQuestionOption3 ), ( MentalHealthQuestion5, MentalHealthQuestionOption2 ) ] ++ depressionPossibleAnswers
      , DiagnosisDepressionProbable
      )
    , ( "Suicide Risk", [ ( MentalHealthQuestion10, MentalHealthQuestionOption1 ) ], DiagnosisSuicideRisk )
    ]


{-| The visit with its own diagnoses stored on it, and any `extra` ones.
-}
storingDiagnosesAnd : List PrenatalDiagnosis -> AssembledData -> AssembledData
storingDiagnosesAnd extra visit =
    let
        encounter =
            visit.encounter
    in
    { visit
        | encounter =
            { encounter
                | diagnoses =
                    generatePrenatalDiagnosesForNurse visit
                        |> EverySet.union (EverySet.fromList extra)
            }
    }


mentalHealthVisit : PrenatalEncounterType -> Bool -> List ( PrenatalMentalHealthQuestion, PrenatalMentalHealthQuestionOption ) -> AssembledData
mentalHealthVisit encounterType specialistAtHC answers =
    emptyPrenatalMeasurements
        |> withMentalHealth specialistAtHC answers
        |> visitOfType encounterType []
        |> storingDiagnosesAnd []


hospitalReferralDiagnoses : AssembledData -> List PrenatalDiagnosis
hospitalReferralDiagnoses =
    diagnosesCausingHospitalReferralByPhase PrenatalEncounterPhaseInitial >> EverySet.toList


{-| What the visit stored, the facilities Next Steps asks about, and the
diagnoses behind the hospital referral.
-}
mentalHealthReferral : AssembledData -> ( List PrenatalDiagnosis, List ReferralFacility, List PrenatalDiagnosis )
mentalHealthReferral visit =
    ( EverySet.toList visit.encounter.diagnoses
    , resolveRequiredReferralFacilities visit
    , hospitalReferralDiagnoses visit
    )


{-| An earlier nurse visit of the pregnancy, at 30 weeks, that diagnosed the
given hypertension and treated it with Methyldopa.
-}
hypertensionInPregnancy : PrenatalDiagnosis -> List PreviousEncounterData
hypertensionInPregnancy diagnosis =
    [ earlierNurseVisitAt ( 30, 0 ) [ diagnosis ] [] (withMethyldopa2 emptyPrenatalMeasurements) ]


mentalHealthReferralTest : Test
mentalHealthReferralTest =
    let
        forEachResult toTest =
            List.map toTest resultsNeedingReferral

        -- 185/115 is high enough for an antenatal visit to send a woman with
        -- known hypertension to hospital.
        highBloodPressure =
            withVitals 185 115 emptyPrenatalMeasurements

        hypertensionOrModeratePreeclampsia =
            earlierHypertensionDiagnoses
                ++ [ DiagnosisModeratePreeclampsiaInitialPhase, DiagnosisModeratePreeclampsiaRecurrentPhase ]

        asksHospital visit =
            resolveRequiredReferralFacilities visit
                |> List.member FacilityHospital
    in
    describe "Maternal Mental Health at a nurse's visit: referral in Next Steps"
        [ describe "At a nurse's postpartum visit with no mental health specialist at the health centre, the result asks for a hospital referral in Next Steps" <|
            forEachResult
                (\( name, answers, diagnosis ) ->
                    test name <|
                        \_ ->
                            mentalHealthVisit NursePostpartumEncounter False answers
                                |> mentalHealthReferral
                                |> Expect.equal ( [ diagnosis ], [ FacilityHospital ], [ diagnosis ] )
                )
        , describe "Postpartum, no specialist: the Send to HC task is offered, and is done only once the hospital referral is answered" <|
            forEachResult
                (\( name, answers, _ ) ->
                    test name <|
                        \_ ->
                            let
                                visit =
                                    mentalHealthVisit NursePostpartumEncounter False answers

                                answered =
                                    { visit
                                        | measurements =
                                            savedReferral { emptyReferralForm | referToHospital = Just True, referralFormHospital = Just True } visit.measurements
                                    }
                            in
                            ( sendToHCExpected visit, sendToHCDone visit, sendToHCDone answered )
                                |> Expect.equal ( True, False, True )
                )
        , describe "With a mental health specialist at the health centre, the postpartum result asks for a referral to the specialist, and not for a hospital referral" <|
            forEachResult
                (\( name, answers, diagnosis ) ->
                    test name <|
                        \_ ->
                            mentalHealthVisit NursePostpartumEncounter True answers
                                |> mentalHealthReferral
                                |> Expect.equal ( [ diagnosis ], [ FacilityMentalHealthSpecialist ], [] )
                )
        , test "Depression Not Likely asks for no referral at the postpartum visit, with or without a specialist" <|
            \_ ->
                [ False, True ]
                    |> List.map (\specialist -> mentalHealthReferral (mentalHealthVisit NursePostpartumEncounter specialist depressionNotLikelyAnswers))
                    |> Expect.equal
                        [ ( [ DiagnosisDepressionNotLikely ], [], [] )
                        , ( [ DiagnosisDepressionNotLikely ], [], [] )
                        ]
        , test "postpartum visit where Maternal Mental Health is not answered yet: no referral" <|
            \_ ->
                visitOfType NursePostpartumEncounter [] emptyPrenatalMeasurements
                    |> storingDiagnosesAnd []
                    |> mentalHealthReferral
                    |> Expect.equal ( [], [], [] )
        , test "postpartum, no specialist, excessive bleeding as well: one hospital referral, for both diagnoses" <|
            \_ ->
                let
                    visit =
                        mentalHealthVisit NursePostpartumEncounter False depressionPossibleAnswers
                            |> storingDiagnosesAnd [ DiagnosisPostpartumExcessiveBleeding ]
                in
                ( resolveRequiredReferralFacilities visit
                , TestFixtures.sameListMembers (hospitalReferralDiagnoses visit) [ DiagnosisDepressionPossible, DiagnosisPostpartumExcessiveBleeding ]
                )
                    |> Expect.equal ( [ FacilityHospital ], True )
        , test "postpartum, with a specialist, excessive bleeding as well: hospital for the bleeding only, specialist for the depression" <|
            \_ ->
                let
                    visit =
                        mentalHealthVisit NursePostpartumEncounter True depressionPossibleAnswers
                            |> storingDiagnosesAnd [ DiagnosisPostpartumExcessiveBleeding ]
                in
                ( resolveRequiredReferralFacilities visit, hospitalReferralDiagnoses visit )
                    |> Expect.equal ( [ FacilityHospital, FacilityMentalHealthSpecialist ], [ DiagnosisPostpartumExcessiveBleeding ] )
        , test "Hypertension diagnosed during the pregnancy does not ask for a hospital referral at the postpartum visit" <|
            -- The blood pressure is still 185/115 at the postpartum visit.
            \_ ->
                hypertensionOrModeratePreeclampsia
                    |> List.map
                        (\diagnosis ->
                            postpartumVisitAfter (hypertensionInPregnancy diagnosis) highBloodPressure
                                |> storingDiagnosesAnd []
                                |> (\visit -> ( resolveRequiredReferralFacilities visit, hospitalReferralDiagnoses visit ))
                        )
                    |> Expect.equal (List.map (always ( [], [] )) hypertensionOrModeratePreeclampsia)
        , test "Hypertension in the pregnancy, and depression at the postpartum visit with no specialist: the hospital referral is for the depression only" <|
            \_ ->
                hypertensionOrModeratePreeclampsia
                    |> List.map
                        (\diagnosis ->
                            withMentalHealth False depressionPossibleAnswers highBloodPressure
                                |> postpartumVisitAfter (hypertensionInPregnancy diagnosis)
                                |> storingDiagnosesAnd []
                                |> hospitalReferralDiagnoses
                        )
                    |> Expect.equal (List.map (always [ DiagnosisDepressionPossible ]) hypertensionOrModeratePreeclampsia)
        , describe "Antenatal visits do not change"
            [ test "no specialist: each result asks for a hospital referral" <|
                \_ ->
                    forEachResult (\( _, answers, _ ) -> mentalHealthReferral (mentalHealthVisit NurseEncounter False answers))
                        |> Expect.equal (forEachResult (\( _, _, diagnosis ) -> ( [ diagnosis ], [ FacilityHospital ], [ diagnosis ] )))
            , test "with a specialist: each result asks for the specialist only" <|
                \_ ->
                    forEachResult (\( _, answers, _ ) -> mentalHealthReferral (mentalHealthVisit NurseEncounter True answers))
                        |> Expect.equal (forEachResult (\( _, _, diagnosis ) -> ( [ diagnosis ], [ FacilityMentalHealthSpecialist ], [] )))
            , test "Depression Not Likely: no referral" <|
                \_ ->
                    mentalHealthVisit NurseEncounter False depressionNotLikelyAnswers
                        |> mentalHealthReferral
                        |> Expect.equal ( [ DiagnosisDepressionNotLikely ], [], [] )
            , test "hypertension diagnosed at an earlier visit, 185/115 today: hospital referral" <|
                -- The same history and reading as in the postpartum test above.
                \_ ->
                    hypertensionOrModeratePreeclampsia
                        |> List.map
                            (\diagnosis ->
                                nurseVisitAt ( 34, 0 ) (hypertensionInPregnancy diagnosis) [] highBloodPressure
                                    |> storingDiagnosesAnd []
                                    |> asksHospital
                            )
                        |> Expect.equal (List.map (always True) hypertensionOrModeratePreeclampsia)
            ]
        ]
