module Measurement.Test exposing (all)

import Activity.Model
import App.Model
import AssocList as Dict
import Backend.ChildScoreboardEncounter.Model exposing (emptyChildScoreboardEncounter)
import Backend.Clinic.Model exposing (ClinicType(..))
import Backend.Entities exposing (IndividualEncounterParticipantId, PersonId)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..), emptyIndividualEncounterParticipant)
import Backend.Measurement.Model
    exposing
        ( AdministrationNote(..)
        , AdverseEvent(..)
        , BloodSmearResult(..)
        , ChildNutritionSign(..)
        , ColorAlertIndication(..)
        , CreatinineTestValue
        , HIVTestValue
        , HbA1cTestValue
        , HealthEducationSign(..)
        , HealthEducationValue
        , HeightInCm(..)
        , LiverFunctionTestValue
        , MalariaTestValue
        , MedicalCondition(..)
        , MuacInCm(..)
        , NCDASign(..)
        , NCDAValue
        , NutritionAssessment(..)
        , NutritionFeedingSign(..)
        , NutritionSupplementType(..)
        , OutsideCareMedication(..)
        , OutsideCareSign(..)
        , OutsideCareValue
        , PartnerHIVTestValue
        , PrenatalHIVSign(..)
        , ReasonForNonReferral(..)
        , ReasonForNotProvidingHealthEducation(..)
        , ReasonForNotTaking(..)
        , ReceiveOption(..)
        , ReferralFacility(..)
        , SendToHCSign(..)
        , SendToHCValue
        , SkippedForm(..)
        , StuntingLevel(..)
        , TestExecutionNote(..)
        , TestPrerequisite(..)
        , TestResult(..)
        , TreatmentOngoingSign(..)
        , TreatmentOngoingValue
        , VaccineDose(..)
        , WeightInGrm(..)
        , WeightInKg(..)
        , WellChildVaccineType(..)
        , emptyChildMeasurements
        )
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.NutritionEncounter.Model
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounterType(..), emptyPrenatalEncounter)
import Backend.PrenatalEncounter.Types exposing (PrenatalDiagnosis(..))
import Backend.PrenatalEncounter.Utils exposing (lmpToEDDDate)
import Backend.Session.Model exposing (EditableSession)
import Backend.WellChildEncounter.Model
import Date exposing (Date, Unit(..))
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (Html, div)
import Html.Attributes
import LocalData exposing (LocalData(..))
import Measurement.Model exposing (ModelChild, MsgChild(..), NCDAContentConfig, NCDAData, NCDAForm, NCDAStep(..), OutMsgChild(..), OutsideCareForm, OutsideCareStep(..), RangedMeasurement(..), emptyCreatinineResultForm, emptyHIVTestForm, emptyHIVTestUniversalForm, emptyHbA1cTestForm, emptyHealthEducationForm, emptyHeightForm, emptyHepatitisBTestForm, emptyLiverFunctionResultForm, emptyMalariaResultForm, emptyMalariaTestForm, emptyModelChild, emptyNCDAData, emptyNCDAForm, emptyNutritionFeedingForm, emptyOngoingTreatmentReviewForm, emptyOutsideCareForm, emptyPartnerHIVResultForm, emptyPartnerHIVTestForm, emptyPregnancyTestForm, emptyRandomBloodSugarTestUniversalForm, emptySendToHCForm)
import Measurement.Update exposing (updateChild)
import Measurement.Utils
    exposing
        ( OutsideCareConfig
        , ancVisitDateForMonth
        , birthWeightOutsideConstraints
        , bloodGlucoseOutOfRange
        , bloodGlucoseSaveMsgs
        , bornUnderweightByBirthWeight
        , creatinineResultFormWithDefault
        , generateGroupNutritionAssessmentEntries
        , generateIndividualNutritionAssessmentEntries
        , generateVaccinationProgressDictByChildScoreboard
        , getAllDosesForVaccine
        , getInputConstraintsHeight
        , getInputConstraintsMuac
        , getInputConstraintsWeight
        , getIntervalForVaccine
        , hba1cSaveMsgs
        , hba1cTestFormWithDefault
        , healthEducationFormWithDefault
        , heightFormWithDefault
        , hivTestFormWithDefault
        , initialVaccinationDateByBirthDate
        , knownAsPositiveUpdate
        , knownAsPositiveUpdateHIVTest
        , knownAsPositiveUpdatePartnerHIVTest
        , liverFunctionResultFormWithDefault
        , malariaResultFormWithDefault
        , malariaTestFormWithDefault
        , mergeVaccinationProgressDicts
        , ncdaFormWithDefault
        , ncdaMeasurementsOutOfRange
        , nextVaccinationDataForVaccine
        , ongoingTreatmentReviewFormWithDefault
        , outOfRangeAsEntered
        , outsideCareFormInputsAndTasks
        , outsideCareFormWithDefault
        , partnerHIVResultFormWithDefault
        , rdtKnownAsPositiveUpdate
        , rdtTestPerformedUpdate
        , sendToHCFormWithDefault
        , setNCDAStep
        , setOutsideCareGivenMedicine
        , setOutsideCareGivenNewDiagnosis
        , setOutsideCarePlannedFollowUp
        , setOutsideCareSeenAtAnotherFacility
        , showNCDAMeasurementOutOfRange
        , toHIVTestValueUniversalWithDefault
        , toHIVTestValueWithDefault
        , toHbA1cTestValueWithDefault
        , toHealthEducationValueWithDefault
        , toHepatitisBTestValueWithDefault
        , toMalariaResultValueWithDefault
        , toMalariaTestValueWithDefault
        , toNCDAValueWithDefault
        , toNutritionFeedingValueWithDefault
        , toOngoingTreatmentReviewValueWithDefault
        , toOutsideCareValueWithDefault
        , toPartnerHIVTestValueWithDefault
        , toPregnancyTestValueWithDefault
        , toRandomBloodSugarTestValueUniversalWithDefault
        , toSendToHCValueWithDefault
        , treatmentReviewInputsAndTasks
        )
import Measurement.View exposing (healthEducationFormInputsAndTasks, measurementOutOfRangePopup, nutritionFeedingInputsAndTasks, sendToFacilityInputsAndTasks, viewChild, viewColorAlertIndication, viewNCDAContent)
import Pages.ChildScoreboard.Activity.Model as ChildScoreboardActivity
import Pages.ChildScoreboard.Activity.Update as ChildScoreboardActivityUpdate
import Pages.NCD.Activity.Utils
import Pages.Nutrition.Activity.Model as NutritionActivity
import Pages.Nutrition.Activity.Update as NutritionActivityUpdate
import Pages.Prenatal.Utils
import Pages.Utils exposing (setMultiSelectInputValue)
import Pages.WellChild.Activity.Model as WellChildActivity
import Pages.WellChild.Activity.Update as WellChildActivityUpdate
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (fromEntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event exposing (Event)
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute, class, classes, containing, selected, tag, text)
import TestFixtures exposing (VisitWithDates, finishedVisit, groupMeasurementsOfVisits, nutritionMeasurementsOfVisit, sameListMembers, sameOutsideCare, testChild, testParticipant, wellChildMeasurementsOfVisit, wrapMeasurement)
import Time exposing (Month(..))
import Translate
import Translate.Model exposing (Language(..))
import ZScore.Model


viewChildFormsTest : Test
viewChildFormsTest =
    test "Re-implement viewChildFormsTest" <|
        always Expect.pass


viewMotherFormsTest : Test
viewMotherFormsTest =
    test "Re-implement viewMotherFormsTest" <|
        always Expect.pass


viewColorAlertIndicationTest : Test
viewColorAlertIndicationTest =
    describe "viewColorAlertIndication"
        [ test "red" <|
            \_ ->
                viewColorAlertIndication English ColorAlertRed
                    |> Query.fromHtml
                    |> Query.has
                        [ classes [ "label-red" ]
                        , text "RED"
                        ]
        , test "yellow" <|
            \_ ->
                viewColorAlertIndication English ColorAlertYellow
                    |> Query.fromHtml
                    |> Query.has
                        [ classes [ "label-yellow" ]
                        , text "YELLOW"
                        ]
        , test "green" <|
            \_ ->
                viewColorAlertIndication English ColorAlertGreen
                    |> Query.fromHtml
                    |> Query.has
                        [ classes [ "label-green" ]
                        , text "GREEN"
                        ]
        ]


{-| Vaccine scheduling tests.

ORACLE: the "Standard Pediatric Visit" tab of the clinical sheet (Rwanda
schedule). Each [sheet]-marked expectation is taken from that sheet, not from
the code. [CODE]-marked cases are not covered by the sheet; they pin current
code behavior (findings, not oracle matches).

-}
getIntervalForVaccineTest : Test
getIntervalForVaccineTest =
    describe "getIntervalForVaccine"
        [ test "Rwanda OPV - sheet: no sooner than 28 days between doses (= 4 weeks)" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineOPV
                    |> Expect.equal ( 4, Weeks )
        , test "Rwanda DTP - sheet: 28 days between doses (= 4 weeks)" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineDTP
                    |> Expect.equal ( 4, Weeks )
        , test "Rwanda PCV13 - sheet: 28 days between doses (= 4 weeks)" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccinePCV13
                    |> Expect.equal ( 4, Weeks )
        , test "Rwanda Rotarix - sheet: 28 days between doses (= 4 weeks)" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineRotarix
                    |> Expect.equal ( 4, Weeks )
        , test "Rwanda HPV - sheet: 6 months between doses" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineHPV
                    |> Expect.equal ( 6, Months )
        , test "Rwanda MR - sheet: doses 9mo -> 15mo (= 6 months apart)" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineMR
                    |> Expect.equal ( 6, Months )
        , test "Rwanda BCG - sheet: single dose (interval 0)" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineBCG
                    |> Expect.equal ( 0, Days )
        , test "[CODE] Burundi MR - sheet is Rwanda; Burundi interval differs (9 months)" <|
            \_ ->
                getIntervalForVaccine SiteBurundi VaccineMR
                    |> Expect.equal ( 9, Months )
        , test "[CODE] Rwanda IPV - placeholder 0; real 2nd-dose interval is special-cased per issue #1426" <|
            \_ ->
                getIntervalForVaccine SiteRwanda VaccineIPV
                    |> Expect.equal ( 0, Days )
        ]


getAllDosesForVaccineTest : Test
getAllDosesForVaccineTest =
    describe "getAllDosesForVaccine (Rwanda)"
        [ test "OPV, initialOpvAdministered=True - sheet: 4 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineOPV
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        , VaccineDoseThird
                        , VaccineDoseFourth
                        ]
        , test "[CODE] OPV, initialOpvAdministered=False - without the birth dose, 3 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda False VaccineOPV
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        , VaccineDoseThird
                        ]
        , test "DTP - sheet: 3 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineDTP
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        , VaccineDoseThird
                        ]
        , test "PCV13 - sheet: 3 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccinePCV13
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        , VaccineDoseThird
                        ]
        , test "Rotarix - sheet: 2 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineRotarix
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        ]
        , test "MR - sheet: 2 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineMR
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        ]
        , test "HPV - sheet: 2 doses" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineHPV
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        ]
        , test "BCG - sheet: 1 dose" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineBCG
                    |> Expect.equal
                        [ VaccineDoseFirst ]
        , test "[CODE] IPV - sheet shows only 1 IPV dose at 14wk; code adds a 2nd dose for Rwanda per issue #1426" <|
            \_ ->
                getAllDosesForVaccine SiteRwanda True VaccineIPV
                    |> Expect.equal
                        [ VaccineDoseFirst
                        , VaccineDoseSecond
                        ]
        ]


nextVaccinationDataForVaccineTest : Test
nextVaccinationDataForVaccineTest =
    let
        birthDate =
            Date.fromCalendarDate 2026 Time.Jan 1

        lastDoseDate =
            Date.fromCalendarDate 2026 Time.Jun 1

        -- Rwanda gives three doses of DTP, four weeks apart.
        nextDTPDose dose =
            nextVaccinationDataForVaccine SiteRwanda (Just birthDate) VaccineDTP False lastDoseDate dose
    in
    describe "nextVaccinationDataForVaccine (Rwanda, DTP)"
        [ test "a dose is due while the doses given are short of the three expected" <|
            \_ ->
                nextDTPDose VaccineDoseSecond
                    |> Expect.equal
                        (Just ( VaccineDoseThird, Date.fromCalendarDate 2026 Time.Jun 29 ))
        , test "no dose is due once the third has been given" <|
            \_ ->
                nextDTPDose VaccineDoseThird
                    |> Expect.equal Nothing
        , test "no dose is due when more doses are recorded than the three expected" <|
            \_ ->
                -- A record holding a fourth dose has no dose left to receive.
                -- Read as still owing one, the child is behind from the day the
                -- dose that does not exist falls due, and nothing clears it.
                nextDTPDose VaccineDoseFourth
                    |> Expect.equal Nothing
        ]


mergeVaccinationProgressDictsTest : Test
mergeVaccinationProgressDictsTest =
    let
        date day month year =
            Date.fromCalendarDate year month day

        wellChildProgress doses =
            Dict.fromList [ ( VaccineOPV, Dict.fromList doses ), ( VaccineBCG, Dict.empty ) ]

        -- The OPV doses of a child followed by both Well Child and Child Scoreboard.
        mergedOPVDoses wellChildDoses childScoreboardDoses =
            mergeVaccinationProgressDicts
                (wellChildProgress wellChildDoses)
                (Dict.fromList [ ( VaccineOPV, Dict.fromList childScoreboardDoses ), ( VaccineBCG, Dict.empty ) ])
                |> Dict.get VaccineOPV
                |> Maybe.map Dict.toList

        firstTwoDoses =
            [ ( VaccineDoseFirst, date 1 Oct 2025 ), ( VaccineDoseSecond, date 15 Aug 2026 ) ]
    in
    describe "mergeVaccinationProgressDicts"
        [ test "keeps the doses in dose order for a child followed by one program" <|
            \_ ->
                mergeVaccinationProgressDicts (wellChildProgress firstTwoDoses) Dict.empty
                    |> Dict.get VaccineOPV
                    |> Maybe.map Dict.toList
                    |> Expect.equal (Just firstTwoDoses)
        , test "keeps the doses in dose order when the other program has none" <|
            \_ ->
                mergedOPVDoses firstTwoDoses []
                    |> Expect.equal (Just firstTwoDoses)
        , test "puts doses recorded by both programs in dose order" <|
            \_ ->
                mergedOPVDoses
                    [ ( VaccineDoseFirst, date 1 Oct 2025 ), ( VaccineDoseThird, date 20 Sep 2026 ) ]
                    [ ( VaccineDoseSecond, date 15 Aug 2026 ) ]
                    |> Expect.equal
                        (Just
                            [ ( VaccineDoseFirst, date 1 Oct 2025 )
                            , ( VaccineDoseSecond, date 15 Aug 2026 )
                            , ( VaccineDoseThird, date 20 Sep 2026 )
                            ]
                        )
        , test "keeps the later date of a dose both programs recorded" <|
            \_ ->
                mergedOPVDoses
                    [ ( VaccineDoseFirst, date 1 Oct 2025 ) ]
                    [ ( VaccineDoseFirst, date 3 Oct 2025 ) ]
                    |> Expect.equal (Just [ ( VaccineDoseFirst, date 3 Oct 2025 ) ])
        ]


initialVaccinationDateByBirthDateTest : Test
initialVaccinationDateByBirthDateTest =
    let
        birthDate =
            Date.fromCalendarDate 2020 Time.Jan 1

        -- For dose-1 cases dosesInterval is 0, so the empty progress dict is
        -- never consulted. VaccinationProgressDict is an AssocList.Dict.
        emptyProgress =
            Dict.empty

        firstDoseDate vaccineType =
            initialVaccinationDateByBirthDate SiteRwanda birthDate True emptyProgress ( vaccineType, VaccineDoseFirst )
    in
    describe "initialVaccinationDateByBirthDate (Rwanda, dose 1 start age)"
        [ test "BCG - sheet: birth" <|
            \_ ->
                firstDoseDate VaccineBCG
                    |> Expect.equal birthDate
        , test "OPV - sheet: birth" <|
            \_ ->
                firstDoseDate VaccineOPV
                    |> Expect.equal birthDate
        , test "DTP - sheet: 6 weeks" <|
            \_ ->
                firstDoseDate VaccineDTP
                    |> Expect.equal (Date.add Weeks 6 birthDate)
        , test "PCV13 - sheet: 6 weeks" <|
            \_ ->
                firstDoseDate VaccinePCV13
                    |> Expect.equal (Date.add Weeks 6 birthDate)
        , test "Rotarix - sheet: 6 weeks" <|
            \_ ->
                firstDoseDate VaccineRotarix
                    |> Expect.equal (Date.add Weeks 6 birthDate)
        , test "IPV - sheet: 14 weeks" <|
            \_ ->
                firstDoseDate VaccineIPV
                    |> Expect.equal (Date.add Weeks 14 birthDate)
        , test "MR - sheet: 36 weeks / 9 months" <|
            \_ ->
                firstDoseDate VaccineMR
                    |> Expect.equal (Date.add Weeks 36 birthDate)
        , test "HPV - sheet: 12 years" <|
            \_ ->
                firstDoseDate VaccineHPV
                    |> Expect.equal (Date.add Years 12 birthDate)
        , test "[CODE] MR dose 2 - 36wk + 6mo (~14.3mo); sheet says 15 months (~3-week precision gap)" <|
            \_ ->
                initialVaccinationDateByBirthDate SiteRwanda birthDate True emptyProgress ( VaccineMR, VaccineDoseSecond )
                    |> Expect.equal (Date.add Months 6 (Date.add Weeks 36 birthDate))
        ]


updateChildSetMuacTest : Test
updateChildSetMuacTest =
    -- The NCDA MUAC field stores cm. At Burundi the nurse enters mm, so the
    -- group-session input handler must divide by 10 (like every other MUAC
    -- field) rather than store the typed value verbatim.
    describe "updateChild SetMuac (group NCDA MUAC input is site-aware)"
        [ test "Burundi: entering 125 (mm) stores 12.5 cm" <|
            \_ ->
                let
                    ( model, _, _ ) =
                        updateChild SiteBurundi (SetMuac "125") emptyModelChild
                in
                model.ncdaData.form.muac
                    |> Expect.equal (Just (MuacInCm 12.5))
        , test "Rwanda: entering 12.5 (cm) stores 12.5 cm unchanged" <|
            \_ ->
                let
                    ( model, _, _ ) =
                        updateChild SiteRwanda (SetMuac "12.5") emptyModelChild
                in
                model.ncdaData.form.muac
                    |> Expect.equal (Just (MuacInCm 12.5))
        ]


{-| The treatment question is asked only while the MUAC is off. An answer the
form kept from before the MUAC changed would be saved behind a hidden question,
for a child the form no longer calls malnourished.
-}
ncdaTreatmentAnswerSavedTest : Test
ncdaTreatmentAnswerSavedTest =
    let
        treatedSaved saved form =
            toNCDAValueWithDefault saved form
                |> Maybe.map (.signs >> EverySet.member TreatedForAcuteMalnutrition)

        answeredYes =
            { emptyNCDAForm | treatedForAcuteMalnutrition = Just True }

        savedWithOffMuac =
            Just
                { signs = EverySet.singleton TreatedForAcuteMalnutrition
                , birthWeight = Nothing
                , ancVisitsDates = EverySet.empty
                , receivesVitaminA = Nothing
                , stuntingLevel = Nothing
                , weight = Nothing
                , muac = Just (MuacInCm 11)
                }
    in
    describe "the treatment answer and the MUAC it was asked for"
        [ test "an answer is saved while the MUAC is off" <|
            \_ ->
                treatedSaved Nothing { answeredYes | muac = Just (MuacInCm 11) }
                    |> Expect.equal (Just True)
        , test "an answer kept from before the MUAC was corrected to green is not saved" <|
            \_ ->
                treatedSaved Nothing { answeredYes | muac = Just (MuacInCm 14) }
                    |> Expect.equal (Just False)
        , test "an answer kept from before the saved MUAC was marked not taken is not saved" <|
            \_ ->
                treatedSaved savedWithOffMuac { answeredYes | muacNotTaken = Just True }
                    |> Expect.equal (Just False)
        , test "a saved answer is not saved again once the MUAC on the form is green" <|
            \_ ->
                treatedSaved savedWithOffMuac { emptyNCDAForm | muac = Just (MuacInCm 14) }
                    |> Expect.equal (Just False)
        ]


ncdaMeasurementsOutOfRangeTest : Test
ncdaMeasurementsOutOfRangeTest =
    -- The form may only be stopped over a measurement the nurse can actually
    -- reach. Each of these questions is asked only in some circumstances, and a
    -- value saved earlier stays on the form even once its question is gone, so
    -- a form stopped over one it does not show could not be left at all. Every
    -- condition is checked on its own here for that reason.
    let
        allSteps =
            [ NCDAStepAntenatalCare
            , NCDAStepNutritionAssessment
            , NCDAStepUniversalInterventions
            ]

        newbornExamWithoutBirthWeight =
            Nothing

        newbornExamWithBirthWeight =
            Just
                { expectedDateConcluded = Date.fromCalendarDate 2020 Jan 1
                , deliveryComplications = EverySet.empty
                , signs = EverySet.empty
                , apgarOneMin = Nothing
                , apgarFiveMin = Nothing
                , birthWeight = Just (WeightInGrm 3000)
                , birthLength = Nothing
                , birthDefects = EverySet.empty
                }
    in
    describe "ncdaMeasurementsOutOfRange"
        [ describe "the birth weight, asked on the Antenatal Care step"
            [ test "a weight in kilograms is named, on the step that asks it" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | birthWeight = Just (WeightInGrm 3) }
                        |> Expect.equal [ ( MeasurementBirthWeight, NCDAStepAntenatalCare ) ]
            , test "a weight in grams is not named" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | birthWeight = Just (WeightInGrm 3000) }
                        |> Expect.equal []
            , test "without that step it is not named, though the form still holds it" <|
                -- The step is dropped once an NCDA was filled before, and the
                -- weight saved then is still on the form. There is no field to
                -- correct it, so stopping here would leave the form unsavable.
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda [ NCDAStepNutritionAssessment ] newbornExamWithoutBirthWeight True { emptyNCDAForm | birthWeight = Just (WeightInGrm 3) }
                        |> Expect.equal []
            , test "when the newborn exam already recorded one, it is not asked and not named" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithBirthWeight True { emptyNCDAForm | birthWeight = Just (WeightInGrm 3) }
                        |> Expect.equal []
            ]
        , describe "the weight, asked on the Nutrition Assessment step"
            [ test "a weight in grams is named, on the step that asks it" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | weight = Just (WeightInKg 8500) }
                        |> Expect.equal [ ( MeasurementWeight, NCDAStepNutritionAssessment ) ]
            , test "a weight in kilograms is not named" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | weight = Just (WeightInKg 8.5) }
                        |> Expect.equal []
            , test "at a health centre that step is not asked, so it is not named" <|
                -- The step is only part of the form when the NCDA is filled by
                -- a CHW, and a weight saved earlier is still on the form.
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda [ NCDAStepAntenatalCare ] newbornExamWithoutBirthWeight True { emptyNCDAForm | weight = Just (WeightInKg 8500) }
                        |> Expect.equal []
            , test "a form holding no weight is not named" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True emptyNCDAForm
                        |> Expect.equal []
            ]
        , describe "the MUAC, asked from six months of age"
            [ test "a MUAC in millimetres is named, on the step that asks it" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | muac = Just (MuacInCm 125) }
                        |> Expect.equal [ ( MeasurementMuac, NCDAStepNutritionAssessment ) ]
            , test "a MUAC in centimetres is not named" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | muac = Just (MuacInCm 12.5) }
                        |> Expect.equal []
            , test "under six months it is not asked, so it is not named" <|
                -- The exact regression this had three times before: the MUAC
                -- input is only drawn from six months, and gating on a value
                -- the form never shows deadened the button with nothing on
                -- screen to correct.
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight False { emptyNCDAForm | muac = Just (MuacInCm 125) }
                        |> Expect.equal []
            , test "Burundi: a form holding 12.5 cm is 125 mm there, so it is not named" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteBurundi allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | muac = Just (MuacInCm 12.5) }
                        |> Expect.equal []
            , test "Burundi: a form holding 1.25 cm is 12.5 mm there, below the range" <|
                \_ ->
                    ncdaMeasurementsOutOfRange SiteBurundi allSteps newbornExamWithoutBirthWeight True { emptyNCDAForm | muac = Just (MuacInCm 1.25) }
                        |> Expect.equal [ ( MeasurementMuac, NCDAStepNutritionAssessment ) ]
            ]
        , describe "saying a measurement could not be taken"
            [ test "empties it, so there is nothing left to be out of range" <|
                -- Ticking the box clears the value, and hydrating a saved form
                -- keeps it cleared. Were either to leave the old value behind,
                -- the form would be stopped by a measurement whose input is not
                -- even drawn.
                \_ ->
                    ncdaFormWithDefault
                        { emptyNCDAForm | weightNotTaken = Just True }
                        (Just
                            { signs = EverySet.empty
                            , birthWeight = Nothing
                            , ancVisitsDates = EverySet.empty
                            , receivesVitaminA = Nothing
                            , stuntingLevel = Nothing
                            , weight = Just (WeightInKg 8500)
                            , muac = Nothing
                            }
                        )
                        |> ncdaMeasurementsOutOfRange SiteRwanda allSteps newbornExamWithoutBirthWeight True
                        |> Expect.equal []
            ]
        , describe "several at once"
            [ test "all are named, in the order the form asks them" <|
                -- The nurse is told about every one, rather than correcting one
                -- and being stopped again by the next.
                \_ ->
                    ncdaMeasurementsOutOfRange SiteRwanda
                        allSteps
                        newbornExamWithoutBirthWeight
                        True
                        { emptyNCDAForm
                            | birthWeight = Just (WeightInGrm 3)
                            , weight = Just (WeightInKg 8500)
                            , muac = Just (MuacInCm 125)
                        }
                        |> Expect.equal
                            [ ( MeasurementBirthWeight, NCDAStepAntenatalCare )
                            , ( MeasurementWeight, NCDAStepNutritionAssessment )
                            , ( MeasurementMuac, NCDAStepNutritionAssessment )
                            ]
            ]
        ]


{-| The warning has to leave the nurse looking at the input it names.

Four pages hold this form and each moves it the same way, which is why the move
is said once and asked for here: dropping it on any one of them would name a
measurement asked on a step she is not on, and nothing else would notice.

-}
showNCDAMeasurementOutOfRangeTest : Test
showNCDAMeasurementOutOfRangeTest =
    let
        onStep step data =
            { data | form = (\form -> { form | step = Just step }) data.form }

        shownAndStep data =
            ( data.showMeasurementOutOfRangePopup, data.form.step )
    in
    describe "showNCDAMeasurementOutOfRange"
        [ test "showing it opens the form on the step that asks for the measurement" <|
            \_ ->
                emptyNCDAData
                    |> onStep NCDAStepInfrastructureEnvironment
                    |> showNCDAMeasurementOutOfRange (Just NCDAStepNutritionAssessment)
                    |> shownAndStep
                    |> Expect.equal ( True, Just NCDAStepNutritionAssessment )
        , test "hiding it leaves the form where it is" <|
            \_ ->
                emptyNCDAData
                    |> onStep NCDAStepNutritionAssessment
                    |> showNCDAMeasurementOutOfRange Nothing
                    |> shownAndStep
                    |> Expect.equal ( False, Just NCDAStepNutritionAssessment )
        , test "hiding it on a form that was never moved leaves it unmoved" <|
            \_ ->
                emptyNCDAData
                    |> showNCDAMeasurementOutOfRange Nothing
                    |> shownAndStep
                    |> Expect.equal ( False, Nothing )
        , test "setNCDAStep moves the form and touches nothing else" <|
            \_ ->
                setNCDAStep NCDAStepTargetedInterventions emptyNCDAData
                    |> shownAndStep
                    |> Expect.equal ( False, Just NCDAStepTargetedInterventions )
        ]


bornUnderweightByBirthWeightTest : Test
bornUnderweightByBirthWeightTest =
    -- Below 2500g the child was born underweight - the threshold the red
    -- callout, the scorecard and the aggregated scorecard all ask for. A weight
    -- that cannot be read answers that we do not know, rather than that the
    -- child was not underweight.
    describe "bornUnderweightByBirthWeight"
        [ test "an ordinary birth weight is not underweight" <|
            \_ ->
                bornUnderweightByBirthWeight (Just (WeightInGrm 3000))
                    |> Expect.equal (Just False)
        , test "a weight below the threshold is underweight" <|
            \_ ->
                bornUnderweightByBirthWeight (Just (WeightInGrm 2300))
                    |> Expect.equal (Just True)
        , test "the threshold itself is not underweight" <|
            \_ ->
                ( bornUnderweightByBirthWeight (Just (WeightInGrm 2499))
                , bornUnderweightByBirthWeight (Just (WeightInGrm 2500))
                )
                    |> Expect.equal ( Just True, Just False )
        , test "the smallest weight that can be read is answered" <|
            \_ ->
                bornUnderweightByBirthWeight (Just (WeightInGrm 300))
                    |> Expect.equal (Just True)
        , test "a weight too small to read is not an answer" <|
            -- Kilograms typed into a grams field, and values that cannot be
            -- interpreted at all. Answering False here would count them as
            -- children known not to be underweight.
            \_ ->
                ( bornUnderweightByBirthWeight (Just (WeightInGrm 299))
                , bornUnderweightByBirthWeight (Just (WeightInGrm 3.2))
                )
                    |> Expect.equal ( Nothing, Nothing )
        , test "a weight that was never taken is not an answer" <|
            \_ ->
                bornUnderweightByBirthWeight Nothing
                    |> Expect.equal Nothing
        ]


birthWeightOutsideConstraintsTest : Test
birthWeightOutsideConstraintsTest =
    -- Birth weight is stored in grams, but is often typed in kilograms. The
    -- kilogram value lands inside the range a weight in grams cannot be, which
    -- is what this reports so that the form can say so and refuse to save.
    describe "birthWeightOutsideConstraints"
        [ test "an ordinary birth weight in grams is inside the range" <|
            \_ ->
                birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 3000))
                    |> Expect.equal False
        , test "a genuinely low birth weight is still inside the range" <|
            \_ ->
                birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 1200))
                    |> Expect.equal False
        , test "the same weight typed in kilograms is outside the range" <|
            \_ ->
                birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 3))
                    |> Expect.equal True
        , test "a weight far above what a newborn can be is outside the range" <|
            \_ ->
                birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 350022))
                    |> Expect.equal True
        , test "the extremes that do occur are accepted" <|
            -- Babies have survived under 500g, and a very large baby can be
            -- over 6000g. Both have to be recordable as they are.
            \_ ->
                ( birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 300))
                , birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 7000))
                )
                    |> Expect.equal ( False, False )
        , test "just outside either end is refused" <|
            \_ ->
                ( birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 299))
                , birthWeightOutsideConstraints SiteRwanda (Just (WeightInGrm 7001))
                )
                    |> Expect.equal ( True, True )
        , test "a weight that has not been entered is not reported" <|
            -- Whether the measurement still has to be taken is answered by the
            -- task count, not here.
            \_ ->
                birthWeightOutsideConstraints SiteRwanda Nothing
                    |> Expect.equal False
        ]


{-| A saved creatinine test with both results filled in, so the tests can check
what happens when the nurse clears one and re-opens the recurrent encounter.
-}
savedCreatinineTest : CreatinineTestValue
savedCreatinineTest =
    { executionNote = TestNoteRunToday
    , executionDate = Just (Date.fromCalendarDate 2024 Time.Jan 1)
    , creatinineResult = Just 1.2
    , bunResult = Just 15
    }


creatinineResultFormWithDefaultTest : Test
creatinineResultFormWithDefaultTest =
    let
        resolve form =
            creatinineResultFormWithDefault form (Just savedCreatinineTest)
    in
    describe "creatinineResultFormWithDefault"
        [ test "a cleared creatinine result stays cleared when the field is dirty" <|
            \_ ->
                resolve { emptyCreatinineResultForm | creatinineResultDirty = True }
                    |> .creatinineResult
                    |> Expect.equal Nothing
        , test "an untouched creatinine result loads from the saved value" <|
            \_ ->
                resolve emptyCreatinineResultForm
                    |> .creatinineResult
                    |> Expect.equal (Just 1.2)
        , test "an edited creatinine result wins over the saved value" <|
            \_ ->
                resolve { emptyCreatinineResultForm | creatinineResultDirty = True, creatinineResult = Just 2.5 }
                    |> .creatinineResult
                    |> Expect.equal (Just 2.5)
        , test "a cleared BUN result stays cleared when the field is dirty" <|
            \_ ->
                resolve { emptyCreatinineResultForm | bunResultDirty = True }
                    |> .bunResult
                    |> Expect.equal Nothing
        ]


{-| A saved liver function test with both results filled in, for the same
clear-then-reopen check.
-}
savedLiverFunctionTest : LiverFunctionTestValue
savedLiverFunctionTest =
    { executionNote = TestNoteRunToday
    , executionDate = Just (Date.fromCalendarDate 2024 Time.Jan 1)
    , altResult = Just 30
    , astResult = Just 25
    }


{-| The lab technician reopens a partner HIV test they declined because the
partner was not present.
-}
partnerHIVResultFormNotPresentTest : Test
partnerHIVResultFormNotPresentTest =
    let
        saved : PartnerHIVTestValue
        saved =
            { executionNote = TestNoteNotPresent
            , executionDate = Just (Date.fromCalendarDate 2024 Time.Jan 1)
            , testPrerequisites = Nothing
            , testResult = Nothing
            , hivSigns = Nothing
            }
    in
    describe "partnerHIVResultFormWithDefault, on a partner who was not present"
        [ test "shows the test will not be performed today" <|
            \_ ->
                partnerHIVResultFormWithDefault emptyPartnerHIVResultForm (Just saved)
                    |> .runConfirmedByLabTech
                    |> Expect.equal (Just False)
        ]


liverFunctionResultFormWithDefaultTest : Test
liverFunctionResultFormWithDefaultTest =
    let
        resolve form =
            liverFunctionResultFormWithDefault form (Just savedLiverFunctionTest)
    in
    describe "liverFunctionResultFormWithDefault"
        [ test "a cleared ALT result stays cleared when the field is dirty" <|
            \_ ->
                resolve { emptyLiverFunctionResultForm | altResultDirty = True }
                    |> .altResult
                    |> Expect.equal Nothing
        , test "an untouched ALT result loads from the saved value" <|
            \_ ->
                resolve emptyLiverFunctionResultForm
                    |> .altResult
                    |> Expect.equal (Just 30)
        , test "a cleared AST result stays cleared when the field is dirty" <|
            \_ ->
                resolve { emptyLiverFunctionResultForm | astResultDirty = True }
                    |> .astResult
                    |> Expect.equal Nothing
        ]


{-| A malaria test the nurse did not run as an RDT, ordering a blood smear at
the lab instead. The execution note says why the RDT was not run; the pending
marker says the smear is still owed a result.
-}
orderedBloodSmear : MalariaTestValue
orderedBloodSmear =
    { executionNote = TestNoteLackOfReagents
    , executionDate = Just (Date.fromCalendarDate 2024 Time.Jan 1)
    , testPrerequisites = Just EverySet.empty
    , testResult = Nothing
    , bloodSmearResult = BloodSmearPendingInput
    , bloodSmearOrdered = True
    }


{-| A malaria test the nurse ran as a rapid test and sent to the lab to be
read. No smear was taken, so the lab is owed a rapid test result.
-}
rapidTestAtLab : MalariaTestValue
rapidTestAtLab =
    { orderedBloodSmear
        | executionNote = TestNoteRunToday
        , bloodSmearResult = BloodSmearNotTaken
        , bloodSmearOrdered = False
    }


malariaResultFormWithDefaultTest : Test
malariaResultFormWithDefaultTest =
    let
        resolve value =
            malariaResultFormWithDefault emptyMalariaResultForm (Just value)
    in
    describe "malariaResultFormWithDefault"
        [ test "an ordered blood smear leaves the lab technician's confirmation unanswered" <|
            \_ ->
                resolve orderedBloodSmear
                    |> .runConfirmedByLabTech
                    |> Expect.equal Nothing
        , test "an ordered blood smear is a smear, so the smear result is asked for" <|
            \_ ->
                resolve orderedBloodSmear
                    |> .bloodSmearTaken
                    |> Expect.equal True
        , test "an ordered blood smear carries no result yet" <|
            \_ ->
                resolve orderedBloodSmear
                    |> .bloodSmearResult
                    |> Expect.equal Nothing
        , test "a smear the lab technician cancelled keeps their No" <|
            \_ ->
                resolve { orderedBloodSmear | bloodSmearResult = BloodSmearNotTaken }
                    |> .runConfirmedByLabTech
                    |> Expect.equal (Just False)
        , test "a smear the lab technician ran keeps their Yes" <|
            \_ ->
                resolve
                    { orderedBloodSmear
                        | executionNote = TestNoteRunConfirmedByLabTech
                        , bloodSmearResult = BloodSmearNegative
                    }
                    |> .runConfirmedByLabTech
                    |> Expect.equal (Just True)
        ]


{-| Whether the form asks about the blood smear or about the rapid test.

The lab declining a test leaves no result and overwrites the execution note
with the lab technician's own reason, so after a decline a smear and a rapid
test look the same in both. What tells them apart is whether a smear was
ordered, which is recorded once by the nurse and kept.

-}
malariaResultFormBloodSmearTakenTest : Test
malariaResultFormBloodSmearTakenTest =
    let
        resolve value =
            malariaResultFormWithDefault emptyMalariaResultForm (Just value)
                |> .bloodSmearTaken
    in
    describe "malariaResultFormWithDefault, asking about the right test"
        [ test "a smear the lab did not run is still a smear" <|
            \_ ->
                resolve
                    { orderedBloodSmear
                        | executionNote = TestNoteBrokenEquipment
                        , bloodSmearResult = BloodSmearNotTaken
                    }
                    |> Expect.equal True
        , test "a smear the lab read is a smear" <|
            \_ ->
                resolve
                    { orderedBloodSmear
                        | executionNote = TestNoteRunConfirmedByLabTech
                        , bloodSmearResult = BloodSmearNegative
                    }
                    |> Expect.equal True
        , test "a rapid test sent to the lab is not a smear" <|
            \_ ->
                resolve rapidTestAtLab
                    |> Expect.equal False
        , test "a rapid test the lab did not run is still not a smear" <|
            \_ ->
                resolve { rapidTestAtLab | executionNote = TestNoteBrokenEquipment }
                    |> Expect.equal False
        , test "a smear ordered before the record said so is still a smear" <|
            \_ ->
                resolve { orderedBloodSmear | bloodSmearOrdered = False }
                    |> Expect.equal True
        , -- The nurse's own Laboratory form reads the same record, and has to
          -- reach the same answer, or a save from it writes the order away.
          test "the nurse's form agrees about a smear ordered before the record said so" <|
            \_ ->
                malariaTestFormWithDefault emptyMalariaTestForm
                    (Just { orderedBloodSmear | bloodSmearOrdered = False })
                    |> .bloodSmearTaken
                    |> Expect.equal (Just True)
        , test "the nurse's form agrees a rapid test sent to the lab is not a smear" <|
            \_ ->
                malariaTestFormWithDefault emptyMalariaTestForm (Just rapidTestAtLab)
                    |> .bloodSmearTaken
                    |> Expect.equal (Just False)
        ]


{-| What the result select starts on. Neither the pending marker nor "not
taken" is a result the smear scale offers, so carrying either into the form
would show its first option, "Negative", as though it had been chosen.
-}
malariaResultFormSmearResultTest : Test
malariaResultFormSmearResultTest =
    let
        resolve value =
            malariaResultFormWithDefault emptyMalariaResultForm (Just value)
                |> .bloodSmearResult
    in
    describe "malariaResultFormWithDefault, the smear result it starts on"
        [ test "a smear still awaited by the lab is unanswered" <|
            \_ ->
                resolve orderedBloodSmear
                    |> Expect.equal Nothing
        , test "a smear the lab did not run is unanswered" <|
            \_ ->
                resolve
                    { orderedBloodSmear
                        | executionNote = TestNoteBrokenEquipment
                        , bloodSmearResult = BloodSmearNotTaken
                    }
                    |> Expect.equal Nothing
        , test "a smear the lab read shows what they read" <|
            \_ ->
                resolve
                    { orderedBloodSmear
                        | executionNote = TestNoteRunConfirmedByLabTech
                        , bloodSmearResult = BloodSmearPlus
                    }
                    |> Expect.equal (Just BloodSmearPlus)
        ]


{-| A rapid test result on a record that ordered a smear is one nobody entered
for it, and it is read back as a rapid test that was run. Saving the smear
clears it.
-}
toMalariaResultValueTestResultTest : Test
toMalariaResultValueTestResultTest =
    let
        saveWithResult saved =
            toMalariaResultValueWithDefault (Just saved)
                { emptyMalariaResultForm
                    | runConfirmedByLabTech = Just True
                    , executionNote = Just TestNoteRunConfirmedByLabTech
                    , executionNoteDirty = True
                    , testResult = Just TestPositive
                    , testResultDirty = True
                }
                |> Maybe.map .testResult
    in
    describe "toMalariaResultValue, the rapid test result it keeps"
        [ test "saving a smear keeps no rapid test result" <|
            \_ ->
                saveWithResult orderedBloodSmear
                    |> Expect.equal (Just Nothing)
        , test "saving a rapid test sent to the lab keeps its result" <|
            \_ ->
                saveWithResult rapidTestAtLab
                    |> Expect.equal (Just (Just TestPositive))
        ]


{-| The record keeps saying what was ordered through everything the lab does
with it - a decline included - so that reopening it asks about the same test.
-}
bloodSmearOrderedTest : Test
bloodSmearOrderedTest =
    let
        declined saved =
            toMalariaResultValueWithDefault (Just saved)
                { emptyMalariaResultForm
                    | runConfirmedByLabTech = Just False
                    , executionNote = Just TestNoteBrokenEquipment
                    , executionNoteDirty = True
                }
                |> Maybe.map .bloodSmearOrdered

        ordered bloodSmearTaken =
            toMalariaTestValueWithDefault Nothing
                { emptyMalariaTestForm
                    | testPerformed = Just False
                    , executionNote = Just TestNoteLackOfReagents
                    , bloodSmearTaken = Just bloodSmearTaken
                    , immediateResult = Just False
                }
                |> Maybe.map .bloodSmearOrdered
    in
    describe "bloodSmearOrdered"
        [ test "the nurse ordering a smear records it" <|
            \_ ->
                ordered True
                    |> Expect.equal (Just True)
        , test "the nurse declining the rapid test without a smear records none" <|
            \_ ->
                ordered False
                    |> Expect.equal (Just False)
        , test "the lab declining an ordered smear keeps it ordered" <|
            \_ ->
                declined orderedBloodSmear
                    |> Expect.equal (Just True)
        , -- The lab confirming the run makes the nurse's form read the rapid
          -- test as performed again; a save from it must not drop the order.
          test "a nurse re-save after the lab read the smear keeps it ordered" <|
            \_ ->
                toMalariaTestValueWithDefault
                    (Just
                        { orderedBloodSmear
                            | executionNote = TestNoteRunConfirmedByLabTech
                            , bloodSmearResult = BloodSmearNegative
                        }
                    )
                    emptyMalariaTestForm
                    |> Maybe.map .bloodSmearOrdered
                    |> Expect.equal (Just True)
        , test "the lab declining a rapid test does not invent an order" <|
            \_ ->
                declined
                    rapidTestAtLab
                    |> Expect.equal (Just False)
        ]


generateIndividualNutritionAssessmentEntriesTest : Test
generateIndividualNutritionAssessmentEntriesTest =
    let
        date =
            Date.fromCalendarDate 2026 Oct 1

        entriesForSignsTapped signs =
            generateIndividualNutritionAssessmentEntries
                [ { nutrition =
                        Just
                            ( ()
                            , { dateMeasured = date
                              , value =
                                    { signs = EverySet.fromList signs
                                    , assesment = EverySet.singleton (AssesmentMalnutritionSigns signs)
                                    }
                              }
                            )
                  , followUp =
                        Just
                            ( ()
                            , { dateMeasured = date
                              , value =
                                    { options = EverySet.empty
                                    , resolutionDate = Nothing
                                    , assesment = EverySet.singleton (AssesmentMalnutritionSigns [ Apathy, Edema ])
                                    }
                              }
                            )
                  }
                ]

        expected =
            [ ( date, [ AssesmentMalnutritionSigns [ Apathy, Edema ] ] ) ]
    in
    describe "generateIndividualNutritionAssessmentEntries"
        [ test "signs tapped in sorted order give one malnutrition signs entry" <|
            \_ ->
                entriesForSignsTapped [ Apathy, Edema ]
                    |> Expect.equal expected
        , test "signs tapped in reverse order give one malnutrition signs entry" <|
            \_ ->
                entriesForSignsTapped [ Edema, Apathy ]
                    |> Expect.equal expected
        ]


{-| The malnutrition entries the report lists, when the follow-up of an
encounter was saved on a later day than its nutrition signs. The same visits
are given as Nutrition, Well Child and group encounters.
-}
nutritionAssessmentEntriesOfLateFollowUpTest : Test
nutritionAssessmentEntriesOfLateFollowUpTest =
    describe "a follow-up belongs to the day of its encounter's nutrition signs, and the malnutrition is listed once"
        [ describe "Nutrition" <|
            lateFollowUpEntriesTests (List.map nutritionMeasurementsOfVisit >> generateIndividualNutritionAssessmentEntries)
        , describe "Well Child" <|
            lateFollowUpEntriesTests (List.map wellChildMeasurementsOfVisit >> generateIndividualNutritionAssessmentEntries)
        , describe "group" <|
            lateFollowUpEntriesTests (groupMeasurementsOfVisits >> generateGroupNutritionAssessmentEntries)
        ]


lateFollowUpEntriesTests : (List VisitWithDates -> List ( NominalDate, List NutritionAssessment )) -> List Test
lateFollowUpEntriesTests generateEntries =
    let
        firstDay =
            Date.fromCalendarDate 2026 Oct 10

        secondDay =
            Date.fromCalendarDate 2026 Nov 2

        thirdDay =
            Date.fromCalendarDate 2026 Nov 8

        moderate =
            [ AssesmentAcuteMalnutritionModerate ]

        underweight =
            [ AssesmentUnderweightModerate ]

        visitWith assessment followUp date =
            let
                visit =
                    finishedVisit date
            in
            { visit | signs = Just ( [ NormalChildNutrition ], assessment ), followUp = followUp }

        entries visits =
            generateEntries visits
                |> List.sortBy (Tuple.first >> Date.toRataDie)
    in
    [ test "follow-up saved on a later day: one entry, on the day of the signs" <|
        \_ ->
            entries [ visitWith moderate (Just ( secondDay, moderate )) firstDay ]
                |> Expect.equal [ ( firstDay, moderate ) ]
    , test "follow-up saved on the day of the signs: one entry" <|
        \_ ->
            entries [ visitWith moderate (Just ( firstDay, moderate )) firstDay ]
                |> Expect.equal [ ( firstDay, moderate ) ]
    , test "no follow-up: one entry" <|
        \_ ->
            entries [ visitWith moderate Nothing firstDay ]
                |> Expect.equal [ ( firstDay, moderate ) ]
    , test "follow-up saved on a later day, without weight and MUAC: one entry, on the day of the signs" <|
        \_ ->
            let
                visit =
                    visitWith moderate (Just ( secondDay, moderate )) firstDay
            in
            entries [ { visit | weight = Nothing, muac = Nothing } ]
                |> Expect.equal [ ( firstDay, moderate ) ]
    , test "follow-up saved after a newer encounter that found no malnutrition: one entry, on the day of the signs" <|
        \_ ->
            entries
                [ visitWith moderate (Just ( thirdDay, moderate )) firstDay
                , finishedVisit secondDay
                ]
                |> Expect.equal [ ( firstDay, moderate ) ]
    , test "follow-up saved on the day of a newer encounter: each encounter lists its own malnutrition" <|
        \_ ->
            entries
                [ visitWith moderate (Just ( secondDay, moderate )) firstDay
                , visitWith underweight Nothing secondDay
                ]
                |> Expect.equal [ ( firstDay, moderate ), ( secondDay, underweight ) ]
    , test "two encounters on the same day: the entry of the day holds the malnutrition of both" <|
        \_ ->
            let
                secondVisit =
                    visitWith underweight (Just ( thirdDay, underweight )) firstDay
            in
            entries
                [ visitWith moderate (Just ( secondDay, moderate )) firstDay
                , { secondVisit | id = "second-visit" }
                ]
                |> List.map (Tuple.mapSecond List.length)
                |> Expect.equal [ ( firstDay, 2 ) ]
    , test "two encounters, both follow-ups saved on a later day: one entry for each encounter" <|
        \_ ->
            entries
                [ visitWith moderate (Just ( thirdDay, moderate )) firstDay
                , visitWith underweight (Just ( thirdDay, underweight )) secondDay
                ]
                |> Expect.equal [ ( firstDay, moderate ), ( secondDay, underweight ) ]
    , test "follow-up saved on a later day, without malnutrition: only the entry of the signs" <|
        \_ ->
            entries [ visitWith moderate (Just ( secondDay, [ NoNutritionAssessment ] )) firstDay ]
                |> Expect.equal [ ( firstDay, moderate ) ]
    , test "no malnutrition at all: no entries" <|
        \_ ->
            entries [ visitWith [ NoNutritionAssessment ] (Just ( secondDay, [ NoNutritionAssessment ] )) firstDay ]
                |> Expect.equal []
    ]


{-| A child should have one Child Scoreboard participant, but some have two.
A dose recorded under either one must count, or it is offered again.
-}
vaccinationProgressAcrossDuplicateParticipantsTest : Test
vaccinationProgressAcrossDuplicateParticipantsTest =
    let
        childId : PersonId
        childId =
            toEntityUuid "child"

        -- The first OPV dose was given under one participant, the second
        -- under the other.
        doses : List ( IndividualEncounterParticipantId, VaccineDose, Date )
        doses =
            [ ( toEntityUuid "participant-a", VaccineDoseFirst, Date.fromCalendarDate 2020 Jan 10 )
            , ( toEntityUuid "participant-b", VaccineDoseSecond, Date.fromCalendarDate 2020 Feb 10 )
            ]

        encounterId participantId =
            toEntityUuid ("encounter-" ++ fromEntityUuid participantId)

        measurementsWithOPV participantId dose date =
            { ncda = Nothing
            , bcgImmunisation = Nothing
            , dtpImmunisation = Nothing
            , dtpStandaloneImmunisation = Nothing
            , ipvImmunisation = Nothing
            , mrImmunisation = Nothing
            , opvImmunisation =
                Just
                    ( toEntityUuid ("opv-" ++ fromEntityUuid participantId)
                    , { dateMeasured = date
                      , nurse = Nothing
                      , healthCenter = Nothing
                      , participantId = childId
                      , deleted = False
                      , encounterId = Just (encounterId participantId)
                      , value =
                            { administeredDoses = EverySet.singleton dose
                            , administrationDates = EverySet.singleton date
                            , administrationNote = AdministeredToday
                            }
                      }
                    )
            , pcv13Immunisation = Nothing
            , rotarixImmunisation = Nothing
            }

        db : ModelIndexedDb
        db =
            { emptyModelIndexedDb
                | individualParticipantsByPerson =
                    Dict.singleton childId
                        (Success <|
                            Dict.fromList <|
                                List.map
                                    (\( participantId, _, date ) ->
                                        ( participantId
                                        , emptyIndividualEncounterParticipant date childId ChildScoreboardEncounter (toEntityUuid "health-center")
                                        )
                                    )
                                    doses
                        )
                , childScoreboardEncountersByParticipant =
                    Dict.fromList <|
                        List.map
                            (\( participantId, _, date ) ->
                                ( participantId
                                , Success <| Dict.singleton (encounterId participantId) (emptyChildScoreboardEncounter participantId date Nothing)
                                )
                            )
                            doses
                , childScoreboardMeasurements =
                    Dict.fromList <|
                        List.map
                            (\( participantId, dose, date ) ->
                                ( encounterId participantId, Success <| measurementsWithOPV participantId dose date )
                            )
                            doses
            }
    in
    describe "Child Scoreboard doses of a child with two participants"
        [ test "both OPV doses count, whichever participant holds them" <|
            \_ ->
                generateVaccinationProgressDictByChildScoreboard SiteRwanda db childId
                    |> Dict.get VaccineOPV
                    |> Maybe.map Dict.toList
                    |> Expect.equal
                        (Just
                            [ ( VaccineDoseFirst, Date.fromCalendarDate 2020 Jan 10 )
                            , ( VaccineDoseSecond, Date.fromCalendarDate 2020 Feb 10 )
                            ]
                        )
        , test "a child with no Child Scoreboard participant has no doses" <|
            \_ ->
                generateVaccinationProgressDictByChildScoreboard SiteRwanda emptyModelIndexedDb childId
                    |> Expect.equal Dict.empty
        ]


all : Test
all =
    describe "Measurement of children: form tests"
        [ nextVaccinationDataForVaccineTest
        , nutritionFeedingWaterQuestionTest
        , toNutritionFeedingValueTest
        , generateIndividualNutritionAssessmentEntriesTest
        , nutritionAssessmentEntriesOfLateFollowUpTest
        , viewChildFormsTest
        , viewMotherFormsTest
        , viewColorAlertIndicationTest
        , getIntervalForVaccineTest
        , getAllDosesForVaccineTest
        , initialVaccinationDateByBirthDateTest
        , mergeVaccinationProgressDictsTest
        , vaccinationProgressAcrossDuplicateParticipantsTest
        , updateChildSetMuacTest
        , ncdaFormWithDefaultNotTakenTest
        , bloodGlucoseOutOfRangeTest
        , hba1cSaveTest
        , hba1cOutOfRangeMessageTest
        , bloodGlucoseSaveTest
        , outOfRangeAsEnteredTest
        , updateChildOutOfRangePopupTest
        , ncdaMeasurementsOutOfRangeTest
        , ncdaTreatmentAnswerSavedTest
        , ncdaFollowUpAnswersTest
        , showNCDAMeasurementOutOfRangeTest
        , birthWeightOutsideConstraintsTest
        , bornUnderweightByBirthWeightTest
        , heightFormWithDefaultSkippedTest
        , creatinineResultFormWithDefaultTest
        , liverFunctionResultFormWithDefaultTest
        , partnerHIVResultFormNotPresentTest
        , malariaResultFormWithDefaultTest
        , malariaResultFormBloodSmearTakenTest
        , malariaResultFormSmearResultTest
        , toMalariaResultValueTestResultTest
        , bloodSmearOrderedTest
        , knownAsPositiveSavesNoPrerequisitesTest
        , knownAsPositiveUpdateTest
        , withdrawnTestResultTest
        , ncdHIVTestFollowUpAnswersTest
        , ancVisitDateForMonthTest
        , ncdaAncMonthTapsTest
        , ncdaAncMonthsViewTest
        , ncdaAncVisitsNotOnRecordTest
        , referralWhyNotTest
        , healthEducationWhyNotTest
        , ongoingTreatmentReviewFollowUpTest
        , outsideCareGivenMedicineChangedTest
        , outsideCareTapAgainTest
        , outsideCareNoClearsMedicinesTest
        , outsideCareReopenedTest
        ]


{-| The range check asks the form the nurse is looking at, which is why it does
not have to ask separately whether the measurement could be taken: a form that
was skipped holds no height to be out of range.
-}
heightFormWithDefaultSkippedTest : Test
heightFormWithDefaultSkippedTest =
    describe "heightFormWithDefault, on a measurement that could not be taken"
        [ test "holds no height when the encounter says the form was skipped" <|
            \_ ->
                heightFormWithDefault (EverySet.singleton SkippedHeight)
                    emptyHeightForm
                    (Just (HeightInCm 1050))
                    |> Expect.equal
                        { height = Nothing
                        , heightDirty = False
                        , measurementNotTaken = Just True
                        }
        , test "holds no height when the nurse said so on the form" <|
            \_ ->
                heightFormWithDefault EverySet.empty
                    { emptyHeightForm | height = Just 1050, measurementNotTaken = Just True }
                    Nothing
                    |> Expect.equal
                        { height = Nothing
                        , heightDirty = False
                        , measurementNotTaken = Just True
                        }
        ]


{-| Blood glucose is entered in milligrams per decilitre. A reading typed in
millimoles per litre is about eighteen times smaller - 12.5 mmol/L is 225
mg/dL - which is what the bottom of the range is there to catch. A reading the
form is not showing is left alone, because it cannot be corrected.
-}
bloodGlucoseOutOfRangeTest : Test
bloodGlucoseOutOfRangeTest =
    describe "bloodGlucoseOutOfRange"
        [ test "a reading typed in millimoles per litre is outside the range" <|
            \_ ->
                bloodGlucoseOutOfRange True (Just 12.5)
                    |> Expect.equal [ MeasurementBloodGlucose ]
        , test "the same reading in milligrams per decilitre is within it" <|
            \_ ->
                bloodGlucoseOutOfRange True (Just 225)
                    |> Expect.equal []
        , test "a laboratory result above what a meter can show is within it" <|
            \_ ->
                bloodGlucoseOutOfRange True (Just 900)
                    |> Expect.equal []
        , test "a reading above what a laboratory reports is outside it" <|
            \_ ->
                bloodGlucoseOutOfRange True (Just 1201)
                    |> Expect.equal [ MeasurementBloodGlucose ]
        , test "both ends of the range are within it" <|
            \_ ->
                ( bloodGlucoseOutOfRange True (Just 20)
                , bloodGlucoseOutOfRange True (Just 1200)
                )
                    |> Expect.equal ( [], [] )
        , test "a reading the form is not showing is not asked about" <|
            \_ ->
                bloodGlucoseOutOfRange False (Just 12.5)
                    |> Expect.equal []
        , test "no reading is not out of range" <|
            \_ ->
                bloodGlucoseOutOfRange True Nothing
                    |> Expect.equal []
        ]


{-| What pressing Save produced: the save, or the warning with the measurements
it names.
-}
type SavePress
    = Saved
    | Warned (List RangedMeasurement)


{-| An HbA1c result is a percentage, accepted from 2 to 20. The form is asked
with the values it shows, so a result loaded from the record counts the same as
one just typed.
-}
hba1cSaveTest : Test
hba1cSaveTest =
    let
        pressSave result =
            hba1cSaveMsgs result Saved Warned

        warning =
            [ Warned [ MeasurementHbA1c ] ]

        saves result =
            test (String.fromFloat result ++ " % is saved") <|
                \_ ->
                    pressSave (Just result)
                        |> Expect.equal [ Saved ]

        refuses result =
            test (String.fromFloat result ++ " % is not saved, and the message is shown") <|
                \_ ->
                    pressSave (Just result)
                        |> Expect.equal warning

        executionDate =
            Date.fromCalendarDate 2026 Nov 2

        stored result =
            Just
                { executionNote = TestNoteRunPreviously
                , executionDate = Just executionDate
                , hba1cResult = Just result
                }

        -- The patient has not had the test, as the form records it.
        storedNotDone : Maybe HbA1cTestValue
        storedNotDone =
            Just
                { executionNote = TestNoteToBeDoneAtHospital
                , executionDate = Nothing
                , hba1cResult = Nothing
                }

        pressSaveOnForm saved form =
            (hba1cTestFormWithDefault form saved).hba1cResult
                |> pressSave

        typed result =
            { emptyHbA1cTestForm | hba1cResult = Just result, hba1cResultDirty = True }

        answeredNotDone =
            { emptyHbA1cTestForm
                | gotResultsPreviously = Just False
                , executionNote = Just TestNoteToBeDoneAtHospital
                , executionNoteDirty = True
                , executionDateDirty = True
                , hba1cResultDirty = True
            }
    in
    describe "saving the HBA1C form"
        [ describe "a result from 2 to 20 % can be saved, including exactly 2 and exactly 20" <|
            List.map saves [ 2, 2.1, 5.6, 14, 14.1, 19.9, 20 ]
        , describe "a result below 2 or above 20 is not saved, and the message is shown" <|
            List.map refuses [ 0, 1, 1.9, 1.99, 20.01, 20.1, 42, 90, 5000 ]
        , test "after the message, the result can be corrected and saved" <|
            \_ ->
                ( pressSaveOnForm Nothing (typed 90), pressSaveOnForm Nothing (typed 9) )
                    |> Expect.equal ( warning, [ Saved ] )
        , describe "answering that the patient has not had the test can be saved"
            [ test "on a new form" <|
                \_ ->
                    pressSaveOnForm Nothing answeredNotDone
                        |> Expect.equal [ Saved ]
            , test "on a form saved with that answer and opened again" <|
                \_ ->
                    pressSaveOnForm storedNotDone emptyHbA1cTestForm
                        |> Expect.equal [ Saved ]
            , test "in place of a stored result outside the range" <|
                \_ ->
                    pressSaveOnForm (stored 90) answeredNotDone
                        |> Expect.equal [ Saved ]
            ]
        , describe "a result saved earlier outside the range"
            [ test "stays as it is when its form is opened" <|
                \_ ->
                    toHbA1cTestValueWithDefault (stored 90) emptyHbA1cTestForm
                        |> Expect.equal (stored 90)
            , test "shows the message when its form is opened again and saved" <|
                \_ ->
                    List.map (\result -> pressSaveOnForm (stored result) emptyHbA1cTestForm) [ 0, 90 ]
                        |> Expect.equal [ warning, warning ]
            , test "shows the message again when corrected to another result outside the range" <|
                \_ ->
                    pressSaveOnForm (stored 90) (typed 80)
                        |> Expect.equal warning
            , test "is saved once corrected" <|
                \_ ->
                    pressSaveOnForm (stored 90) (typed 9)
                        |> Expect.equal [ Saved ]
            ]
        , test "a result saved earlier within the range is saved again without the message" <|
            \_ ->
                pressSaveOnForm (stored 7.5) emptyHbA1cTestForm
                    |> Expect.equal [ Saved ]
        ]


{-| The range is the same at every site, unlike the one for MUAC.
-}
hba1cOutOfRangeMessageTest : Test
hba1cOutOfRangeMessageTest =
    describe "the message shown for an HBA1C result outside the range" <|
        List.map
            (\( siteName, site ) ->
                test (siteName ++ ": says that HBA1C is recorded in percent, and gives the allowed range") <|
                    \_ ->
                        measurementOutOfRangePopup English site [ MeasurementHbA1c ] ()
                            |> Query.fromHtml
                            |> Expect.all
                                [ Query.has [ containing [ text "HBA1C is recorded in percent" ] ]
                                , Query.has [ containing [ text "between 2 and 20." ] ]
                                ]
            )
            [ ( "Burundi", SiteBurundi ), ( "Rwanda", SiteRwanda ) ]


{-| The blood sugar form has a range of its own, in milligrams per decilitre,
which the HBA1C range does not affect.
-}
bloodGlucoseSaveTest : Test
bloodGlucoseSaveTest =
    test "the range of the blood sugar form is 20 to 1200" <|
        \_ ->
            List.map (\sugarCount -> bloodGlucoseSaveMsgs True (Just sugarCount) Saved Warned) [ 19.9, 20, 600, 1200, 1200.1 ]
                |> Expect.equal
                    [ [ Warned [ MeasurementBloodGlucose ] ]
                    , [ Saved ]
                    , [ Saved ]
                    , [ Saved ]
                    , [ Warned [ MeasurementBloodGlucose ] ]
                    ]


{-| The group session forms hold what the nurse typed, in the unit they show:
millimetres for MUAC at Burundi, centimetres elsewhere. The range they are
compared against is the one shown above the input, so the value is compared as
it is - converting here as well would report every MUAC at Burundi.
-}
outOfRangeAsEnteredTest : Test
outOfRangeAsEnteredTest =
    describe "outOfRangeAsEntered"
        [ test "Burundi: 125 mm is within the range shown there" <|
            \_ ->
                outOfRangeAsEntered (getInputConstraintsMuac SiteBurundi) MeasurementMuac 125
                    |> Expect.equal []
        , test "Rwanda: 125 is outside the range shown there, being millimetres" <|
            \_ ->
                outOfRangeAsEntered (getInputConstraintsMuac SiteRwanda) MeasurementMuac 125
                    |> Expect.equal [ MeasurementMuac ]
        , test "Rwanda: 12.5 cm is within the range shown there" <|
            \_ ->
                outOfRangeAsEntered (getInputConstraintsMuac SiteRwanda) MeasurementMuac 12.5
                    |> Expect.equal []
        , test "Burundi: 12.5 is outside the range shown there, being centimetres" <|
            \_ ->
                outOfRangeAsEntered (getInputConstraintsMuac SiteBurundi) MeasurementMuac 12.5
                    |> Expect.equal [ MeasurementMuac ]
        , test "a height of 1050 is outside its range, which is the same everywhere" <|
            \_ ->
                outOfRangeAsEntered getInputConstraintsHeight MeasurementHeight 1050
                    |> Expect.equal [ MeasurementHeight ]
        , test "a weight of 850 is outside its range" <|
            \_ ->
                outOfRangeAsEntered getInputConstraintsWeight MeasurementWeight 850
                    |> Expect.equal [ MeasurementWeight ]
        , test "both ends of a range are within it" <|
            \_ ->
                ( outOfRangeAsEntered getInputConstraintsHeight MeasurementHeight 25
                , outOfRangeAsEntered getInputConstraintsHeight MeasurementHeight 250
                )
                    |> Expect.equal ( [], [] )
        ]


{-| What the group session form asks for is named on a warning until the nurse
closes it.
-}
updateChildOutOfRangePopupTest : Test
updateChildOutOfRangePopupTest =
    describe "updateChild SetMeasurementOutOfRangePopupState"
        [ test "names the measurement the form asked for" <|
            \_ ->
                let
                    ( model, _, _ ) =
                        updateChild SiteRwanda
                            (SetMeasurementOutOfRangePopupState [ MeasurementMuac ])
                            emptyModelChild
                in
                model.measurementOutOfRangePopupState
                    |> Expect.equal [ MeasurementMuac ]
        , test "closing it names nothing, and saves nothing on the way" <|
            \_ ->
                let
                    ( model, _, outMsg ) =
                        updateChild SiteRwanda
                            (SetMeasurementOutOfRangePopupState [])
                            { emptyModelChild | measurementOutOfRangePopupState = [ MeasurementWeight ] }
                in
                ( model.measurementOutOfRangePopupState, outMsg )
                    |> Expect.equal ( [], Nothing )
        ]


{-| The Child Scorecard is filled over several steps and saved only at the end,
so what the form holds between them is what gets saved. Ticking "measurement
not taken" empties the input and hides it; the measurement saved at an earlier
encounter must not come back in its place, or it is live behind a box saying it
was not taken, and saved again at the end.
-}
ncdaFormWithDefaultNotTakenTest : Test
ncdaFormWithDefaultNotTakenTest =
    let
        saved =
            { signs = EverySet.empty
            , birthWeight = Nothing
            , ancVisitsDates = EverySet.empty
            , receivesVitaminA = Nothing
            , stuntingLevel = Just LevelYellow
            , weight = Just (WeightInKg 12)
            , muac = Just (MuacInCm 14)
            }

        emptyForm =
            emptyNCDAData.form

        hydrate form =
            ncdaFormWithDefault form (Just saved)
    in
    describe "ncdaFormWithDefault, on a measurement said not to have been taken"
        [ test "the weight saved earlier does not come back" <|
            \_ ->
                hydrate { emptyForm | weightNotTaken = Just True }
                    |> .weight
                    |> Expect.equal Nothing
        , test "the MUAC saved earlier does not come back" <|
            \_ ->
                hydrate { emptyForm | muacNotTaken = Just True }
                    |> .muac
                    |> Expect.equal Nothing
        , test "the stunting level saved earlier does not come back" <|
            \_ ->
                hydrate { emptyForm | stuntingLevelNotTaken = Just True }
                    |> .stuntingLevel
                    |> Expect.equal Nothing
        , test "saying one was not taken leaves the others alone" <|
            \_ ->
                let
                    form =
                        hydrate { emptyForm | weightNotTaken = Just True }
                in
                ( form.weight, form.muac, form.stuntingLevel )
                    |> Expect.equal ( Nothing, Just (MuacInCm 14), Just LevelYellow )
        , test "a form nobody has touched still inherits what was saved" <|
            \_ ->
                let
                    form =
                        hydrate emptyForm
                in
                ( form.weight, form.muac, form.stuntingLevel )
                    |> Expect.equal ( Just (WeightInKg 12), Just (MuacInCm 14), Just LevelYellow )
        , test "what the nurse has typed is kept over what was saved" <|
            \_ ->
                hydrate { emptyForm | weight = Just (WeightInKg 13) }
                    |> .weight
                    |> Expect.equal (Just (WeightInKg 13))
        ]


{-| A test sent to the lab, then corrected to known as positive or to not
performed. The form reads the old "immediate result" answer back from the saved
run, but the saved record must not claim a run.
-}
knownAsPositiveSavesNoPrerequisitesTest : Test
knownAsPositiveSavesNoPrerequisitesTest =
    let
        sentToLab =
            Just (EverySet.singleton NoTestPrerequisites)

        savedHIVTest =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testPrerequisites = sentToLab
            , testResult = Nothing
            , hivSigns = Nothing
            }
    in
    describe "a test corrected to one not run saves no prerequisites"
        [ test "HIV test" <|
            \_ ->
                knownAsPositiveUpdateHIVTest True emptyHIVTestUniversalForm
                    |> toHIVTestValueUniversalWithDefault (Just savedHIVTest)
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just Nothing)
        , test "partner HIV test" <|
            \_ ->
                knownAsPositiveUpdatePartnerHIVTest True emptyPartnerHIVTestForm
                    |> toPartnerHIVTestValueWithDefault (Just savedHIVTest)
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just Nothing)
        , test "Hepatitis B test" <|
            \_ ->
                knownAsPositiveUpdate True emptyHepatitisBTestForm
                    |> toHepatitisBTestValueWithDefault
                        (Just
                            { executionNote = TestNoteRunToday
                            , executionDate = Nothing
                            , testPrerequisites = sentToLab
                            , testResult = Nothing
                            , originatingEncounter = Nothing
                            }
                        )
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just Nothing)
        , test "NCD HIV test" <|
            \_ ->
                rdtKnownAsPositiveUpdate True emptyHIVTestForm
                    |> toHIVTestValueWithDefault (Just savedHIVTest)
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just Nothing)
        , test "a run sent to the lab, then not performed with a reason, saves no prerequisites" <|
            \_ ->
                { emptyPartnerHIVTestForm
                    | testPerformed = Just False
                    , testPerformedDirty = True
                    , executionNote = Just TestNoteLackOfReagents
                    , executionNoteDirty = True
                }
                    |> toPartnerHIVTestValueWithDefault (Just savedHIVTest)
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just Nothing)
        , test "a run sent to the lab still saves its prerequisites" <|
            \_ ->
                emptyPartnerHIVTestForm
                    |> toPartnerHIVTestValueWithDefault (Just savedHIVTest)
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just sentToLab)
        , test "Prenatal random blood sugar test, not performed with a reason" <|
            \_ ->
                { emptyRandomBloodSugarTestUniversalForm
                    | testPerformed = Just False
                    , testPerformedDirty = True
                    , executionNote = Just TestNoteNotIndicated
                    , executionNoteDirty = True
                }
                    |> toRandomBloodSugarTestValueUniversalWithDefault
                        (Just
                            { executionNote = TestNoteRunToday
                            , executionDate = Nothing
                            , testPrerequisites = sentToLab
                            , sugarCount = Nothing
                            , originatingEncounter = Nothing
                            }
                        )
                    |> Maybe.map .testPrerequisites
                    |> Expect.equal (Just Nothing)
        ]


{-| The questions that follow a test result are only asked while the answer to
"known as positive" is No: the patient's own result and the questions under it
on the HIV test, and the result and ARV questions on the partner's test. Saying
Yes withdraws them, so what they hold is cleared, and cleared as dirty, rather
than read back from the saved value as a result the patient never had.

An answer that repeats what the form already shows is not a correction, and a
bool input fires on every tap, so it has to leave the entry alone.

-}
knownAsPositiveUpdateTest : Test
knownAsPositiveUpdateTest =
    let
        answeredHIVTest =
            { emptyHIVTestUniversalForm
                | knownAsPositive = Just False
                , testPerformed = Just True
                , immediateResult = Just True
                , executionNote = Just TestNoteRunToday
                , testResult = Just TestNegative
                , hivProgramHC = Just False
                , partnerHIVPositive = Just True
                , partnerTakingARV = Just False
                , partnerSurpressedViralLoad = Just False
            }

        knownPositiveHIVTest =
            { emptyHIVTestUniversalForm
                | knownAsPositive = Just True
                , executionNote = Just TestNoteKnownAsPositive
            }

        answeredPartnerHIVTest =
            { emptyPartnerHIVTestForm
                | knownAsPositive = Just False
                , testPerformed = Just True
                , executionNote = Just TestNoteRunToday
                , testResult = Just TestPositive
                , partnerTakingARV = Just True
                , partnerSurpressedViralLoad = Just True
            }
    in
    describe "known as positive withdraws the answers that depend on the test"
        [ test "HIV test: the result and every partner question are cleared" <|
            \_ ->
                let
                    updated =
                        knownAsPositiveUpdateHIVTest True answeredHIVTest
                in
                ( updated.testResult
                , [ updated.hivProgramHC
                  , updated.partnerHIVPositive
                  , updated.partnerTakingARV
                  , updated.partnerSurpressedViralLoad
                  ]
                )
                    |> Expect.equal ( Nothing, [ Nothing, Nothing, Nothing, Nothing ] )
        , test "HIV test: every cleared field is marked dirty, so the saved value is not read back over it" <|
            \_ ->
                let
                    updated =
                        knownAsPositiveUpdateHIVTest True answeredHIVTest
                in
                [ updated.testResultDirty
                , updated.hivProgramHCDirty
                , updated.partnerHIVPositiveDirty
                , updated.partnerTakingARVDirty
                , updated.partnerSurpressedViralLoadDirty
                ]
                    |> Expect.equal [ True, True, True, True, True ]
        , test "HIV test: the execution note records that the patient is known as positive" <|
            \_ ->
                let
                    updated =
                        knownAsPositiveUpdateHIVTest True answeredHIVTest
                in
                ( updated.knownAsPositive, updated.executionNote, updated.testPerformed )
                    |> Expect.equal ( Just True, Just TestNoteKnownAsPositive, Nothing )
        , test "HIV test: correcting back to No leaves nothing claiming a test was run" <|
            \_ ->
                let
                    updated =
                        knownAsPositiveUpdateHIVTest False knownPositiveHIVTest
                in
                ( updated.knownAsPositive, updated.executionNote, updated.testPerformed )
                    |> Expect.equal ( Just False, Nothing, Nothing )
        , test "HIV test: re-tapping the No already chosen leaves the entry untouched" <|
            \_ ->
                knownAsPositiveUpdateHIVTest False answeredHIVTest
                    |> Expect.equal answeredHIVTest
        , test "HIV test: re-tapping the Yes already chosen leaves the entry untouched" <|
            \_ ->
                knownAsPositiveUpdateHIVTest True knownPositiveHIVTest
                    |> Expect.equal knownPositiveHIVTest
        , test "partner HIV test: the result and the ARV questions are cleared" <|
            \_ ->
                let
                    updated =
                        knownAsPositiveUpdatePartnerHIVTest True answeredPartnerHIVTest
                in
                ( updated.testResult, updated.partnerTakingARV, updated.partnerSurpressedViralLoad )
                    |> Expect.equal ( Nothing, Nothing, Nothing )
        , test "partner HIV test: every cleared field is marked dirty" <|
            \_ ->
                let
                    updated =
                        knownAsPositiveUpdatePartnerHIVTest True answeredPartnerHIVTest
                in
                [ updated.testResultDirty
                , updated.partnerTakingARVDirty
                , updated.partnerSurpressedViralLoadDirty
                ]
                    |> Expect.equal [ True, True, True ]
        , test "partner HIV test: re-tapping the No already chosen leaves the entry untouched" <|
            \_ ->
                knownAsPositiveUpdatePartnerHIVTest False answeredPartnerHIVTest
                    |> Expect.equal answeredPartnerHIVTest
        ]


{-| The NCD pregnancy and HIV tests keep the result out of sight once the
nurse answers that the test was not performed, or that the patient is known as
positive. A withdrawn run clears its result as dirty, so the saved result is
not read back and saved again unseen; an untouched form still reads it, and a
result the nurse enters wins over it.
-}
withdrawnTestResultTest : Test
withdrawnTestResultTest =
    let
        savedNegative =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testResult = Just TestNegative
            }

        savedNegativeHIV =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testPrerequisites = Nothing
            , testResult = Just TestNegative
            , hivSigns = Nothing
            }

        -- The form as the nurse leaves it after changing "performed" to No
        -- on a test she had run, and giving the reason.
        notPerformed form =
            let
                withdrawn =
                    rdtTestPerformedUpdate False (performed Nothing form)
            in
            { withdrawn | executionNote = Just TestNoteLackOfReagents, executionNoteDirty = True }

        -- The form once the test was run and read.
        performed result form =
            { form
                | knownAsPositive = Just False
                , testPerformed = Just True
                , testPerformedDirty = True
                , testPerformedToday = Just True
                , executionNote = Just TestNoteRunToday
                , testResult = result
            }
    in
    describe "a withdrawn test does not save the result it used to have"
        [ test "performed changed to No withdraws the result, as dirty" <|
            \_ ->
                let
                    updated =
                        rdtTestPerformedUpdate False (performed (Just TestPositive) emptyPregnancyTestForm)
                in
                ( updated.testPerformed, updated.testResult, updated.testResultDirty )
                    |> Expect.equal ( Just False, Nothing, True )
        , test "repeating Yes on performed leaves the entered result alone" <|
            \_ ->
                let
                    answered =
                        performed (Just TestPositive) emptyPregnancyTestForm
                in
                rdtTestPerformedUpdate True answered
                    |> Expect.equal answered
        , test "known as positive withdraws the result, as dirty, with the run" <|
            \_ ->
                let
                    updated =
                        rdtKnownAsPositiveUpdate True (performed (Just TestNegative) emptyHIVTestForm)
                in
                ( ( updated.testResult, updated.testResultDirty )
                , ( updated.executionNote, updated.testPerformed, updated.testPerformedToday )
                )
                    |> Expect.equal ( ( Nothing, True ), ( Just TestNoteKnownAsPositive, Nothing, Nothing ) )
        , test "repeating No on known as positive leaves the entered result alone" <|
            \_ ->
                let
                    answered =
                        performed (Just TestNegative) emptyHIVTestForm
                in
                rdtKnownAsPositiveUpdate False answered
                    |> Expect.equal answered
        , test "pregnancy test: the saved result is not read back into the value" <|
            \_ ->
                toPregnancyTestValueWithDefault (Just savedNegative) (notPerformed emptyPregnancyTestForm)
                    |> Maybe.map .testResult
                    |> Expect.equal (Just Nothing)
        , test "pregnancy test: an untouched form still reads the saved result" <|
            \_ ->
                toPregnancyTestValueWithDefault (Just savedNegative) emptyPregnancyTestForm
                    |> Maybe.map .testResult
                    |> Expect.equal (Just (Just TestNegative))
        , test "pregnancy test: a result the nurse enters wins over the saved one" <|
            \_ ->
                toPregnancyTestValueWithDefault (Just savedNegative)
                    { emptyPregnancyTestForm | testResult = Just TestPositive, testResultDirty = True }
                    |> Maybe.map .testResult
                    |> Expect.equal (Just (Just TestPositive))
        , test "HIV test: the saved result is not read back into the value" <|
            \_ ->
                toHIVTestValueWithDefault (Just savedNegativeHIV) (notPerformed emptyHIVTestForm)
                    |> Maybe.map .testResult
                    |> Expect.equal (Just Nothing)
        , test "HIV test: the follow-up answers given under the result are not saved once the run is withdrawn" <|
            \_ ->
                let
                    answered =
                        performed (Just TestPositive) emptyHIVTestForm
                in
                toHIVTestValueWithDefault (Just savedNegativeHIV)
                    (notPerformed { answered | hivProgramHC = Just True, partnerHIVPositive = Just True })
                    |> Maybe.map .hivSigns
                    |> Expect.equal (Just Nothing)
        , test "HIV test: an untouched form still reads the saved result" <|
            \_ ->
                toHIVTestValueWithDefault (Just savedNegativeHIV) emptyHIVTestForm
                    |> Maybe.map .testResult
                    |> Expect.equal (Just (Just TestNegative))
        ]


{-| NCDA Antenatal Care step: the nine pregnancy months, where the months that
already hold a recorded antenatal visit are shown checked and greyed out.

The pregnancy in these tests starts on 10 January 2025. Its recorded visits
sit in month 2 (in the middle of it), month 4 (on its very first day, 10 April)
and month 6 (on its very last day, 9 July), so a month computed one off on
either side of a recorded visit shows up as a wrong answer. A month is the
number of whole months from the pregnancy start to the date, plus 1.

A picked month N is stored as pregnancy start + (N - 1) months + 14 days.

-}
ancPregnancyStart : NominalDate
ancPregnancyStart =
    Date.fromCalendarDate 2025 Jan 10


{-| What a pick of month N stores: 14 days into that pregnancy month.
-}
ancPickedDate : Int -> NominalDate
ancPickedDate monthNumber =
    Date.add Months (monthNumber - 1) ancPregnancyStart
        |> Date.add Days 14


ancRecordedMonth2 : NominalDate
ancRecordedMonth2 =
    Date.fromCalendarDate 2025 Feb 15


ancRecordedMonth4FirstDay : NominalDate
ancRecordedMonth4FirstDay =
    Date.fromCalendarDate 2025 Apr 10


ancRecordedMonth6LastDay : NominalDate
ancRecordedMonth6LastDay =
    Date.fromCalendarDate 2025 Jul 9


ancRecordedVisits : EverySet NominalDate
ancRecordedVisits =
    EverySet.fromList [ ancRecordedMonth2, ancRecordedMonth4FirstDay, ancRecordedMonth6LastDay ]


ancVisitDateForMonthTest : Test
ancVisitDateForMonthTest =
    let
        tap =
            ancVisitDateForMonth ancPregnancyStart ancRecordedVisits

        monthOf date =
            Date.diff Months ancPregnancyStart date + 1
    in
    describe "ancVisitDateForMonth (what a tap on an NCDA ANC pregnancy month adds)"
        [ describe "A month that already shows a recorded antenatal visit does not change when tapped, and tapping it adds no visit to the questionnaire"
            [ test "a visit recorded in the middle of month 2: tapping month 2 adds no visit" <|
                \_ ->
                    tap 2 |> Expect.equal Nothing
            , test "a visit recorded on the first day of month 4: tapping month 4 adds no visit" <|
                \_ ->
                    tap 4 |> Expect.equal Nothing
            , test "a visit recorded on the last day of month 6: tapping month 6 adds no visit" <|
                \_ ->
                    tap 6 |> Expect.equal Nothing
            , test "two visits recorded in the same month: tapping that month adds no visit" <|
                \_ ->
                    ancVisitDateForMonth ancPregnancyStart
                        (EverySet.fromList [ Date.fromCalendarDate 2025 Mar 12, Date.fromCalendarDate 2025 Apr 2 ])
                        3
                        |> Expect.equal Nothing
            ]
        , describe "A month with no recorded visit still adds its date when tapped"
            [ -- Months 3, 5 and 7 border the recorded visits on the first
              -- day of month 4 and the last day of month 6. A month computed
              -- one off would block one of them.
              test "months 1, 3, 5, 7, 8 and 9, beside the recorded months, each add their date" <|
                \_ ->
                    [ 1, 3, 5, 7, 8, 9 ]
                        |> List.map tap
                        |> Expect.equal (List.map (ancPickedDate >> Just) [ 1, 3, 5, 7, 8, 9 ])
            , test "with no recorded visits at all, every month 1 to 9 adds its date" <|
                \_ ->
                    List.range 1 9
                        |> List.map (ancVisitDateForMonth ancPregnancyStart EverySet.empty)
                        |> Expect.equal (List.map (ancPickedDate >> Just) (List.range 1 9))
            , -- A visit recorded after the ninth month (a late, post-term
              -- encounter) falls in no month on the grid, so it blocks none.
              test "a visit recorded in month 10 blocks none of months 1 to 9" <|
                \_ ->
                    List.range 1 9
                        |> List.map
                            (ancVisitDateForMonth ancPregnancyStart
                                (EverySet.singleton (Date.fromCalendarDate 2025 Oct 13))
                            )
                        |> Expect.equal (List.map (ancPickedDate >> Just) (List.range 1 9))
            ]
        , describe "A picked month N is stored as the date 14 days into that pregnancy month (pregnancy start + N-1 months + 14 days)"
            [ test "month 1 is stored as 24 January 2025" <|
                \_ ->
                    tap 1 |> Expect.equal (Just (Date.fromCalendarDate 2025 Jan 24))
            , test "month 9 is stored as 24 September 2025" <|
                \_ ->
                    tap 9 |> Expect.equal (Just (Date.fromCalendarDate 2025 Sep 24))
            , -- The months are added before the 14 days, so a pregnancy that
              -- starts on 31 January has month 2 start on 28 February, and
              -- month 2 is stored as 14 March.
              test "a pregnancy starting on 31 January stores month 2 as 14 March" <|
                \_ ->
                    ancVisitDateForMonth (Date.fromCalendarDate 2025 Jan 31) EverySet.empty 2
                        |> Expect.equal (Just (Date.fromCalendarDate 2025 Mar 14))
            , -- The stored date must fall in the month that was tapped, or the
              -- grid would show a different month checked than the one picked.
              test "the date stored for each month 1 to 9 falls in that month" <|
                \_ ->
                    List.range 1 9
                        |> List.map (ancVisitDateForMonth ancPregnancyStart EverySet.empty >> Maybe.map monthOf)
                        |> Expect.equal (List.map Just (List.range 1 9))
            ]
        ]


{-| A tap on a month, as the questionnaire handles it: the view turns the tap
into the date `ancVisitDateForMonth` gives, and a date toggles it on the form.
A tap that gives no date sends nothing.

The group session handles the toggle in `updateChild`. Nutrition, Well Child
and Child Scoreboard have their own toggle handlers, but every one of them
receives its date from the same shared NCDA view and its call to
`ancVisitDateForMonth`.

The questionnaire starts after the nurse answered "Yes" to unrecorded ANC
visits, which leaves the form with an empty set of picked months.

-}
ncdaAncMonthTapsTest : Test
ncdaAncMonthTapsTest =
    let
        answeredYes recorded =
            ( recorded
            , updateChild SiteRwanda (SetUpdateANCVisits True) emptyModelChild
                |> (\( model, _, _ ) -> model)
            )

        tapMonth monthNumber ( recorded, model ) =
            ( recorded
            , ancVisitDateForMonth ancPregnancyStart recorded monthNumber
                |> Maybe.map
                    (\date ->
                        updateChild SiteRwanda (ToggleANCVisitDate date) model
                            |> (\( updated, _, _ ) -> updated)
                    )
                |> Maybe.withDefault model
            )

        pickedOnForm ( _, model ) =
            Maybe.withDefault EverySet.empty model.ncdaData.form.ancVisitsDates

        -- The NCDA activity saved before, with every other answer given, so
        -- the save produces a value and the ANC dates come from the form.
        savedBefore =
            { signs = EverySet.empty
            , birthWeight = Nothing
            , ancVisitsDates = EverySet.empty
            , receivesVitaminA = Nothing
            , stuntingLevel = Nothing
            , weight = Nothing
            , muac = Nothing
            }

        savedDates ( _, model ) =
            toNCDAValueWithDefault (Just savedBefore) model.ncdaData.form
                |> Maybe.map .ancVisitsDates

        -- The rule the shared view applies to show the counseling message:
        -- recorded visits plus picked months fewer than 4.
        counselingShown (( recorded, _ ) as state) =
            EverySet.size recorded + EverySet.size (pickedOnForm state) < 4
    in
    describe "NCDA ANC month taps on the questionnaire"
        [ describe "After tapping such months and saving, the questionnaire holds only the months the user picked that had no recorded visit"
            [ test "tapping recorded months 2, 4 and 6 between picks of months 3 and 8 saves only months 3 and 8" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 2
                        |> tapMonth 3
                        |> tapMonth 4
                        |> tapMonth 8
                        |> tapMonth 6
                        |> savedDates
                        |> Expect.equal (Just (EverySet.fromList [ ancPickedDate 3, ancPickedDate 8 ]))
            , test "tapping only recorded months saves no visit dates" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 2
                        |> tapMonth 4
                        |> tapMonth 6
                        |> savedDates
                        |> Expect.equal (Just EverySet.empty)
            ]
        , describe "A month with no recorded visit is picked by a tap and un-picked by a second tap, as today"
            [ test "one tap on month 3 picks it" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 3
                        |> pickedOnForm
                        |> Expect.equal (EverySet.singleton (ancPickedDate 3))
            , test "a second tap on month 3 un-picks it" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 3
                        |> tapMonth 3
                        |> pickedOnForm
                        |> Expect.equal EverySet.empty
            , test "a tap on recorded month 4 between the two taps on month 3 leaves nothing picked" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 3
                        |> tapMonth 4
                        |> tapMonth 3
                        |> pickedOnForm
                        |> Expect.equal EverySet.empty
            , test "with no recorded visits, a tap on month 2 picks it and a second tap un-picks it" <|
                \_ ->
                    let
                        picked =
                            answeredYes EverySet.empty |> tapMonth 2
                    in
                    ( pickedOnForm picked, pickedOnForm (tapMonth 2 picked) )
                        |> Expect.equal ( EverySet.singleton (ancPickedDate 2), EverySet.empty )
            ]
        , describe "The \"fewer than 4 ANC visits\" counseling message shows when recorded visits plus picked months are fewer than 4; tapping a recorded month does not change it"
            [ test "3 recorded visits, nothing picked: the message shows" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> counselingShown
                        |> Expect.equal True
            , test "3 recorded visits, recorded month 4 tapped: the message still shows" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 4
                        |> counselingShown
                        |> Expect.equal True
            , test "3 recorded visits, month 3 picked: the message is gone" <|
                \_ ->
                    answeredYes ancRecordedVisits
                        |> tapMonth 3
                        |> counselingShown
                        |> Expect.equal False
            , -- Visits are counted, not months: two visits recorded in month 3
              -- and one in month 5 are 3 visits, and tapping month 3 adds none.
              test "2 visits recorded in month 3 and 1 in month 5, month 3 tapped: the message still shows" <|
                \_ ->
                    answeredYes
                        (EverySet.fromList
                            [ Date.fromCalendarDate 2025 Mar 12
                            , Date.fromCalendarDate 2025 Apr 2
                            , Date.fromCalendarDate 2025 May 20
                            ]
                        )
                        |> tapMonth 3
                        |> counselingShown
                        |> Expect.equal True
            ]
        ]


{-| The child the NCDA Antenatal Care step is filled for: born on 17 October
2025, three months old on the day the questionnaire is filled.
-}
ancChildId : PersonId
ancChildId =
    toEntityUuid "ncda-child"


ancChildBirthDate : NominalDate
ancChildBirthDate =
    Date.fromCalendarDate 2025 Oct 17


ancQuestionnaireDate : NominalDate
ancQuestionnaireDate =
    Date.fromCalendarDate 2026 Jan 15


{-| The child's mother has a pregnancy whose EDD puts its start on 10 January
2025, with nurse prenatal encounters on the three recorded visit dates. A
postpartum encounter is not an antenatal visit and blocks no month.
-}
ancPregnancyDb : ModelIndexedDb
ancPregnancyDb =
    let
        participantId =
            toEntityUuid "ncda-pregnancy"

        pregnancy =
            let
                participant =
                    testParticipant ancPregnancyStart AntenatalEncounter
            in
            { participant | eddDate = Just (lmpToEDDDate ancPregnancyStart) }

        encounters =
            [ ( "enc-1", emptyPrenatalEncounter participantId ancRecordedMonth2 NurseEncounter Nothing )
            , ( "enc-2", emptyPrenatalEncounter participantId ancRecordedMonth4FirstDay NurseEncounter Nothing )
            , ( "enc-3", emptyPrenatalEncounter participantId ancRecordedMonth6LastDay NurseEncounter Nothing )
            , ( "enc-4", emptyPrenatalEncounter participantId ancChildBirthDate NursePostpartumEncounter Nothing )
            ]
                |> List.map (\( id, encounter ) -> ( toEntityUuid id, encounter ))
                |> Dict.fromList
    in
    { emptyModelIndexedDb
        | pregnancyByNewborn = Dict.singleton ancChildId (Success (Just ( participantId, pregnancy )))
        , prenatalEncountersByParticipant = Dict.singleton participantId (Success encounters)
    }


{-| The NCDA config the group session builds, for a child whose NCDA was never
filled before (so the Antenatal Care step is asked), with no newborn exam (so
the birth weight and birth defect questions are asked on that step too).
-}
groupNCDAConfig : NCDAContentConfig MsgChild
groupNCDAConfig =
    { atHealthCenter = True
    , showTasksTray = False
    , pregnancySummary = Nothing
    , ncdaNeverFilled = True
    , ncdaNotFilledAfterAgeOfSixMonths = True
    , setUpdateANCVisitsMsg = SetUpdateANCVisits
    , toggleANCVisitDateMsg = ToggleANCVisitDate
    , setBoolInputMsg = SetNCDABoolInput
    , setBirthWeightMsg = SetBirthWeight
    , setChildReceivesVitaminAMsg = SetChildReceivesVitaminA
    , setStuntingLevelMsg = SetStuntingLevel
    , setWeightMsg = SetWeight
    , setMuacMsg = SetMuac
    , setStepMsg = SetNCDAFormStep
    , setHelperStateMsg = SetNCDAHelperState
    , setMeasurementOutOfRangePopupMsg = SetMeasurementOutOfRangePopup
    , saveMsg = SendOutMsgChild NoOp
    }


{-| The NCDA questionnaire as the shared view renders it for the child above,
on the day it is filled, at Rwanda.
-}
renderNCDA : NCDAContentConfig msg -> ModelIndexedDb -> NCDAForm -> Query.Single msg
renderNCDA config db form =
    viewNCDAContent English
        ancQuestionnaireDate
        SiteRwanda
        ancChildId
        (testChild ancChildBirthDate)
        config
        Nothing
        False
        form
        db
        |> div []
        |> Query.fromHtml


{-| The NCDA Antenatal Care step as the shared view renders it. The group
session, Nutrition, Well Child and Child Scoreboard all render this one view,
each passing its own toggle message; the group session's is used here.
-}
ncdaAncMonthsViewTest : Test
ncdaAncMonthsViewTest =
    let
        rendered =
            renderNCDA groupNCDAConfig
                ancPregnancyDb
                { emptyNCDAForm
                    | step = Just NCDAStepAntenatalCare
                    , updateANCVisits = Just True
                    , ancVisitsDates = Just EverySet.empty
                }

        monthRadio monthNumber =
            rendered
                |> Query.findAll [ class "month-radio" ]
                |> Query.index (monthNumber - 1)

        tapMonth monthNumber =
            monthRadio monthNumber
                |> Query.find [ tag "label" ]
                |> Event.simulate Event.click
    in
    describe "NCDA ANC months, as the shared view renders them"
        [ describe "A month that already shows a recorded antenatal visit does not change when tapped, and tapping it adds no visit to the questionnaire"
            [ test "recorded months 2, 4 and 6 are shown checked and greyed out" <|
                \_ ->
                    Expect.all
                        (List.map
                            (\monthNumber _ ->
                                monthRadio monthNumber
                                    |> Query.find [ tag "input" ]
                                    |> Query.has [ classes [ "checked", "disabled" ] ]
                            )
                            [ 2, 4, 6 ]
                        )
                        ()
            , test "tapping recorded month 2 sends no message" <|
                \_ ->
                    tapMonth 2 |> Event.toResult |> Expect.err
            , test "tapping recorded month 4 sends no message" <|
                \_ ->
                    tapMonth 4 |> Event.toResult |> Expect.err
            , test "tapping recorded month 6 sends no message" <|
                \_ ->
                    tapMonth 6 |> Event.toResult |> Expect.err
            ]
        , describe "A month with no recorded visit is picked by a tap, with the date 14 days into that month"
            [ test "tapping month 3 toggles 24 March 2025" <|
                \_ ->
                    tapMonth 3 |> Event.expect (ToggleANCVisitDate (ancPickedDate 3))
            , test "tapping month 7 toggles 24 July 2025" <|
                \_ ->
                    tapMonth 7 |> Event.expect (ToggleANCVisitDate (ancPickedDate 7))
            , test "month 3 is shown neither checked nor greyed out" <|
                \_ ->
                    monthRadio 3
                        |> Query.find [ tag "input" ]
                        |> Expect.all
                            [ Query.hasNot [ class "checked" ]
                            , Query.hasNot [ class "disabled" ]
                            ]
            ]
        , test "3 recorded visits and nothing picked: the \"fewer than 4 ANC visits\" counseling message shows" <|
            \_ ->
                rendered
                    |> Query.has [ classes [ "label", "counseling" ] ]
        ]



-- NCDA ANTENATAL CARE: ANC VISITS NOT ON RECORD


{-| The Antenatal Care step with every question but the ANC visits one
answered: no supplements during pregnancy, no birth defect, born at 3000 g.

With no newborn exam, the step's tasks are the ANC visits question, the months
(only after "Yes"), supplements, birth defect and birth weight. So after "No"
the step has 4 tasks, and after "Yes" it has 5.

-}
ancOtherQuestionsAnswered : NCDAForm
ancOtherQuestionsAnswered =
    { emptyNCDAForm
        | step = Just NCDAStepAntenatalCare
        , supplementsDuringPregnancy = Just False
        , bornWithBirthDefect = Just False
        , birthWeight = Just (WeightInGrm 3000)
    }


{-| The "ANC visits not on record" question is the first Yes/No question on
the Antenatal Care step; its first answer is "Yes", its second "No".
-}
ancVisitsAnswer : Int -> Query.Single msg -> Query.Single msg
ancVisitsAnswer index rendered =
    rendered
        |> Query.findAll [ class "yes-no" ]
        |> Query.first
        |> Query.findAll [ tag "input" ]
        |> Query.index index


tapAncVisitsAnswer : Bool -> Query.Single msg -> Event msg
tapAncVisitsAnswer answer rendered =
    rendered
        |> Query.findAll [ class "yes-no" ]
        |> Query.first
        |> Query.findAll [ tag "label" ]
        |> Query.index
            (if answer then
                0

             else
                1
            )
        |> Event.simulate Event.click


tapAncMonth : Int -> Query.Single msg -> Event msg
tapAncMonth monthNumber rendered =
    rendered
        |> Query.findAll [ class "month-radio" ]
        |> Query.index (monthNumber - 1)
        |> Query.find [ tag "label" ]
        |> Event.simulate Event.click


{-| What the nurse sees of the step's state: the task counter, and whether the
one button below the step (Save, which also moves on to the next step) can be
pressed. A button that cannot be pressed is greyed out and sends nothing.
-}
expectAncStep : { counter : String, canMoveOn : Bool } -> Query.Single msg -> Expect.Expectation
expectAncStep expected rendered =
    let
        button =
            rendered
                |> Query.find [ class "actions" ]
                |> Query.find [ tag "button" ]
    in
    Expect.all
        [ \_ ->
            rendered
                |> Query.find [ class "tasks-count" ]
                |> Query.has [ text expected.counter ]
        , \_ ->
            if expected.canMoveOn then
                button |> Query.has [ class "active" ]

            else
                button |> Query.has [ class "disabled" ]
        , \_ ->
            if expected.canMoveOn then
                button |> Event.simulate Event.click |> Event.toResult |> Expect.ok

            else
                button |> Event.simulate Event.click |> Event.toResult |> Expect.err
        ]
        ()


ancStepIncomplete : { counter : String, canMoveOn : Bool }
ancStepIncomplete =
    { counter = "4/5 Tasks Completed", canMoveOn = False }


ancStepCompleteAfterYes : { counter : String, canMoveOn : Bool }
ancStepCompleteAfterYes =
    { counter = "5/5 Tasks Completed", canMoveOn = True }


ancStepCompleteAfterNo : { counter : String, canMoveOn : Bool }
ancStepCompleteAfterNo =
    { counter = "4/4 Tasks Completed", canMoveOn = True }


{-| The Antenatal Care step, rendered by the shared view from a form in a given
state. The group session's config is used; the hosts below drive the same view
with their own configs.

The child's mother has visits on record in months 2, 4 and 6, which the view
shows checked and greyed out. Those are not months the nurse ticked.

-}
ncdaAncVisitsNotOnRecordViewTest : Test
ncdaAncVisitsNotOnRecordViewTest =
    let
        shown form =
            renderNCDA groupNCDAConfig ancPregnancyDb form

        answeredYes picked =
            { ancOtherQuestionsAnswered | updateANCVisits = Just True, ancVisitsDates = Just picked }

        answeredNo picked =
            { ancOtherQuestionsAnswered | updateANCVisits = Just False, ancVisitsDates = picked }

        -- The NCDA saved earlier the same day, with every Antenatal Care
        -- question answered "No" and a birth weight of 3000 g, and the given
        -- months of ANC visits not on record.
        savedWithMonths months =
            { signs = EverySet.singleton NoNCDASigns
            , birthWeight = Just (WeightInGrm 3000)
            , ancVisitsDates = EverySet.fromList (List.map ancPickedDate months)
            , receivesVitaminA = Nothing
            , stuntingLevel = Nothing
            , weight = Nothing
            , muac = Nothing
            }

        reopened saved =
            shown (ncdaFormWithDefault { emptyNCDAForm | step = Just NCDAStepAntenatalCare } (Just saved))

        monthInput monthNumber rendered =
            rendered
                |> Query.findAll [ class "month-radio" ]
                |> Query.index (monthNumber - 1)
                |> Query.find [ tag "input" ]

        -- The Child Scoreboard's step tray: the Antenatal Care tab is marked
        -- completed when it is not the step being shown and its tasks are done.
        ancTab rendered =
            rendered
                |> Query.find [ class "link-section", containing [ class "icon-ncda-antenatal" ] ]

        childScoreboardOnLaterStep form =
            renderNCDA (childScoreboardNCDAConfig ancChildId)
                ancPregnancyDb
                { form | step = Just NCDAStepUniversalInterventions }
    in
    describe "NCDA Antenatal Care: the \"ANC visits not on record\" answer and its months"
        [ describe "In the NCDA questionnaire's Antenatal Care step, answering \"Yes\" to \"there are ANC visits not on record\" with no month ticked leaves the step incomplete: the task counter is short by one, and the step cannot be saved or continued"
            [ test "\"Yes\" with no month ticked: the counter reads 4/5 and the button is greyed out and sends nothing" <|
                \_ ->
                    shown (answeredYes EverySet.empty)
                        |> expectAncStep ancStepIncomplete
            , -- Months 2, 4 and 6 show checked because visits are on record
              -- in them. The nurse ticked none, so nothing about missing
              -- visits would be saved.
              test "\"Yes\" with only the months of recorded visits showing checked: the step is still incomplete" <|
                \_ ->
                    Expect.all
                        [ \rendered ->
                            monthInput 4 rendered |> Query.has [ classes [ "checked", "disabled" ] ]
                        , expectAncStep ancStepIncomplete
                        ]
                        (shown (answeredYes EverySet.empty))
            , test "\"Yes\" with no month ticked, for a child whose mother has no pregnancy on record: the step is incomplete" <|
                \_ ->
                    renderNCDA groupNCDAConfig emptyModelIndexedDb (answeredYes EverySet.empty)
                        |> expectAncStep ancStepIncomplete
            , test "\"Yes\" before any set of months exists on the form: the step is incomplete" <|
                \_ ->
                    shown { ancOtherQuestionsAnswered | updateANCVisits = Just True, ancVisitsDates = Nothing }
                        |> expectAncStep ancStepIncomplete
            , test "the Child Scoreboard tray, on a later step: the Antenatal Care tab is not marked completed after \"Yes\" with no month" <|
                \_ ->
                    childScoreboardOnLaterStep (answeredYes EverySet.empty)
                        |> ancTab
                        |> Query.hasNot [ class "completed" ]
            ]
        , describe "Ticking at least one month completes the step"
            [ test "\"Yes\" with month 3 ticked: 5/5, the button can be pressed" <|
                \_ ->
                    shown (answeredYes (EverySet.singleton (ancPickedDate 3)))
                        |> expectAncStep ancStepCompleteAfterYes
            , test "\"Yes\" with months 3 and 8 ticked: 5/5, the button can be pressed" <|
                \_ ->
                    shown (answeredYes (EverySet.fromList [ ancPickedDate 3, ancPickedDate 8 ]))
                        |> expectAncStep ancStepCompleteAfterYes
            , test "the Child Scoreboard tray, on a later step: the Antenatal Care tab is marked completed after \"Yes\" with month 3" <|
                \_ ->
                    childScoreboardOnLaterStep (answeredYes (EverySet.singleton (ancPickedDate 3)))
                        |> ancTab
                        |> Query.has [ class "completed" ]
            ]
        , describe "Answering \"No\" completes the step without any month"
            [ test "\"No\" with no set of months on the form: 4/4, the button can be pressed, no months are asked" <|
                \_ ->
                    Expect.all
                        [ expectAncStep ancStepCompleteAfterNo
                        , Query.findAll [ class "month-radio" ] >> Query.count (Expect.equal 0)
                        ]
                        (shown (answeredNo Nothing))
            , -- The shape the form is left in when "No" is tapped, or when the
              -- last ticked month is unticked: "No" with an empty set of months.
              test "\"No\" with an empty set of months: 4/4, the button can be pressed" <|
                \_ ->
                    shown (answeredNo (Just EverySet.empty))
                        |> expectAncStep ancStepCompleteAfterNo
            ]
        , describe "Reopening a saved questionnaire with months ticked shows \"Yes\" with those months, and the step is complete"
            [ test "saved with months 3 and 8: \"Yes\" is selected" <|
                \_ ->
                    reopened (savedWithMonths [ 3, 8 ])
                        |> ancVisitsAnswer 0
                        |> Query.has [ class "checked" ]
            , test "saved with months 3 and 8: months 3 and 8 show ticked, and are not greyed out" <|
                \_ ->
                    Expect.all
                        (List.concatMap
                            (\monthNumber ->
                                [ monthInput monthNumber >> Query.has [ class "checked" ]
                                , monthInput monthNumber >> Query.hasNot [ class "disabled" ]
                                ]
                            )
                            [ 3, 8 ]
                        )
                        (reopened (savedWithMonths [ 3, 8 ]))
            , test "saved with months 3 and 8: month 5 shows unticked" <|
                \_ ->
                    reopened (savedWithMonths [ 3, 8 ])
                        |> monthInput 5
                        |> Query.hasNot [ class "checked" ]
            , test "saved with months 3 and 8: 5/5, the button can be pressed" <|
                \_ ->
                    reopened (savedWithMonths [ 3, 8 ])
                        |> expectAncStep ancStepCompleteAfterYes
            , -- A saved NCDA holds no answer to the question itself, only the
              -- months; no months reads back as "No".
              test "saved with no months: \"No\" is selected, 4/4, the button can be pressed" <|
                \_ ->
                    Expect.all
                        [ ancVisitsAnswer 1 >> Query.has [ class "checked" ]
                        , expectAncStep ancStepCompleteAfterNo
                        ]
                        (reopened (savedWithMonths []))
            ]
        ]


{-| One place the NCDA questionnaire appears: the config it builds for the
shared view, how it holds the form, and its own handler for the messages the
view sends.
-}
type alias NCDAHost msg model =
    { name : String
    , config : NCDAContentConfig msg
    , start : NCDAForm -> model
    , update : msg -> model -> model
    , form : model -> NCDAForm
    }


withNCDAForm : NCDAForm -> { a | ncdaData : NCDAData } -> { a | ncdaData : NCDAData }
withNCDAForm form model =
    let
        data =
            model.ncdaData
    in
    { model | ncdaData = { data | form = form } }


groupSessionHost : NCDAHost MsgChild ModelChild
groupSessionHost =
    { name = "group session"
    , config = groupNCDAConfig
    , start = \form -> withNCDAForm form emptyModelChild
    , update = \msg model -> updateChild SiteRwanda msg model |> (\( updated, _, _ ) -> updated)
    , form = .ncdaData >> .form
    }


{-| The config the Child Scoreboard builds: filled by a CHW (not at a health
centre), with the step tray.
-}
childScoreboardNCDAConfig : PersonId -> NCDAContentConfig ChildScoreboardActivity.Msg
childScoreboardNCDAConfig personId =
    { atHealthCenter = False
    , showTasksTray = True
    , pregnancySummary = Nothing
    , ncdaNeverFilled = True
    , ncdaNotFilledAfterAgeOfSixMonths = True
    , setUpdateANCVisitsMsg = ChildScoreboardActivity.SetUpdateANCVisits
    , toggleANCVisitDateMsg = ChildScoreboardActivity.ToggleANCVisitDate
    , setBoolInputMsg = ChildScoreboardActivity.SetNCDABoolInput
    , setBirthWeightMsg = ChildScoreboardActivity.SetBirthWeight
    , setChildReceivesVitaminAMsg = ChildScoreboardActivity.SetChildReceivesVitaminA
    , setStuntingLevelMsg = ChildScoreboardActivity.SetStuntingLevel
    , setWeightMsg = ChildScoreboardActivity.SetWeight
    , setMuacMsg = ChildScoreboardActivity.SetMuac
    , setStepMsg = ChildScoreboardActivity.SetNCDAFormStep
    , setHelperStateMsg = ChildScoreboardActivity.SetNCDAHelperState
    , setMeasurementOutOfRangePopupMsg = ChildScoreboardActivity.SetMeasurementOutOfRangePopup
    , saveMsg = ChildScoreboardActivity.SaveNCDA personId Nothing
    }


childScoreboardHost : NCDAHost ChildScoreboardActivity.Msg ChildScoreboardActivity.Model
childScoreboardHost =
    { name = "Child Scoreboard"
    , config = childScoreboardNCDAConfig ancChildId
    , start = \form -> withNCDAForm form ChildScoreboardActivity.emptyModel
    , update =
        \msg model ->
            ChildScoreboardActivityUpdate.update ancQuestionnaireDate SiteRwanda (toEntityUuid "encounter") emptyModelIndexedDb msg model
                |> (\( updated, _, _ ) -> updated)
    , form = .ncdaData >> .form
    }


{-| The config Nutrition (individual) builds: at a health centre, with the
step tray.
-}
nutritionHost : NCDAHost NutritionActivity.Msg NutritionActivity.Model
nutritionHost =
    { name = "Nutrition (individual)"
    , config =
        { atHealthCenter = True
        , showTasksTray = True
        , pregnancySummary = Nothing
        , ncdaNeverFilled = True
        , ncdaNotFilledAfterAgeOfSixMonths = True
        , setUpdateANCVisitsMsg = NutritionActivity.SetUpdateANCVisits
        , toggleANCVisitDateMsg = NutritionActivity.ToggleANCVisitDate
        , setBoolInputMsg = NutritionActivity.SetNCDABoolInput
        , setBirthWeightMsg = NutritionActivity.SetBirthWeight
        , setChildReceivesVitaminAMsg = NutritionActivity.SetChildReceivesVitaminA
        , setStuntingLevelMsg = NutritionActivity.SetStuntingLevel
        , setWeightMsg = NutritionActivity.SetWeightForNCDA
        , setMuacMsg = NutritionActivity.SetMuacForNCDA
        , setStepMsg = NutritionActivity.SetNCDAFormStep
        , setHelperStateMsg = NutritionActivity.SetNCDAHelperState
        , setMeasurementOutOfRangePopupMsg = NutritionActivity.SetMeasurementOutOfRangePopup
        , saveMsg = NutritionActivity.SaveNCDA ancChildId Nothing
        }
    , start = \form -> withNCDAForm form NutritionActivity.emptyModel
    , update =
        \msg model ->
            NutritionActivityUpdate.update SiteRwanda (toEntityUuid "encounter") emptyModelIndexedDb msg model
                |> (\( updated, _, _ ) -> updated)
    , form = .ncdaData >> .form
    }


{-| The config Well Child builds: at a health centre, with the step tray.
-}
wellChildHost : NCDAHost WellChildActivity.Msg WellChildActivity.Model
wellChildHost =
    { name = "Well Child"
    , config =
        { atHealthCenter = True
        , showTasksTray = True
        , pregnancySummary = Nothing
        , ncdaNeverFilled = True
        , ncdaNotFilledAfterAgeOfSixMonths = True
        , setUpdateANCVisitsMsg = WellChildActivity.SetUpdateANCVisits
        , toggleANCVisitDateMsg = WellChildActivity.ToggleANCVisitDate
        , setBoolInputMsg = WellChildActivity.SetNCDABoolInput
        , setBirthWeightMsg = WellChildActivity.SetBirthWeight
        , setChildReceivesVitaminAMsg = WellChildActivity.SetChildReceivesVitaminA
        , setStuntingLevelMsg = WellChildActivity.SetStuntingLevel
        , setWeightMsg = WellChildActivity.SetWeightForNCDA
        , setMuacMsg = WellChildActivity.SetMuacForNCDA
        , setStepMsg = WellChildActivity.SetNCDAFormStep
        , setHelperStateMsg = WellChildActivity.SetNCDAHelperState
        , setMeasurementOutOfRangePopupMsg = WellChildActivity.SetMeasurementOutOfRangePopup
        , saveMsg = WellChildActivity.SaveNCDA ancChildId Nothing
        }
    , start = \form -> withNCDAForm form WellChildActivity.emptyModel
    , update =
        \msg model ->
            WellChildActivityUpdate.update ancQuestionnaireDate SiteRwanda (toEntityUuid "encounter") emptyModelIndexedDb msg model
                |> (\( updated, _, _ ) -> updated)
    , form = .ncdaData >> .form
    }


{-| The nurse's taps, played through one place the questionnaire appears: each
tap is made on the step as the shared view renders the current form, and the
message it sends goes to that place's own handler. A tap that sends nothing
stops the play with the reason.
-}
playAncTaps : NCDAHost msg model -> List (Query.Single msg -> Event msg) -> Result String model
playAncTaps host taps =
    List.foldl
        (\tap ->
            Result.andThen
                (\model ->
                    renderNCDA host.config ancPregnancyDb (host.form model)
                        |> tap
                        |> Event.toResult
                        |> Result.map (\msg -> host.update msg model)
                )
        )
        (Ok (host.start ancOtherQuestionsAnswered))
        taps


expectAfterAncTaps : NCDAHost msg model -> List (Query.Single msg -> Event msg) -> (Query.Single msg -> Expect.Expectation) -> Expect.Expectation
expectAfterAncTaps host taps expectation =
    case playAncTaps host taps of
        Err reason ->
            Expect.fail reason

        Ok model ->
            renderNCDA host.config ancPregnancyDb (host.form model)
                |> expectation


{-| Every criterion, played as taps on the step through each place the
questionnaire appears. Month 3 and month 8 have no visit on record.
-}
ncdaAncVisitsNotOnRecordHostTest : NCDAHost msg model -> Test
ncdaAncVisitsNotOnRecordHostTest host =
    let
        yes =
            tapAncVisitsAnswer True

        no =
            tapAncVisitsAnswer False

        expectAnswer index =
            ancVisitsAnswer index >> Query.has [ class "checked" ]
    in
    describe ("This holds wherever the questionnaire appears: " ++ host.name)
        [ test "answering \"Yes\" with no month ticked leaves the step incomplete: 4/5, the button is greyed out and sends nothing" <|
            \_ ->
                expectAfterAncTaps host [ yes ] (expectAncStep ancStepIncomplete)
        , test "ticking at least one month completes the step: \"Yes\", month 3 — 5/5, the button can be pressed" <|
            \_ ->
                expectAfterAncTaps host [ yes, tapAncMonth 3 ] (expectAncStep ancStepCompleteAfterYes)
        , test "\"Yes\", months 3 and 8, month 8 unticked: \"Yes\" stays, 5/5, the button can be pressed" <|
            \_ ->
                expectAfterAncTaps host
                    [ yes, tapAncMonth 3, tapAncMonth 8, tapAncMonth 8 ]
                    (Expect.all [ expectAnswer 0, expectAncStep ancStepCompleteAfterYes ])
        , test "unticking the last ticked month switches the answer to \"No\", and the step is complete: 4/4" <|
            \_ ->
                expectAfterAncTaps host
                    [ yes, tapAncMonth 3, tapAncMonth 3 ]
                    (Expect.all [ expectAnswer 1, expectAncStep ancStepCompleteAfterNo ])
        , test "answering \"No\" completes the step without any month: 4/4" <|
            \_ ->
                expectAfterAncTaps host [ no ] (expectAncStep ancStepCompleteAfterNo)
        , test "\"Yes\" then \"No\": the step is complete without any month: 4/4" <|
            \_ ->
                expectAfterAncTaps host [ yes, no ] (expectAncStep ancStepCompleteAfterNo)
        , test "\"No\" then \"Yes\" with no month ticked: the step is incomplete: 4/5" <|
            \_ ->
                expectAfterAncTaps host [ no, yes ] (expectAncStep ancStepIncomplete)
        ]


ncdaAncVisitsNotOnRecordTest : Test
ncdaAncVisitsNotOnRecordTest =
    describe "NCDA Antenatal Care: ANC visits not on record"
        [ ncdaAncVisitsNotOnRecordViewTest
        , ncdaAncVisitsNotOnRecordHostTest childScoreboardHost
        , ncdaAncVisitsNotOnRecordHostTest groupSessionHost
        , ncdaAncVisitsNotOnRecordHostTest nutritionHost
        , ncdaAncVisitsNotOnRecordHostTest wellChildHost
        ]



-- NCDA QUESTIONS WITH A FOLLOW-UP


{-| An NCDA question asked only when another one is answered "Yes": the two
signs that are saved, the step both are asked on, and how the page's form holds
the answers.

`answerMain` is what the page does when the main question is answered: it sets
the answer, and leaves the follow-up question unanswered on the form.

-}
type alias NCDAFollowUpPair =
    { name : String
    , main : NCDASign
    , followUp : NCDASign
    , step : NCDAStep
    , mainAnswer : NCDAForm -> Maybe Bool
    , answerMain : Bool -> NCDAForm -> NCDAForm
    , answerFollowUp : Bool -> NCDAForm -> NCDAForm
    }


supplementsPair : NCDAFollowUpPair
supplementsPair =
    { name = "supplements in pregnancy"
    , main = SupplementsDuringPregnancy
    , followUp = TakenSupplementsPerGuidance
    , step = NCDAStepAntenatalCare
    , mainAnswer = .supplementsDuringPregnancy
    , answerMain = \value form -> { form | supplementsDuringPregnancy = Just value, takenSupplementsPerGuidance = Nothing }
    , answerFollowUp = \value form -> { form | takenSupplementsPerGuidance = Just value }
    }


ongeraPair : NCDAFollowUpPair
ongeraPair =
    { name = "Ongera"
    , main = OngeraMNP
    , followUp = TakingOngeraMNP
    , step = NCDAStepUniversalInterventions
    , mainAnswer = .ongeraMNP
    , answerMain = \value form -> { form | ongeraMNP = Just value, takingOngeraMNP = Nothing }
    , answerFollowUp = \value form -> { form | takingOngeraMNP = Just value }
    }


fbfPair : NCDAFollowUpPair
fbfPair =
    { name = "FBF"
    , main = ChildReceivesFBF
    , followUp = ChildTakingFBF
    , step = NCDAStepTargetedInterventions
    , mainAnswer = .childReceivesFBF
    , answerMain = \value form -> { form | childReceivesFBF = Just value, childTakingFBF = Nothing }
    , answerFollowUp = \value form -> { form | childTakingFBF = Just value }
    }


cashTransferPair : NCDAFollowUpPair
cashTransferPair =
    { name = "cash transfer"
    , main = BeneficiaryCashTransfer
    , followUp = ReceivingCashTransfer
    , step = NCDAStepTargetedInterventions
    , mainAnswer = .beneficiaryCashTransfer
    , answerMain = \value form -> { form | beneficiaryCashTransfer = Just value, receivingCashTransfer = Nothing }
    , answerFollowUp = \value form -> { form | receivingCashTransfer = Just value }
    }


disabilitySupportPair : NCDAFollowUpPair
disabilitySupportPair =
    { name = "disability support"
    , main = ChildWithDisability
    , followUp = ReceivingSupport
    , step = NCDAStepTargetedInterventions
    , mainAnswer = .childWithDisability
    , answerMain = \value form -> { form | childWithDisability = Just value, receivingSupport = Nothing }
    , answerFollowUp = \value form -> { form | receivingSupport = Just value }
    }


ncdaFollowUpPairs : List NCDAFollowUpPair
ncdaFollowUpPairs =
    [ supplementsPair, ongeraPair, fbfPair, cashTransferPair, disabilitySupportPair ]


{-| An NCDA saved with the given signs, and with values in the other fields, so
that a save which loses any of them is noticed.
-}
ncdaSavedWith : List NCDASign -> NCDAValue
ncdaSavedWith signs =
    { signs = EverySet.fromList signs
    , birthWeight = Just (WeightInGrm 3000)
    , ancVisitsDates = EverySet.singleton (ancPickedDate 3)
    , receivesVitaminA = Just OptionReceive
    , stuntingLevel = Just LevelGreen
    , weight = Just (WeightInKg 6)
    , muac = Just (MuacInCm 13.5)
    }


{-| Both questions of every pair answered "Yes", and a sign that belongs to no
pair.
-}
ncdaAllPairsYes : List NCDASign
ncdaAllPairsYes =
    HasCleanWater :: List.concatMap (\pair -> [ pair.main, pair.followUp ]) ncdaFollowUpPairs


{-| The record is the one given, with exactly these signs, in any order.
-}
expectNCDASaved : List NCDASign -> Maybe NCDAValue -> Expect.Expectation
expectNCDASaved signs saved =
    case saved of
        Nothing ->
            Expect.fail "nothing was saved"

        Just value ->
            Expect.all
                [ \_ ->
                    if sameListMembers signs (EverySet.toList value.signs) then
                        Expect.pass

                    else
                        -- Shows both lists in the failure.
                        EverySet.toList value.signs |> Expect.equal signs
                , \_ ->
                    { value | signs = EverySet.empty }
                        |> Expect.equal (ncdaSavedWith [])
                ]
                ()


{-| What is saved for a question and its follow-up. The page's form starts
empty on a reopened questionnaire, and holds only what is answered since.

The scorecard ticks a row when the follow-up sign is among the saved signs, so
a follow-up sign that is not saved gives no tick.

-}
ncdaFollowUpAnswerSavedTest : NCDAFollowUpPair -> Test
ncdaFollowUpAnswerSavedTest pair =
    let
        resavedAfter savedSigns changes =
            List.foldl (<|) emptyNCDAForm changes
                |> toNCDAValueWithDefault (Just (ncdaSavedWith savedSigns))

        -- A questionnaire never saved, with every question answered "No" and
        -- the rest as in `ncdaSavedWith`, before the given changes.
        firstSaveAfter changes =
            List.foldl (<|) (ncdaFormWithDefault emptyNCDAForm (Just (ncdaSavedWith []))) changes
                |> toNCDAValueWithDefault Nothing

        withoutPair =
            List.filter (\sign -> sign /= pair.main && sign /= pair.followUp) ncdaAllPairsYes
    in
    describe pair.name
        [ describe "When a main NCDA question is changed from Yes to No and saved, its follow-up answer is no longer saved as Yes"
            [ test "neither the main answer nor the follow-up is saved, and every other answer is kept" <|
                \_ ->
                    resavedAfter ncdaAllPairsYes [ pair.answerMain False ]
                        |> expectNCDASaved withoutPair
            , test "when these were the only signs saved, the record is saved with no signs" <|
                \_ ->
                    resavedAfter [ pair.main, pair.followUp ] [ pair.answerMain False ]
                        |> expectNCDASaved [ NoNCDASigns ]
            , test "changed to No, back to Yes, and to No again" <|
                \_ ->
                    resavedAfter ncdaAllPairsYes [ pair.answerMain False, pair.answerMain True, pair.answerMain False ]
                        |> expectNCDASaved withoutPair
            , test "the follow-up was saved as No: it is still not saved as Yes" <|
                \_ ->
                    resavedAfter [ HasCleanWater, pair.main ] [ pair.answerMain False ]
                        |> expectNCDASaved [ HasCleanWater ]
            , test "on a questionnaire never saved: Yes to both, then No to the main question" <|
                \_ ->
                    firstSaveAfter [ pair.answerMain True, pair.answerFollowUp True, pair.answerMain False ]
                        |> expectNCDASaved [ NoNCDASigns ]
            ]
        , describe "When both are answered Yes, both are saved"
            [ test "on a questionnaire never saved" <|
                \_ ->
                    firstSaveAfter [ pair.answerMain True, pair.answerFollowUp True ]
                        |> expectNCDASaved [ pair.main, pair.followUp ]
            , test "on a reopened questionnaire saved with No to the main question" <|
                \_ ->
                    resavedAfter [ HasCleanWater ] [ pair.answerMain True, pair.answerFollowUp True ]
                        |> expectNCDASaved [ HasCleanWater, pair.main, pair.followUp ]
            , test "on a reopened questionnaire, after the main answer was changed to No and back" <|
                \_ ->
                    resavedAfter ncdaAllPairsYes [ pair.answerMain False, pair.answerMain True, pair.answerFollowUp True ]
                        |> expectNCDASaved ncdaAllPairsYes
            , test "Yes to the main question and No to the follow-up saves the main answer alone" <|
                \_ ->
                    resavedAfter [ HasCleanWater, pair.main, pair.followUp ] [ pair.answerFollowUp False ]
                        |> expectNCDASaved [ HasCleanWater, pair.main ]
            ]
        , describe "Saving a reopened form without changes keeps both"
            [ test "both saved as Yes are saved again" <|
                \_ ->
                    resavedAfter [ pair.main, pair.followUp ] []
                        |> expectNCDASaved [ pair.main, pair.followUp ]
            , test "a change to a question outside the pair keeps both" <|
                \_ ->
                    resavedAfter [ HasCleanWater, pair.main, pair.followUp ] [ \form -> { form | hasCleanWater = Just False } ]
                        |> expectNCDASaved [ pair.main, pair.followUp ]
            ]
        ]


{-| A place the questionnaire appears, with the pairs it asks about, and what
it stores when a questionnaire saved earlier is saved again.
-}
type alias NCDAResaveHost msg model =
    { host : NCDAHost msg model
    , pairs : List NCDAFollowUpPair
    , resave : NCDAValue -> model -> Result String NCDAValue
    }


{-| Every pair is asked about only when the questionnaire is filled by a CHW:
at a health centre the FBF questions are left out.
-}
filledByCHW : NCDAHost msg model -> NCDAHost msg model
filledByCHW host =
    let
        config =
            host.config
    in
    { host | config = { config | atHealthCenter = False } }


ncdaValueSent : (App.Model.Msg -> Maybe NCDAValue) -> ( model, Cmd msg, List App.Model.Msg ) -> Result String NCDAValue
ncdaValueSent toValue ( _, _, appMsgs ) =
    List.filterMap toValue appMsgs
        |> List.head
        |> Result.fromMaybe "the page saved nothing"


childScoreboardResave : NCDAResaveHost ChildScoreboardActivity.Msg ChildScoreboardActivity.Model
childScoreboardResave =
    { host = childScoreboardHost
    , pairs = ncdaFollowUpPairs
    , resave =
        \saved model ->
            ChildScoreboardActivityUpdate.update ancQuestionnaireDate
                SiteRwanda
                (toEntityUuid "encounter")
                emptyModelIndexedDb
                (ChildScoreboardActivity.SaveNCDA ancChildId (wrapMeasurement ancQuestionnaireDate saved))
                model
                |> ncdaValueSent
                    (\msg ->
                        case msg of
                            App.Model.MsgIndexedDb (Backend.Model.MsgChildScoreboardEncounter _ (Backend.ChildScoreboardEncounter.Model.SaveNCDA _ _ value)) ->
                                Just value

                            _ ->
                                Nothing
                    )
    }


nutritionResave : NCDAResaveHost NutritionActivity.Msg NutritionActivity.Model
nutritionResave =
    { host = filledByCHW nutritionHost
    , pairs = ncdaFollowUpPairs
    , resave =
        \saved model ->
            NutritionActivityUpdate.update SiteRwanda
                (toEntityUuid "encounter")
                emptyModelIndexedDb
                (NutritionActivity.SaveNCDA ancChildId (wrapMeasurement ancQuestionnaireDate saved))
                model
                |> ncdaValueSent
                    (\msg ->
                        case msg of
                            App.Model.MsgIndexedDb (Backend.Model.MsgNutritionEncounter _ (Backend.NutritionEncounter.Model.SaveNCDA _ _ value)) ->
                                Just value

                            _ ->
                                Nothing
                    )
    }


wellChildResave : NCDAResaveHost WellChildActivity.Msg WellChildActivity.Model
wellChildResave =
    { host = filledByCHW wellChildHost
    , pairs = ncdaFollowUpPairs
    , resave =
        \saved model ->
            WellChildActivityUpdate.update ancQuestionnaireDate
                SiteRwanda
                (toEntityUuid "encounter")
                emptyModelIndexedDb
                (WellChildActivity.SaveNCDA ancChildId (wrapMeasurement ancQuestionnaireDate saved))
                model
                |> ncdaValueSent
                    (\msg ->
                        case msg of
                            App.Model.MsgIndexedDb (Backend.Model.MsgWellChildEncounter _ (Backend.WellChildEncounter.Model.SaveNCDA _ _ value)) ->
                                Just value

                            _ ->
                                Nothing
                    )
    }


{-| A group session is always at a health centre, so it does not ask about FBF.
What it stores is worked out by its view and sent by the Save button of the last
step, so the page is rendered and the button is pressed.
-}
groupSessionResave : NCDAResaveHost MsgChild ModelChild
groupSessionResave =
    { host = groupSessionHost
    , pairs = List.filter (\pair -> pair.main /= ChildReceivesFBF) ncdaFollowUpPairs
    , resave =
        \saved model ->
            let
                form =
                    model.ncdaData.form

                sent =
                    viewChild English
                        ancQuestionnaireDate
                        SiteRwanda
                        False
                        ( ancChildId, testChild ancChildBirthDate )
                        Activity.Model.NCDA
                        { previous = emptyChildMeasurements
                        , current = { emptyChildMeasurements | ncda = wrapMeasurement ancQuestionnaireDate saved }
                        , update = NotAsked
                        }
                        ZScore.Model.emptyModel
                        openGroupSession
                        ancPregnancyDb
                        (withNCDAForm { form | step = Just NCDAStepInfrastructureEnvironment } model)
                        { height = Nothing, muac = Nothing, weight = Nothing, headCircumference = Nothing }
                        |> Query.fromHtml
                        |> Query.find [ class "actions" ]
                        |> Query.findAll [ tag "button" ]
                        -- The first button is Back.
                        |> Query.index -1
                        |> Event.simulate Event.click
                        |> Event.toResult
            in
            case sent of
                Ok (SendOutMsgChild (SaveNCDA _ value)) ->
                    Ok value

                Ok _ ->
                    Err "the page saved nothing"

                Err reason ->
                    Err reason
    }


openGroupSession : EditableSession
openGroupSession =
    { offlineSession =
        { session =
            { startDate = ancQuestionnaireDate
            , endDate = Nothing
            , clinicId = toEntityUuid "clinic"
            , clinicType = Pmtct
            , deleted = False
            }
        , allParticipantForms = Dict.empty
        , everyCounselingSchedule = Dict.empty
        , participants = { byId = Dict.empty, byChildId = Dict.empty, byMotherId = Dict.empty }
        , mothers = Dict.empty
        , children = Dict.singleton ancChildId (testChild ancChildBirthDate)
        , measurements = NotNeeded
        }
    , saveRequests = Backend.Session.Model.emptyModel
    , checkedIn = NotNeeded
    , summaryByParticipant = NotNeeded
    , summaryByActivity = NotNeeded
    }


{-| The criteria played through one place the questionnaire appears. The saved
questionnaire is reopened on the step that asks the main question, "No" is
tapped there as the page renders it, and the questionnaire is saved.

The main question is found by what its "No" does to the form, since the
questions on a step differ between a health centre and a CHW.

-}
ncdaFollowUpAnswerHostTest : NCDAResaveHost msg model -> Test
ncdaFollowUpAnswerHostTest { host, pairs, resave } =
    let
        saved =
            ncdaSavedWith ncdaAllPairsYes

        reopenedOn step =
            host.start { emptyNCDAForm | step = Just step }

        tapNoOnMain pair =
            let
                model =
                    reopenedOn pair.step

                rendered =
                    ncdaFormWithDefault (host.form model) (Just saved)
                        |> renderNCDA host.config ancPregnancyDb
            in
            List.range 0 9
                |> List.filterMap
                    (\index ->
                        rendered
                            |> Query.findAll [ class "yes-no" ]
                            |> Query.index index
                            |> Query.findAll [ tag "label" ]
                            |> Query.index 1
                            |> Event.simulate Event.click
                            |> Event.toResult
                            |> Result.toMaybe
                            |> Maybe.map (\msg -> host.update msg model)
                    )
                |> List.filter (host.form >> pair.mainAnswer >> (==) (Just False))
                |> List.head
                |> Result.fromMaybe "the main question is not on its step"

        expectSigns signs result =
            case result of
                Err reason ->
                    Expect.fail reason

                Ok value ->
                    expectNCDASaved signs (Just value)
    in
    describe ("This works the same in " ++ host.name)
        (test "saving a reopened form without changes keeps both answers of every pair"
            (\_ ->
                resave saved (reopenedOn NCDAStepTargetedInterventions)
                    |> expectSigns ncdaAllPairsYes
            )
            :: List.map
                (\pair ->
                    test (pair.name ++ ": No tapped on the main question and saved, the follow-up is no longer saved as Yes") <|
                        \_ ->
                            tapNoOnMain pair
                                |> Result.andThen (resave saved)
                                |> expectSigns (List.filter (\sign -> sign /= pair.main && sign /= pair.followUp) ncdaAllPairsYes)
                )
                pairs
        )


ncdaFollowUpAnswersTest : Test
ncdaFollowUpAnswersTest =
    describe "NCDA questions with a follow-up"
        (List.map ncdaFollowUpAnswerSavedTest ncdaFollowUpPairs
            ++ [ ncdaFollowUpAnswerHostTest childScoreboardResave
               , ncdaFollowUpAnswerHostTest groupSessionResave
               , ncdaFollowUpAnswerHostTest nutritionResave
               , ncdaFollowUpAnswerHostTest wellChildResave
               ]
        )



-- YES/NO QUESTIONS WITH A FOLLOW-UP


{-| A task list is complete when every entry holds an answer.
-}
followUpTasksComplete : List (Maybe Bool) -> Bool
followUpTasksComplete =
    List.all ((/=) Nothing)


{-| What the nurse sees of a "Why not?" question in the rendered inputs: whether
its options are on screen at all, how many of them are ticked, and whether the
task list counts as complete.

A stored "no reason" placeholder is not among the options, so it never shows
ticked; what gives the defect away is the task list reading complete while
nothing is ticked.

-}
expectWhyNot : { asked : Bool, ticked : Int, complete : Bool } -> ( List (Html msg), List (Maybe Bool) ) -> Expect.Expectation
expectWhyNot expected ( inputs, tasks ) =
    let
        rendered =
            Query.fromHtml (div [] inputs)

        options =
            Query.findAll [ classes [ "ui", "checkbox", "activity" ] ] rendered
    in
    Expect.all
        [ \_ ->
            if expected.asked then
                Query.count (Expect.atLeast 1) options

            else
                Query.count (Expect.equal 0) options
        , \_ ->
            Query.findAll
                [ classes [ "ui", "checkbox", "activity" ]
                , containing [ tag "input", class "checked" ]
                ]
                rendered
                |> Query.count (Expect.equal expected.ticked)
        , \_ ->
            followUpTasksComplete tasks
                |> Expect.equal expected.complete
        ]
        ()


{-| Referral to a facility asks "Why not?" after a "No". The saved record is
passed as `saved`; the form is the page's own form after the answer handler
ran, which sets the Yes/No answer and clears the reason. A stored "no reason"
is `NoReasonForNonReferral`.
-}
referralWhyNotTest : Test
referralWhyNotTest =
    let
        savedReferred =
            { signs = EverySet.fromList [ HandReferrerForm, ReferToHealthCenter ]
            , reasonForNotSendingToHC = NoReasonForNonReferral
            }

        savedNotReferred : ReasonForNonReferral -> SendToHCValue
        savedNotReferred reason =
            { signs = EverySet.singleton NoSendToHCSigns
            , reasonForNotSendingToHC = reason
            }

        -- The page's form right after "Yes" or "No" is tapped on a reopened record.
        answered value =
            { emptySendToHCForm | referToHealthCenter = Just value, reasonForNotSendingToHC = Nothing }

        reasonChosen reason form =
            { form | reasonForNotSendingToHC = Just reason }

        shown facility saved form =
            sendToHCFormWithDefault form saved
                |> sendToFacilityInputsAndTasks English facility (always ()) (always ()) (always ()) Nothing

        -- The record as comparable data: a set of signs compares unequal when built in another order.
        comparable =
            Maybe.map
                (\value ->
                    ( List.filter (\sign -> EverySet.member sign value.signs)
                        [ EnrollToNutritionProgram, HandReferrerForm, NoSendToHCSigns, PrenatalAccompanyToHC, ReferToHealthCenter, ReferToNutritionProgram ]
                    , value.reasonForNotSendingToHC
                    )
                )

        stored saved form =
            toSendToHCValueWithDefault saved form

        expectRecord expected =
            comparable >> Expect.equal (comparable (Just expected))
    in
    describe "Referral: the \"Why not?\" follow-up when a saved answer is changed"
        [ describe "A referral saved with \"Yes\", reopened and changed to \"No\": \"Why not?\" is unanswered and the task is not complete until a reason is chosen"
            [ test "health centre referral: \"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    shown FacilityHealthCenter (Just savedReferred) (answered False)
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            , test "hospital referral: \"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    shown FacilityHospital (Just savedReferred) (answered False)
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            , test "once a reason is chosen it is ticked and the task is complete" <|
                \_ ->
                    shown FacilityHealthCenter (Just savedReferred) (answered False |> reasonChosen ClientRefused)
                        |> expectWhyNot { asked = True, ticked = 1, complete = True }
            , test "the chosen reason is what gets saved, with no referral" <|
                \_ ->
                    stored (Just savedReferred) (answered False |> reasonChosen NoAmbulance)
                        |> Maybe.map
                            (\value ->
                                ( EverySet.member ReferToHealthCenter value.signs
                                , value.reasonForNotSendingToHC
                                )
                            )
                        |> Expect.equal (Just ( False, NoAmbulance ))
            , test "changed to \"No\" and back to \"Yes\": the task is complete and no reason is saved" <|
                \_ ->
                    Expect.all
                        [ \form ->
                            shown FacilityHealthCenter (Just savedReferred) form
                                |> expectWhyNot { asked = False, ticked = 0, complete = True }
                        , \form ->
                            stored (Just savedReferred) form
                                |> Maybe.map .reasonForNotSendingToHC
                                |> Expect.equal (Just NoReasonForNonReferral)
                        ]
                        (answered True)
            ]
        , describe "A referral saved with \"No\" and a reason, changed to \"Yes\" and saved: the record holds no reason"
            (List.map
                (\( label, reason ) ->
                    test ("saved reason: " ++ label) <|
                        \_ ->
                            stored (Just (savedNotReferred reason)) (answered True)
                                |> Maybe.map
                                    (\value ->
                                        ( EverySet.member ReferToHealthCenter value.signs
                                        , value.reasonForNotSendingToHC
                                        )
                                    )
                                |> Expect.equal (Just ( True, NoReasonForNonReferral ))
                )
                [ ( "client already in care", ClientAlreadyInCare )
                , ( "client refused", ClientRefused )
                , ( "client unable to afford fees", ClientUnableToAffordFees )
                , ( "no ambulance", NoAmbulance )
                , ( "not indicated", ReasonForNonReferralNotIndicated )
                , ( "other", ReasonForNonReferralOther )
                ]
                ++ [ test "the \"Why not?\" question is no longer asked and the task is complete" <|
                        \_ ->
                            shown FacilityHealthCenter (Just (savedNotReferred ClientRefused)) (answered True)
                                |> expectWhyNot { asked = False, ticked = 0, complete = True }
                   ]
            )
        , describe "A referral saved with \"No\" and a reason, reopened without changes: the reason is shown selected and the task is complete"
            [ test "the saved reason is ticked and the task is complete" <|
                \_ ->
                    shown FacilityHealthCenter (Just (savedNotReferred ClientRefused)) emptySendToHCForm
                        |> expectWhyNot { asked = True, ticked = 1, complete = True }
            , test "saving it again stores the same record" <|
                \_ ->
                    stored (Just (savedNotReferred ClientRefused)) emptySendToHCForm
                        |> expectRecord (savedNotReferred ClientRefused)
            , test "a different reason chosen replaces the saved one" <|
                \_ ->
                    stored (Just (savedNotReferred ClientRefused)) (reasonChosen NoAmbulance emptySendToHCForm)
                        |> expectRecord (savedNotReferred NoAmbulance)
            ]
        , describe "An older referral saved with \"No\" and no reason, reopened: \"Why not?\" is unanswered and the task is not complete"
            [ test "\"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    shown FacilityHealthCenter (Just (savedNotReferred NoReasonForNonReferral)) emptySendToHCForm
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    Expect.all
                        [ \form ->
                            shown FacilityHealthCenter (Just (savedNotReferred NoReasonForNonReferral)) form
                                |> expectWhyNot { asked = True, ticked = 1, complete = True }
                        , \form ->
                            stored (Just (savedNotReferred NoReasonForNonReferral)) form
                                |> expectRecord (savedNotReferred ClientUnableToAffordFees)
                        ]
                        (reasonChosen ClientUnableToAffordFees emptySendToHCForm)
            ]
        , describe "Records the defect does not touch stay as they are"
            [ test "a referral saved with \"Yes\", reopened without changes, is complete and saves the same record" <|
                \_ ->
                    Expect.all
                        [ \form ->
                            shown FacilityHealthCenter (Just savedReferred) form
                                |> expectWhyNot { asked = False, ticked = 0, complete = True }
                        , \form ->
                            stored (Just savedReferred) form
                                |> expectRecord savedReferred
                        ]
                        emptySendToHCForm
            , test "a first-time \"No\", with no saved record, leaves \"Why not?\" unanswered and the task not complete" <|
                \_ ->
                    let
                        form =
                            answered False
                    in
                    shown FacilityHealthCenter Nothing { form | handReferralForm = Just False }
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            ]
        ]


{-| Health education asks "Why not?" after a "No". The saved record is passed
as `saved`; the form is the page's own form after the answer handler ran, which
sets the Yes/No answer and clears the reason. A stored "no reason" is
`NoReasonForNotProvidingHealthEducation`.
-}
healthEducationWhyNotTest : Test
healthEducationWhyNotTest =
    let
        savedProvided =
            { signs = EverySet.singleton MalariaPrevention
            , reasonForNotProvidingHealthEducation = NoReasonForNotProvidingHealthEducation
            }

        savedNotProvided : ReasonForNotProvidingHealthEducation -> HealthEducationValue
        savedNotProvided reason =
            { signs = EverySet.singleton NoHealthEducationSigns
            , reasonForNotProvidingHealthEducation = reason
            }

        -- The page's form right after "Yes" or "No" is tapped on a reopened record.
        answered value =
            { emptyHealthEducationForm | educationForDiagnosis = Just value, reasonForNotProvidingHealthEducation = Nothing }

        reasonChosen reason form =
            { form | reasonForNotProvidingHealthEducation = Just reason }

        shown saved form =
            healthEducationFormWithDefault form saved
                |> healthEducationFormInputsAndTasks English (always ()) (always ())

        stored saved form =
            toHealthEducationValueWithDefault saved form
    in
    describe "Health education: the \"Why not?\" follow-up when a saved answer is changed"
        [ describe "Health education saved with \"Yes\", reopened and changed to \"No\": \"Why not?\" is unanswered and the task is not complete until a reason is chosen"
            [ test "\"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    shown (Just savedProvided) (answered False)
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            , test "once a reason is chosen it is ticked and the task is complete" <|
                \_ ->
                    shown (Just savedProvided) (answered False |> reasonChosen PatientRefused)
                        |> expectWhyNot { asked = True, ticked = 1, complete = True }
            , test "the chosen reason is what gets saved, with no education provided" <|
                \_ ->
                    stored (Just savedProvided) (answered False |> reasonChosen PatientTooIll)
                        |> Expect.equal (Just (savedNotProvided PatientTooIll))
            , test "changed to \"No\" and back to \"Yes\": the task is complete and no reason is saved" <|
                \_ ->
                    Expect.all
                        [ \form ->
                            shown (Just savedProvided) form
                                |> expectWhyNot { asked = False, ticked = 0, complete = True }
                        , \form ->
                            stored (Just savedProvided) form
                                |> Expect.equal (Just savedProvided)
                        ]
                        (answered True)
            ]
        , describe "Health education saved with \"No\" and a reason, changed to \"Yes\" and saved: the record holds no reason"
            (List.map
                (\( label, reason ) ->
                    test ("saved reason: " ++ label) <|
                        \_ ->
                            stored (Just (savedNotProvided reason)) (answered True)
                                |> Expect.equal (Just savedProvided)
                )
                [ ( "lack of appropriate education user guide", LackOfAppropriateEducationUserGuide )
                , ( "patient needs emergency referral", PatientNeedsEmergencyReferral )
                , ( "patient refused", PatientRefused )
                , ( "patient too ill", PatientTooIll )
                , ( "received emergency case", ReceivedEmergencyCase )
                ]
                ++ [ test "the \"Why not?\" question is no longer asked and the task is complete" <|
                        \_ ->
                            shown (Just (savedNotProvided PatientRefused)) (answered True)
                                |> expectWhyNot { asked = False, ticked = 0, complete = True }
                   ]
            )
        , describe "Health education saved with \"No\" and a reason, reopened without changes: the reason is shown selected and the task is complete"
            [ test "the saved reason is ticked and the task is complete" <|
                \_ ->
                    shown (Just (savedNotProvided PatientRefused)) emptyHealthEducationForm
                        |> expectWhyNot { asked = True, ticked = 1, complete = True }
            , test "saving it again stores the same record" <|
                \_ ->
                    stored (Just (savedNotProvided PatientRefused)) emptyHealthEducationForm
                        |> Expect.equal (Just (savedNotProvided PatientRefused))
            , test "a different reason chosen replaces the saved one" <|
                \_ ->
                    stored (Just (savedNotProvided PatientRefused)) (reasonChosen ReceivedEmergencyCase emptyHealthEducationForm)
                        |> Expect.equal (Just (savedNotProvided ReceivedEmergencyCase))
            ]
        , describe "Older health education saved with \"No\" and no reason, reopened: \"Why not?\" is unanswered and the task is not complete"
            [ test "\"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    shown (Just (savedNotProvided NoReasonForNotProvidingHealthEducation)) emptyHealthEducationForm
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    Expect.all
                        [ \form ->
                            shown (Just (savedNotProvided NoReasonForNotProvidingHealthEducation)) form
                                |> expectWhyNot { asked = True, ticked = 1, complete = True }
                        , \form ->
                            stored (Just (savedNotProvided NoReasonForNotProvidingHealthEducation)) form
                                |> Expect.equal (Just (savedNotProvided PatientRefused))
                        ]
                        (reasonChosen PatientRefused emptyHealthEducationForm)
            ]
        , describe "Records the defect does not touch stay as they are"
            [ test "health education saved with \"Yes\", reopened without changes, is complete and saves the same record" <|
                \_ ->
                    Expect.all
                        [ \form ->
                            shown (Just savedProvided) form
                                |> expectWhyNot { asked = False, ticked = 0, complete = True }
                        , \form ->
                            stored (Just savedProvided) form
                                |> Expect.equal (Just savedProvided)
                        ]
                        emptyHealthEducationForm
            , test "a first-time \"No\", with no saved record, leaves \"Why not?\" unanswered and the task not complete" <|
                \_ ->
                    shown Nothing (answered False)
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            ]
        ]


{-| The treatment review (Acute Illness subsequent visit, HIV, Tuberculosis)
asks "Why not?" after "taken as prescribed: No" and "How many doses?" after
"missed doses: Yes".

Its Yes/No handlers live inside `treatmentReviewInputsAndTasks`, so each test
reads the real handler off the rendered Yes/No label instead of copying it. The
pages run that handler on the form already merged with the saved record, keep
the result as the page's form, and merge it with the saved record again to
draw and to save; `tap` and `choose*` below follow the same steps.

A stored "no reason" is `NoReasonForNotTakingSign`; stored "no number" is 0
missed doses.

-}
ongoingTreatmentReviewFollowUpTest : Test
ongoingTreatmentReviewFollowUpTest =
    let
        savedWith : List TreatmentOngoingSign -> ReasonForNotTaking -> Int -> TreatmentOngoingValue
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

        merged saved pageForm =
            ongoingTreatmentReviewFormWithDefault pageForm saved

        -- The page's form after the label `answer` of the Yes/No input `inputClass` is tapped.
        tap inputClass answer saved pageForm =
            let
                form =
                    merged saved pageForm
            in
            treatmentReviewInputsAndTasks English
                (\updateFunc value -> updateFunc value)
                (always identity)
                (always identity)
                (always identity)
                form
                |> Tuple.first
                |> div []
                |> Query.fromHtml
                |> Query.find [ class inputClass ]
                |> Query.find [ tag "label", containing [ text answer ] ]
                |> Event.simulate Event.click
                |> Event.toResult
                |> Result.map (\updateFunc -> updateFunc form)

        -- The page's form after a reason for not taking is picked.
        chooseReason reason saved pageForm =
            let
                form =
                    merged saved pageForm
            in
            { form | reasonForNotTaking = Just reason, reasonForNotTakingDirty = True }

        -- The page's form after a number of missed doses is picked.
        chooseDoses doses saved pageForm =
            let
                form =
                    merged saved pageForm
            in
            { form | totalMissedDoses = Just doses, totalMissedDosesDirty = True }

        shown saved pageForm =
            merged saved pageForm
                |> treatmentReviewInputsAndTasks English (\_ _ -> ()) (always ()) (always ()) (always ())

        -- The record as comparable data: a set of signs compares unequal when built in another order.
        comparable =
            Maybe.map
                (\value ->
                    { signs =
                        List.filter (\sign -> EverySet.member sign value.signs)
                            [ FeelingBetter, MissedDoses, NoTreatmentOngoingSign, SideEffects, TakenAsPrescribed ]
                    , reasonForNotTaking = value.reasonForNotTaking
                    , missedDoses = value.missedDoses
                    , adverseEvents = EverySet.toList value.adverseEvents
                    }
                )

        stored saved pageForm =
            toOngoingTreatmentReviewValueWithDefault saved pageForm
                |> comparable

        expectRecord expected =
            Expect.equal (comparable (Just expected))

        onTapped result expectation =
            case result of
                Ok pageForm ->
                    expectation pageForm

                Err error ->
                    Expect.fail error

        -- "How many doses?" as drawn: asked or not, the number it shows (Nothing for empty), and the task list.
        expectHowManyDoses expected ( inputs, tasks ) =
            let
                selects =
                    Query.fromHtml (div [] inputs)
                        |> Query.findAll [ tag "select" ]

                numberShown =
                    case expected.number of
                        Just number ->
                            Query.first selects
                                |> Query.find [ tag "option", selected True ]
                                |> Query.has [ attribute (Html.Attributes.value (String.fromInt number)) ]

                        Nothing ->
                            -- Empty: any option marked selected is the blank one.
                            Query.first selects
                                |> Query.findAll [ tag "option", selected True ]
                                |> Query.each (Query.has [ attribute (Html.Attributes.value "") ])
            in
            Expect.all
                [ \_ ->
                    if expected.asked then
                        Expect.all [ \_ -> Query.count (Expect.equal 1) selects, \_ -> numberShown ] ()

                    else
                        Query.count (Expect.equal 0) selects
                , \_ ->
                    followUpTasksComplete tasks
                        |> Expect.equal expected.complete
                ]
                ()
    in
    describe "Treatment review: \"Why not?\" and \"How many doses?\" when a saved answer is changed"
        [ describe "A treatment review saved with \"taken as prescribed: Yes\", changed to \"No\": \"Why not?\" is unanswered and the task is not complete until a reason is chosen"
            [ test "\"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    onTapped (tap "taken-as-prescribed" "No" (Just savedAllGood) emptyOngoingTreatmentReviewForm)
                        (shown (Just savedAllGood)
                            >> expectWhyNot { asked = True, ticked = 0, complete = False }
                        )
            , test "once a reason is chosen it is ticked and the task is complete" <|
                \_ ->
                    onTapped (tap "taken-as-prescribed" "No" (Just savedAllGood) emptyOngoingTreatmentReviewForm)
                        (chooseReason NotTakingNoMoney (Just savedAllGood)
                            >> shown (Just savedAllGood)
                            >> expectWhyNot { asked = True, ticked = 1, complete = True }
                        )
            , test "the chosen reason is what gets saved" <|
                \_ ->
                    onTapped (tap "taken-as-prescribed" "No" (Just savedAllGood) emptyOngoingTreatmentReviewForm)
                        (chooseReason NotTakingMemoryProblems (Just savedAllGood)
                            >> stored (Just savedAllGood)
                            >> expectRecord (savedNotTaken NotTakingMemoryProblems)
                        )
            , test "changed to \"No\" and back to \"Yes\": the task is complete and no reason is saved" <|
                \_ ->
                    onTapped
                        (tap "taken-as-prescribed" "No" (Just savedAllGood) emptyOngoingTreatmentReviewForm
                            |> Result.andThen (tap "taken-as-prescribed" "Yes" (Just savedAllGood))
                        )
                        (Expect.all
                            [ shown (Just savedAllGood) >> expectWhyNot { asked = False, ticked = 0, complete = True }
                            , stored (Just savedAllGood) >> expectRecord savedAllGood
                            ]
                        )
            ]
        , describe "A treatment review saved with \"missed doses: No\", changed to \"Yes\": \"How many doses?\" is empty and the task is not complete until a number is chosen"
            [ test "\"How many doses?\" is asked, shows no number, the task is not complete" <|
                \_ ->
                    onTapped (tap "missed-doses" "Yes" (Just savedAllGood) emptyOngoingTreatmentReviewForm)
                        (shown (Just savedAllGood)
                            >> expectHowManyDoses { asked = True, number = Nothing, complete = False }
                        )
            , test "once a number is chosen it is shown and the task is complete" <|
                \_ ->
                    onTapped (tap "missed-doses" "Yes" (Just savedAllGood) emptyOngoingTreatmentReviewForm)
                        (chooseDoses 3 (Just savedAllGood)
                            >> shown (Just savedAllGood)
                            >> expectHowManyDoses { asked = True, number = Just 3, complete = True }
                        )
            , test "the chosen number is what gets saved" <|
                \_ ->
                    onTapped (tap "missed-doses" "Yes" (Just savedAllGood) emptyOngoingTreatmentReviewForm)
                        (chooseDoses 21 (Just savedAllGood)
                            >> stored (Just savedAllGood)
                            >> expectRecord (savedMissed 21)
                        )
            , test "changed to \"Yes\" and back to \"No\": the task is complete and zero doses are saved" <|
                \_ ->
                    onTapped
                        (tap "missed-doses" "Yes" (Just savedAllGood) emptyOngoingTreatmentReviewForm
                            |> Result.andThen (tap "missed-doses" "No" (Just savedAllGood))
                        )
                        (Expect.all
                            [ shown (Just savedAllGood) >> expectHowManyDoses { asked = False, number = Nothing, complete = True }
                            , stored (Just savedAllGood) >> expectRecord savedAllGood
                            ]
                        )
            ]
        , describe "A treatment review whose follow-up is no longer asked saves no earlier answer"
            [ test "saved \"taken as prescribed: No\" with a reason, changed to \"Yes\" and saved: the record holds no reason" <|
                \_ ->
                    onTapped (tap "taken-as-prescribed" "Yes" (Just (savedNotTaken NotTakingNoMoney)) emptyOngoingTreatmentReviewForm)
                        (stored (Just (savedNotTaken NotTakingNoMoney))
                            >> expectRecord savedAllGood
                        )
            , test "saved \"missed doses: Yes\" with 5 doses, changed to \"No\" and saved: the record holds zero doses" <|
                \_ ->
                    onTapped (tap "missed-doses" "No" (Just (savedMissed 5)) emptyOngoingTreatmentReviewForm)
                        (stored (Just (savedMissed 5))
                            >> expectRecord savedAllGood
                        )
            ]
        , describe "A treatment review saved with \"No\" and a reason, reopened without changes: the reason is shown selected and the task is complete"
            [ test "the saved reason is ticked and the task is complete" <|
                \_ ->
                    shown (Just (savedNotTaken NotTakingAdverseEvent)) emptyOngoingTreatmentReviewForm
                        |> expectWhyNot { asked = True, ticked = 1, complete = True }
            , test "saving it again stores the same record" <|
                \_ ->
                    stored (Just (savedNotTaken NotTakingAdverseEvent)) emptyOngoingTreatmentReviewForm
                        |> expectRecord (savedNotTaken NotTakingAdverseEvent)
            , test "the saved reason stays ticked when another question's answer is changed" <|
                \_ ->
                    onTapped (tap "feeling-better" "No" (Just (savedNotTaken NotTakingAdverseEvent)) emptyOngoingTreatmentReviewForm)
                        (shown (Just (savedNotTaken NotTakingAdverseEvent))
                            >> expectWhyNot { asked = True, ticked = 1, complete = True }
                        )
            , test "saved \"missed doses: Yes\" with 5 doses, reopened: 5 is shown and the task is complete" <|
                \_ ->
                    shown (Just (savedMissed 5)) emptyOngoingTreatmentReviewForm
                        |> expectHowManyDoses { asked = True, number = Just 5, complete = True }
            , test "saved \"missed doses: Yes\" with 5 doses, saved again: the same record" <|
                \_ ->
                    stored (Just (savedMissed 5)) emptyOngoingTreatmentReviewForm
                        |> expectRecord (savedMissed 5)
            ]
        , describe "An older treatment review saved with \"No\" and no reason, reopened: \"Why not?\" is unanswered and the task is not complete"
            [ test "\"Why not?\" is asked, nothing is ticked, the task is not complete" <|
                \_ ->
                    shown (Just (savedNotTaken NoReasonForNotTakingSign)) emptyOngoingTreatmentReviewForm
                        |> expectWhyNot { asked = True, ticked = 0, complete = False }
            , test "once a reason is chosen the task is complete and the reason is saved" <|
                \_ ->
                    Expect.all
                        [ shown (Just (savedNotTaken NoReasonForNotTakingSign)) >> expectWhyNot { asked = True, ticked = 1, complete = True }
                        , stored (Just (savedNotTaken NoReasonForNotTakingSign)) >> expectRecord (savedNotTaken NotTakingOther)
                        ]
                        (chooseReason NotTakingOther (Just (savedNotTaken NoReasonForNotTakingSign)) emptyOngoingTreatmentReviewForm)
            , test "saved \"missed doses: Yes\" with zero doses, reopened: \"How many doses?\" is empty and the task is not complete" <|
                \_ ->
                    shown (Just (savedMissed 0)) emptyOngoingTreatmentReviewForm
                        |> expectHowManyDoses { asked = True, number = Nothing, complete = False }
            ]
        , describe "Records the defect does not touch stay as they are"
            [ test "a review with no follow-up asked, reopened without changes, is complete and saves the same record" <|
                \_ ->
                    Expect.all
                        [ shown (Just savedAllGood) >> expectWhyNot { asked = False, ticked = 0, complete = True }
                        , stored (Just savedAllGood) >> expectRecord savedAllGood
                        ]
                        emptyOngoingTreatmentReviewForm
            , test "a first-time \"taken as prescribed: No\", with no saved record, leaves \"Why not?\" unanswered and the task not complete" <|
                \_ ->
                    onTapped
                        (tap "taken-as-prescribed"
                            "No"
                            Nothing
                            { emptyOngoingTreatmentReviewForm
                                | feelingBetter = Just True
                                , missedDoses = Just False
                                , sideEffects = Just False
                            }
                        )
                        (shown Nothing
                            >> expectWhyNot { asked = True, ticked = 0, complete = False }
                        )
            , test "a first-time \"missed doses: Yes\", with no saved record, leaves \"How many doses?\" empty and the task not complete" <|
                \_ ->
                    onTapped
                        (tap "missed-doses"
                            "Yes"
                            Nothing
                            { emptyOngoingTreatmentReviewForm
                                | feelingBetter = Just True
                                , sideEffects = Just False
                                , takenAsPrescribed = Just True
                            }
                        )
                        (shown Nothing
                            >> expectHowManyDoses { asked = True, number = Nothing, complete = False }
                        )
            ]
        ]


nutritionFeedingWaterQuestionTest : Test
nutritionFeedingWaterQuestionTest =
    let
        feedingForm supplementType eatenWithWater =
            nutritionFeedingInputsAndTasks English
                (toEntityUuid "child")
                (\_ _ -> ())
                (\_ -> ())
                (\_ -> ())
                emptyModelIndexedDb
                { emptyNutritionFeedingForm
                    | receiveSupplement = Just True
                    , supplementType = Just supplementType
                    , eatenWithWater = eatenWithWater
                }

        answeredTasks supplementType eatenWithWater =
            feedingForm supplementType eatenWithWater
                |> Tuple.second
                |> List.filterMap identity
                |> List.length

        showsWaterQuestion supplementType =
            feedingForm supplementType Nothing
                |> Tuple.first
                |> div []
                |> Query.fromHtml
                |> Query.findAll [ text "Is water given to the child when eating the food supplement" ]
    in
    describe "nutritionFeedingInputsAndTasks, the water question"
        [ test "with RUTF, the question is shown" <|
            \_ ->
                showsWaterQuestion Rutf
                    |> Query.count (Expect.atLeast 1)
        , test "with RUTF, answering it completes one more task" <|
            \_ ->
                answeredTasks Rutf (Just False)
                    |> Expect.equal (answeredTasks Rutf Nothing + 1)
        , test "with fortified porridge, the question is not shown" <|
            \_ ->
                showsWaterQuestion FortifiedPorridge
                    |> Query.count (Expect.equal 0)
        , test "with fortified porridge, it is not a task" <|
            \_ ->
                answeredTasks FortifiedPorridge (Just False)
                    |> Expect.equal (answeredTasks FortifiedPorridge Nothing)
        ]


toNutritionFeedingValueTest : Test
toNutritionFeedingValueTest =
    let
        rutfForm =
            { emptyNutritionFeedingForm
                | receiveSupplement = Just True
                , supplementType = Just Rutf
                , eatenWithWater = Just True
                , sachetsPerDay = Just 2
            }

        savedRutf =
            Just
                { signs = EverySet.fromList [ ReceiveSupplement, EatenWithWater ]
                , supplementType = Rutf
                , sachetsPerDay = 3
                }

        waterAndSachets =
            Maybe.map (\value -> ( EverySet.member EatenWithWater value.signs, value.sachetsPerDay ))
    in
    describe "toNutritionFeedingValueWithDefault, the water and sachets answers"
        [ test "kept for RUTF that is received" <|
            \_ ->
                toNutritionFeedingValueWithDefault Nothing rutfForm
                    |> waterAndSachets
                    |> Expect.equal (Just ( True, 2 ))
        , test "dropped for another supplement" <|
            \_ ->
                toNutritionFeedingValueWithDefault Nothing { rutfForm | supplementType = Just FortifiedPorridge }
                    |> waterAndSachets
                    |> Expect.equal (Just ( False, 0 ))
        , test "dropped when an edit switches saved RUTF to another supplement" <|
            \_ ->
                toNutritionFeedingValueWithDefault savedRutf { emptyNutritionFeedingForm | supplementType = Just FortifiedPorridge }
                    |> waterAndSachets
                    |> Expect.equal (Just ( False, 0 ))
        , test "dropped when an edit says the supplement is no longer received" <|
            \_ ->
                toNutritionFeedingValueWithDefault savedRutf { emptyNutritionFeedingForm | receiveSupplement = Just False }
                    |> waterAndSachets
                    |> Expect.equal (Just ( False, 0 ))
        ]



-- OUTSIDE CARE: "GIVEN MEDICINE" CHANGED FROM YES TO NO
--
-- The Outside Care form (Prenatal and NCD) asks whether she was given medicine
-- for the diagnoses made at another facility; only a Yes leads to the
-- medicines step. When a saved Yes is changed to No and the form saved, the
-- record must list no medicines. Taps change the form the way the Outside
-- Care form does: answering "given medicine" clears the medicines on the form,
-- and picking a diagnosis first lays the form in the model over the stored
-- record, as the page's update does.


{-| The medicines a stored record lists. The "none of these" values are not
medicines.
-}
outsideCareMedicinesStored : Maybe (OutsideCareValue diagnosis) -> List OutsideCareMedication
outsideCareMedicinesStored =
    let
        noMedicine =
            [ NoOutsideCareMedicationForMalaria
            , NoOutsideCareMedicationForSyphilis
            , NoOutsideCareMedicationForHypertension
            , NoOutsideCareMedicationForHIV
            , NoOutsideCareMedicationForAnemia
            , NoOutsideCareMedications
            ]
    in
    Maybe.andThen .medications
        >> Maybe.map (EverySet.toList >> List.filter (\medication -> not (List.member medication noMedicine)))
        >> Maybe.withDefault []


type alias OutsideCareAnswers =
    { newDiagnosis : Bool
    , givenMedicine : Bool
    , medicines : List OutsideCareMedication
    , diagnosesStored : Bool
    , followUp : Bool
    }


{-| What a saved record holds for "new diagnosis", "given medicine", the
medicines, the diagnoses and the planned follow-up. Nothing when no record is saved.
-}
answersAfterNoNewDiagnosis : Maybe (OutsideCareValue diagnosis) -> Maybe OutsideCareAnswers
answersAfterNoNewDiagnosis =
    Maybe.map
        (\value ->
            { newDiagnosis = EverySet.member GivenNewDiagnoses value.signs
            , givenMedicine = givenMedicineStored (Just value)
            , medicines = outsideCareMedicinesStored (Just value)
            , diagnosesStored = value.diagnoses /= Nothing
            , followUp = EverySet.member PlannedFollowUpCareWithSpecialist value.signs
            }
        )


noNewDiagnosisAnswers : OutsideCareAnswers
noNewDiagnosisAnswers =
    { newDiagnosis = False, givenMedicine = False, medicines = [], diagnosesStored = False, followUp = False }


givenMedicineStored : Maybe (OutsideCareValue diagnosis) -> Bool
givenMedicineStored =
    Maybe.map (.signs >> EverySet.member GivenMedicine) >> Maybe.withDefault False


{-| A Prenatal Outside Care record saved by the form: seen at another facility,
diagnosed with malaria, HIV and chronic hypertension, given medicine for each,
with a follow-up planned.
-}
prenatalGivenMedicineForm : OutsideCareForm PrenatalDiagnosis
prenatalGivenMedicineForm =
    { emptyOutsideCareForm
        | step = OutsideCareStepMedications
        , seenAtAnotherFacility = Just True
        , givenNewDiagnosis = Just True
        , givenMedicine = Just True
        , plannedFollowUp = Just True
        , diagnoses = Just [ DiagnosisMalariaInitialPhase, DiagnosisHIVInitialPhase, DiagnosisChronicHypertensionImmediate ]
        , malariaMedications = Just [ OutsideCareMedicationCoartem ]
        , hivMedications = Just [ OutsideCareMedicationTDF3TC ]
        , hypertensionMedications = Just [ OutsideCareMedicationMethyldopa2 ]
    }


prenatalGivenMedicine : Maybe (OutsideCareValue PrenatalDiagnosis)
prenatalGivenMedicine =
    toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing prenatalGivenMedicineForm


prenatalNoMedicine : Maybe (OutsideCareValue PrenatalDiagnosis)
prenatalNoMedicine =
    toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing (setOutsideCareGivenMedicine False { prenatalGivenMedicineForm | step = OutsideCareStepDiagnoses })


{-| The same for NCD: hypertension, syphilis and anemia, with medicine for each.
-}
ncdGivenMedicineForm : OutsideCareForm MedicalCondition
ncdGivenMedicineForm =
    { emptyOutsideCareForm
        | step = OutsideCareStepMedications
        , seenAtAnotherFacility = Just True
        , givenNewDiagnosis = Just True
        , givenMedicine = Just True
        , plannedFollowUp = Just False
        , diagnoses = Just [ MedicalConditionHypertension, MedicalConditionSyphilis, MedicalConditionAnemia ]
        , hypertensionMedications = Just [ OutsideCareMedicationAmlodipine ]
        , syphilisMedications = Just [ OutsideCareMedicationPenecilin1 ]
        , anemiaMedications = Just [ OutsideCareMedicationIron1 ]
    }


ncdGivenMedicine : Maybe (OutsideCareValue MedicalCondition)
ncdGivenMedicine =
    toOutsideCareValueWithDefault NoMedicalConditions Nothing ncdGivenMedicineForm


ncdNoMedicine : Maybe (OutsideCareValue MedicalCondition)
ncdNoMedicine =
    toOutsideCareValueWithDefault NoMedicalConditions Nothing (setOutsideCareGivenMedicine False { ncdGivenMedicineForm | step = OutsideCareStepDiagnoses })


outsideCareGivenMedicineChangedTest : Test
outsideCareGivenMedicineChangedTest =
    describe "Outside Care: a saved \"given medicine\" answer changed and saved again"
        [ describe "Outside Care (Prenatal and NCD): changing \"given medicine\" from \"Yes\" to \"No\" and saving stores no medicines."
            [ test "precondition: the Prenatal record saved with Yes lists its medicines" <|
                \_ ->
                    ( givenMedicineStored prenatalGivenMedicine, List.length (outsideCareMedicinesStored prenatalGivenMedicine) )
                        |> Expect.equal ( True, 3 )
            , test "Prenatal: changed to No on the reopened form and saved: the record says No and lists no medicines" <|
                \_ ->
                    toOutsideCareValueWithDefault NoPrenatalDiagnosis prenatalGivenMedicine (setOutsideCareGivenMedicine False emptyOutsideCareForm)
                        |> (\value -> ( givenMedicineStored value, outsideCareMedicinesStored value ))
                        |> Expect.equal ( False, [] )
            , test "Prenatal: a diagnosis picked first, then given medicine changed to No: no medicines stored" <|
                \_ ->
                    outsideCareFormWithDefault emptyOutsideCareForm prenatalGivenMedicine
                        |> (\shown -> { shown | diagnoses = Just [ DiagnosisMalariaInitialPhase, DiagnosisHIVInitialPhase ] })
                        |> setOutsideCareGivenMedicine False
                        |> toOutsideCareValueWithDefault NoPrenatalDiagnosis prenatalGivenMedicine
                        |> outsideCareMedicinesStored
                        |> Expect.equal []
            , test "Prenatal: given medicine changed to No, then a diagnosis picked: no medicines stored" <|
                \_ ->
                    setOutsideCareGivenMedicine False emptyOutsideCareForm
                        |> (\form -> outsideCareFormWithDefault form prenatalGivenMedicine)
                        |> (\shown -> { shown | diagnoses = Just [ DiagnosisMalariaInitialPhase, DiagnosisHIVInitialPhase ] })
                        |> toOutsideCareValueWithDefault NoPrenatalDiagnosis prenatalGivenMedicine
                        |> outsideCareMedicinesStored
                        |> Expect.equal []
            , test "Prenatal: changed to No, the diagnoses and other answers are kept" <|
                \_ ->
                    toOutsideCareValueWithDefault NoPrenatalDiagnosis prenatalGivenMedicine (setOutsideCareGivenMedicine False emptyOutsideCareForm)
                        |> Maybe.map
                            (\value ->
                                ( sameListMembers (EverySet.toList value.signs) [ SeenAtAnotherFacility, GivenNewDiagnoses, PlannedFollowUpCareWithSpecialist ]
                                , sameListMembers (Maybe.map EverySet.toList value.diagnoses |> Maybe.withDefault [])
                                    [ DiagnosisMalariaInitialPhase, DiagnosisHIVInitialPhase, DiagnosisChronicHypertensionImmediate ]
                                )
                            )
                        |> Expect.equal (Just ( True, True ))
            , test "NCD: changed to No on the reopened form and saved: the record says No and lists no medicines" <|
                \_ ->
                    toOutsideCareValueWithDefault NoMedicalConditions ncdGivenMedicine (setOutsideCareGivenMedicine False emptyOutsideCareForm)
                        |> (\value -> ( givenMedicineStored value, outsideCareMedicinesStored value ))
                        |> Expect.equal ( False, [] )
            , test "NCD: a diagnosis picked first, then given medicine changed to No: no medicines stored" <|
                \_ ->
                    outsideCareFormWithDefault emptyOutsideCareForm ncdGivenMedicine
                        |> (\shown -> { shown | diagnoses = Just [ MedicalConditionHypertension, MedicalConditionSyphilis ] })
                        |> setOutsideCareGivenMedicine False
                        |> toOutsideCareValueWithDefault NoMedicalConditions ncdGivenMedicine
                        |> outsideCareMedicinesStored
                        |> Expect.equal []
            , test "NCD: given medicine changed to No, then a diagnosis picked: no medicines stored" <|
                \_ ->
                    setOutsideCareGivenMedicine False emptyOutsideCareForm
                        |> (\form -> outsideCareFormWithDefault form ncdGivenMedicine)
                        |> (\shown -> { shown | diagnoses = Just [ MedicalConditionHypertension, MedicalConditionSyphilis ] })
                        |> toOutsideCareValueWithDefault NoMedicalConditions ncdGivenMedicine
                        |> outsideCareMedicinesStored
                        |> Expect.equal []
            , test "Prenatal (guard): changed from No to Yes and a medicine picked: the record lists that medicine" <|
                \_ ->
                    setOutsideCareGivenMedicine True emptyOutsideCareForm
                        |> (\form -> { form | malariaMedications = Just [ OutsideCareMedicationQuinineSulphate ], hivMedications = Just [ OutsideCareMedicationDolutegravir ], hypertensionMedications = Just [ OutsideCareMedicationCarvedilol ] })
                        |> toOutsideCareValueWithDefault NoPrenatalDiagnosis prenatalNoMedicine
                        |> (\value ->
                                ( givenMedicineStored value
                                , sameListMembers (outsideCareMedicinesStored value)
                                    [ OutsideCareMedicationQuinineSulphate, OutsideCareMedicationDolutegravir, OutsideCareMedicationCarvedilol ]
                                )
                           )
                        |> Expect.equal ( True, True )
            ]
        , describe "Outside Care (Prenatal and NCD): changing \"new diagnosis\" from \"Yes\" to \"No\" and saving stores neither \"given medicine\", any medicines, nor a planned follow-up."
            [ test "precondition: the Prenatal record saved with Yes plans a follow-up with a specialist" <|
                \_ ->
                    answersAfterNoNewDiagnosis prenatalGivenMedicine
                        |> Maybe.map .followUp
                        |> Expect.equal (Just True)
            , test "precondition: the NCD record saved with Yes lists its medicines" <|
                \_ ->
                    ( givenMedicineStored ncdGivenMedicine, List.length (outsideCareMedicinesStored ncdGivenMedicine) )
                        |> Expect.equal ( True, 3 )
            , test "Prenatal: new diagnosis changed to No on the reopened form and saved: the record says no new diagnosis, no medicine given and no planned follow-up, and lists no diagnoses and no medicines" <|
                \_ ->
                    toOutsideCareValueWithDefault NoPrenatalDiagnosis prenatalGivenMedicine (setOutsideCareGivenNewDiagnosis False emptyOutsideCareForm)
                        |> answersAfterNoNewDiagnosis
                        |> Expect.equal (Just noNewDiagnosisAnswers)
            , test "NCD: new diagnosis changed to No on the reopened form and saved: the record says no new diagnosis, no medicine given and no planned follow-up, and lists no diagnoses and no medicines" <|
                \_ ->
                    toOutsideCareValueWithDefault NoMedicalConditions ncdGivenMedicine (setOutsideCareGivenNewDiagnosis False emptyOutsideCareForm)
                        |> answersAfterNoNewDiagnosis
                        |> Expect.equal (Just noNewDiagnosisAnswers)
            ]
        , describe "Outside Care: a saved form reopened and saved without changes keeps all its answers as before." <|
            List.map
                (\( name, saved ) ->
                    test ("Prenatal, " ++ name ++ ": saved again unchanged, the record holds the same answers") <|
                        \_ ->
                            toOutsideCareValueWithDefault NoPrenatalDiagnosis saved emptyOutsideCareForm
                                |> sameOutsideCare saved
                                |> Expect.equal True
                )
                [ ( "given medicine", prenatalGivenMedicine )
                , ( "given no medicine", prenatalNoMedicine )
                , ( "given medicine, None of these for malaria"
                  , toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing { prenatalGivenMedicineForm | malariaMedications = Just [ NoOutsideCareMedicationForMalaria ] }
                  )
                , ( "seen at another facility, no new diagnosis"
                  , toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing { emptyOutsideCareForm | seenAtAnotherFacility = Just True, givenNewDiagnosis = Just False }
                  )
                , ( "not seen at another facility"
                  , toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing { emptyOutsideCareForm | seenAtAnotherFacility = Just False }
                  )
                ]
                ++ List.map
                    (\( name, saved ) ->
                        test ("NCD, " ++ name ++ ": saved again unchanged, the record holds the same answers") <|
                            \_ ->
                                toOutsideCareValueWithDefault NoMedicalConditions saved emptyOutsideCareForm
                                    |> sameOutsideCare saved
                                    |> Expect.equal True
                    )
                    [ ( "given medicine", ncdGivenMedicine )
                    , ( "given no medicine", ncdNoMedicine )
                    ]
        ]



-- OUTSIDE CARE: A YES/NO ANSWER TAPPED AGAIN
--
-- The page sends every yes/no tap through the setter, also a tap on the answer
-- already selected. "Seen at another facility", "new diagnosis" and "given
-- medicine" each open further questions. A tap on the answer already selected
-- must leave those further questions as they were; a change of answer must
-- still clear them.
--
-- A tap lands on one of three forms:
--   - the form filled in during this visit, with no record saved yet: the form
--     in the model holds every answer the screen shows;
--   - a reopened saved record, nothing touched yet: the form in the model is
--     still empty, and the screen shows the saved answers laid under it
--     (outsideCareFormWithDefault);
--   - a reopened saved record after a diagnosis was picked: picking lays the
--     form over the saved record first, so the form in the model then holds
--     everything the screen shows, the new pick included.
-- What is shown is read through outsideCareFormWithDefault, and what is saved
-- through toOutsideCareValueWithDefault, as the page does.


{-| One program's Outside Care form, filled in with Yes to all three questions,
diagnoses picked and medicines picked for them. `otherDiagnosis` is a diagnosis
the filled form does not hold, picked on the reopened record.
-}
type alias OutsideCareProgram diagnosis =
    { name : String
    , noneValue : diagnosis
    , otherDiagnosis : diagnosis
    , filled : OutsideCareForm diagnosis
    }


prenatalOutsideCare : OutsideCareProgram PrenatalDiagnosis
prenatalOutsideCare =
    { name = "Prenatal"
    , noneValue = NoPrenatalDiagnosis
    , otherDiagnosis = DiagnosisOther
    , filled = { prenatalGivenMedicineForm | step = OutsideCareStepDiagnoses }
    }


ncdOutsideCare : OutsideCareProgram MedicalCondition
ncdOutsideCare =
    { name = "NCD"
    , noneValue = NoMedicalConditions
    , otherDiagnosis = MedicalConditionOther
    , filled = { ncdGivenMedicineForm | step = OutsideCareStepDiagnoses }
    }


{-| What the screen shows for a form in the model laid over a saved record.
Whether the diagnoses were touched is bookkeeping, not an answer, so it is left
out of the comparison.
-}
shownOutsideCare : Maybe (OutsideCareValue diagnosis) -> OutsideCareForm diagnosis -> OutsideCareForm diagnosis
shownOutsideCare saved form =
    outsideCareFormWithDefault form saved
        |> (\shown -> { shown | diagnosesDirty = False })


outsideCareFormMedications : OutsideCareForm diagnosis -> List (Maybe (List OutsideCareMedication))
outsideCareFormMedications form =
    [ form.malariaMedications
    , form.hypertensionMedications
    , form.syphilisMedications
    , form.hivMedications
    , form.anemiaMedications
    ]


{-| The diagnoses a saved record lists, leaving out the "none" value.
-}
outsideCareDiagnosesStored : diagnosis -> Maybe (OutsideCareValue diagnosis) -> List diagnosis
outsideCareDiagnosesStored noneValue =
    Maybe.andThen .diagnoses
        >> Maybe.map (EverySet.toList >> List.filter ((/=) noneValue))
        >> Maybe.withDefault []


outsideCareSignStored : OutsideCareSign -> Maybe (OutsideCareValue diagnosis) -> Bool
outsideCareSignStored sign =
    Maybe.map (.signs >> EverySet.member sign) >> Maybe.withDefault False


{-| "Yes" tapped again, on a question whose answer is already Yes, on each of the
three forms. Also: tapped twice in a row, and with "None of these" picked as the
hypertension medicine, a stored shape that means "no medicine for it".
-}
yesAgainTests : (Bool -> OutsideCareForm diagnosis -> OutsideCareForm diagnosis) -> String -> OutsideCareProgram diagnosis -> List Test
yesAgainTests set question program =
    let
        filled =
            program.filled

        save =
            toOutsideCareValueWithDefault program.noneValue

        saved =
            save Nothing filled

        reopened =
            shownOutsideCare saved emptyOutsideCareForm

        picked =
            { reopened
                | diagnoses = Maybe.map (\diagnoses -> diagnoses ++ [ program.otherDiagnosis ]) reopened.diagnoses
                , diagnosesDirty = True
            }

        -- Picking a medicine lays the form over the saved record too. Carvedilol
        -- is neither program's saved hypertension medicine, so a form that
        -- falls back to the saved record would show something else.
        pickedMedicine =
            { reopened | hypertensionMedications = Just [ OutsideCareMedicationCarvedilol ] }

        noneOfTheseForHypertension =
            { filled | hypertensionMedications = Just [ NoOutsideCareMedicationForHypertension ] }

        prefix =
            program.name ++ ": \"" ++ question ++ "\" tapped Yes again"
    in
    [ test (prefix ++ " on the form filled in this visit: every answer below it is still shown") <|
        \_ ->
            shownOutsideCare Nothing (set True filled)
                |> Expect.equal (shownOutsideCare Nothing filled)
    , test (prefix ++ " on the form filled in this visit, then saved: the record holds the same answers as before the tap") <|
        \_ ->
            save Nothing (set True filled)
                |> sameOutsideCare saved
                |> Expect.equal True
    , test (prefix ++ " twice in a row on the form filled in this visit: every answer below it is still shown") <|
        \_ ->
            shownOutsideCare Nothing (set True (set True filled))
                |> Expect.equal (shownOutsideCare Nothing filled)
    , test (prefix ++ " with None of these picked for hypertension: None of these is still picked") <|
        \_ ->
            (set True noneOfTheseForHypertension).hypertensionMedications
                |> Expect.equal (Just [ NoOutsideCareMedicationForHypertension ])
    , test (prefix ++ " on a reopened saved record: every answer below it is still shown") <|
        \_ ->
            shownOutsideCare saved (set True emptyOutsideCareForm)
                |> Expect.equal reopened
    , test (prefix ++ " on a reopened saved record, then saved: the record holds the same answers") <|
        \_ ->
            save saved (set True emptyOutsideCareForm)
                |> sameOutsideCare saved
                |> Expect.equal True
    , test (prefix ++ " on a reopened record after another diagnosis was picked: every answer below it, the new pick included, is still shown") <|
        \_ ->
            shownOutsideCare saved (set True picked)
                |> Expect.equal (shownOutsideCare saved picked)
    , test (prefix ++ " on a reopened record after another medicine was picked: every answer below it, the new medicine included, is still shown") <|
        \_ ->
            shownOutsideCare saved (set True pickedMedicine)
                |> Expect.equal (shownOutsideCare saved pickedMedicine)
    ]


{-| The form without the marks a No leaves on the answers it cleared. They are
not shown, and only stop a cleared answer coming back from the saved record.
-}
withoutClearMarks : OutsideCareForm diagnosis -> OutsideCareForm diagnosis
withoutClearMarks form =
    { form
        | givenNewDiagnosisDirty = False
        , givenMedicineDirty = False
        , plannedFollowUpDirty = False
        , medicationsDirty = False
    }


{-| "No" tapped again, on a question whose answer is already No, on the form
filled in this visit and on a reopened saved record.
-}
noAgainTests : (Bool -> OutsideCareForm diagnosis -> OutsideCareForm diagnosis) -> String -> OutsideCareProgram diagnosis -> OutsideCareForm diagnosis -> List Test
noAgainTests set question program answeredNo =
    let
        save =
            toOutsideCareValueWithDefault program.noneValue

        saved =
            save Nothing answeredNo

        prefix =
            program.name ++ ": \"" ++ question ++ "\" tapped No again"
    in
    [ test (prefix ++ " on the form filled in this visit: the form is as it was") <|
        \_ ->
            shownOutsideCare Nothing (set False answeredNo)
                |> withoutClearMarks
                |> Expect.equal (withoutClearMarks (shownOutsideCare Nothing answeredNo))
    , test (prefix ++ " on the form filled in this visit, then saved: the record holds the same answers") <|
        \_ ->
            save Nothing (set False answeredNo)
                |> sameOutsideCare saved
                |> Expect.equal True
    , test (prefix ++ " on a reopened saved record: the form is as it was") <|
        \_ ->
            shownOutsideCare saved (set False emptyOutsideCareForm)
                |> withoutClearMarks
                |> Expect.equal (withoutClearMarks (shownOutsideCare saved emptyOutsideCareForm))
    , test (prefix ++ " on a reopened saved record, then saved: the record holds the same answers") <|
        \_ ->
            save saved (set False emptyOutsideCareForm)
                |> sameOutsideCare saved
                |> Expect.equal True
    ]


noAgainProgramTests : OutsideCareProgram diagnosis -> List Test
noAgainProgramTests program =
    let
        filled =
            program.filled
    in
    noAgainTests setOutsideCareSeenAtAnotherFacility
        "seen at another facility"
        program
        { emptyOutsideCareForm | seenAtAnotherFacility = Just False }
        ++ noAgainTests setOutsideCareGivenNewDiagnosis
            "new diagnosis"
            program
            { emptyOutsideCareForm | seenAtAnotherFacility = Just True, givenNewDiagnosis = Just False }
        ++ noAgainTests setOutsideCareGivenMedicine
            "given medicine"
            program
            { filled
                | givenMedicine = Just False
                , malariaMedications = Nothing
                , hypertensionMedications = Nothing
                , syphilisMedications = Nothing
                , hivMedications = Nothing
                , anemiaMedications = Nothing
            }


{-| A change of answer clears the questions that depend on it: "seen at another
facility" clears "new diagnosis", the diagnoses and "given medicine"; "new
diagnosis" clears the diagnoses and "given medicine"; "given medicine" clears
the medicines. A Yes after a No does not bring back the answers given before the
No. On a reopened record saved with No to "seen at another facility", the "new
diagnosis" answer is not asserted after a change to Yes: the screen lays the
saved record under it, and what it should show there is not part of this issue.
-}
changedAnswerTests : OutsideCareProgram diagnosis -> List Test
changedAnswerTests program =
    let
        filled =
            program.filled

        save =
            toOutsideCareValueWithDefault program.noneValue

        saved =
            save Nothing filled

        savedNotSeen =
            save Nothing { emptyOutsideCareForm | seenAtAnotherFacility = Just False }

        belowSeen form =
            ( form.givenNewDiagnosis, form.givenMedicine, form.diagnoses )

        belowNewDiagnosis form =
            ( form.givenMedicine, form.diagnoses )

        storedBelowSeen value =
            ( outsideCareSignStored GivenNewDiagnoses value
            , outsideCareSignStored GivenMedicine value
            , outsideCareDiagnosesStored program.noneValue value
            )

        storedBelowNewDiagnosis value =
            ( outsideCareSignStored GivenMedicine value
            , outsideCareDiagnosesStored program.noneValue value
            )

        noMedicines =
            List.repeat 5 Nothing

        name =
            program.name ++ ": "
    in
    [ test (name ++ "precondition: the reopened record shows Yes to all three questions, three diagnoses and their medicines") <|
        \_ ->
            shownOutsideCare saved emptyOutsideCareForm
                |> (\shown ->
                        ( ( shown.seenAtAnotherFacility, shown.givenNewDiagnosis, shown.givenMedicine )
                        , Maybe.map List.length shown.diagnoses
                        , List.length (outsideCareMedicinesStored saved)
                        )
                   )
                |> Expect.equal ( ( Just True, Just True, Just True ), Just 3, 3 )
    , test (name ++ "\"seen at another facility\" changed from Yes to No on the form filled in this visit: new diagnosis, given medicine and the diagnoses are cleared") <|
        \_ ->
            shownOutsideCare Nothing (setOutsideCareSeenAtAnotherFacility False filled)
                |> belowSeen
                |> Expect.equal ( Nothing, Nothing, Nothing )
    , test (name ++ "\"seen at another facility\" changed from Yes to No on the form filled in this visit, then saved: no new diagnosis, no medicine given and no diagnoses are stored") <|
        \_ ->
            save Nothing (setOutsideCareSeenAtAnotherFacility False filled)
                |> storedBelowSeen
                |> Expect.equal ( False, False, [] )
    , test (name ++ "\"seen at another facility\" changed from Yes to No on a reopened saved record: new diagnosis, given medicine, the diagnoses and the medicines are cleared") <|
        \_ ->
            shownOutsideCare saved (setOutsideCareSeenAtAnotherFacility False emptyOutsideCareForm)
                |> (\shown -> ( belowSeen shown, outsideCareFormMedications shown ))
                |> Expect.equal ( ( Nothing, Nothing, Nothing ), noMedicines )
    , test (name ++ "\"seen at another facility\" changed from Yes to No on a reopened saved record, then saved: no new diagnosis, no medicine given, no diagnoses and no medicines are stored") <|
        \_ ->
            save saved (setOutsideCareSeenAtAnotherFacility False emptyOutsideCareForm)
                |> (\value -> ( storedBelowSeen value, outsideCareMedicinesStored value ))
                |> Expect.equal ( ( False, False, [] ), [] )
    , test (name ++ "\"seen at another facility\" changed from Yes to No and back to Yes on the form filled in this visit: new diagnosis, given medicine and the diagnoses are not brought back") <|
        \_ ->
            shownOutsideCare Nothing (setOutsideCareSeenAtAnotherFacility True (setOutsideCareSeenAtAnotherFacility False filled))
                |> belowSeen
                |> Expect.equal ( Nothing, Nothing, Nothing )
    , test (name ++ "\"seen at another facility\" changed from No to Yes on a reopened record saved with No: no diagnoses, no given medicine and no medicines are shown") <|
        \_ ->
            shownOutsideCare savedNotSeen (setOutsideCareSeenAtAnotherFacility True emptyOutsideCareForm)
                |> (\shown -> ( shown.givenMedicine, shown.diagnoses, outsideCareFormMedications shown ))
                |> Expect.equal ( Nothing, Nothing, noMedicines )
    , test (name ++ "\"new diagnosis\" changed from Yes to No on the form filled in this visit: given medicine and the diagnoses are cleared") <|
        \_ ->
            shownOutsideCare Nothing (setOutsideCareGivenNewDiagnosis False filled)
                |> belowNewDiagnosis
                |> Expect.equal ( Nothing, Nothing )
    , test (name ++ "\"new diagnosis\" changed from Yes to No on the form filled in this visit, then saved: no medicine given and no diagnoses are stored") <|
        \_ ->
            save Nothing (setOutsideCareGivenNewDiagnosis False filled)
                |> storedBelowNewDiagnosis
                |> Expect.equal ( False, [] )
    , test (name ++ "\"new diagnosis\" changed from Yes to No on a reopened saved record: given medicine, the diagnoses and the medicines are cleared") <|
        \_ ->
            shownOutsideCare saved (setOutsideCareGivenNewDiagnosis False emptyOutsideCareForm)
                |> (\shown -> ( belowNewDiagnosis shown, outsideCareFormMedications shown ))
                |> Expect.equal ( ( Nothing, Nothing ), noMedicines )
    , test (name ++ "\"new diagnosis\" changed from Yes to No and back to Yes on the form filled in this visit: given medicine and the diagnoses are not brought back") <|
        \_ ->
            shownOutsideCare Nothing (setOutsideCareGivenNewDiagnosis True (setOutsideCareGivenNewDiagnosis False filled))
                |> belowNewDiagnosis
                |> Expect.equal ( Nothing, Nothing )
    , test (name ++ "\"given medicine\" changed from Yes to No on the form filled in this visit: the medicines are cleared") <|
        \_ ->
            shownOutsideCare Nothing (setOutsideCareGivenMedicine False filled)
                |> outsideCareFormMedications
                |> Expect.equal noMedicines
    , test (name ++ "\"given medicine\" changed from Yes to No on the form filled in this visit, then saved: no medicines are stored") <|
        \_ ->
            save Nothing (setOutsideCareGivenMedicine False filled)
                |> (\value -> ( outsideCareSignStored GivenMedicine value, outsideCareMedicinesStored value ))
                |> Expect.equal ( False, [] )
    , test (name ++ "\"given medicine\" changed from Yes to No and back to Yes on the form filled in this visit: the medicines are not brought back") <|
        \_ ->
            shownOutsideCare Nothing (setOutsideCareGivenMedicine True (setOutsideCareGivenMedicine False filled))
                |> outsideCareFormMedications
                |> Expect.equal noMedicines
    ]


outsideCareTapAgainTest : Test
outsideCareTapAgainTest =
    describe "Outside Care: a yes/no answer tapped again"
        [ describe "Tapping \"Yes\" again on \"seen at another facility\" keeps every answer below it: new diagnosis, the diagnoses, given medicine and the medicines." <|
            yesAgainTests setOutsideCareSeenAtAnotherFacility "seen at another facility" prenatalOutsideCare
                ++ yesAgainTests setOutsideCareSeenAtAnotherFacility "seen at another facility" ncdOutsideCare
        , describe "Tapping \"Yes\" again on \"new diagnosis\" keeps the diagnoses, given medicine and the medicines." <|
            yesAgainTests setOutsideCareGivenNewDiagnosis "new diagnosis" prenatalOutsideCare
                ++ yesAgainTests setOutsideCareGivenNewDiagnosis "new diagnosis" ncdOutsideCare
        , describe "Tapping \"Yes\" again on \"given medicine\" keeps the medicines picked." <|
            yesAgainTests setOutsideCareGivenMedicine "given medicine" prenatalOutsideCare
                ++ yesAgainTests setOutsideCareGivenMedicine "given medicine" ncdOutsideCare
        , describe "Tapping \"No\" again on any of these three questions leaves the form as it was." <|
            noAgainProgramTests prenatalOutsideCare
                ++ noAgainProgramTests ncdOutsideCare
        , describe "Changing an answer from Yes to No, or from No to Yes, still clears the questions that depend on it, as today." <|
            changedAnswerTests prenatalOutsideCare
                ++ changedAnswerTests ncdOutsideCare
        ]


{-| A No on "seen at another facility" or "new diagnosis", given during the
visit after medicines were picked, saves none of those medicines: the questions
they were picked under are no longer asked.
-}
outsideCareNoClearsMedicinesTest : Test
outsideCareNoClearsMedicinesTest =
    let
        -- One setter per program: a let-bound argument is not polymorphic.
        savedAfterNo prenatalSetter ncdSetter =
            [ test "Prenatal" <|
                \_ ->
                    prenatalSetter False prenatalGivenMedicineForm
                        |> toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing
                        |> outsideCareMedicinesStored
                        |> Expect.equal []
            , test "NCD" <|
                \_ ->
                    ncdSetter False ncdGivenMedicineForm
                        |> toOutsideCareValueWithDefault NoMedicalConditions Nothing
                        |> outsideCareMedicinesStored
                        |> Expect.equal []
            ]

        followUpSaved =
            outsideCareSignStored PlannedFollowUpCareWithSpecialist

        ncdFollowUpForm =
            { ncdGivenMedicineForm | plannedFollowUp = Just True }

        followUpAfterNo =
            [ test "precondition: the Prenatal and NCD visit forms save their planned follow-up" <|
                \_ ->
                    ( followUpSaved prenatalGivenMedicine
                    , toOutsideCareValueWithDefault NoMedicalConditions Nothing ncdFollowUpForm |> followUpSaved
                    )
                        |> Expect.equal ( True, True )
            , test "Prenatal: \"seen at another facility\" changed to No" <|
                \_ ->
                    setOutsideCareSeenAtAnotherFacility False prenatalGivenMedicineForm
                        |> toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing
                        |> followUpSaved
                        |> Expect.equal False
            , test "Prenatal: \"new diagnosis\" changed to No" <|
                \_ ->
                    setOutsideCareGivenNewDiagnosis False prenatalGivenMedicineForm
                        |> toOutsideCareValueWithDefault NoPrenatalDiagnosis Nothing
                        |> followUpSaved
                        |> Expect.equal False
            , test "NCD: \"seen at another facility\" changed to No" <|
                \_ ->
                    setOutsideCareSeenAtAnotherFacility False ncdFollowUpForm
                        |> toOutsideCareValueWithDefault NoMedicalConditions Nothing
                        |> followUpSaved
                        |> Expect.equal False
            , test "NCD: \"new diagnosis\" changed to No" <|
                \_ ->
                    setOutsideCareGivenNewDiagnosis False ncdFollowUpForm
                        |> toOutsideCareValueWithDefault NoMedicalConditions Nothing
                        |> followUpSaved
                        |> Expect.equal False
            ]
    in
    describe "Outside Care (Prenatal and NCD): a Yes changed to No during the visit saves none of the medicines picked under it"
        [ test "precondition: the Prenatal and NCD visit forms save their medicines" <|
            \_ ->
                ( List.length (outsideCareMedicinesStored prenatalGivenMedicine), List.length (outsideCareMedicinesStored ncdGivenMedicine) )
                    |> Expect.equal ( 3, 3 )
        , describe "\"seen at another facility\" changed to No" (savedAfterNo setOutsideCareSeenAtAnotherFacility setOutsideCareSeenAtAnotherFacility)
        , describe "\"new diagnosis\" changed to No" (savedAfterNo setOutsideCareGivenNewDiagnosis setOutsideCareGivenNewDiagnosis)
        , describe "the planned follow-up asked under \"new diagnosis\" is not saved either" followUpAfterNo
        ]



-- OUTSIDE CARE: A REOPENED RECORD ASKS WHAT WAS NEVER ANSWERED
--
-- Each Outside Care question appears only after a Yes to the one above it:
-- seen at another facility, then new diagnosis, then the diagnoses, "medicine
-- given" and the planned follow-up, then (on the second step) the medicines.
--
-- On a reopened record the page keeps a form that starts empty and is NOT
-- merged with the saved record first: a Yes/No tap applies the setter to that
-- form. Picking a diagnosis or a medicine first merges the form with the saved
-- record (outsideCareFormWithDefault) and applies the pick to the result,
-- which the page then keeps. The screen shows, and counts its tasks from,
-- outsideCareFormWithDefault form saved; Save stores
-- toOutsideCareValueWithDefault noneDiagnosis saved form. The helpers below
-- reproduce exactly that, so these tests say what the nurse sees and what the
-- record ends up holding.
--
-- A question the record never held, or one whose answer the nurse cleared with
-- a No above it, must come back unanswered after a Yes above it, and its task
-- must wait for an answer. A record reopened and saved untouched must keep
-- every answer it holds, including the stored shapes that mean No (a missing
-- sign under a question that was asked).


{-| One program's Outside Care form, with the configuration its page passes to
the form view, and a diagnosis that asks for a hypertension medicine.
-}
type alias ReopenedOutsideCare diagnosis =
    { program : OutsideCareProgram diagnosis
    , config : OutsideCareConfig diagnosis ()
    , hypertension : diagnosis
    }


{-| The configuration a page passes to the Outside Care form view. Only the
diagnosis lists decide which questions, and so which tasks, appear; the
messages are never sent by these tests.
-}
outsideCareTestConfig :
    { malaria : List diagnosis
    , hypertension : List diagnosis
    , syphilis : List diagnosis
    , anemia : List diagnosis
    , hiv : List diagnosis
    , leftColumn : List diagnosis
    , rightColumn : List diagnosis
    , other : diagnosis
    , transId : diagnosis -> Translate.TranslationId
    }
    -> OutsideCareConfig diagnosis ()
outsideCareTestConfig diagnoses =
    { setBoolInputMsg = \_ _ -> ()
    , setDiagnosisMsg = always ()
    , setMalariaMedicationMsg = always ()
    , setHypertensionMedicationMsg = always ()
    , setSyphilisMedicationMsg = always ()
    , setAnemiaMedicationMsg = always ()
    , setHIVMedicationMsg = always ()
    , malariaDiagnoses = diagnoses.malaria
    , hypertensionDiagnoses = diagnoses.hypertension
    , syphilisDiagnoses = diagnoses.syphilis
    , anemiaDiagnoses = diagnoses.anemia
    , hivDiagnoses = diagnoses.hiv
    , malariaHeaderTransId = Translate.Hypertension
    , resolveHypertensionHeaderTransId = always Translate.Hypertension
    , syphilisHeaderTransId = Translate.Hypertension
    , anemiaHeaderTransId = Translate.Hypertension
    , hivHeaderTransId = Translate.Hypertension
    , diagnosesLeftColumn = diagnoses.leftColumn
    , diagnosesRightColumn = diagnoses.rightColumn
    , otherDiagnosis = diagnoses.other
    , diagnosisTransId = diagnoses.transId
    }


{-| Prenatal, with the diagnosis lists the Prenatal page uses.
-}
reopenedPrenatalOutsideCare : ReopenedOutsideCare PrenatalDiagnosis
reopenedPrenatalOutsideCare =
    { program = prenatalOutsideCare
    , config =
        outsideCareTestConfig
            { malaria = Pages.Prenatal.Utils.outsideCareMalariaDiagnoses
            , hypertension = Pages.Prenatal.Utils.outsideCareHypertensionDiagnoses
            , syphilis = Pages.Prenatal.Utils.outsideCareSyphilisDiagnoses
            , anemia = Pages.Prenatal.Utils.outsideCareAnemiaDiagnoses
            , hiv = Pages.Prenatal.Utils.outsideCareHIVDiagnoses
            , leftColumn = Pages.Prenatal.Utils.outsideCareDiagnosesLeftColumn
            , rightColumn = Pages.Prenatal.Utils.outsideCareDiagnosesRightColumn
            , other = DiagnosisOther
            , transId = Translate.PrenatalDiagnosis
            }
    , hypertension = DiagnosisChronicHypertensionImmediate
    }


{-| NCD, with the diagnosis lists the NCD page uses.
-}
reopenedNCDOutsideCare : ReopenedOutsideCare MedicalCondition
reopenedNCDOutsideCare =
    { program = ncdOutsideCare
    , config =
        outsideCareTestConfig
            { malaria = [ MedicalConditionMalaria ]
            , hypertension = [ MedicalConditionHypertension ]
            , syphilis = [ MedicalConditionSyphilis ]
            , anemia = [ MedicalConditionAnemia ]
            , hiv = [ MedicalConditionHIV ]
            , leftColumn = Pages.NCD.Activity.Utils.outsideCareDiagnosesLeftColumn
            , rightColumn = Pages.NCD.Activity.Utils.outsideCareDiagnosesRightColumn
            , other = MedicalConditionOther
            , transId = Translate.MedicalCondition
            }
    , hypertension = MedicalConditionHypertension
    }


{-| The tasks the screen counts for a step: ( answered, total ).
-}
outsideCareTasksShown : ReopenedOutsideCare diagnosis -> OutsideCareStep -> Maybe (OutsideCareValue diagnosis) -> OutsideCareForm diagnosis -> ( Int, Int )
outsideCareTasksShown reopened step saved form =
    outsideCareFormWithDefault form saved
        |> outsideCareFormInputsAndTasks English reopened.config step
        |> Tuple.second
        |> (\tasks -> ( List.length (List.filterMap identity tasks), List.length tasks ))


{-| An option tapped in a multi-select on the page: the form is merged with the
saved record, then the pick is applied, and the page keeps the result.
-}
pickOutsideCare :
    (OutsideCareForm diagnosis -> Maybe (List option))
    -> (Maybe (List option) -> OutsideCareForm diagnosis -> OutsideCareForm diagnosis)
    -> option
    -> option
    -> Maybe (OutsideCareValue diagnosis)
    -> OutsideCareForm diagnosis
    -> OutsideCareForm diagnosis
pickOutsideCare get set noneOption option saved form =
    let
        merged =
            outsideCareFormWithDefault form saved
    in
    setMultiSelectInputValue get (\value -> set value merged) noneOption option merged


{-| A diagnosis tapped on the page.
-}
pickOutsideCareDiagnosis : ReopenedOutsideCare diagnosis -> diagnosis -> Maybe (OutsideCareValue diagnosis) -> OutsideCareForm diagnosis -> OutsideCareForm diagnosis
pickOutsideCareDiagnosis reopened =
    pickOutsideCare .diagnoses (\value form -> { form | diagnoses = value }) reopened.program.otherDiagnosis


{-| The answers below "new diagnosis" the screen shows.
-}
answersBelowNewDiagnosis :
    Maybe (OutsideCareValue diagnosis)
    -> OutsideCareForm diagnosis
    ->
        { diagnoses : Maybe (List diagnosis)
        , givenMedicine : Maybe Bool
        , medicines : List (Maybe (List OutsideCareMedication))
        , plannedFollowUp : Maybe Bool
        }
answersBelowNewDiagnosis saved form =
    let
        shown =
            outsideCareFormWithDefault form saved
    in
    { diagnoses = shown.diagnoses
    , givenMedicine = shown.givenMedicine
    , medicines = outsideCareFormMedications shown
    , plannedFollowUp = shown.plannedFollowUp
    }


unansweredBelowNewDiagnosis :
    { diagnoses : Maybe (List diagnosis)
    , givenMedicine : Maybe Bool
    , medicines : List (Maybe (List OutsideCareMedication))
    , plannedFollowUp : Maybe Bool
    }
unansweredBelowNewDiagnosis =
    { diagnoses = Nothing
    , givenMedicine = Nothing
    , medicines = List.repeat 5 Nothing
    , plannedFollowUp = Nothing
    }


{-| What a saved record holds, question by question. Nothing when nothing was
saved.
-}
outsideCareStored :
    diagnosis
    -> Maybe (OutsideCareValue diagnosis)
    ->
        Maybe
            { seenAtAnotherFacility : Bool
            , newDiagnosis : Bool
            , givenMedicine : Bool
            , plannedFollowUp : Bool
            , diagnoses : List diagnosis
            , medicines : List OutsideCareMedication
            }
outsideCareStored noneValue value =
    Maybe.map
        (\_ ->
            { seenAtAnotherFacility = outsideCareSignStored SeenAtAnotherFacility value
            , newDiagnosis = outsideCareSignStored GivenNewDiagnoses value
            , givenMedicine = outsideCareSignStored GivenMedicine value
            , plannedFollowUp = outsideCareSignStored PlannedFollowUpCareWithSpecialist value
            , diagnoses = outsideCareDiagnosesStored noneValue value
            , medicines = outsideCareMedicinesStored value
            }
        )
        value


{-| The saved records the tests reopen, all saved by the form in an earlier
visit.
-}
type alias SavedOutsideCareRecords diagnosis =
    { -- Seen at another facility: No.
      notSeen : Maybe (OutsideCareValue diagnosis)

    -- Seen at another facility: Yes; new diagnosis: No.
    , noNewDiagnosis : Maybe (OutsideCareValue diagnosis)

    -- New diagnosis Yes, three diagnoses, medicine given Yes with a medicine
    -- for each, planned follow-up Yes.
    , givenMedicine : Maybe (OutsideCareValue diagnosis)

    -- The same, but medicine given No: no medicines.
    , noMedicine : Maybe (OutsideCareValue diagnosis)

    -- New diagnosis Yes with only the "other" diagnosis, which asks no
    -- medicine question; planned follow-up No.
    , otherDiagnosisOnly : Maybe (OutsideCareValue diagnosis)

    -- As givenMedicine, with "None of these" picked for hypertension.
    , noneOfTheseForHypertension : Maybe (OutsideCareValue diagnosis)
    }


savedOutsideCareRecords : ReopenedOutsideCare diagnosis -> SavedOutsideCareRecords diagnosis
savedOutsideCareRecords reopened =
    let
        program =
            reopened.program

        filled =
            program.filled

        save =
            toOutsideCareValueWithDefault program.noneValue Nothing

        givenMedicineForm =
            { filled | plannedFollowUp = Just True }
    in
    { notSeen = save { emptyOutsideCareForm | seenAtAnotherFacility = Just False }
    , noNewDiagnosis = save { emptyOutsideCareForm | seenAtAnotherFacility = Just True, givenNewDiagnosis = Just False }
    , givenMedicine = save givenMedicineForm
    , noMedicine = save (setOutsideCareGivenMedicine False givenMedicineForm)
    , otherDiagnosisOnly =
        save
            { emptyOutsideCareForm
                | seenAtAnotherFacility = Just True
                , givenNewDiagnosis = Just True
                , diagnoses = Just [ program.otherDiagnosis ]
                , plannedFollowUp = Just False
            }
    , noneOfTheseForHypertension = save { givenMedicineForm | hypertensionMedications = Just [ NoOutsideCareMedicationForHypertension ] }
    }


{-| Reopen a record saved with "seen at another facility" No and tap Yes.
-}
reopenedSeenYesTests : ReopenedOutsideCare diagnosis -> List Test
reopenedSeenYesTests reopened =
    let
        saved =
            (savedOutsideCareRecords reopened).notSeen

        tappedYes =
            setOutsideCareSeenAtAnotherFacility True emptyOutsideCareForm

        tasks =
            outsideCareTasksShown reopened OutsideCareStepDiagnoses

        name =
            reopened.program.name ++ ": "
    in
    [ test (name ++ "precondition: a record saved with \"seen at another facility\" No reopens showing No, with its one task answered") <|
        \_ ->
            ( (outsideCareFormWithDefault emptyOutsideCareForm saved).seenAtAnotherFacility
            , tasks saved emptyOutsideCareForm
            )
                |> Expect.equal ( Just False, ( 1, 1 ) )
    , test (name ++ "reopen a record saved with \"seen at another facility\" No and tap Yes: \"new diagnosis\" is unanswered") <|
        \_ ->
            (outsideCareFormWithDefault tappedYes saved).givenNewDiagnosis
                |> Expect.equal Nothing
    , test (name ++ "reopen a record saved with \"seen at another facility\" No and tap Yes: the task waits for an answer") <|
        \_ ->
            tasks saved tappedYes
                |> Expect.equal ( 1, 2 )
    , test (name ++ "no record saved yet, \"seen at another facility\" Yes: \"new diagnosis\" is unanswered and its task waits") <|
        \_ ->
            ( (outsideCareFormWithDefault tappedYes Nothing).givenNewDiagnosis
            , tasks Nothing tappedYes
            )
                |> Expect.equal ( Nothing, ( 1, 2 ) )
    , test (name ++ "reopened with \"seen at another facility\" No, Yes tapped, then No on \"new diagnosis\": it shows No and every task is answered") <|
        \_ ->
            let
                form =
                    setOutsideCareGivenNewDiagnosis False tappedYes
            in
            ( (outsideCareFormWithDefault form saved).givenNewDiagnosis
            , tasks saved form
            )
                |> Expect.equal ( Just False, ( 2, 2 ) )

    -- The record never held the questions below "new diagnosis" either; the
    -- issue's reason (a missing answer read as No) applies to them as well.
    , test (name ++ "reopened with \"seen at another facility\" No, Yes tapped, then Yes on \"new diagnosis\": the diagnoses and \"planned follow-up\" are unanswered, and their tasks wait") <|
        \_ ->
            let
                form =
                    setOutsideCareGivenNewDiagnosis True tappedYes
            in
            ( answersBelowNewDiagnosis saved form
            , tasks saved form
            )
                |> Expect.equal ( unansweredBelowNewDiagnosis, ( 2, 4 ) )

    -- The same for a record whose "new diagnosis" was answered No: the
    -- questions below it were never asked.
    , test (name ++ "reopen a record saved with \"new diagnosis\" No and tap Yes: the diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are unanswered, and their tasks wait") <|
        \_ ->
            let
                savedNoNewDiagnosis =
                    (savedOutsideCareRecords reopened).noNewDiagnosis

                form =
                    setOutsideCareGivenNewDiagnosis True emptyOutsideCareForm
            in
            ( answersBelowNewDiagnosis savedNoNewDiagnosis form
            , tasks savedNoNewDiagnosis form
            )
                |> Expect.equal ( unansweredBelowNewDiagnosis, ( 2, 4 ) )
    ]


{-| Reopen a record saved with new diagnosis Yes, medicine given Yes with a
medicine, and follow-up Yes; tap No on "new diagnosis", then Yes.
-}
reopenedNewDiagnosisNoThenYesTests : ReopenedOutsideCare diagnosis -> List Test
reopenedNewDiagnosisNoThenYesTests reopened =
    let
        records =
            savedOutsideCareRecords reopened

        saved =
            records.givenMedicine

        noThenYes =
            setOutsideCareGivenNewDiagnosis True (setOutsideCareGivenNewDiagnosis False emptyOutsideCareForm)

        -- The step the issue reports: a diagnosis that asks for medicine is
        -- picked after the Yes.
        picked =
            pickOutsideCareDiagnosis reopened reopened.hypertension saved noThenYes

        tasks =
            outsideCareTasksShown reopened

        name =
            reopened.program.name ++ ": "
    in
    [ test (name ++ "precondition: the record reopens with medicine given Yes, its medicines, planned follow-up Yes, and every task answered") <|
        \_ ->
            let
                shown =
                    outsideCareFormWithDefault emptyOutsideCareForm saved
            in
            ( ( shown.givenNewDiagnosis, shown.givenMedicine, shown.plannedFollowUp )
            , List.length (List.concat (List.filterMap identity (outsideCareFormMedications shown)))
            , tasks OutsideCareStepDiagnoses saved emptyOutsideCareForm
            )
                |> Expect.equal ( ( Just True, Just True, Just True ), 3, ( 5, 5 ) )
    , test (name ++ "reopen a record saved with new diagnosis Yes, medicine given Yes with a medicine, and follow-up Yes; tap No on \"new diagnosis\", then Yes: diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered") <|
        \_ ->
            answersBelowNewDiagnosis saved noThenYes
                |> Expect.equal unansweredBelowNewDiagnosis
    , test (name ++ "after No, then Yes, on \"new diagnosis\": the tasks wait for the diagnoses and \"planned follow-up\"") <|
        \_ ->
            tasks OutsideCareStepDiagnoses saved noThenYes
                |> Expect.equal ( 2, 4 )
    , test (name ++ "after No, then Yes, on \"new diagnosis\", a diagnosis that asks for medicine picked: \"medicine given\", the medicines and \"planned follow-up\" are still unanswered") <|
        \_ ->
            answersBelowNewDiagnosis saved picked
                |> Expect.equal { unansweredBelowNewDiagnosis | diagnoses = Just [ reopened.hypertension ] }
    , test (name ++ "after No, then Yes, on \"new diagnosis\", a diagnosis that asks for medicine picked: the tasks wait for \"medicine given\" and \"planned follow-up\"") <|
        \_ ->
            tasks OutsideCareStepDiagnoses saved picked
                |> Expect.equal ( 3, 5 )
    , test (name ++ "after No, then Yes, on \"new diagnosis\", a diagnosis picked and \"medicine given\" Yes: the medicines step waits for the medicine") <|
        \_ ->
            tasks OutsideCareStepMedications saved (setOutsideCareGivenMedicine True picked)
                |> Expect.equal ( 0, 1 )
    , test (name ++ "a record saved with medicine given No, reopened, No then Yes on \"new diagnosis\": diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered") <|
        \_ ->
            answersBelowNewDiagnosis records.noMedicine noThenYes
                |> Expect.equal unansweredBelowNewDiagnosis
    , test (name ++ "no record saved yet, the form filled in this visit, No then Yes on \"new diagnosis\": diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered") <|
        \_ ->
            reopened.program.filled
                |> setOutsideCareGivenNewDiagnosis False
                |> setOutsideCareGivenNewDiagnosis True
                |> answersBelowNewDiagnosis Nothing
                |> Expect.equal unansweredBelowNewDiagnosis
    ]


{-| The same record; tap No on "seen at another facility", then Yes.
-}
reopenedSeenNoThenYesTests : ReopenedOutsideCare diagnosis -> List Test
reopenedSeenNoThenYesTests reopened =
    let
        saved =
            (savedOutsideCareRecords reopened).givenMedicine

        noThenYes =
            setOutsideCareSeenAtAnotherFacility True (setOutsideCareSeenAtAnotherFacility False emptyOutsideCareForm)

        thenNewDiagnosisYes =
            setOutsideCareGivenNewDiagnosis True noThenYes

        tasks =
            outsideCareTasksShown reopened OutsideCareStepDiagnoses

        name =
            reopened.program.name ++ ": "
    in
    [ test (name ++ "after No, then Yes, on \"seen at another facility\": diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered") <|
        \_ ->
            answersBelowNewDiagnosis saved noThenYes
                |> Expect.equal unansweredBelowNewDiagnosis

    -- A No on "seen at another facility" clears "new diagnosis" as well, so
    -- after the Yes it is unanswered, as on a record saved with No.
    , test (name ++ "after No, then Yes, on \"seen at another facility\": \"new diagnosis\" is unanswered too, and its task waits") <|
        \_ ->
            ( (outsideCareFormWithDefault noThenYes saved).givenNewDiagnosis
            , tasks saved noThenYes
            )
                |> Expect.equal ( Nothing, ( 1, 2 ) )
    , test (name ++ "after No, then Yes, on \"seen at another facility\", then Yes on \"new diagnosis\": diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered, and their tasks wait") <|
        \_ ->
            ( answersBelowNewDiagnosis saved thenNewDiagnosisYes
            , tasks saved thenNewDiagnosisYes
            )
                |> Expect.equal ( unansweredBelowNewDiagnosis, ( 2, 4 ) )
    , test (name ++ "after No, then Yes, on \"seen at another facility\", Yes on \"new diagnosis\", a diagnosis that asks for medicine picked: \"medicine given\", the medicines and \"planned follow-up\" are still unanswered") <|
        \_ ->
            pickOutsideCareDiagnosis reopened reopened.hypertension saved thenNewDiagnosisYes
                |> answersBelowNewDiagnosis saved
                |> Expect.equal { unansweredBelowNewDiagnosis | diagnoses = Just [ reopened.hypertension ] }
    , test (name ++ "no record saved yet, the form filled in this visit, No then Yes on \"seen at another facility\": \"new diagnosis\" and every answer below it are unanswered") <|
        \_ ->
            reopened.program.filled
                |> setOutsideCareSeenAtAnotherFacility False
                |> setOutsideCareSeenAtAnotherFacility True
                |> (\form -> ( (outsideCareFormWithDefault form Nothing).givenNewDiagnosis, answersBelowNewDiagnosis Nothing form ))
                |> Expect.equal ( Nothing, unansweredBelowNewDiagnosis )
    ]


{-| Saving after those steps stores only the answers given on screen.
-}
reopenedSaveTests : ReopenedOutsideCare diagnosis -> List Test
reopenedSaveTests reopened =
    let
        records =
            savedOutsideCareRecords reopened

        noneValue =
            reopened.program.noneValue

        other =
            reopened.program.otherDiagnosis

        save saved form =
            toOutsideCareValueWithDefault noneValue saved form
                |> outsideCareStored noneValue

        newDiagnosisNoThenYes =
            setOutsideCareGivenNewDiagnosis True (setOutsideCareGivenNewDiagnosis False emptyOutsideCareForm)

        seenNoThenYes =
            setOutsideCareSeenAtAnotherFacility True (setOutsideCareSeenAtAnotherFacility False emptyOutsideCareForm)

        name =
            reopened.program.name ++ ": "
    in
    [ test (name ++ "No, then Yes, on \"new diagnosis\", the \"other\" diagnosis picked and follow-up No, then saved: stores those answers, no medicine given and no medicines") <|
        \_ ->
            newDiagnosisNoThenYes
                |> pickOutsideCareDiagnosis reopened other records.givenMedicine
                |> setOutsideCarePlannedFollowUp False
                |> save records.givenMedicine
                |> Expect.equal
                    (Just
                        { seenAtAnotherFacility = True
                        , newDiagnosis = True
                        , givenMedicine = False
                        , plannedFollowUp = False
                        , diagnoses = [ other ]
                        , medicines = []
                        }
                    )
    , test (name ++ "No, then Yes, on \"new diagnosis\", a hypertension diagnosis, follow-up No, medicine given Yes and Carvedilol picked, then saved: stores those answers and Carvedilol only") <|
        \_ ->
            newDiagnosisNoThenYes
                |> pickOutsideCareDiagnosis reopened reopened.hypertension records.givenMedicine
                |> setOutsideCarePlannedFollowUp False
                |> setOutsideCareGivenMedicine True
                |> pickOutsideCare .hypertensionMedications (\value form -> { form | hypertensionMedications = value }) NoOutsideCareMedicationForHypertension OutsideCareMedicationCarvedilol records.givenMedicine
                |> save records.givenMedicine
                |> Expect.equal
                    (Just
                        { seenAtAnotherFacility = True
                        , newDiagnosis = True
                        , givenMedicine = True
                        , plannedFollowUp = False
                        , diagnoses = [ reopened.hypertension ]
                        , medicines = [ OutsideCareMedicationCarvedilol ]
                        }
                    )
    , test (name ++ "No, then Yes, on \"seen at another facility\", Yes on \"new diagnosis\", the \"other\" diagnosis picked and follow-up Yes, then saved: stores those answers, no medicine given and no medicines") <|
        \_ ->
            setOutsideCareGivenNewDiagnosis True seenNoThenYes
                |> pickOutsideCareDiagnosis reopened other records.givenMedicine
                |> setOutsideCarePlannedFollowUp True
                |> save records.givenMedicine
                |> Expect.equal
                    (Just
                        { seenAtAnotherFacility = True
                        , newDiagnosis = True
                        , givenMedicine = False
                        , plannedFollowUp = True
                        , diagnoses = [ other ]
                        , medicines = []
                        }
                    )
    , test (name ++ "a record saved with \"seen at another facility\" No, Yes tapped, Yes on \"new diagnosis\", the \"other\" diagnosis picked and follow-up Yes, then saved: stores those answers") <|
        \_ ->
            setOutsideCareSeenAtAnotherFacility True emptyOutsideCareForm
                |> setOutsideCareGivenNewDiagnosis True
                |> pickOutsideCareDiagnosis reopened other records.notSeen
                |> setOutsideCarePlannedFollowUp True
                |> save records.notSeen
                |> Expect.equal
                    (Just
                        { seenAtAnotherFacility = True
                        , newDiagnosis = True
                        , givenMedicine = False
                        , plannedFollowUp = True
                        , diagnoses = [ other ]
                        , medicines = []
                        }
                    )
    , test (name ++ "a record saved with \"seen at another facility\" No, Yes tapped, No on \"new diagnosis\", then saved: stores seen Yes and nothing below \"new diagnosis\"") <|
        \_ ->
            setOutsideCareSeenAtAnotherFacility True emptyOutsideCareForm
                |> setOutsideCareGivenNewDiagnosis False
                |> save records.notSeen
                |> Expect.equal
                    (Just
                        { seenAtAnotherFacility = True
                        , newDiagnosis = False
                        , givenMedicine = False
                        , plannedFollowUp = False
                        , diagnoses = []
                        , medicines = []
                        }
                    )
    ]


{-| Reopening a saved record and saving without changes keeps every saved
answer, and the reopened screen shows every task answered.
-}
reopenedUnchangedTests : ReopenedOutsideCare diagnosis -> List Test
reopenedUnchangedTests reopened =
    let
        records =
            savedOutsideCareRecords reopened

        tasks step saved =
            outsideCareTasksShown reopened step saved emptyOutsideCareForm

        allAnswered ( answered, total ) =
            Expect.equal total answered
    in
    List.concatMap
        (\( shape, saved ) ->
            let
                prefix =
                    reopened.program.name ++ ", " ++ shape ++ ": "
            in
            [ test (prefix ++ "reopened and saved without changes, the record holds the same answers") <|
                \_ ->
                    toOutsideCareValueWithDefault reopened.program.noneValue saved emptyOutsideCareForm
                        |> sameOutsideCare saved
                        |> Expect.equal True
            , test (prefix ++ "reopened, every task on the first step is answered") <|
                \_ ->
                    allAnswered (tasks OutsideCareStepDiagnoses saved)
            , test (prefix ++ "reopened, every task on the medicines step is answered") <|
                \_ ->
                    allAnswered (tasks OutsideCareStepMedications saved)
            ]
        )
        [ ( "seen at another facility No", records.notSeen )
        , ( "new diagnosis No", records.noNewDiagnosis )
        , ( "medicine given Yes with medicines, follow-up Yes", records.givenMedicine )
        , ( "medicine given No, follow-up Yes", records.noMedicine )
        , ( "only a diagnosis with no medicine question, follow-up No", records.otherDiagnosisOnly )
        , ( "None of these for hypertension", records.noneOfTheseForHypertension )
        ]
        ++ [ test (reopened.program.name ++ ": precondition: the records reopened above hold what their names say") <|
                \_ ->
                    [ records.notSeen, records.noNewDiagnosis, records.givenMedicine, records.noMedicine, records.otherDiagnosisOnly ]
                        |> List.map (outsideCareStored reopened.program.noneValue >> Maybe.map (\stored -> ( stored.seenAtAnotherFacility, stored.newDiagnosis, ( stored.givenMedicine, stored.plannedFollowUp, List.length stored.medicines ) )))
                        |> Expect.equal
                            [ Just ( False, False, ( False, False, 0 ) )
                            , Just ( True, False, ( False, False, 0 ) )
                            , Just ( True, True, ( True, True, 3 ) )
                            , Just ( True, True, ( False, True, 0 ) )
                            , Just ( True, True, ( False, False, 0 ) )
                            ]
           , test (reopened.program.name ++ ", medicine given No: reopened, \"medicine given\" shows No") <|
                \_ ->
                    (outsideCareFormWithDefault emptyOutsideCareForm records.noMedicine).givenMedicine
                        |> Expect.equal (Just False)
           , test (reopened.program.name ++ ", new diagnosis No: reopened, \"new diagnosis\" shows No") <|
                \_ ->
                    (outsideCareFormWithDefault emptyOutsideCareForm records.noNewDiagnosis).givenNewDiagnosis
                        |> Expect.equal (Just False)
           , test (reopened.program.name ++ ", only a diagnosis with no medicine question: reopened, \"planned follow-up\" shows No") <|
                \_ ->
                    (outsideCareFormWithDefault emptyOutsideCareForm records.otherDiagnosisOnly).plannedFollowUp
                        |> Expect.equal (Just False)
           ]


outsideCareReopenedTest : Test
outsideCareReopenedTest =
    describe "Outside Care (Prenatal and NCD): a reopened record asks what was never answered"
        [ describe "Reopen a record saved with \"seen at another facility\" No and tap Yes: \"new diagnosis\" is unanswered, and the task waits for an answer." <|
            reopenedSeenYesTests reopenedPrenatalOutsideCare
                ++ reopenedSeenYesTests reopenedNCDOutsideCare
        , describe "Reopen a record saved with new diagnosis Yes, medicine given Yes with a medicine, and follow-up Yes. Tap No on \"new diagnosis\", then Yes: diagnoses, \"medicine given\", the medicines and \"planned follow-up\" are all unanswered." <|
            reopenedNewDiagnosisNoThenYesTests reopenedPrenatalOutsideCare
                ++ reopenedNewDiagnosisNoThenYesTests reopenedNCDOutsideCare
        , describe "The same holds after No, then Yes, on \"seen at another facility\"." <|
            reopenedSeenNoThenYesTests reopenedPrenatalOutsideCare
                ++ reopenedSeenNoThenYesTests reopenedNCDOutsideCare
        , describe "Saving after those steps stores only the answers given on screen." <|
            reopenedSaveTests reopenedPrenatalOutsideCare
                ++ reopenedSaveTests reopenedNCDOutsideCare
        , describe "Reopening a saved record and saving without changes keeps every saved answer." <|
            reopenedUnchangedTests reopenedPrenatalOutsideCare
                ++ reopenedUnchangedTests reopenedNCDOutsideCare
        ]


{-| The NCD HIV test asks follow-up questions under the result: a positive
result asks whether the patient receives HIV care at this health centre, a
negative one asks whether the partner is HIV positive, then whether the
partner takes ARVs, then whether the partner's viral load is suppressed.

Older NCD records hold a result with no follow-up answers at all (`hivSigns`
is `Nothing`). Reopening such a test must leave the questions unanswered, and
saving it again without answering them must store no answers - not the "No"
that nobody gave. A test whose answers were saved, including all four "No"
(stored as `NoPrenatalHIVSign`), reopens with them, and whatever the nurse
answers or changes is shown and saved as she gave it.

The answers the nurse gives are written the way the form's inputs set them: a
partner answer clears the dependent questions below it, as dirty.

-}
ncdHIVTestFollowUpAnswersTest : Test
ncdHIVTestFollowUpAnswersTest =
    let
        savedTest : TestResult -> Maybe (EverySet PrenatalHIVSign) -> HIVTestValue
        savedTest result savedSigns =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testPrerequisites = Nothing
            , testResult = Just result
            , hivSigns = savedSigns
            }

        -- The four follow-up answers as the reopened form holds them, in the
        -- order: HIV care here, partner positive, partner on ARVs, partner
        -- viral load suppressed.
        answers form =
            ( ( form.hivProgramHC, form.partnerHIVPositive )
            , ( form.partnerTakingARV, form.partnerSurpressedViralLoad )
            )

        unanswered =
            ( ( Nothing, Nothing ), ( Nothing, Nothing ) )

        reopened saved =
            hivTestFormWithDefault emptyHIVTestForm (Just saved)

        -- What saving stores for the follow-up answers, the way the activity
        -- saves: the form it holds (already read from the saved test) is
        -- read against the saved test once more.
        storedSigns saved form =
            toHIVTestValueWithDefault (Just saved) form
                |> Maybe.andThen .hivSigns

        -- No answers stored: either no signs at all, or only the marker that
        -- the follow-up is still pending for the nurse. Anything else is
        -- returned as the error, so a failure shows what was stored.
        storesNoAnswers saved form =
            toHIVTestValueWithDefault (Just saved) form
                |> Maybe.map .hivSigns
                |> (\stored ->
                        if
                            (stored == Just Nothing)
                                || (stored == Just (Just (EverySet.singleton PrenatalHIVSignPendingInput)))
                        then
                            Ok ()

                        else
                            Err stored
                   )

        signs =
            Just << EverySet.fromList

        allNo =
            signs [ NoPrenatalHIVSign ]

        partnerPositiveOnARVSuppressed =
            signs [ PartnerHIVPositive, PartnerTakingARV, PartnerSurpressedViralLoad ]

        setHIVProgramHC value form =
            { form | hivProgramHC = Just value, hivProgramHCDirty = True }

        setPartnerHIVPositive value form =
            { form
                | partnerHIVPositive = Just value
                , partnerHIVPositiveDirty = True
                , partnerTakingARV = Nothing
                , partnerTakingARVDirty = True
                , partnerSurpressedViralLoad = Nothing
                , partnerSurpressedViralLoadDirty = True
            }

        setPartnerTakingARV value form =
            { form
                | partnerTakingARV = Just value
                , partnerTakingARVDirty = True
                , partnerSurpressedViralLoad = Nothing
                , partnerSurpressedViralLoadDirty = True
            }

        setPartnerSurpressedViralLoad value form =
            { form | partnerSurpressedViralLoad = Just value, partnerSurpressedViralLoadDirty = True }
    in
    describe "NCD HIV test follow-up answers"
        [ describe "A saved NCD HIV test that has a result but no follow-up answers reopens with the follow-up questions unanswered"
            [ test "negative result: receiving HIV care here, partner HIV positive, partner taking ARVs, partner viral load suppressed are unanswered" <|
                \_ ->
                    reopened (savedTest TestNegative Nothing)
                        |> answers
                        |> Expect.equal unanswered
            , test "positive result: the four follow-up questions are unanswered" <|
                \_ ->
                    reopened (savedTest TestPositive Nothing)
                        |> answers
                        |> Expect.equal unanswered
            , test "indeterminate result: the four follow-up questions are unanswered" <|
                \_ ->
                    reopened (savedTest TestIndeterminate Nothing)
                        |> answers
                        |> Expect.equal unanswered
            , test "the reopened form still holds the saved result" <|
                \_ ->
                    reopened (savedTest TestNegative Nothing)
                        |> .testResult
                        |> Expect.equal (Just TestNegative)
            ]
        , describe "Saving such a test without answering them stores no answers for them, not No"
            [ test "negative result, saved from an untouched form" <|
                \_ ->
                    storesNoAnswers (savedTest TestNegative Nothing) emptyHIVTestForm
                        |> Expect.equal (Ok ())
            , test "negative result, saved from the reopened form" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative Nothing
                    in
                    storesNoAnswers saved (reopened saved)
                        |> Expect.equal (Ok ())
            , test "positive result, saved from the reopened form" <|
                \_ ->
                    let
                        saved =
                            savedTest TestPositive Nothing
                    in
                    storesNoAnswers saved (reopened saved)
                        |> Expect.equal (Ok ())
            , test "indeterminate result, saved from the reopened form" <|
                \_ ->
                    let
                        saved =
                            savedTest TestIndeterminate Nothing
                    in
                    storesNoAnswers saved (reopened saved)
                        |> Expect.equal (Ok ())
            , test "a repeated Yes on performed, then saved, still stores no answers" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative Nothing
                    in
                    reopened saved
                        |> rdtTestPerformedUpdate True
                        |> storesNoAnswers saved
                        |> Expect.equal (Ok ())
            , test "the saved run and result are stored unchanged" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative Nothing
                    in
                    toHIVTestValueWithDefault (Just saved) (reopened saved)
                        |> Maybe.map (\value -> ( value.executionNote, value.testResult ))
                        |> Expect.equal (Just ( TestNoteRunToday, Just TestNegative ))
            ]
        , describe "A saved test with follow-up answers reopens with those answers, as today, including all four answered No"
            [ test "all four answered No reopen as No" <|
                \_ ->
                    reopened (savedTest TestNegative allNo)
                        |> answers
                        |> Expect.equal ( ( Just False, Just False ), ( Just False, Just False ) )
            , test "all four answered No are saved again as No" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative allNo
                    in
                    storedSigns saved (reopened saved)
                        |> Expect.equal allNo
            , test "partner positive, on ARVs, viral load suppressed reopen as Yes" <|
                \_ ->
                    reopened (savedTest TestNegative partnerPositiveOnARVSuppressed)
                        |> answers
                        |> Tuple.mapFirst Tuple.second
                        |> Expect.equal ( Just True, ( Just True, Just True ) )
            , test "partner positive, on ARVs, viral load suppressed are saved again as given" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative partnerPositiveOnARVSuppressed
                    in
                    storedSigns saved (reopened saved)
                        |> Expect.equal partnerPositiveOnARVSuppressed
            , test "partner positive but not on ARVs reopens as Yes, then No" <|
                \_ ->
                    reopened (savedTest TestNegative (signs [ PartnerHIVPositive ]))
                        |> (\form -> ( form.partnerHIVPositive, form.partnerTakingARV ))
                        |> Expect.equal ( Just True, Just False )
            , test "receiving HIV care here reopens as Yes on a positive result" <|
                \_ ->
                    reopened (savedTest TestPositive (signs [ HIVProgramHC ]))
                        |> .hivProgramHC
                        |> Expect.equal (Just True)
            , test "not receiving HIV care here reopens as No on a positive result" <|
                \_ ->
                    reopened (savedTest TestPositive allNo)
                        |> .hivProgramHC
                        |> Expect.equal (Just False)
            , test "receiving HIV care here is saved again as given" <|
                \_ ->
                    let
                        saved =
                            savedTest TestPositive (signs [ HIVProgramHC ])
                    in
                    storedSigns saved (reopened saved)
                        |> Expect.equal (signs [ HIVProgramHC ])
            ]
        , describe "An answer the nurse gives or changes is shown and saved as given"
            [ test "partner not HIV positive, given on a test saved with no answers, is shown" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative Nothing

                        answered =
                            reopened saved |> setPartnerHIVPositive False
                    in
                    hivTestFormWithDefault answered (Just saved)
                        |> .partnerHIVPositive
                        |> Expect.equal (Just False)
            , test "partner not HIV positive, given on a test saved with no answers, is saved as No" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative Nothing
                    in
                    reopened saved
                        |> setPartnerHIVPositive False
                        |> storedSigns saved
                        |> Expect.equal allNo
            , test "partner positive, on ARVs, viral load not suppressed, given on a test saved with no answers, is saved as given" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative Nothing
                    in
                    reopened saved
                        |> setPartnerHIVPositive True
                        |> setPartnerTakingARV True
                        |> setPartnerSurpressedViralLoad False
                        |> storedSigns saved
                        |> Expect.equal (signs [ PartnerHIVPositive, PartnerTakingARV ])
            , test "receiving HIV care here, given on a positive test saved with no answers, is shown and saved as Yes" <|
                \_ ->
                    let
                        saved =
                            savedTest TestPositive Nothing

                        answered =
                            reopened saved |> setHIVProgramHC True
                    in
                    ( hivTestFormWithDefault answered (Just saved) |> .hivProgramHC
                    , storedSigns saved answered
                    )
                        |> Expect.equal ( Just True, signs [ HIVProgramHC ] )
            , test "not receiving HIV care here, given on a positive test saved with no answers, is saved as No" <|
                \_ ->
                    let
                        saved =
                            savedTest TestPositive Nothing
                    in
                    reopened saved
                        |> setHIVProgramHC False
                        |> storedSigns saved
                        |> Expect.equal allNo
            , test "partner HIV positive changed to No clears the partner answers below it and is saved as No" <|
                \_ ->
                    let
                        saved =
                            savedTest TestNegative partnerPositiveOnARVSuppressed

                        changed =
                            reopened saved |> setPartnerHIVPositive False
                    in
                    ( hivTestFormWithDefault changed (Just saved)
                        |> answers
                        |> Tuple.mapFirst Tuple.second
                    , storedSigns saved changed
                    )
                        |> Expect.equal ( ( Just False, ( Nothing, Nothing ) ), allNo )
            , test "receiving HIV care here changed from No to Yes is saved as Yes" <|
                \_ ->
                    let
                        saved =
                            savedTest TestPositive allNo
                    in
                    reopened saved
                        |> setHIVProgramHC True
                        |> storedSigns saved
                        |> Expect.equal (signs [ HIVProgramHC ])
            , test "receiving HIV care here changed from Yes to No is saved as No" <|
                \_ ->
                    let
                        saved =
                            savedTest TestPositive (signs [ HIVProgramHC ])
                    in
                    reopened saved
                        |> setHIVProgramHC False
                        |> storedSigns saved
                        |> Expect.equal allNo
            , test "a first test with no saved value saves partner not HIV positive as No" <|
                \_ ->
                    { emptyHIVTestForm
                        | knownAsPositive = Just False
                        , testPerformed = Just True
                        , testPerformedDirty = True
                        , testPerformedToday = Just True
                        , executionNote = Just TestNoteRunToday
                        , executionNoteDirty = True
                        , testResult = Just TestNegative
                        , testResultDirty = True
                    }
                        |> setPartnerHIVPositive False
                        |> toHIVTestValueWithDefault Nothing
                        |> Maybe.andThen .hivSigns
                        |> Expect.equal allNo
            ]
        ]
