module Pages.AcuteIllness.Activity.Utils exposing (activityCompleted, acuteFindingsFormInputsAndTasks, acuteFindingsFormWithDefault, allSymptomsGISigns, allSymptomsGeneralSigns, allSymptomsRespiratorySigns, contactsTracingFormWithDefault, coreExamFormInputsAndTasks, coreExamFormWithDefault, coughLessThan2WeeksConstant, covidTestingFormInputsAndTasks, covidTestingFormWithDefault, dangerSignsTasksCompletedFromTotal, expectActivity, expectLaboratoryTask, expectPhysicalExamTask, feverRecorded, followUpFormInputsAndTasks, followUpFormWithDefault, gastrointestinalInfectionDangerSignsPresent, generateVitalsFormConfig, healthEducationFormInputsAndTasks, laboratoryTasks, laboratoryTasksCompletedFromTotal, malariaDangerSignsPresent, malariaTestingFormInputsAndTasks, malariaTestingFormWithDefault, mandatoryActivitiesCompletedSubsequentVisit, medicationDistributionFormInputsAndTasks, medicationDistributionFormWithDefault, medicationOutOfStockOrPatientAlergic, mildGastrointestinalInfectionSymptomsPresent, muacRedOnSubsequentVisit, nextStepsTaskCompleted, nextStepsTasksCompletedFromTotal, noImprovementOnSubsequentVisit, nonBloodyDiarrheaAtSymptoms, nutritionFormInputsAndTasks, nutritionFormWithDefault, ongoingTreatmentTasksCompletedFromTotal, physicalExamTasks, physicalExamTasksCompletedFromTotal, resolveAcuteIllnessDiagnosis, resolveAcuteIllnessDiagnosisByMalariaRDT, resolveAmoxicillinDosage, resolveCoartemDosage, resolveMedicationsNonAdministrationReasons, resolveNextStep, resolveNextStepsTasks, resolveORSDosage, resolvePreviousValue, resolveZincDosage, respiratoryInfectionDangerSignsPresent, respiratoryRateAbnormalForAge, respiratoryRateElevated, respiratoryRateElevatedByAge, respiratoryRateElevatedByAgeForCovid19, reviewDangerSignsFormInputsAndTasks, reviewDangerSignsFormWithDefault, sendToHCOnSubsequentVisitByNutrition, setCovidTestPositive, subsequentEncounterDiagnosisUpdate, symptomMaxDuration, symptomsGIFormWithDefault, symptomsGeneralFormWithDefault, symptomsReliefFormInputsAndTasks, symptomsRespiratoryFormWithDefault, symptomsTasksCompletedFromTotal, toAcuteFindingsValueWithDefault, toContactsTracingValueWithDefault, toCoreExamValueWithDefault, toCovidTestingValueWithDefault, toFollowUpValueWithDefault, toMalariaTestingValueWithDefault, toMedicationDistributionValueWithDefault, toNutritionValueWithDefault, toReviewDangerSignsValueWithDefault, toSymptomsGIValueWithDefault, toSymptomsGeneralValueWithDefault, toSymptomsRespiratoryValueWithDefault, toTreatmentReviewValueWithDefault, toggleSymptomsSign, treatmentReviewFormInputsAndTasks, treatmentReviewFormWithDefault, treatmentTasksCompletedFromTotal, viewAdministeredMedicationLabel, viewAmoxicillinAdministrationInstructions, viewHCRecommendation, viewOralSolutionPrescription, viewParacetamolAdministrationInstructions, viewTabletsPrescription, vomitingAtSymptoms)

import AssocList as Dict exposing (Dict)
import Backend.AcuteIllnessActivity.Model exposing (AcuteIllnessActivity(..))
import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..))
import Backend.Entities exposing (PersonId)
import Backend.Measurement.Encoder exposing (malariaRapidTestResultAsString)
import Backend.Measurement.Model exposing (..)
import Backend.Measurement.Utils exposing (getMeasurementValueFunc, muacIndicationForChild)
import Backend.Person.Model exposing (Person)
import Backend.Person.Utils exposing (ageInMonths, ageInYears, isChildUnderAgeOf5, isPersonAFertileWoman)
import Backend.Utils exposing (tuberculosisManagementEnabled)
import EverySet exposing (EverySet)
import Gizra.Html exposing (emptyNode)
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (..)
import Html.Attributes exposing (..)
import Maybe.Extra exposing (andMap, isJust, isNothing, or, unwrap)
import Measurement.Model exposing (HealthEducationForm, InvokationModule(..), VitalsFormConfig, VitalsFormMode(..))
import Measurement.Utils
    exposing
        ( healthEducationFormWithDefault
        , muacFormWithDefault
        , ongoingTreatmentReviewFormWithDefault
        , renderDatePart
        , sendToHCFormWithDefault
        , treatmentReviewInputsAndTasks
        , viewAdministeredMedicationCustomLabel
        , viewAdministeredMedicationQuestion
        , vitalsFormWithDefault
        )
import Measurement.View exposing (sendToFacilityInputsAndTasks, vitalsFormInputsAndTasks)
import Pages.AcuteIllness.Activity.Model exposing (AcuteFindingsForm, AcuteIllnessCoreExamForm, AcuteIllnessNutritionForm, ContactsTracingForm, CovidTestingForm, DangerSignsData, FollowUpForm, LaboratoryData, MalariaTestingForm, MedicationDistributionForm, Msg(..), NextStepsData, OngoingTreatmentData, PhysicalExamData, PriorTreatmentData, ReviewDangerSignsForm, SymptomsData, SymptomsGIForm, SymptomsGeneralForm, SymptomsRespiratoryForm, TreatmentReviewForm, emptyCovidTestingForm, emptyMedicationDistributionForm)
import Pages.AcuteIllness.Activity.Types exposing (AILaboratoryTask(..), DangerSignsTask(..), NextStepsTask(..), OngoingTreatmentTask(..), PhysicalExamTask(..), PriorTreatmentTask(..), SymptomReliefType(..), SymptomsTask(..))
import Pages.AcuteIllness.Encounter.Model exposing (AssembledData)
import Pages.Utils
    exposing
        ( concatInputsAndTasksSections
        , getCurrentReasonForMedicationNonAdministration
        , ifEverySetEmpty
        , ifNullableTrue
        , ifTrue
        , maybeToBoolTask
        , nonAdministrationReasonToSign
        , resolveTasksCompletedFromTotal
        , viewBoolInput
        , viewCheckBoxMultipleSelectInput
        , viewCheckBoxSelectInput
        , viewCustomLabel
        , viewCustomSelectListInput
        , viewInstructionsLabel
        , viewLabel
        , viewQuestionLabel
        , viewRedAlertForSelect
        )
import SyncManager.Model exposing (Site(..), SiteFeature)
import Translate exposing (TranslationId, translate)
import Translate.Model exposing (Language(..))


expectActivity : NominalDate -> Bool -> AssembledData -> AcuteIllnessActivity -> Bool
expectActivity currentDate isChw assembled activity =
    case activity of
        AcuteIllnessSymptoms ->
            assembled.initialEncounter

        AcuteIllnessPriorTreatment ->
            assembled.initialEncounter

        AcuteIllnessDangerSigns ->
            not assembled.initialEncounter

        AcuteIllnessPhysicalExam ->
            List.filter (expectPhysicalExamTask currentDate assembled.person isChw assembled.initialEncounter) physicalExamTasks
                |> List.isEmpty
                |> not

        AcuteIllnessLaboratory ->
            List.filter (expectLaboratoryTask currentDate isChw assembled) laboratoryTasks
                |> List.isEmpty
                |> not

        AcuteIllnessOngoingTreatment ->
            if assembled.initialEncounter then
                False

            else
                let
                    initialWithSubsequent =
                        if List.isEmpty assembled.previousSecondInitialWithSubsequent then
                            assembled.previousFirstInitialWithSubsequent

                        else
                            assembled.previousSecondInitialWithSubsequent
                in
                -- Show activity, if medication was perscribed at any of previous encounters.
                List.filterMap
                    (.measurements
                        >> .medicationDistribution
                        >> Maybe.andThen
                            (Tuple.second
                                >> .value
                                >> .distributionSigns
                                >> (\medications ->
                                        if
                                            (medications /= EverySet.singleton NoMedicationDistributionSigns)
                                                -- Lemon juice does not count as a medication.
                                                && (medications /= EverySet.singleton LemonJuiceOrHoney)
                                        then
                                            Just True

                                        else
                                            Nothing
                                   )
                            )
                    )
                    initialWithSubsequent
                    |> List.isEmpty
                    |> not

        AcuteIllnessNextSteps ->
            resolveNextStepsTasks currentDate isChw assembled
                |> List.isEmpty
                |> not


activityCompleted : NominalDate -> Bool -> AssembledData -> AcuteIllnessActivity -> Bool
activityCompleted currentDate isChw assembled activity =
    let
        person =
            assembled.person

        measurements =
            assembled.measurements

        activityExpected =
            expectActivity currentDate isChw assembled
    in
    case activity of
        AcuteIllnessSymptoms ->
            mandatoryActivityCompletedFirstEncounter currentDate person isChw measurements AcuteIllnessSymptoms

        AcuteIllnessPhysicalExam ->
            if assembled.initialEncounter then
                mandatoryActivityCompletedFirstEncounter currentDate person isChw measurements AcuteIllnessPhysicalExam

            else
                mandatoryActivityCompletedSubsequentVisit currentDate isChw assembled AcuteIllnessPhysicalExam

        AcuteIllnessPriorTreatment ->
            isJust measurements.treatmentReview

        AcuteIllnessLaboratory ->
            (not <| activityExpected AcuteIllnessLaboratory)
                || List.all (laboratoryTaskCompleted currentDate isChw assembled) laboratoryTasks

        AcuteIllnessNextSteps ->
            (not <| activityExpected AcuteIllnessNextSteps)
                || (resolveNextStepsTasks currentDate isChw assembled
                        |> List.all (nextStepsTaskCompleted currentDate isChw assembled)
                   )

        AcuteIllnessDangerSigns ->
            mandatoryActivityCompletedSubsequentVisit currentDate isChw assembled AcuteIllnessDangerSigns

        AcuteIllnessOngoingTreatment ->
            mandatoryActivityCompletedSubsequentVisit currentDate isChw assembled AcuteIllnessOngoingTreatment


physicalExamTasks : List PhysicalExamTask
physicalExamTasks =
    [ PhysicalExamVitals
    , PhysicalExamCoreExam
    , PhysicalExamMuac
    , PhysicalExamNutrition
    , PhysicalExamAcuteFindings
    ]


symptomsGeneralDangerSigns : List SymptomsGeneralSign
symptomsGeneralDangerSigns =
    [ Lethargy
    , PoorSuck
    , UnableToDrink
    , UnableToEat
    , IncreasedThirst
    , DryMouth
    , SevereWeakness
    , YellowEyes
    , CokeColoredUrine
    , SymptomsGeneralConvulsions
    , SpontaneousBleeding
    ]


allSymptomsGeneralSigns : ( List SymptomsGeneralSign, SymptomsGeneralSign )
allSymptomsGeneralSigns =
    ( [ SymptomGeneralFever
      , Chills
      , NightSweats
      , BodyAches
      , Headache
      ]
        ++ symptomsGeneralDangerSigns
    , NoSymptomsGeneral
    )


allSymptomsRespiratorySigns : ( List SymptomsRespiratorySign, SymptomsRespiratorySign )
allSymptomsRespiratorySigns =
    ( [ Cough
      , ShortnessOfBreath
      , NasalCongestion
      , BloodInSputum
      , SoreThroat
      , LossOfSmell
      , StabbingChestPain
      ]
    , NoSymptomsRespiratory
    )


allSymptomsGISigns : ( List SymptomsGISign, SymptomsGISign )
allSymptomsGISigns =
    ( [ BloodyDiarrhea
      , NonBloodyDiarrhea
      , Nausea
      , Vomiting
      , SymptomGIAbdominalPain
      ]
    , NoSymptomsGI
    )


toggleSymptomsSign : a -> a -> Dict a Int -> Dict a Int
toggleSymptomsSign sign noneSign signs =
    if sign == noneSign then
        Dict.singleton sign 1

    else
        let
            signs_ =
                Dict.remove noneSign signs
        in
        if Dict.member sign signs_ then
            Dict.remove sign signs_

        else
            Dict.insert sign 1 signs_


symptomsTasksCompletedFromTotal : AcuteIllnessMeasurements -> SymptomsData -> SymptomsTask -> ( Int, Int )
symptomsTasksCompletedFromTotal measurements data task =
    case task of
        SymptomsGeneral ->
            let
                form =
                    getMeasurementValueFunc measurements.symptomsGeneral
                        |> symptomsGeneralFormWithDefault data.symptomsGeneralForm
            in
            ( taskNotCompleted (Dict.isEmpty form.signs)
            , 1
            )

        SymptomsRespiratory ->
            let
                ( coughCompleted, coughTotal ) =
                    Dict.get Cough form.signs
                        |> Maybe.map
                            (\value ->
                                case value of
                                    -- Value is set to 1 when Cough symptom is checked, but
                                    -- period (more / less than 2 weeks ) was not selected.
                                    1 ->
                                        ( 0, 1 )

                                    -- Possible values are symptomMaxDuration  (14),
                                    -- or coughLessThan2WeeksConstant (7). In both cases,
                                    -- Cough symptom is checked and period is selected.
                                    _ ->
                                        ( 1, 1 )
                            )
                        |> Maybe.withDefault ( 0, 0 )

                form =
                    getMeasurementValueFunc measurements.symptomsRespiratory
                        |> symptomsRespiratoryFormWithDefault data.symptomsRespiratoryForm
            in
            ( taskNotCompleted (Dict.isEmpty form.signs) + coughCompleted
            , 1 + coughTotal
            )

        SymptomsGI ->
            let
                form =
                    getMeasurementValueFunc measurements.symptomsGI
                        |> symptomsGIFormWithDefault data.symptomsGIForm

                totalDerived =
                    if Dict.member Vomiting form.signs then
                        1

                    else
                        0

                completedDerived =
                    if totalDerived > 0 then
                        taskNotCompleted (isNothing form.intractableVomiting)

                    else
                        0
            in
            ( taskNotCompleted (Dict.isEmpty form.signs) + completedDerived
            , 1 + totalDerived
            )


physicalExamTasksCompletedFromTotal :
    NominalDate
    -> Bool
    -> AssembledData
    -> PhysicalExamData
    -> PhysicalExamTask
    -> ( Int, Int )
physicalExamTasksCompletedFromTotal currentDate isChw assembled data task =
    let
        measurements =
            assembled.measurements

        ( _, tasks ) =
            case task of
                PhysicalExamVitals ->
                    let
                        formConfig =
                            generateVitalsFormConfig isChw assembled
                    in
                    getMeasurementValueFunc measurements.vitals
                        |> vitalsFormWithDefault data.vitalsForm
                        |> vitalsFormInputsAndTasks English currentDate formConfig

                PhysicalExamCoreExam ->
                    getMeasurementValueFunc measurements.coreExam
                        |> coreExamFormWithDefault data.coreExamForm
                        |> coreExamFormInputsAndTasks English

                PhysicalExamMuac ->
                    getMeasurementValueFunc measurements.muac
                        |> muacFormWithDefault data.muacForm
                        |> Measurement.View.muacFormInputsAndTasks English currentDate SiteRwanda assembled.person Nothing SetMuac True

                PhysicalExamAcuteFindings ->
                    getMeasurementValueFunc measurements.acuteFindings
                        |> acuteFindingsFormWithDefault data.acuteFindingsForm
                        |> acuteFindingsFormInputsAndTasks English

                PhysicalExamNutrition ->
                    getMeasurementValueFunc measurements.nutrition
                        |> nutritionFormWithDefault data.nutritionForm
                        |> nutritionFormInputsAndTasks English
    in
    resolveTasksCompletedFromTotal tasks


generateVitalsFormConfig : Bool -> AssembledData -> VitalsFormConfig Msg
generateVitalsFormConfig isChw assembled =
    { setIntInputMsg = SetVitalsIntInput
    , setFloatInputMsg = SetVitalsFloatInput
    , setRespiratoryRateNotTakenMsg = always NoOp
    , setBodyTemperatureNotTakenMsg = always NoOp
    , sysBloodPressurePreviousValue = resolvePreviousMaybeValue assembled .vitals .sys
    , diaBloodPressurePreviousValue = resolvePreviousMaybeValue assembled .vitals .dia
    , heartRatePreviousValue =
        resolvePreviousMaybeValue assembled .vitals .heartRate
            |> Maybe.map toFloat
    , respiratoryRatePreviousValue =
        resolvePreviousMaybeValue assembled .vitals .respiratoryRate
            |> Maybe.map toFloat
    , bodyTemperaturePreviousValue = resolvePreviousMaybeValue assembled .vitals .bodyTemperature
    , birthDate = assembled.person.birthDate
    , formClass = "vitals"
    , mode =
        if isChw then
            VitalsFormBasic

        else
            VitalsFormFull
    , invokationModule = InvokationModuleAcuteIllness
    , allowSkipping = False
    }


acuteFindingsFormInputsAndTasks : Language -> AcuteFindingsForm -> ( List (Html Msg), List (Maybe Bool) )
acuteFindingsFormInputsAndTasks language form =
    ( [ viewQuestionLabel language Translate.PatientExhibitAnyFindings
      , viewCustomLabel language Translate.CheckAllThatApply "." "helper"
      , viewCheckBoxMultipleSelectInput language
            [ LethargicOrUnconscious, AcuteFindingsPoorSuck, SunkenEyes, PoorSkinTurgor, Jaundice, NoAcuteFindingsGeneralSigns ]
            []
            (form.signsGeneral |> Maybe.withDefault [])
            Nothing
            SetAcuteFindingsGeneralSign
            Translate.AcuteFindingsGeneralSign
      , viewQuestionLabel language Translate.PatientExhibitAnyRespiratoryFindings
      , viewCustomLabel language Translate.CheckAllThatApply "." "helper"
      , viewCheckBoxMultipleSelectInput language
            [ Stridor, NasalFlaring, SevereWheezing, SubCostalRetractions, NoAcuteFindingsRespiratorySigns ]
            []
            (form.signsRespiratory |> Maybe.withDefault [])
            Nothing
            SetAcuteFindingsRespiratorySign
            Translate.AcuteFindingsRespiratorySign
      ]
    , [ maybeToBoolTask form.signsGeneral, maybeToBoolTask form.signsRespiratory ]
    )


coreExamFormInputsAndTasks : Language -> AcuteIllnessCoreExamForm -> ( List (Html Msg), List (Maybe Bool) )
coreExamFormInputsAndTasks language form =
    ( [ div [ class "ui grid" ]
            [ div [ class "twelve wide column" ]
                [ viewLabel language Translate.Heart ]
            , div [ class "four wide column" ]
                [ viewRedAlertForSelect
                    (form.heart |> Maybe.map List.singleton |> Maybe.withDefault [])
                    [ NormalRateAndRhythm ]
                ]
            ]
      , viewCheckBoxSelectInput language
            [ IrregularRhythm, SinusTachycardia, NormalRateAndRhythm ]
            []
            form.heart
            SetCoreExamHeart
            Translate.HeartCPESign
      , div [ class "separator" ] []
      , div [ class "ui grid" ]
            [ div [ class "twelve wide column" ]
                [ viewLabel language Translate.Lungs ]
            , div [ class "four wide column" ]
                [ viewRedAlertForSelect
                    (form.lungs |> Maybe.withDefault [])
                    [ NormalLungs ]
                ]
            ]
      , viewCheckBoxMultipleSelectInput language
            [ Wheezes, Crackles, NormalLungs ]
            []
            (form.lungs |> Maybe.withDefault [])
            Nothing
            SetCoreExamLungs
            Translate.LungsCPESign
      ]
    , [ maybeToBoolTask form.heart, maybeToBoolTask form.lungs ]
    )


nutritionFormInputsAndTasks : Language -> AcuteIllnessNutritionForm -> ( List (Html Msg), List (Maybe Bool) )
nutritionFormInputsAndTasks language form =
    ( [ p [] [ text <| translate language Translate.NutritionHelper ]
      , viewLabel language Translate.SelectAllSigns
      , viewCheckBoxMultipleSelectInput language
            [ Edema, AbdominalDistension, DrySkin ]
            [ Apathy, PoorAppetite, BrittleHair ]
            (form.signs |> Maybe.withDefault [])
            (Just NormalChildNutrition)
            SetNutritionSign
            Translate.ChildNutritionSignLabel
      ]
    , [ maybeToBoolTask form.signs ]
    )


laboratoryTasksCompletedFromTotal : NominalDate -> Person -> AcuteIllnessMeasurements -> LaboratoryData -> AILaboratoryTask -> ( Int, Int )
laboratoryTasksCompletedFromTotal currentDate person measurements data task =
    let
        ( _, tasks ) =
            case task of
                LaboratoryMalariaTesting ->
                    getMeasurementValueFunc measurements.malariaTesting
                        |> malariaTestingFormWithDefault data.malariaTestingForm
                        |> malariaTestingFormInputsAndTasks English currentDate person

                LaboratoryCovidTesting ->
                    getMeasurementValueFunc measurements.covidTesting
                        |> covidTestingFormWithDefault data.covidTestingForm
                        |> covidTestingFormInputsAndTasks English currentDate person
    in
    resolveTasksCompletedFromTotal tasks


malariaTestingFormInputsAndTasks : Language -> NominalDate -> Person -> MalariaTestingForm -> ( List (Html Msg), List (Maybe Bool) )
malariaTestingFormInputsAndTasks language currentDate person form =
    let
        testResultPositive =
            form.rapidTestResult == Just RapidTestPositive || form.rapidTestResult == Just RapidTestPositiveAndPregnant

        isPregnantSection =
            if testResultPositive && isPersonAFertileWoman currentDate person then
                isPregnantInputsAndTasks language SetIsPregnant form.isPregnant

            else
                ( [], [] )
    in
    concatInputsAndTasksSections
        [ ( [ viewLabel language Translate.MalariaRapidDiagnosticTest
            , viewCustomSelectListInput form.rapidTestResult
                [ RapidTestNegative, RapidTestPositive, RapidTestIndeterminate, RapidTestUnableToRun ]
                malariaRapidTestResultAsString
                SetRapidTestResult
                (Translate.RapidTestResult >> translate language)
                "form-input rapid-test-result"
                (isNothing form.rapidTestResult)
            ]
          , [ maybeToBoolTask form.rapidTestResult ]
          )
        , isPregnantSection
        ]


isPregnantInputsAndTasks : Language -> (Bool -> Msg) -> Maybe Bool -> ( List (Html Msg), List (Maybe Bool) )
isPregnantInputsAndTasks language setMsg currentValue =
    ( [ viewQuestionLabel language Translate.CurrentlyPregnantQuestion
      , viewBoolInput
            language
            currentValue
            setMsg
            "is-pregnant"
            Nothing
      ]
    , [ currentValue ]
    )


{-| Answering the test result asks about pregnancy afresh, so a changed result never keeps the earlier answer.
-}
setCovidTestPositive : Bool -> CovidTestingForm -> CovidTestingForm
setCovidTestPositive value form =
    { form | testPositive = Just value, isPregnant = Nothing }


covidTestingFormInputsAndTasks : Language -> NominalDate -> Person -> CovidTestingForm -> ( List (Html Msg), List (Maybe Bool) )
covidTestingFormInputsAndTasks language currentDate person form =
    let
        derivedSection =
            Maybe.map
                (\testPerformed ->
                    let
                        isPregnantSection =
                            if isPersonAFertileWoman currentDate person then
                                isPregnantInputsAndTasks language
                                    (SetCovidTestingBoolInput (\value form_ -> { form_ | isPregnant = Just value }))
                                    form.isPregnant

                            else
                                ( [], [] )
                    in
                    if testPerformed then
                        let
                            isPregnantSectionForView =
                                if form.testPositive == Just True then
                                    isPregnantSection

                                else
                                    ( [], [] )
                        in
                        concatInputsAndTasksSections
                            [ ( [ viewQuestionLabel language Translate.TestResultsQuestion
                                , viewBoolInput
                                    language
                                    form.testPositive
                                    (SetCovidTestingBoolInput setCovidTestPositive)
                                    "test-result"
                                    (Just ( Translate.RapidTestResult RapidTestPositive, Translate.RapidTestResult RapidTestNegative ))
                                ]
                              , [ maybeToBoolTask form.testPositive ]
                              )
                            , isPregnantSectionForView
                            ]

                    else
                        concatInputsAndTasksSections
                            [ ( [ div [ class "why-not" ]
                                    [ viewQuestionLabel language Translate.WhyNot
                                    , viewCheckBoxSelectInput language
                                        [ AdministeredPreviously
                                        , NonAdministrationLackOfStock
                                        , NonAdministrationPatientDeclined
                                        , NonAdministrationPatientUnableToAfford
                                        , NonAdministrationOther
                                        ]
                                        []
                                        form.administrationNote
                                        SetCovidTestingAdministrationNote
                                        Translate.AdministrationNote
                                    ]
                                ]
                              , [ maybeToBoolTask form.administrationNote ]
                              )
                            , isPregnantSection
                            ]
                )
                form.testPerformed
                |> Maybe.withDefault ( [], [] )
    in
    concatInputsAndTasksSections
        [ ( [ viewCustomLabel language Translate.CovidTestingInstructions "." "instructions"
            , viewQuestionLabel language Translate.TestPerformedQuestion
            , viewBoolInput
                language
                form.testPerformed
                (SetCovidTestingBoolInput
                    (\value form_ ->
                        { form_
                            | testPerformed = Just value
                            , testPositive = Nothing
                            , isPregnant = Nothing
                            , administrationNote = Nothing
                        }
                    )
                )
                "test-performed"
                Nothing
            ]
          , [ form.testPerformed ]
          )
        , derivedSection
        ]


treatmentTasksCompletedFromTotal : AcuteIllnessMeasurements -> PriorTreatmentData -> PriorTreatmentTask -> ( Int, Int )
treatmentTasksCompletedFromTotal measurements data task =
    case task of
        TreatmentReview ->
            let
                ( _, tasks ) =
                    getMeasurementValueFunc measurements.treatmentReview
                        |> treatmentReviewFormWithDefault data.treatmentReviewForm
                        |> treatmentReviewFormInputsAndTasks English
            in
            resolveTasksCompletedFromTotal tasks


treatmentReviewFormInputsAndTasks : Language -> TreatmentReviewForm -> ( List (Html Msg), List (Maybe Bool) )
treatmentReviewFormInputsAndTasks language form =
    let
        feverPast6HoursUpdateFunc value form_ =
            if value then
                { form_ | feverPast6Hours = Just True }

            else
                { form_ | feverPast6Hours = Just False, feverPast6HoursHelped = Nothing }

        feverPast6HoursHelpedUpdateFunc value form_ =
            { form_ | feverPast6HoursHelped = Just value }

        malariaTodayUpdateFunc value form_ =
            if value then
                { form_ | malariaToday = Just True }

            else
                { form_ | malariaToday = Just False, malariaTodayHelped = Nothing }

        malariaTodayHelpedUpdateFunc value form_ =
            { form_ | malariaTodayHelped = Just value }

        malariaWithinPastMonthUpdateFunc value form_ =
            if value then
                { form_ | malariaWithinPastMonth = Just True }

            else
                { form_ | malariaWithinPastMonth = Just False, malariaWithinPastMonthHelped = Nothing }

        malariaWithinPastMonthHelpedUpdateFunc value form_ =
            { form_ | malariaWithinPastMonthHelped = Just value }

        medicationHelpedQuestion =
            div [ class "ui grid" ]
                [ div [ class "one wide column" ] []
                , div [ class "fifteen wide column" ]
                    [ viewQuestionLabel language Translate.MedicationHelpedQuestion ]
                ]

        feverPast6HoursSection =
            let
                feverPast6HoursPositive =
                    Maybe.withDefault False form.feverPast6Hours

                feverPast6HoursHelpedSection =
                    if feverPast6HoursPositive then
                        ( [ medicationHelpedQuestion
                          , viewBoolInput
                                language
                                form.feverPast6HoursHelped
                                (SetTreatmentReviewBoolInput feverPast6HoursHelpedUpdateFunc)
                                "fever-past-6-hours-helped derived"
                                Nothing
                          ]
                        , [ form.feverPast6HoursHelped ]
                        )

                    else
                        ( [], [] )
            in
            concatInputsAndTasksSections
                [ ( [ viewQuestionLabel language Translate.MedicationForFeverPast6HoursQuestion
                    , viewBoolInput
                        language
                        form.feverPast6Hours
                        (SetTreatmentReviewBoolInput feverPast6HoursUpdateFunc)
                        "fever-past-6-hours"
                        Nothing
                    ]
                  , [ form.feverPast6Hours ]
                  )
                , feverPast6HoursHelpedSection
                ]

        malariaTodaySection =
            let
                malariaTodayPositive =
                    Maybe.withDefault False form.malariaToday

                malariaTodayHelpedSection =
                    if malariaTodayPositive then
                        ( [ medicationHelpedQuestion
                          , viewBoolInput
                                language
                                form.malariaTodayHelped
                                (SetTreatmentReviewBoolInput malariaTodayHelpedUpdateFunc)
                                "malaria-today-helped derived"
                                Nothing
                          ]
                        , [ form.malariaTodayHelped ]
                        )

                    else
                        ( [], [] )
            in
            concatInputsAndTasksSections
                [ ( [ viewQuestionLabel language Translate.MedicationForMalariaTodayQuestion
                    , viewBoolInput
                        language
                        form.malariaToday
                        (SetTreatmentReviewBoolInput malariaTodayUpdateFunc)
                        "malaria-today"
                        Nothing
                    ]
                  , [ form.malariaToday ]
                  )
                , malariaTodayHelpedSection
                ]

        malariaWithinPastMonthSection =
            let
                malariaWithinPastMonthPositive =
                    Maybe.withDefault False form.malariaWithinPastMonth

                malariaWithinPastMonthHelpedSection =
                    if malariaWithinPastMonthPositive then
                        ( [ medicationHelpedQuestion
                          , viewBoolInput
                                language
                                form.malariaWithinPastMonthHelped
                                (SetTreatmentReviewBoolInput malariaWithinPastMonthHelpedUpdateFunc)
                                "malaria-within-past-month-helped derived"
                                Nothing
                          ]
                        , [ form.malariaWithinPastMonthHelped ]
                        )

                    else
                        ( [], [] )
            in
            concatInputsAndTasksSections
                [ ( [ viewQuestionLabel language Translate.MedicationForMalariaWithinPastMonthQuestion
                    , viewBoolInput
                        language
                        form.malariaWithinPastMonth
                        (SetTreatmentReviewBoolInput malariaWithinPastMonthUpdateFunc)
                        "malaria-within-past-month"
                        Nothing
                    ]
                  , [ form.malariaWithinPastMonth ]
                  )
                , malariaWithinPastMonthHelpedSection
                ]
    in
    concatInputsAndTasksSections
        [ feverPast6HoursSection
        , malariaTodaySection
        , malariaWithinPastMonthSection
        ]


nextStepsTasksCompletedFromTotal :
    NominalDate
    -> Bool
    -> Person
    -> Maybe AcuteIllnessDiagnosis
    -> AcuteIllnessMeasurements
    -> NextStepsData
    -> NextStepsTask
    -> ( Int, Int )
nextStepsTasksCompletedFromTotal currentDate isChw person diagnosis measurements data task =
    let
        ( _, tasks ) =
            case task of
                NextStepsMedicationDistribution ->
                    getMeasurementValueFunc measurements.medicationDistribution
                        |> medicationDistributionFormWithDefault data.medicationDistributionForm
                        |> medicationDistributionFormInputsAndTasks English currentDate person diagnosis

                NextStepsSendToHC ->
                    let
                        facility =
                            if isChw then
                                FacilityHealthCenter

                            else
                                FacilityHospital
                    in
                    getMeasurementValueFunc measurements.sendToHC
                        |> sendToHCFormWithDefault data.sendToHCForm
                        |> sendToFacilityInputsAndTasks English
                            facility
                            SetReferToHealthCenter
                            SetReasonForNonReferral
                            SetHandReferralForm
                            Nothing

                NextStepsHealthEducation ->
                    getMeasurementValueFunc measurements.healthEducation
                        |> healthEducationFormWithDefault data.healthEducationForm
                        |> healthEducationFormInputsAndTasks English diagnosis

                NextStepsSymptomsReliefGuidance ->
                    getMeasurementValueFunc measurements.healthEducation
                        |> healthEducationFormWithDefault data.healthEducationForm
                        |> symptomsReliefFormInputsAndTasks English

                NextStepsFollowUp ->
                    getMeasurementValueFunc measurements.followUp
                        |> followUpFormWithDefault data.followUpForm
                        |> followUpFormInputsAndTasks English isChw

                NextStepsContactTracing ->
                    if data.contactsTracingForm.finished then
                        ( [], [ Just True ] )

                    else
                        ( [], [ Nothing ] )
    in
    resolveTasksCompletedFromTotal tasks


viewHCRecommendation : Language -> HCRecommendation -> Html any
viewHCRecommendation language recommendation =
    let
        riskLevel =
            case recommendation of
                SendAmbulance ->
                    Translate.HighRiskCase

                HomeIsolation ->
                    Translate.HighRiskCase

                ComeToHealthCenter ->
                    Translate.LowRiskCase

                ChwMonitoring ->
                    Translate.LowRiskCase

                HCRecommendationNotApplicable ->
                    Translate.LowRiskCase
    in
    label []
        [ text <| translate language Translate.HealthCenterDetermined
        , span [ class "strong" ] [ text <| translate language riskLevel ]
        , text <| translate language Translate.AndSentence
        , span [ class "strong" ] [ text <| translate language <| Translate.HCRecommendation recommendation ]
        ]


medicationDistributionFormInputsAndTasks :
    Language
    -> NominalDate
    -> Person
    -> Maybe AcuteIllnessDiagnosis
    -> MedicationDistributionForm
    -> ( List (Html Msg), List (Maybe Bool) )
medicationDistributionFormInputsAndTasks language currentDate person diagnosis form =
    let
        ( instructions, ( inputs, tasks ) ) =
            let
                derivedQuestionInputsAndTasks medication reasonToSignFunc =
                    let
                        currentValue =
                            getCurrentReasonForMedicationNonAdministration reasonToSignFunc form
                    in
                    ( [ viewQuestionLabel language Translate.WhyNot
                      , viewCheckBoxSelectInput language
                            [ NonAdministrationLackOfStock, NonAdministrationKnownAllergy, NonAdministrationPatientUnableToAfford ]
                            [ NonAdministrationPatientDeclined, NonAdministrationOther ]
                            currentValue
                            (SetMedicationDistributionAdministrationNote currentValue medication)
                            Translate.AdministrationNote
                      ]
                    , [ maybeToBoolTask currentValue ]
                    )

                -- When answer for medication administartion is Yes, we clean the reason for not adminsetering the medication.
                updateNonAdministrationSigns medication reasonToSignFunc value form_ =
                    if value then
                        form_.nonAdministrationSigns
                            |> Maybe.andThen
                                (\nonAdministrationSigns ->
                                    getCurrentReasonForMedicationNonAdministration reasonToSignFunc form_
                                        |> Maybe.map
                                            (\reason ->
                                                Just <| EverySet.remove (nonAdministrationReasonToSign medication reason) nonAdministrationSigns
                                            )
                                        |> Maybe.withDefault (Just nonAdministrationSigns)
                                )

                    else
                        form_.nonAdministrationSigns

                amoxicillinAdministration =
                    resolveAmoxicillinDosage currentDate person
                        |> Maybe.map
                            (\( numberOfPills, pillMass, duration ) ->
                                let
                                    amoxicillinUpdateFunc value form_ =
                                        { form_ | amoxicillin = Just value, nonAdministrationSigns = updateNonAdministrationSigns Amoxicillin MedicationAmoxicillin value form_ }

                                    derivedQuestionSection =
                                        case form.amoxicillin of
                                            Just False ->
                                                derivedQuestionInputsAndTasks Amoxicillin MedicationAmoxicillin

                                            _ ->
                                                ( [], [] )

                                    administeredMedicationQuestion =
                                        if pillMass == "500" then
                                            viewQuestionLabel language Translate.AdministeredOneOfAboveMedicinesQuestion

                                        else
                                            viewAdministeredMedicationQuestion language (Translate.MedicationDistributionSign Amoxicillin)
                                in
                                ( div [ class "instructions respiratory-infection-uncomplicated" ] <|
                                    viewAmoxicillinAdministrationInstructions language numberOfPills pillMass duration Nothing
                                , concatInputsAndTasksSections
                                    [ ( [ administeredMedicationQuestion
                                        , viewBoolInput
                                            language
                                            form.amoxicillin
                                            (SetMedicationDistributionBoolInput amoxicillinUpdateFunc)
                                            "amoxicillin-medication"
                                            Nothing
                                        ]
                                      , [ form.amoxicillin ]
                                      )
                                    , derivedQuestionSection
                                    ]
                                )
                            )
                        |> Maybe.withDefault ( emptyNode, ( [], [] ) )
            in
            case diagnosis of
                Just DiagnosisMalariaUncomplicated ->
                    let
                        coartemUpdateFunc value form_ =
                            { form_ | coartem = Just value, nonAdministrationSigns = updateNonAdministrationSigns Coartem MedicationCoartem value form_ }

                        derivedQuestionSection =
                            case form.coartem of
                                Just False ->
                                    derivedQuestionInputsAndTasks Coartem MedicationCoartem

                                _ ->
                                    ( [], [] )
                    in
                    ( resolveCoartemDosage currentDate person
                        |> Maybe.map
                            (\dosage ->
                                div [ class "instructions malaria-uncomplicated" ]
                                    [ viewAdministeredMedicationLabel language Translate.Administer (Translate.MedicationDistributionSign Coartem) "icon-pills" Nothing
                                    , viewTabletsPrescription language dosage (Translate.ByMouthTwiceADayForXDays 3)
                                    ]
                            )
                        |> Maybe.withDefault emptyNode
                    , concatInputsAndTasksSections
                        [ ( [ viewAdministeredMedicationQuestion language (Translate.MedicationDistributionSign Coartem)
                            , viewBoolInput
                                language
                                form.coartem
                                (SetMedicationDistributionBoolInput coartemUpdateFunc)
                                "coartem-medication"
                                Nothing
                            ]
                          , [ form.coartem ]
                          )
                        , derivedQuestionSection
                        ]
                    )

                Just DiagnosisGastrointestinalInfectionUncomplicated ->
                    let
                        orsUpdateFunc value form_ =
                            { form_ | ors = Just value, nonAdministrationSigns = updateNonAdministrationSigns ORS MedicationORS value form_ }

                        zincUpdateFunc value form_ =
                            { form_ | zinc = Just value, nonAdministrationSigns = updateNonAdministrationSigns Zinc MedicationZinc value form_ }

                        orsDerivedQuestionSection =
                            case form.ors of
                                Just False ->
                                    derivedQuestionInputsAndTasks ORS MedicationORS

                                _ ->
                                    ( [], [] )

                        zincDerivedQuestionSection =
                            case form.zinc of
                                Just False ->
                                    derivedQuestionInputsAndTasks Zinc MedicationZinc

                                _ ->
                                    ( [], [] )
                    in
                    ( Maybe.map2
                        (\orsDosage zincDosage ->
                            div [ class "instructions gastrointestinal-uncomplicated" ]
                                [ viewAdministeredMedicationLabel language Translate.Administer (Translate.MedicationDistributionSign ORS) "icon-oral-solution" Nothing
                                , viewOralSolutionPrescription language orsDosage
                                , viewAdministeredMedicationLabel language Translate.Administer (Translate.MedicationDistributionSign Zinc) "icon-pills" Nothing
                                , viewTabletsPrescription language zincDosage (Translate.ByMouthDailyForXDays 10)
                                ]
                        )
                        (resolveORSDosage currentDate person)
                        (resolveZincDosage currentDate person)
                        |> Maybe.withDefault emptyNode
                    , concatInputsAndTasksSections
                        [ ( [ viewAdministeredMedicationQuestion language (Translate.MedicationDistributionSign ORS)
                            , viewBoolInput
                                language
                                form.ors
                                (SetMedicationDistributionBoolInput orsUpdateFunc)
                                "ors-medication"
                                Nothing
                            ]
                          , [ form.ors ]
                          )
                        , orsDerivedQuestionSection
                        , ( [ viewAdministeredMedicationQuestion language (Translate.MedicationDistributionSign Zinc)
                            , viewBoolInput
                                language
                                form.zinc
                                (SetMedicationDistributionBoolInput zincUpdateFunc)
                                "zinc-medication"
                                Nothing
                            ]
                          , [ form.zinc ]
                          )
                        , zincDerivedQuestionSection
                        ]
                    )

                Just DiagnosisSimpleColdAndCough ->
                    let
                        lemonJuiceOrHoneyUpdateFunc value form_ =
                            { form_ | lemonJuiceOrHoney = Just value }
                    in
                    ( div [ class "instructions simple-cough-and-cold" ]
                        [ viewAdministeredMedicationLabel language Translate.Administer (Translate.MedicationDistributionSign LemonJuiceOrHoney) "icon-pills" Nothing ]
                    , ( [ viewAdministeredMedicationQuestion language (Translate.MedicationDistributionSign LemonJuiceOrHoney)
                        , viewBoolInput
                            language
                            form.lemonJuiceOrHoney
                            (SetMedicationDistributionBoolInput lemonJuiceOrHoneyUpdateFunc)
                            "lemon-juice-or-honey-medication"
                            Nothing
                        ]
                      , [ form.lemonJuiceOrHoney ]
                      )
                    )

                Just DiagnosisRespiratoryInfectionUncomplicated ->
                    amoxicillinAdministration

                Just DiagnosisPneuminialCovid19 ->
                    amoxicillinAdministration

                _ ->
                    ( emptyNode, ( [], [] ) )
    in
    ( [ h2 [] [ text <| translate language Translate.ActionsToTake ++ ":" ]
      , instructions
      ]
        ++ inputs
    , tasks
    )


viewAmoxicillinAdministrationInstructions : Language -> String -> String -> TranslationId -> Maybe NominalDate -> List (Html any)
viewAmoxicillinAdministrationInstructions language numberOfPills pillMassInMg duration maybeDate =
    let
        ( medicationLabelSuffix, prescription ) =
            if numberOfPills == "0.5" then
                ( " (" ++ (translate language <| Translate.HalfOfDosage pillMassInMg) ++ ")"
                , div [ class "prescription" ]
                    [ text <| translate language Translate.SeeDosageScheduleByWeight ]
                )

            else
                ( " (" ++ pillMassInMg ++ ")"
                , viewTabletsPrescription language numberOfPills duration
                )

        alternateMedicineSection =
            if pillMassInMg == "500" then
                [ p [ class "or" ] [ text <| translate language Translate.Or ]
                , viewAdministeredMedicationCustomLabel
                    language
                    Translate.Administer
                    Translate.MedicationDoxycycline
                    ""
                    "icon-pills"
                    ":"
                    maybeDate
                , viewTabletsPrescription language "1" (Translate.ByMouthTwiceADayForXDays 5)
                ]

            else
                []
    in
    [ viewAdministeredMedicationCustomLabel
        language
        Translate.Administer
        (Translate.MedicationDistributionSign Amoxicillin)
        medicationLabelSuffix
        "icon-pills"
        ":"
        maybeDate
    , prescription
    ]
        ++ alternateMedicineSection


viewParacetamolAdministrationInstructions : Language -> Maybe NominalDate -> Bool -> List (Html any)
viewParacetamolAdministrationInstructions language maybeDate isAdult =
    let
        ( medicationLabelSuffix, prescription ) =
            if isAdult then
                ( " (1g)", Translate.ParacetamolPrescriptionForAdult )

            else
                ( " (15mg per kg)", Translate.SeeDosageScheduleByWeight )
    in
    [ viewAdministeredMedicationCustomLabel
        language
        Translate.Administer
        (Translate.MedicationDistributionSign Paracetamol)
        medicationLabelSuffix
        "icon-pills"
        ":"
        maybeDate
    , div [ class "prescription" ]
        [ text <| translate language prescription ]
    ]


viewAdministeredMedicationLabel : Language -> TranslationId -> TranslationId -> String -> Maybe NominalDate -> Html any
viewAdministeredMedicationLabel language administerTranslationId medicineTranslationId iconClass maybeDate =
    viewAdministeredMedicationCustomLabel language administerTranslationId medicineTranslationId "" iconClass "." maybeDate


viewTabletsPrescription : Language -> String -> TranslationId -> Html any
viewTabletsPrescription language dosage duration =
    div [ class "prescription" ]
        [ span [] [ text <| translate language (Translate.TabletSinglePlural dosage) ]
        , text " "
        , text <| translate language duration
        , text "."
        ]


viewOralSolutionPrescription : Language -> String -> Html any
viewOralSolutionPrescription language dosage =
    div [ class "prescription" ]
        [ span [] [ text <| translate language (Translate.Glass dosage) ]
        , text " "
        , text <| translate language Translate.AfterEachLiquidStool
        , text "."
        ]


healthEducationFormInputsAndTasks :
    Language
    -> Maybe AcuteIllnessDiagnosis
    -> HealthEducationForm
    -> ( List (Html Msg), List (Maybe Bool) )
healthEducationFormInputsAndTasks language maybeDiagnosis form =
    Maybe.map
        (\diagnosis ->
            let
                healthEducationSection =
                    let
                        providedHealthEducation =
                            Maybe.withDefault True form.educationForDiagnosis

                        reasonForNotProvidingHealthEducationSection =
                            if not providedHealthEducation then
                                let
                                    reasonForNotProvidingHealthEducationOptions =
                                        [ PatientNeedsEmergencyReferral
                                        , ReceivedEmergencyCase
                                        , LackOfAppropriateEducationUserGuide
                                        , PatientRefused
                                        ]
                                in
                                ( [ viewQuestionLabel language Translate.WhyNot
                                  , viewCheckBoxSelectInput language
                                        reasonForNotProvidingHealthEducationOptions
                                        []
                                        form.reasonForNotProvidingHealthEducation
                                        SetReasonForNotProvidingHealthEducation
                                        Translate.ReasonForNotProvidingHealthEducation
                                  ]
                                , [ maybeToBoolTask form.reasonForNotProvidingHealthEducation ]
                                )

                            else
                                ( [], [] )
                    in
                    concatInputsAndTasksSections
                        [ ( [ div [ class "label" ]
                                [ text <| translate language Translate.ProvidedPreventionEducationQuestion
                                , text " "
                                , text <| translate language <| Translate.AcuteIllnessDiagnosis diagnosis
                                , text "?"
                                , viewBoolInput
                                    language
                                    form.educationForDiagnosis
                                    SetProvidedEducationForDiagnosis
                                    "education-for-diagnosis"
                                    Nothing
                                ]
                            ]
                          , [ form.educationForDiagnosis ]
                          )
                        , reasonForNotProvidingHealthEducationSection
                        ]
            in
            concatInputsAndTasksSections
                [ ( [ h2 [] [ text <| translate language Translate.ActionsToTake ++ ":" ]
                    , div [ class "instructions" ]
                        [ viewHealthEducationLabel language
                            Translate.ProvideHealthEducation
                            (Translate.AcuteIllnessDiagnosis diagnosis)
                            "icon-open-book"
                            Nothing
                        ]
                    ]
                  , []
                  )
                , healthEducationSection
                ]
        )
        maybeDiagnosis
        |> Maybe.withDefault ( [], [] )


viewHealthEducationLabel : Language -> TranslationId -> TranslationId -> String -> Maybe NominalDate -> Html any
viewHealthEducationLabel language actionTranslationId diagnosisTranslationId iconClass maybeDate =
    let
        message =
            div [] <|
                [ text <| translate language actionTranslationId
                , text " "
                , span [] [ text <| translate language diagnosisTranslationId ]
                ]
                    ++ renderDatePart language maybeDate
                    ++ [ text "." ]
    in
    viewInstructionsLabel iconClass message


symptomsReliefFormInputsAndTasks :
    Language
    -> HealthEducationForm
    -> ( List (Html Msg), List (Maybe Bool) )
symptomsReliefFormInputsAndTasks language form =
    let
        viewSymptomRelief symptomsRelief =
            li [] [ text <| translate language <| Translate.SymptomRelief symptomsRelief ]

        symptomsReliefList =
            [ SymptomReliefParacetamol
            , SymptomReliefVitaminC
            , SymptomReliefPaidoterineSyrup
            , SymptomReliefCoughMixture
            ]
    in
    ( [ viewCustomLabel language Translate.AcuteIllnessLowRiskCaseHelper "." "instructions"
      , viewLabel language Translate.RecommendedSymptomRelief
      , ul [] <|
            List.map viewSymptomRelief symptomsReliefList
      , viewQuestionLabel language Translate.ProvidedSymtomReliefGuidanceQuestion
      , viewBoolInput
            language
            form.educationForDiagnosis
            SetProvidedEducationForDiagnosis
            "education-for-diagnosis"
            Nothing
      ]
    , [ form.educationForDiagnosis ]
    )


followUpFormInputsAndTasks : Language -> Bool -> FollowUpForm -> ( List (Html Msg), List (Maybe Bool) )
followUpFormInputsAndTasks language isChw form =
    let
        ( headerHelper, label ) =
            if isChw then
                ( [], Translate.FollowUpByChwLabel )

            else
                ( [ h2 [] [ text <| translate language Translate.ActionsToTake ++ ":" ]
                  , div [ class "instructions" ]
                        [ viewFollowUpLabel language Translate.AlertChwToFollowUp "icon-house"
                        ]
                  ]
                , Translate.FollowUpLabel
                )
    in
    ( headerHelper
        ++ [ viewLabel language label
           , viewCheckBoxSelectInput language
                [ OneDay, ThreeDays, OneWeek, TwoWeeks, FollowUpNotNeeded ]
                []
                form.option
                SetFollowUpOption
                Translate.FollowUpOption
           ]
    , [ maybeToBoolTask form.option ]
    )


viewFollowUpLabel : Language -> TranslationId -> String -> Html any
viewFollowUpLabel language actionTranslationId iconClass =
    let
        message =
            div [] [ text <| translate language actionTranslationId ++ "." ]
    in
    viewInstructionsLabel iconClass message


ongoingTreatmentTasksCompletedFromTotal : AcuteIllnessMeasurements -> OngoingTreatmentData -> OngoingTreatmentTask -> ( Int, Int )
ongoingTreatmentTasksCompletedFromTotal measurements data task =
    case task of
        OngoingTreatmentReview ->
            let
                ( _, tasks ) =
                    getMeasurementValueFunc measurements.treatmentOngoing
                        |> ongoingTreatmentReviewFormWithDefault data.treatmentReviewForm
                        |> treatmentReviewInputsAndTasks English
                            SetOngoingTreatmentReviewBoolInput
                            SetReasonForNotTaking
                            SetTotalMissedDoses
                            SetAdverseEvent
            in
            resolveTasksCompletedFromTotal tasks


dangerSignsTasksCompletedFromTotal : AcuteIllnessMeasurements -> DangerSignsData -> DangerSignsTask -> ( Int, Int )
dangerSignsTasksCompletedFromTotal measurements data task =
    case task of
        ReviewDangerSigns ->
            let
                ( _, tasks ) =
                    getMeasurementValueFunc measurements.dangerSigns
                        |> reviewDangerSignsFormWithDefault data.reviewDangerSignsForm
                        |> reviewDangerSignsFormInputsAndTasks English
            in
            resolveTasksCompletedFromTotal tasks


reviewDangerSignsFormInputsAndTasks : Language -> ReviewDangerSignsForm -> ( List (Html Msg), List (Maybe Bool) )
reviewDangerSignsFormInputsAndTasks language form =
    ( [ viewQuestionLabel language Translate.ConditionImprovingQuestion
      , viewBoolInput
            language
            form.conditionImproving
            SetConditionImproving
            "conditionImproving"
            Nothing
      , viewQuestionLabel language Translate.HaveAnyOfTheFollowingQuestion
      , viewCustomLabel language Translate.CheckAllThatApply "." "helper"
      , viewCheckBoxMultipleSelectInput language
            [ DangerSignUnableDrinkSuck
            , DangerSignVomiting
            , DangerSignConvulsions
            , DangerSignLethargyUnconsciousness
            , DangerSignRespiratoryDistress
            , DangerSignSpontaneousBleeding
            , DangerSignBloodyDiarrhea
            , DangerSignNewSkinRash
            , NoAcuteIllnessDangerSign
            ]
            []
            (form.symptoms |> Maybe.withDefault [])
            Nothing
            SetDangerSign
            Translate.AcuteIllnessDangerSign
      ]
    , [ form.conditionImproving, maybeToBoolTask form.symptoms ]
    )


taskNotCompleted : Bool -> Int
taskNotCompleted notCompleted =
    if notCompleted then
        0

    else
        1


symptomsGeneralFormWithDefault : SymptomsGeneralForm -> Maybe (Dict SymptomsGeneralSign Int) -> SymptomsGeneralForm
symptomsGeneralFormWithDefault form saved =
    if form.signsDirty then
        form

    else
        saved
            |> unwrap
                form
                (\value ->
                    if Dict.isEmpty form.signs then
                        SymptomsGeneralForm value False

                    else
                        form
                )


toSymptomsGeneralValueWithDefault : Maybe (Dict SymptomsGeneralSign Int) -> SymptomsGeneralForm -> Dict SymptomsGeneralSign Int
toSymptomsGeneralValueWithDefault saved form =
    symptomsGeneralFormWithDefault form saved
        |> .signs


symptomsRespiratoryFormWithDefault : SymptomsRespiratoryForm -> Maybe (Dict SymptomsRespiratorySign Int) -> SymptomsRespiratoryForm
symptomsRespiratoryFormWithDefault form saved =
    if form.signsDirty then
        form

    else
        saved
            |> unwrap
                form
                (\value ->
                    if Dict.isEmpty form.signs then
                        SymptomsRespiratoryForm value False

                    else
                        form
                )


toSymptomsRespiratoryValueWithDefault : Maybe (Dict SymptomsRespiratorySign Int) -> SymptomsRespiratoryForm -> Dict SymptomsRespiratorySign Int
toSymptomsRespiratoryValueWithDefault saved form =
    symptomsRespiratoryFormWithDefault form saved
        |> .signs


symptomsGIFormWithDefault : SymptomsGIForm -> Maybe SymptomsGIValue -> SymptomsGIForm
symptomsGIFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                let
                    signs =
                        if form.signsDirty then
                            form.signs

                        else if Dict.isEmpty form.signs then
                            value.signs

                        else
                            form.signs

                    intractableVomiting =
                        if form.intractableVomitingDirty then
                            form.intractableVomiting

                        else if isJust form.intractableVomiting then
                            form.intractableVomiting

                        else if Dict.member Vomiting value.signs then
                            Just (EverySet.member IntractableVomiting value.derivedSigns)

                        else
                            -- The saved record never asked the question, because it had no vomiting.
                            Nothing
                in
                { signs = signs
                , signsDirty = form.signsDirty
                , intractableVomiting = intractableVomiting
                , intractableVomitingDirty = form.intractableVomitingDirty
                }
            )


toSymptomsGIValueWithDefault : Maybe SymptomsGIValue -> SymptomsGIForm -> SymptomsGIValue
toSymptomsGIValueWithDefault saved form =
    let
        formWithDefault =
            symptomsGIFormWithDefault form saved

        derivedSigns =
            if Dict.member Vomiting formWithDefault.signs && formWithDefault.intractableVomiting == Just True then
                EverySet.singleton IntractableVomiting

            else
                EverySet.singleton NoSymptomsGIDerived
    in
    { signs = formWithDefault.signs
    , derivedSigns = derivedSigns
    }


acuteFindingsFormWithDefault : AcuteFindingsForm -> Maybe AcuteFindingsValue -> AcuteFindingsForm
acuteFindingsFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { signsGeneral = or form.signsGeneral (EverySet.toList value.signsGeneral |> Just)
                , signsRespiratory = or form.signsRespiratory (EverySet.toList value.signsRespiratory |> Just)
                }
            )


toAcuteFindingsValueWithDefault : Maybe AcuteFindingsValue -> AcuteFindingsForm -> Maybe AcuteFindingsValue
toAcuteFindingsValueWithDefault saved form =
    acuteFindingsFormWithDefault form saved
        |> toAcuteFindingsValue


toAcuteFindingsValue : AcuteFindingsForm -> Maybe AcuteFindingsValue
toAcuteFindingsValue form =
    let
        signsGeneralSet =
            form.signsGeneral
                |> Maybe.map (EverySet.fromList >> ifEverySetEmpty NoAcuteFindingsGeneralSigns)

        signsRespiratorySet =
            form.signsRespiratory
                |> Maybe.map (EverySet.fromList >> ifEverySetEmpty NoAcuteFindingsRespiratorySigns)
    in
    Maybe.map AcuteFindingsValue signsGeneralSet
        |> andMap signsRespiratorySet


fromMalariaTestingValue : Maybe RapidTestResult -> MalariaTestingForm
fromMalariaTestingValue saved =
    if saved == Just RapidTestPositiveAndPregnant then
        { rapidTestResult = Just RapidTestPositive
        , isPregnant = Just True
        }

    else
        { rapidTestResult = saved
        , isPregnant =
            -- Only a positive result asks about pregnancy; other results leave it unanswered.
            if saved == Just RapidTestPositive then
                Just False

            else
                Nothing
        }


malariaTestingFormWithDefault : MalariaTestingForm -> Maybe RapidTestResult -> MalariaTestingForm
malariaTestingFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\_ ->
                let
                    formWithDefault =
                        fromMalariaTestingValue saved
                in
                { rapidTestResult = or form.rapidTestResult formWithDefault.rapidTestResult
                , isPregnant = or form.isPregnant formWithDefault.isPregnant
                }
            )


toMalariaTestingValueWithDefault : Maybe RapidTestResult -> MalariaTestingForm -> Maybe RapidTestResult
toMalariaTestingValueWithDefault saved form =
    malariaTestingFormWithDefault form saved
        |> (\form_ ->
                if form_.rapidTestResult == Just RapidTestPositive && form_.isPregnant == Just True then
                    { form_ | rapidTestResult = Just RapidTestPositiveAndPregnant }

                else
                    form_
           )
        |> toMalariaTestingValue


toMalariaTestingValue : MalariaTestingForm -> Maybe RapidTestResult
toMalariaTestingValue form =
    form.rapidTestResult


treatmentReviewFormWithDefault : TreatmentReviewForm -> Maybe (EverySet TreatmentReviewSign) -> TreatmentReviewForm
treatmentReviewFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                let
                    -- "Did it help?" is asked only when the medication was taken, so any other answer leaves it unanswered.
                    takenAndHelped formTaken formHelped takenSign helpedSign =
                        let
                            savedTaken =
                                EverySet.member takenSign value

                            taken =
                                or formTaken (Just savedTaken)
                        in
                        if taken == Just True then
                            ( taken
                            , if savedTaken then
                                or formHelped (EverySet.member helpedSign value |> Just)

                              else
                                formHelped
                            )

                        else
                            ( taken, Nothing )

                    ( feverPast6Hours, feverPast6HoursHelped ) =
                        takenAndHelped form.feverPast6Hours form.feverPast6HoursHelped FeverPast6Hours FeverPast6HoursHelped

                    ( malariaToday, malariaTodayHelped ) =
                        takenAndHelped form.malariaToday form.malariaTodayHelped MalariaToday MalariaTodayHelped

                    ( malariaWithinPastMonth, malariaWithinPastMonthHelped ) =
                        takenAndHelped form.malariaWithinPastMonth form.malariaWithinPastMonthHelped MalariaWithinPastMonth MalariaWithinPastMonthHelped
                in
                { feverPast6Hours = feverPast6Hours
                , feverPast6HoursHelped = feverPast6HoursHelped
                , malariaToday = malariaToday
                , malariaTodayHelped = malariaTodayHelped
                , malariaWithinPastMonth = malariaWithinPastMonth
                , malariaWithinPastMonthHelped = malariaWithinPastMonthHelped
                }
            )


toTreatmentReviewValueWithDefault : Maybe (EverySet TreatmentReviewSign) -> TreatmentReviewForm -> Maybe (EverySet TreatmentReviewSign)
toTreatmentReviewValueWithDefault saved form =
    treatmentReviewFormWithDefault form saved
        |> toTreatmentReviewValue


toTreatmentReviewValue : TreatmentReviewForm -> Maybe (EverySet TreatmentReviewSign)
toTreatmentReviewValue form =
    [ Maybe.map (ifTrue FeverPast6Hours) form.feverPast6Hours
    , ifNullableTrue FeverPast6HoursHelped form.feverPast6HoursHelped
    , Maybe.map (ifTrue MalariaToday) form.malariaToday
    , ifNullableTrue MalariaTodayHelped form.malariaTodayHelped
    , Maybe.map (ifTrue MalariaWithinPastMonth) form.malariaWithinPastMonth
    , ifNullableTrue MalariaWithinPastMonthHelped form.malariaWithinPastMonthHelped
    ]
        |> Maybe.Extra.combine
        |> Maybe.map (List.foldl EverySet.union EverySet.empty >> ifEverySetEmpty NoTreatmentReviewSigns)


medicationDistributionFormWithDefault : MedicationDistributionForm -> Maybe MedicationDistributionValue -> MedicationDistributionForm
medicationDistributionFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { amoxicillin = or form.amoxicillin (savedMedicationAnswer Amoxicillin value)
                , coartem = or form.coartem (savedMedicationAnswer Coartem value)
                , ors = or form.ors (savedMedicationAnswer ORS value)
                , zinc = or form.zinc (savedMedicationAnswer Zinc value)
                , lemonJuiceOrHoney = or form.lemonJuiceOrHoney (savedMedicationAnswer LemonJuiceOrHoney value)
                , nonAdministrationSigns = Just <| nonAdministrationSignsWithDefault form value
                }
            )


{-| The reasons picked on the form, with the saved ones of the other medicines,
unless the form says that the medicine was given.
-}
nonAdministrationSignsWithDefault : MedicationDistributionForm -> MedicationDistributionValue -> EverySet MedicationNonAdministrationSign
nonAdministrationSignsWithDefault form value =
    let
        formSigns =
            Maybe.withDefault EverySet.empty form.nonAdministrationSigns

        formReasons =
            Measurement.Utils.resolveMedicationsNonAdministrationReasons { nonAdministrationSigns = formSigns }

        givenOnForm =
            List.filterMap
                (\( medication, answer ) ->
                    if answer == Just True then
                        Just medication

                    else
                        Nothing
                )
                [ ( Amoxicillin, form.amoxicillin )
                , ( Coartem, form.coartem )
                , ( ORS, form.ors )
                , ( Zinc, form.zinc )
                ]
    in
    Measurement.Utils.resolveMedicationsNonAdministrationReasons value
        |> Dict.filter (\medication _ -> not (Dict.member medication formReasons || List.member medication givenOnForm))
        |> Dict.toList
        |> List.map (\( medication, reason ) -> nonAdministrationReasonToSign medication reason)
        |> EverySet.fromList
        |> EverySet.union formSigns


{-| Nothing when the medicine was not asked about. No is stored as a reason, or,
for lemon juice or honey, which has none, as the "none" sign in both sets.
-}
savedMedicationAnswer : MedicationDistributionSign -> MedicationDistributionValue -> Maybe Bool
savedMedicationAnswer medication value =
    if EverySet.member medication value.distributionSigns then
        Just True

    else if
        if medication == LemonJuiceOrHoney then
            EverySet.member NoMedicationDistributionSigns value.distributionSigns
                && EverySet.member NoMedicationNonAdministrationSigns value.nonAdministrationSigns

        else
            Measurement.Utils.resolveMedicationsNonAdministrationReasons value
                |> Dict.member medication
    then
        Just False

    else
        Nothing


toMedicationDistributionValueWithDefault : Maybe MedicationDistributionValue -> MedicationDistributionForm -> Maybe MedicationDistributionValue
toMedicationDistributionValueWithDefault saved form =
    medicationDistributionFormWithDefault form saved
        |> toMedicationDistributionValue


toMedicationDistributionValue : MedicationDistributionForm -> Maybe MedicationDistributionValue
toMedicationDistributionValue form =
    let
        withNoneSign noneSign signs =
            if EverySet.isEmpty signs || form.lemonJuiceOrHoney == Just False then
                EverySet.insert noneSign signs

            else
                signs

        distributionSigns =
            [ ifNullableTrue Amoxicillin form.amoxicillin
            , ifNullableTrue Coartem form.coartem
            , ifNullableTrue ORS form.ors
            , ifNullableTrue Zinc form.zinc
            , ifNullableTrue LemonJuiceOrHoney form.lemonJuiceOrHoney
            ]
                |> Maybe.Extra.combine
                |> Maybe.map (List.foldl EverySet.union EverySet.empty >> withNoneSign NoMedicationDistributionSigns)

        nonAdministrationSigns =
            form.nonAdministrationSigns
                |> Maybe.withDefault EverySet.empty
                |> withNoneSign NoMedicationNonAdministrationSigns
                |> Just
    in
    Maybe.map MedicationDistributionValue distributionSigns
        |> andMap nonAdministrationSigns


resolveCoartemDosage : NominalDate -> Person -> Maybe String
resolveCoartemDosage currentDate person =
    ageInYears currentDate person
        |> Maybe.map
            (\years ->
                if years < 3 then
                    "1"

                else if years < 8 then
                    "2"

                else if years < 14 then
                    "3"

                else
                    "4"
            )


resolveORSDosage : NominalDate -> Person -> Maybe String
resolveORSDosage currentDate person =
    ageInYears currentDate person
        |> Maybe.map
            (\years ->
                if years < 2 then
                    "½"

                else
                    "1"
            )


resolveZincDosage : NominalDate -> Person -> Maybe String
resolveZincDosage currentDate person =
    ageInMonths currentDate person
        |> Maybe.map
            (\months ->
                if months < 6 then
                    "1"

                else
                    "2"
            )


resolveAmoxicillinDosage : NominalDate -> Person -> Maybe ( String, String, TranslationId )
resolveAmoxicillinDosage currentDate person =
    ageInMonths currentDate person
        |> Maybe.map
            (\months ->
                if months < 2 then
                    ( "0.5", "125", Translate.SeeDosageScheduleByWeight )

                else if months < 5 then
                    ( "1", "125", Translate.ByMouthTwiceADayForXDays 5 )

                else if months < 12 then
                    ( "2", "125", Translate.ByMouthTwiceADayForXDays 5 )

                else if months < round (2.5 * 12) then
                    ( "3", "125", Translate.ByMouthTwiceADayForXDays 5 )

                else if months < (15 * 12) then
                    ( "4", "125", Translate.ByMouthTwiceADayForXDays 5 )

                else
                    ( "1", "500", Translate.ByMouthThreeTimesADayForXDays 5 )
            )


reviewDangerSignsFormWithDefault : ReviewDangerSignsForm -> Maybe (EverySet AcuteIllnessDangerSign) -> ReviewDangerSignsForm
reviewDangerSignsFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { conditionImproving = or form.conditionImproving (EverySet.member DangerSignConditionNotImproving value |> not |> Just)
                , symptoms =
                    or form.symptoms
                        (EverySet.remove DangerSignConditionNotImproving value
                            |> ifEverySetEmpty NoAcuteIllnessDangerSign
                            |> EverySet.toList
                            |> Just
                        )
                }
            )


toReviewDangerSignsValueWithDefault : Maybe (EverySet AcuteIllnessDangerSign) -> ReviewDangerSignsForm -> Maybe (EverySet AcuteIllnessDangerSign)
toReviewDangerSignsValueWithDefault saved form =
    reviewDangerSignsFormWithDefault form saved
        |> toReviewDangerSignsValue


toReviewDangerSignsValue : ReviewDangerSignsForm -> Maybe (EverySet AcuteIllnessDangerSign)
toReviewDangerSignsValue form =
    Maybe.map2
        (\conditionImproving symptoms ->
            let
                conditionNotImprovingSet =
                    if conditionImproving then
                        EverySet.empty

                    else
                        EverySet.singleton DangerSignConditionNotImproving

                symptomsSet =
                    if List.member NoAcuteIllnessDangerSign symptoms && (not <| EverySet.isEmpty conditionNotImprovingSet) then
                        EverySet.empty

                    else
                        EverySet.fromList symptoms
            in
            EverySet.union conditionNotImprovingSet symptomsSet
        )
        form.conditionImproving
        form.symptoms


expectPhysicalExamTask : NominalDate -> Person -> Bool -> Bool -> PhysicalExamTask -> Bool
expectPhysicalExamTask currentDate person isChw isFirstEncounter task =
    case task of
        PhysicalExamVitals ->
            True

        PhysicalExamCoreExam ->
            not isChw

        -- We show Muac for children of 6 months to 5 years old.
        PhysicalExamMuac ->
            ageInMonths currentDate person
                |> Maybe.map (\ageMonths -> ageMonths > 5 && ageMonths < 60)
                |> Maybe.withDefault False

        -- We show Nutrition for children under age of 5.
        PhysicalExamNutrition ->
            isChildUnderAgeOf5 currentDate person

        -- We show Acute Finding only on first encounter
        PhysicalExamAcuteFindings ->
            isFirstEncounter


nutritionFormWithDefault : AcuteIllnessNutritionForm -> Maybe (EverySet ChildNutritionSign) -> AcuteIllnessNutritionForm
nutritionFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { signs = or form.signs (EverySet.toList value |> Just) }
            )


toNutritionValueWithDefault : Maybe (EverySet ChildNutritionSign) -> AcuteIllnessNutritionForm -> Maybe (EverySet ChildNutritionSign)
toNutritionValueWithDefault saved form =
    nutritionFormWithDefault form saved
        |> toNutritionValue


toNutritionValue : AcuteIllnessNutritionForm -> Maybe (EverySet ChildNutritionSign)
toNutritionValue form =
    Maybe.map (EverySet.fromList >> ifEverySetEmpty NormalChildNutrition) form.signs


coreExamFormWithDefault : AcuteIllnessCoreExamForm -> Maybe AcuteIllnessCoreExamValue -> AcuteIllnessCoreExamForm
coreExamFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { heart = or form.heart (value.heart |> EverySet.toList |> List.head)
                , lungs = or form.lungs (value.lungs |> EverySet.toList |> Just)
                }
            )


toCoreExamValueWithDefault : Maybe AcuteIllnessCoreExamValue -> AcuteIllnessCoreExamForm -> Maybe AcuteIllnessCoreExamValue
toCoreExamValueWithDefault saved form =
    coreExamFormWithDefault form saved
        |> toCoreExamValue


toCoreExamValue : AcuteIllnessCoreExamForm -> Maybe AcuteIllnessCoreExamValue
toCoreExamValue form =
    Maybe.map AcuteIllnessCoreExamValue (Maybe.map EverySet.singleton form.heart)
        |> andMap (Maybe.map EverySet.fromList form.lungs)


fromCovidTestingValue : Maybe CovidTestingValue -> CovidTestingForm
fromCovidTestingValue saved =
    Maybe.map
        (\value ->
            let
                testPerformed =
                    not (List.member value.result [ RapidTestUnableToRun, RapidTestUnableToRunAndPregnant ])
                        |> Just

                testPositive =
                    case value.result of
                        RapidTestPositive ->
                            Just True

                        RapidTestPositiveAndPregnant ->
                            Just True

                        RapidTestNegative ->
                            Just False

                        _ ->
                            Nothing

                -- Only these results ask about pregnancy; any other result leaves it unanswered.
                isPregnant =
                    case value.result of
                        RapidTestPositive ->
                            Just False

                        RapidTestPositiveAndPregnant ->
                            Just True

                        RapidTestUnableToRun ->
                            Just False

                        RapidTestUnableToRunAndPregnant ->
                            Just True

                        _ ->
                            Nothing
            in
            { testPerformed = testPerformed
            , testPositive = testPositive
            , isPregnant = isPregnant
            , administrationNote = value.administrationNote
            }
        )
        saved
        |> Maybe.withDefault emptyCovidTestingForm


covidTestingFormWithDefault : CovidTestingForm -> Maybe CovidTestingValue -> CovidTestingForm
covidTestingFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\_ ->
                let
                    formWithDefault =
                        fromCovidTestingValue saved

                    testPerformed =
                        or form.testPerformed formWithDefault.testPerformed

                    -- The other questions depend on this answer, so their saved answers hold only while it is unchanged.
                    followUp formAnswer savedAnswer =
                        if testPerformed == formWithDefault.testPerformed then
                            or formAnswer savedAnswer

                        else
                            formAnswer
                in
                { testPerformed = testPerformed
                , testPositive = followUp form.testPositive formWithDefault.testPositive
                , isPregnant = followUp form.isPregnant formWithDefault.isPregnant
                , administrationNote = followUp form.administrationNote formWithDefault.administrationNote
                }
            )


toCovidTestingValueWithDefault : Maybe CovidTestingValue -> CovidTestingForm -> Maybe CovidTestingValue
toCovidTestingValueWithDefault saved form =
    covidTestingFormWithDefault form saved
        |> toCovidTestingValue


toCovidTestingValue : CovidTestingForm -> Maybe CovidTestingValue
toCovidTestingValue form =
    let
        maybeResult =
            Maybe.andThen
                (\testPerformed ->
                    if testPerformed then
                        case ( form.testPositive, form.isPregnant ) of
                            ( Just True, Just True ) ->
                                Just RapidTestPositiveAndPregnant

                            ( Just True, _ ) ->
                                Just RapidTestPositive

                            ( Just False, _ ) ->
                                Just RapidTestNegative

                            _ ->
                                Nothing

                    else if form.isPregnant == Just True then
                        Just RapidTestUnableToRunAndPregnant

                    else
                        Just RapidTestUnableToRun
                )
                form.testPerformed
    in
    Maybe.map
        (\result -> CovidTestingValue result form.administrationNote)
        maybeResult


expectLaboratoryTask : NominalDate -> Bool -> AssembledData -> AILaboratoryTask -> Bool
expectLaboratoryTask currentDate isChw assembled task =
    case task of
        LaboratoryMalariaTesting ->
            let
                covidNotDiagnosed =
                    Maybe.map (Tuple.second >> covid19Diagnosed >> not)
                        assembled.diagnosis
                        |> -- No diagnosis, so we need to display the task.
                           Maybe.withDefault True
            in
            if assembled.initialEncounter then
                -- Fever is mandatory condition to show Malaria RDT task.
                feverRecorded assembled.measurements
                    && ((-- Show Malaria RDT if mandatory data collected, unless
                         -- we have a confirmed Covid case.
                         mandatoryActivitiesCompletedFirstEncounter currentDate assembled.person isChw assembled.measurements
                            && covidNotDiagnosed
                        )
                            || (-- Show Malaria RDT if Covid test was suggested,
                                -- but not performed.
                                covidRapidTestResult assembled.measurements
                                    |> Maybe.map (\result -> List.member result [ RapidTestUnableToRun, RapidTestUnableToRunAndPregnant ])
                                    |> Maybe.withDefault False
                               )
                       )

            else
                let
                    initialWithSubsequent =
                        if List.isEmpty assembled.previousSecondInitialWithSubsequent then
                            assembled.previousFirstInitialWithSubsequent

                        else
                            assembled.previousSecondInitialWithSubsequent
                in
                -- If patient was not diagnosed with Covid, and fever is recorded
                -- on current encounter, and patient did not test positive
                -- to Malaria during one of previous encounters,
                -- we want patient to take Malaria test.
                covidNotDiagnosed
                    && feverRecorded assembled.measurements
                    && (List.filter
                            (.measurements
                                >> .malariaTesting
                                >> getMeasurementValueFunc
                                >> Maybe.map rapidTestPositive
                                >> Maybe.withDefault False
                            )
                            initialWithSubsequent
                            |> List.isEmpty
                       )

        LaboratoryCovidTesting ->
            not isChw
                && covid19SuspectDiagnosed assembled.measurements


covid19Diagnosed : AcuteIllnessDiagnosis -> Bool
covid19Diagnosed diagnosis =
    List.member diagnosis [ DiagnosisSevereCovid19, DiagnosisPneuminialCovid19, DiagnosisLowRiskCovid19 ]


laboratoryTaskCompleted : NominalDate -> Bool -> AssembledData -> AILaboratoryTask -> Bool
laboratoryTaskCompleted currentDate isChw assembled task =
    let
        measurements =
            assembled.measurements

        taskExpected =
            expectLaboratoryTask currentDate isChw assembled
    in
    case task of
        LaboratoryMalariaTesting ->
            (not <| taskExpected LaboratoryMalariaTesting) || isJust measurements.malariaTesting

        LaboratoryCovidTesting ->
            (not <| taskExpected LaboratoryCovidTesting) || isJust measurements.covidTesting


laboratoryTasks : List AILaboratoryTask
laboratoryTasks =
    [ LaboratoryCovidTesting, LaboratoryMalariaTesting ]


resolveNextStep : NominalDate -> Bool -> AssembledData -> Maybe NextStepsTask
resolveNextStep currentDate isChw assembled =
    resolveNextStepsTasks currentDate isChw assembled
        |> List.head


resolveNextStepsTasks : NominalDate -> Bool -> AssembledData -> List NextStepsTask
resolveNextStepsTasks currentDate isChw assembled =
    if assembled.initialEncounter then
        -- The order is important. Do not change.
        [ NextStepsContactTracing, NextStepsMedicationDistribution, NextStepsSendToHC, NextStepsSymptomsReliefGuidance, NextStepsFollowUp ]
            |> List.filter (expectNextStepsTask currentDate isChw assembled)

    else if mandatoryActivitiesCompletedSubsequentVisit currentDate isChw assembled then
        -- The order is important. Do not change.
        [ NextStepsMedicationDistribution, NextStepsSendToHC, NextStepsHealthEducation, NextStepsFollowUp ]
            |> List.filter (expectNextStepsTask currentDate isChw assembled)

    else
        []


expectNextStepsTask : NominalDate -> Bool -> AssembledData -> NextStepsTask -> Bool
expectNextStepsTask currentDate isChw assembled task =
    let
        diagnosis =
            Maybe.map Tuple.second assembled.diagnosis
    in
    if assembled.initialEncounter then
        expectNextStepsTaskFirstEncounter currentDate isChw assembled.person diagnosis assembled.measurements task

    else
        expectNextStepsTaskSubsequentEncounter currentDate assembled.person diagnosis assembled.measurements task


expectNextStepsTaskFirstEncounter : NominalDate -> Bool -> Person -> Maybe AcuteIllnessDiagnosis -> AcuteIllnessMeasurements -> NextStepsTask -> Bool
expectNextStepsTaskFirstEncounter currentDate isChw person diagnosis measurements task =
    let
        ( ageMonths0To2, ageMonths0To6, ageMonths2To60 ) =
            ageInMonths currentDate person
                |> Maybe.map (\ageMonths -> ( ageMonths < 2, ageMonths < 6, ageMonths >= 2 && ageMonths < 60 ))
                |> Maybe.withDefault ( False, False, False )

        medicationPrescribed =
            (diagnosis == Just DiagnosisMalariaUncomplicated && not ageMonths0To6)
                || (diagnosis == Just DiagnosisGastrointestinalInfectionUncomplicated)
                || (diagnosis == Just DiagnosisSimpleColdAndCough && ageMonths2To60)
                || (diagnosis == Just DiagnosisRespiratoryInfectionUncomplicated && ageMonths2To60)
                || (diagnosis == Just DiagnosisPneuminialCovid19)
    in
    case task of
        NextStepsMedicationDistribution ->
            medicationPrescribed

        NextStepsSendToHC ->
            sendToHCByMalariaTesting ageMonths0To6 diagnosis
                || (diagnosis == Just DiagnosisGastrointestinalInfectionComplicated)
                || (diagnosis == Just DiagnosisSimpleColdAndCough && ageMonths0To2)
                || (diagnosis == Just DiagnosisRespiratoryInfectionUncomplicated && ageMonths0To2)
                || (diagnosis == Just DiagnosisRespiratoryInfectionComplicated)
                || (diagnosis == Just DiagnosisFeverOfUnknownOrigin)
                || (diagnosis == Just DiagnosisUndeterminedMoreEvaluationNeeded)
                || (diagnosis == Just DiagnosisSevereCovid19)
                -- Medication was perscribed, but it's out of stock, or patient is alergic,
                -- excluding case when medication is given for Covid19 (only when there's
                -- Covid with Pneumonia).
                || (medicationPrescribed
                        && sendToHCDueToMedicationNonAdministration diagnosis measurements
                        && (diagnosis /= Just DiagnosisPneuminialCovid19)
                   )
                || (isChw && diagnosis == Just DiagnosisTuberculosisSuspect)

        NextStepsHealthEducation ->
            False

        NextStepsContactTracing ->
            (diagnosis == Just DiagnosisSevereCovid19)
                || (diagnosis == Just DiagnosisPneuminialCovid19)
                || (diagnosis == Just DiagnosisLowRiskCovid19)

        NextStepsFollowUp ->
            if diagnosis == Just DiagnosisTuberculosisSuspect then
                -- This is only at initial encounter, as Tuberculosis Suspect
                -- diagnosis is not tracked (does not have and option for
                -- subsequent encounters).
                True

            else if List.member diagnosis [ Just DiagnosisSevereCovid19, Just DiagnosisFeverOfUnknownOrigin ] then
                -- In these cases patient is sent to hospital, and
                -- there's no need for CHW to follow up.
                False

            else
                -- Whenever any other next step exists.
                expectNextStepsTaskFirstEncounter currentDate isChw person diagnosis measurements NextStepsMedicationDistribution
                    || expectNextStepsTaskFirstEncounter currentDate isChw person diagnosis measurements NextStepsSendToHC

        NextStepsSymptomsReliefGuidance ->
            diagnosis == Just DiagnosisLowRiskCovid19


expectNextStepsTaskSubsequentEncounter : NominalDate -> Person -> Maybe AcuteIllnessDiagnosis -> AcuteIllnessMeasurements -> NextStepsTask -> Bool
expectNextStepsTaskSubsequentEncounter currentDate person diagnosis measurements task =
    let
        malariaDiagnosedAtCurrentEncounter =
            malariaRapidTestResult measurements == Just RapidTestPositive

        ageMonths0To6 =
            ageInMonths currentDate person
                |> Maybe.map (\ageMonths -> ageMonths < 6)
                |> Maybe.withDefault False
    in
    case task of
        NextStepsMedicationDistribution ->
            malariaDiagnosedAtCurrentEncounter
                && (not <| sendToHCByMalariaTesting ageMonths0To6 diagnosis)

        NextStepsSendToHC ->
            if malariaDiagnosedAtCurrentEncounter then
                sendToHCByMalariaTesting ageMonths0To6 diagnosis
                    || -- Medication was perscribed, but it's out of stock, or patient is alergic.
                       sendToHCDueToMedicationNonAdministration diagnosis measurements

            else
                noImprovementOnSubsequentVisit currentDate person measurements

        NextStepsHealthEducation ->
            not malariaDiagnosedAtCurrentEncounter

        NextStepsFollowUp ->
            -- Whenever we have a next step task that is other than NextStepsHealthEducation.
            -- When there's only NextStepsHealthEducation, illness will be resolved, therefore,
            -- there's no need for a follow up.
            expectNextStepsTaskSubsequentEncounter currentDate person diagnosis measurements NextStepsMedicationDistribution
                || expectNextStepsTaskSubsequentEncounter currentDate person diagnosis measurements NextStepsSendToHC

        _ ->
            False


nextStepsTaskCompleted : NominalDate -> Bool -> AssembledData -> NextStepsTask -> Bool
nextStepsTaskCompleted currentDate isChw assembled task =
    let
        measurements =
            assembled.measurements

        taskExpected =
            expectNextStepsTask currentDate isChw assembled
    in
    case task of
        NextStepsMedicationDistribution ->
            (not <| taskExpected NextStepsMedicationDistribution) || medicationDistributionAnswered currentDate assembled

        NextStepsSendToHC ->
            (not <| taskExpected NextStepsSendToHC) || isJust measurements.sendToHC

        NextStepsHealthEducation ->
            (not <| taskExpected NextStepsHealthEducation) || isJust measurements.healthEducation

        NextStepsFollowUp ->
            (not <| taskExpected NextStepsFollowUp) || isJust measurements.followUp

        NextStepsContactTracing ->
            (not <| taskExpected NextStepsContactTracing) || isJust measurements.contactsTracing

        NextStepsSymptomsReliefGuidance ->
            (not <| taskExpected NextStepsSymptomsReliefGuidance) || isJust measurements.healthEducation


{-| Whether the saved record answers for each medicine of the current diagnosis.
-}
medicationDistributionAnswered : NominalDate -> AssembledData -> Bool
medicationDistributionAnswered currentDate assembled =
    getMeasurementValueFunc assembled.measurements.medicationDistribution
        |> Maybe.map
            (\value ->
                medicationDistributionFormWithDefault emptyMedicationDistributionForm (Just value)
                    |> medicationDistributionFormInputsAndTasks English
                        currentDate
                        assembled.person
                        (Maybe.map Tuple.second assembled.diagnosis)
                    |> Tuple.second
                    |> List.all isJust
            )
        |> Maybe.withDefault False


{-| Send patient to health center if patient is alergic to any of prescribed medications,
or, if any of prescribed medications is out of stock.
-}
sendToHCDueToMedicationNonAdministration : Maybe AcuteIllnessDiagnosis -> AcuteIllnessMeasurements -> Bool
sendToHCDueToMedicationNonAdministration diagnosis measurements =
    getMeasurementValueFunc measurements.medicationDistribution
        |> Maybe.map (.nonAdministrationSigns >> medicationOutOfStockOrPatientAlergic diagnosis)
        |> Maybe.withDefault False


{-| Only the medicines of the diagnosis count, as the record can also hold
reasons for the medicines of an earlier diagnosis.
-}
medicationOutOfStockOrPatientAlergic : Maybe AcuteIllnessDiagnosis -> EverySet MedicationNonAdministrationSign -> Bool
medicationOutOfStockOrPatientAlergic diagnosis nonAdministrationSigns =
    let
        prescribed =
            case diagnosis of
                Just DiagnosisGastrointestinalInfectionUncomplicated ->
                    [ ORS, Zinc ]

                Just DiagnosisMalariaUncomplicated ->
                    [ Coartem ]

                Just DiagnosisPneuminialCovid19 ->
                    [ Amoxicillin ]

                Just DiagnosisRespiratoryInfectionUncomplicated ->
                    [ Amoxicillin ]

                _ ->
                    []
    in
    Measurement.Utils.resolveMedicationsNonAdministrationReasons { nonAdministrationSigns = nonAdministrationSigns }
        |> Dict.toList
        |> List.any
            (\( medication, reason ) ->
                List.member medication prescribed
                    && List.member reason [ NonAdministrationLackOfStock, NonAdministrationKnownAllergy ]
            )


resolveMedicationsNonAdministrationReasons : AcuteIllnessMeasurements -> Dict MedicationDistributionSign AdministrationNote
resolveMedicationsNonAdministrationReasons measurements =
    getMeasurementValueFunc measurements.medicationDistribution
        |> Maybe.map Measurement.Utils.resolveMedicationsNonAdministrationReasons
        |> Maybe.withDefault Dict.empty


sendToHCByMalariaTesting : Bool -> Maybe AcuteIllnessDiagnosis -> Bool
sendToHCByMalariaTesting ageMonths0To6 diagnosis =
    (diagnosis == Just DiagnosisMalariaUncomplicated && ageMonths0To6)
        || (diagnosis == Just DiagnosisMalariaComplicated)
        || (diagnosis == Just DiagnosisMalariaUncomplicatedAndPregnant)


noImprovementOnSubsequentVisit : NominalDate -> Person -> AcuteIllnessMeasurements -> Bool
noImprovementOnSubsequentVisit currentDate person measurements =
    noImprovementOnSubsequentVisitWithoutDangerSigns currentDate person measurements
        || dangerSignPresentOnSubsequentVisit measurements


noImprovementOnSubsequentVisitWithoutDangerSigns : NominalDate -> Person -> AcuteIllnessMeasurements -> Bool
noImprovementOnSubsequentVisitWithoutDangerSigns currentDate person measurements =
    (not <| dangerSignPresentOnSubsequentVisit measurements)
        && (conditionNotImprovingOnSubsequentVisit measurements
                || sendToHCOnSubsequentVisitByVitals currentDate person measurements
                || sendToHCOnSubsequentVisitByMuac measurements
                || sendToHCOnSubsequentVisitByNutrition measurements
           )


conditionNotImprovingOnSubsequentVisit : AcuteIllnessMeasurements -> Bool
conditionNotImprovingOnSubsequentVisit measurements =
    measurements.dangerSigns
        |> Maybe.map
            (Tuple.second
                >> .value
                >> EverySet.member DangerSignConditionNotImproving
            )
        |> Maybe.withDefault False


dangerSignPresentOnSubsequentVisit : AcuteIllnessMeasurements -> Bool
dangerSignPresentOnSubsequentVisit measurements =
    measurements.dangerSigns
        |> Maybe.map
            (Tuple.second
                >> .value
                >> (EverySet.toList
                        >> (\signs ->
                                List.any (\sign -> List.member sign signs)
                                    [ DangerSignUnableDrinkSuck
                                    , DangerSignVomiting
                                    , DangerSignConvulsions
                                    , DangerSignLethargyUnconsciousness
                                    , DangerSignRespiratoryDistress
                                    , DangerSignSpontaneousBleeding
                                    , DangerSignBloodyDiarrhea
                                    , DangerSignNewSkinRash
                                    ]
                           )
                   )
            )
        |> Maybe.withDefault False


sendToHCOnSubsequentVisitByVitals : NominalDate -> Person -> AcuteIllnessMeasurements -> Bool
sendToHCOnSubsequentVisitByVitals currentDate person measurements =
    feverRecorded measurements
        || respiratoryRateElevated currentDate person measurements


sendToHCOnSubsequentVisitByMuac : AcuteIllnessMeasurements -> Bool
sendToHCOnSubsequentVisitByMuac measurements =
    muacRedOnSubsequentVisit measurements


sendToHCOnSubsequentVisitByNutrition : AcuteIllnessMeasurements -> Bool
sendToHCOnSubsequentVisitByNutrition measurements =
    measurements.nutrition
        |> Maybe.map
            (Tuple.second
                >> .value
                >> (EverySet.toList
                        >> (\signs ->
                                -- Any of 4 signs requires sending patient to HC.
                                List.any (\sign -> List.member sign signs) [ AbdominalDistension, Apathy, Edema, PoorAppetite ]
                                    -- Existance of both signs togetehr requires sending patient to HC.
                                    || List.all (\sign -> List.member sign signs) [ BrittleHair, DrySkin ]
                           )
                   )
            )
        |> Maybe.withDefault False


muacRedOnSubsequentVisit : AcuteIllnessMeasurements -> Bool
muacRedOnSubsequentVisit measurements =
    measurements.muac
        |> Maybe.map
            (Tuple.second
                >> .value
                >> -- MUAC task is presented for children up until
                   -- age of 5 years.
                   muacIndicationForChild
                >> (==) ColorAlertRed
            )
        |> Maybe.withDefault False


{-| These are the activities that are mandatory for us to come up with diagnosis during first encounter.
Covid19 diagnosis is special, therefore, we assume here that Covid19 is negative.
-}
mandatoryActivitiesCompletedFirstEncounter : NominalDate -> Person -> Bool -> AcuteIllnessMeasurements -> Bool
mandatoryActivitiesCompletedFirstEncounter currentDate person isChw measurements =
    [ AcuteIllnessSymptoms, AcuteIllnessPhysicalExam ]
        |> List.all (mandatoryActivityCompletedFirstEncounter currentDate person isChw measurements)


mandatoryActivityCompletedFirstEncounter : NominalDate -> Person -> Bool -> AcuteIllnessMeasurements -> AcuteIllnessActivity -> Bool
mandatoryActivityCompletedFirstEncounter currentDate person isChw measurements activity =
    case activity of
        AcuteIllnessSymptoms ->
            isJust measurements.symptomsGeneral
                && isJust measurements.symptomsRespiratory
                && isJust measurements.symptomsGI

        AcuteIllnessPhysicalExam ->
            isJust measurements.vitals
                && isJust measurements.acuteFindings
                && ((not <| expectPhysicalExamTask currentDate person isChw True PhysicalExamMuac) || isJust measurements.muac)
                && ((not <| expectPhysicalExamTask currentDate person isChw True PhysicalExamNutrition) || isJust measurements.nutrition)
                && ((not <| expectPhysicalExamTask currentDate person isChw True PhysicalExamCoreExam) || isJust measurements.coreExam)

        _ ->
            False


{-| These are the activities that are mandatory for us to come up with next steps during subsequent encounter.
-}
mandatoryActivitiesCompletedSubsequentVisit : NominalDate -> Bool -> AssembledData -> Bool
mandatoryActivitiesCompletedSubsequentVisit currentDate isChw data =
    [ AcuteIllnessDangerSigns, AcuteIllnessPhysicalExam, AcuteIllnessOngoingTreatment, AcuteIllnessLaboratory ]
        |> List.all (mandatoryActivityCompletedSubsequentVisit currentDate isChw data)


mandatoryActivityCompletedSubsequentVisit : NominalDate -> Bool -> AssembledData -> AcuteIllnessActivity -> Bool
mandatoryActivityCompletedSubsequentVisit currentDate isChw data activity =
    let
        measurements =
            data.measurements
    in
    case activity of
        AcuteIllnessDangerSigns ->
            isJust measurements.dangerSigns

        AcuteIllnessPhysicalExam ->
            let
                person =
                    data.person
            in
            isJust measurements.vitals
                && ((not <| expectPhysicalExamTask currentDate person isChw False PhysicalExamMuac) || isJust measurements.muac)
                && ((not <| expectPhysicalExamTask currentDate person isChw False PhysicalExamNutrition) || isJust measurements.nutrition)
                && ((not <| expectPhysicalExamTask currentDate person isChw False PhysicalExamAcuteFindings) || isJust measurements.acuteFindings)
                && ((not <| expectPhysicalExamTask currentDate person isChw True PhysicalExamCoreExam) || isJust measurements.coreExam)

        AcuteIllnessOngoingTreatment ->
            (not <| expectActivity currentDate isChw data AcuteIllnessOngoingTreatment)
                || isJust measurements.treatmentOngoing

        AcuteIllnessLaboratory ->
            (not <| expectActivity currentDate isChw data AcuteIllnessLaboratory)
                || isJust measurements.malariaTesting

        _ ->
            False


{-| The diagnosis a subsequent encounter should store, when the one derived
from current measurements differs from the stored one - so correcting a
measurement corrects the diagnosis, including clearing it (via
`NoAcuteIllnessDiagnosis`) when the measurements no longer support any.
`Nothing` means the stored diagnosis already matches.
-}
subsequentEncounterDiagnosisUpdate : NominalDate -> EverySet SiteFeature -> Bool -> AssembledData -> Maybe AcuteIllnessDiagnosis
subsequentEncounterDiagnosisUpdate currentDate features isChw assembled =
    let
        diagnosisByCurrentEncounterMeasurements =
            resolveAcuteIllnessDiagnosis currentDate features isChw assembled
                |> Maybe.withDefault NoAcuteIllnessDiagnosis
    in
    if assembled.encounter.diagnosis /= diagnosisByCurrentEncounterMeasurements then
        Just diagnosisByCurrentEncounterMeasurements

    else
        Nothing


resolveAcuteIllnessDiagnosis : NominalDate -> EverySet SiteFeature -> Bool -> AssembledData -> Maybe AcuteIllnessDiagnosis
resolveAcuteIllnessDiagnosis currentDate features isChw assembled =
    if assembled.initialEncounter then
        -- First we check for Covid19.
        let
            covid19AcuteIllnessDiagnosis =
                covid19DiagnosisPath currentDate features assembled.person isChw assembled.measurements
        in
        if isJust covid19AcuteIllnessDiagnosis then
            covid19AcuteIllnessDiagnosis

        else
            nonCovid19DiagnosisPath currentDate features assembled.person isChw assembled.measurements

    else
        malariaRapidTestResult assembled.measurements
            |> Maybe.andThen
                (\testResult ->
                    case testResult of
                        RapidTestPositive ->
                            if dangerSignPresentOnSubsequentVisit assembled.measurements then
                                Just DiagnosisMalariaComplicated

                            else
                                Just DiagnosisMalariaUncomplicated

                        RapidTestPositiveAndPregnant ->
                            if dangerSignPresentOnSubsequentVisit assembled.measurements then
                                Just DiagnosisMalariaComplicated

                            else
                                Just DiagnosisMalariaUncomplicatedAndPregnant

                        _ ->
                            Nothing
                )


covid19SuspectDiagnosed : AcuteIllnessMeasurements -> Bool
covid19SuspectDiagnosed measurements =
    let
        generalSymptomsCount =
            let
                excludesGeneral =
                    SymptomGeneralFever :: symptomsGeneralDangerSigns
            in
            countGeneralSymptoms measurements excludesGeneral

        respiratorySymptomsCount =
            countRespiratorySymptoms measurements []

        feverOnRecord =
            feverRecorded measurements

        malariaRDTResult =
            malariaRapidTestResult measurements

        feverAndRdtNotPositive =
            feverOnRecord
                && isJust malariaRDTResult
                && (malariaRDTResult /= Just RapidTestPositive)
                && (malariaRDTResult /= Just RapidTestPositiveAndPregnant)
    in
    feverAndRdtNotPositive && (respiratorySymptomsCount > 0 || generalSymptomsCount > 1)


{-| A cough that lasts more than 2 weeks makes the patient a Tuberculosis
suspect, on sites where Tuberculosis Management is enabled.
-}
tuberculosisSuspectDiagnosed : EverySet SiteFeature -> AcuteIllnessMeasurements -> Bool
tuberculosisSuspectDiagnosed features measurements =
    tuberculosisManagementEnabled features && coughForMoreThan2Weeks measurements


{-| This may result in Covid diagnosis, or Malaria diagnosis,
if Covid RDT could not be perfrmed.
-}
covid19DiagnosisPath : NominalDate -> EverySet SiteFeature -> Person -> Bool -> AcuteIllnessMeasurements -> Maybe AcuteIllnessDiagnosis
covid19DiagnosisPath currentDate features person isChw measurements =
    if
        -- CHW may not diagnose COVID anymore.
        isChw
            || (not <| covid19SuspectDiagnosed measurements)
            || -- Tuberculosis suspect is diagnosed instead of COVID19,
               -- so we need to exit COVID19 path.
               tuberculosisSuspectDiagnosed features measurements
    then
        Nothing

    else
        covidRapidTestResult measurements
            |> Maybe.map
                (\rdtResult ->
                    let
                        positiveCovidDecisionMatrix =
                            -- Any other result is treated as if RDT was positive.
                            if mandatoryActivitiesCompletedFirstEncounter currentDate person isChw measurements then
                                if
                                    bloodPressureIndicatesSevereCovid19 measurements
                                        || respiratoryRateElevatedForCovid19 currentDate person measurements
                                        || lethargyAtSymptoms measurements
                                        || lethargicOrUnconsciousAtAcuteFindings measurements
                                        || acuteFindinsgRespiratoryDangerSignPresent measurements
                                then
                                    Just DiagnosisSevereCovid19

                                else if
                                    bloodPressureIndicatesCovid19WithPneumonia measurements
                                        || (countRespiratorySymptoms measurements [] > 0)
                                        || (countGeneralSymptoms measurements [] > 0)
                                        && cracklesAtCoreExam measurements
                                then
                                    Just DiagnosisPneuminialCovid19

                                else
                                    Just DiagnosisLowRiskCovid19

                            else
                                -- We don't have enough data to make a decision on COVID severity
                                -- diagnosis, so we report of suspected Covid case.
                                Just DiagnosisCovid19Suspect
                    in
                    case rdtResult of
                        RapidTestNegative ->
                            -- On negative result, we can state that this is not a Covid case.
                            Nothing

                        RapidTestIndeterminate ->
                            -- This is not an option at Covid RDT, so we can
                            -- rule it out.
                            Nothing

                        RapidTestPositiveAndPregnant ->
                            -- Covid with pregnancy always concidered as severe case.
                            Just DiagnosisSevereCovid19

                        RapidTestUnableToRun ->
                            -- Per requirements, if we have a suspected Covid case, but
                            -- can not perform Covid RDT, we treat the case as a positive for Covid.
                            -- However, when test can not be performed and fever is recorded,
                            -- we run Malaria RDT first, to rule out Malaria.
                            if feverRecorded measurements then
                                malariaRapidTestResult measurements
                                    |> Maybe.map
                                        (\result ->
                                            if rapidTestPositive result then
                                                malariaTypeForPositiveRDT measurements result

                                            else
                                                positiveCovidDecisionMatrix
                                        )
                                    |> Maybe.withDefault (Just DiagnosisCovid19Suspect)

                            else
                                positiveCovidDecisionMatrix

                        RapidTestUnableToRunAndPregnant ->
                            -- Per requirements, if we have a suspected Covid case, but
                            -- can not perform Covid RDT, we treat the case as a positive for Covid.
                            -- Confirmed Covid with pregnancy always concidered as severe case.
                            -- However, when test can not be performed and fever is recorded,
                            -- we run Malaria RDT first, to rule out Malaria.
                            if feverRecorded measurements then
                                malariaRapidTestResult measurements
                                    |> Maybe.map
                                        (\result ->
                                            if rapidTestPositive result then
                                                malariaTypeForPositiveRDT measurements result

                                            else
                                                Just DiagnosisSevereCovid19
                                        )
                                    |> Maybe.withDefault (Just DiagnosisCovid19Suspect)

                            else
                                Just DiagnosisSevereCovid19

                        RapidTestPositive ->
                            positiveCovidDecisionMatrix
                )
            -- RDT was not taken yet, so we report of suspected Covid case.
            |> Maybe.withDefault (Just DiagnosisCovid19Suspect)


rapidTestPositive : RapidTestResult -> Bool
rapidTestPositive result =
    List.member result [ RapidTestPositiveAndPregnant, RapidTestPositive ]


nonCovid19DiagnosisPath : NominalDate -> EverySet SiteFeature -> Person -> Bool -> AcuteIllnessMeasurements -> Maybe AcuteIllnessDiagnosis
nonCovid19DiagnosisPath currentDate features person isChw measurements =
    -- Verify that we have enough data to make a decision on diagnosis.
    if mandatoryActivitiesCompletedFirstEncounter currentDate person isChw measurements then
        if tuberculosisSuspectDiagnosed features measurements then
            Just DiagnosisTuberculosisSuspect

        else if feverRecorded measurements then
            resolveAcuteIllnessDiagnosisByMalariaRDT measurements

        else if respiratoryInfectionDangerSignsPresent measurements then
            Just DiagnosisRespiratoryInfectionComplicated

        else if gastrointestinalInfectionDangerSignsPresent False measurements then
            Just DiagnosisGastrointestinalInfectionComplicated

        else if respiratoryInfectionSymptomsPresent measurements then
            if respiratoryRateElevated currentDate person measurements then
                Just DiagnosisRespiratoryInfectionUncomplicated

            else
                Just DiagnosisSimpleColdAndCough

        else if nonBloodyDiarrheaAtSymptoms measurements then
            -- Non Bloody Diarrhea is the only GI symptom that is diagnosed as Uncomplicated, when fever is  not recorded.
            Just DiagnosisGastrointestinalInfectionUncomplicated

        else if mildGastrointestinalInfectionSymptomsPresent measurements then
            Just DiagnosisUndeterminedMoreEvaluationNeeded

        else
            Nothing

    else
        Nothing


resolveAcuteIllnessDiagnosisByMalariaRDT : AcuteIllnessMeasurements -> Maybe AcuteIllnessDiagnosis
resolveAcuteIllnessDiagnosisByMalariaRDT measurements =
    malariaRapidTestResult measurements
        |> Maybe.map
            (\result ->
                case malariaTypeForPositiveRDT measurements result of
                    Just dignosis ->
                        dignosis

                    Nothing ->
                        if respiratoryInfectionDangerSignsPresent measurements then
                            DiagnosisRespiratoryInfectionComplicated

                        else if gastrointestinalInfectionDangerSignsPresent True measurements then
                            -- Fever with Diarrhea is considered to be a complicated case.
                            DiagnosisGastrointestinalInfectionComplicated

                        else
                            DiagnosisFeverOfUnknownOrigin
            )


malariaTypeForPositiveRDT : AcuteIllnessMeasurements -> RapidTestResult -> Maybe AcuteIllnessDiagnosis
malariaTypeForPositiveRDT measurements result =
    case result of
        RapidTestPositive ->
            if malariaDangerSignsPresent measurements then
                Just DiagnosisMalariaComplicated

            else
                Just DiagnosisMalariaUncomplicated

        RapidTestPositiveAndPregnant ->
            if malariaDangerSignsPresent measurements then
                Just DiagnosisMalariaComplicated

            else
                Just DiagnosisMalariaUncomplicatedAndPregnant

        _ ->
            Nothing


countSymptoms : Maybe ( id, m ) -> (m -> Dict k v) -> List k -> Int
countSymptoms measurement getSymptomsListFunc exclusions =
    Maybe.map
        (Tuple.second
            >> getSymptomsListFunc
            >> Dict.keys
            >> List.filter (\sign -> List.member sign exclusions |> not)
            >> List.length
        )
        measurement
        |> Maybe.withDefault 0


countGeneralSymptoms : AcuteIllnessMeasurements -> List SymptomsGeneralSign -> Int
countGeneralSymptoms measurements exclusions =
    countSymptoms measurements.symptomsGeneral .value (NoSymptomsGeneral :: exclusions)


countRespiratorySymptoms : AcuteIllnessMeasurements -> List SymptomsRespiratorySign -> Int
countRespiratorySymptoms measurements exclusions =
    countSymptoms measurements.symptomsRespiratory .value (NoSymptomsRespiratory :: exclusions)


feverRecorded : AcuteIllnessMeasurements -> Bool
feverRecorded measurements =
    feverAtSymptoms measurements || isJust (feverAtPhysicalExam measurements)


feverAtSymptoms : AcuteIllnessMeasurements -> Bool
feverAtSymptoms measurements =
    getMeasurementValueFunc measurements.symptomsGeneral
        |> Maybe.map (symptomAppearsAtSymptomsDict SymptomGeneralFever)
        |> Maybe.withDefault False


feverAtPhysicalExam : AcuteIllnessMeasurements -> Maybe Float
feverAtPhysicalExam measurements =
    measurements.vitals
        |> Maybe.andThen
            (\measurement ->
                Tuple.second measurement
                    |> .value
                    |> .bodyTemperature
                    |> Maybe.andThen
                        (\bodyTemperature ->
                            if bodyTemperature >= 37.5 then
                                Just bodyTemperature

                            else
                                Nothing
                        )
            )


respiratoryRateElevated : NominalDate -> Person -> AcuteIllnessMeasurements -> Bool
respiratoryRateElevated currentDate person measurements =
    Maybe.andThen
        (\measurement ->
            let
                maybeAgeMonths =
                    ageInMonths currentDate person
            in
            Tuple.second measurement
                |> .value
                |> .respiratoryRate
                |> Maybe.map (respiratoryRateElevatedByAge maybeAgeMonths)
        )
        measurements.vitals
        |> Maybe.withDefault False


respiratoryRateElevatedForCovid19 : NominalDate -> Person -> AcuteIllnessMeasurements -> Bool
respiratoryRateElevatedForCovid19 currentDate person measurements =
    Maybe.andThen
        (\measurement ->
            let
                maybeAgeMonths =
                    ageInMonths currentDate person
            in
            Tuple.second measurement
                |> .value
                |> .respiratoryRate
                |> Maybe.map (respiratoryRateElevatedByAgeForCovid19 maybeAgeMonths)
        )
        measurements.vitals
        |> Maybe.withDefault False


respiratoryRateAbnormalForAge : Maybe Int -> Int -> Bool
respiratoryRateAbnormalForAge maybeAgeMonths rate =
    respiratoryRateElevatedByAge maybeAgeMonths rate
        || respiratoryRateRecessedByAge maybeAgeMonths rate


respiratoryRateElevatedByAge : Maybe Int -> Int -> Bool
respiratoryRateElevatedByAge maybeAgeMonths rate =
    maybeAgeMonths
        |> Maybe.map
            (\ageMonths ->
                if ageMonths < 12 then
                    rate >= 50

                else if ageMonths < 5 * 12 then
                    rate >= 40

                else
                    rate > 30
            )
        |> Maybe.withDefault False


respiratoryRateElevatedByAgeForCovid19 : Maybe Int -> Int -> Bool
respiratoryRateElevatedByAgeForCovid19 maybeAgeMonths rate =
    maybeAgeMonths
        |> Maybe.map
            (\ageMonths ->
                if ageMonths < 2 then
                    rate >= 60

                else if ageMonths < 12 then
                    rate >= 50

                else if ageMonths < 5 * 12 then
                    rate >= 40

                else
                    rate > 30
            )
        |> Maybe.withDefault False


respiratoryRateRecessedByAge : Maybe Int -> Int -> Bool
respiratoryRateRecessedByAge maybeAgeMonths rate =
    maybeAgeMonths
        |> Maybe.map
            (\ageMonths ->
                if ageMonths < 12 then
                    rate < 30

                else if ageMonths < (5 * 12) then
                    rate < 24

                else
                    rate < 18
            )
        |> Maybe.withDefault False


covidRapidTestResult : AcuteIllnessMeasurements -> Maybe RapidTestResult
covidRapidTestResult measurements =
    getMeasurementValueFunc measurements.covidTesting
        |> Maybe.map .result


malariaRapidTestResult : AcuteIllnessMeasurements -> Maybe RapidTestResult
malariaRapidTestResult measurements =
    getMeasurementValueFunc measurements.malariaTesting


malariaDangerSignsPresent : AcuteIllnessMeasurements -> Bool
malariaDangerSignsPresent measurements =
    Maybe.map3
        (\symptomsGeneral symptomsGI acuteFindings ->
            let
                symptomsGeneralDict =
                    Tuple.second symptomsGeneral |> .value

                symptomsGIDict =
                    Tuple.second symptomsGI |> .value |> .signs

                symptomsGISet =
                    Tuple.second symptomsGI |> .value |> .derivedSigns

                acuteFindingsValue =
                    Tuple.second acuteFindings |> .value

                lethargy =
                    symptomAppearsAtSymptomsDict Lethargy symptomsGeneralDict
                        || EverySet.member LethargicOrUnconscious acuteFindingsValue.signsGeneral

                poorSuck =
                    symptomAppearsAtSymptomsDict PoorSuck symptomsGeneralDict
                        || EverySet.member AcuteFindingsPoorSuck acuteFindingsValue.signsGeneral

                unableToDrink =
                    symptomAppearsAtSymptomsDict UnableToDrink symptomsGeneralDict

                unableToEat =
                    symptomAppearsAtSymptomsDict UnableToEat symptomsGeneralDict

                severeWeakness =
                    symptomAppearsAtSymptomsDict SevereWeakness symptomsGeneralDict

                cokeColoredUrine =
                    symptomAppearsAtSymptomsDict CokeColoredUrine symptomsGeneralDict

                convulsions =
                    symptomAppearsAtSymptomsDict SymptomsGeneralConvulsions symptomsGeneralDict

                spontaneousBleeding =
                    symptomAppearsAtSymptomsDict SpontaneousBleeding symptomsGeneralDict

                unconsciousness =
                    EverySet.member LethargicOrUnconscious acuteFindingsValue.signsGeneral

                jaundice =
                    EverySet.member Jaundice acuteFindingsValue.signsGeneral

                stridor =
                    EverySet.member Stridor acuteFindingsValue.signsRespiratory

                nasalFlaring =
                    EverySet.member NasalFlaring acuteFindingsValue.signsRespiratory

                severeWheezing =
                    EverySet.member SevereWheezing acuteFindingsValue.signsRespiratory

                subCostalRetractions =
                    EverySet.member SubCostalRetractions acuteFindingsValue.signsRespiratory

                vomiting =
                    symptomAppearsAtSymptomsDict Vomiting symptomsGIDict

                intractableVomiting =
                    vomiting && EverySet.member IntractableVomiting symptomsGISet

                increasedThirst =
                    symptomAppearsAtSymptomsDict IncreasedThirst symptomsGeneralDict

                dryMouth =
                    symptomAppearsAtSymptomsDict DryMouth symptomsGeneralDict

                severeDehydration =
                    intractableVomiting && increasedThirst && dryMouth
            in
            lethargy
                || poorSuck
                || unableToDrink
                || unableToEat
                || severeWeakness
                || cokeColoredUrine
                || convulsions
                || spontaneousBleeding
                || unconsciousness
                || jaundice
                || stridor
                || nasalFlaring
                || severeWheezing
                || subCostalRetractions
                || vomiting
                || severeDehydration
        )
        measurements.symptomsGeneral
        measurements.symptomsGI
        measurements.acuteFindings
        |> Maybe.withDefault False


respiratoryInfectionSymptomsPresent : AcuteIllnessMeasurements -> Bool
respiratoryInfectionSymptomsPresent measurements =
    countRespiratorySymptoms measurements [ LossOfSmell, ShortnessOfBreath, StabbingChestPain ] > 0


respiratoryInfectionDangerSignsPresent : AcuteIllnessMeasurements -> Bool
respiratoryInfectionDangerSignsPresent measurements =
    Maybe.map2
        (\symptomsRespiratory acuteFindings ->
            let
                symptomsRespiratoryDict =
                    Tuple.second symptomsRespiratory |> .value

                acuteFindingsValue =
                    Tuple.second acuteFindings |> .value

                stridor =
                    EverySet.member Stridor acuteFindingsValue.signsRespiratory

                nasalFlaring =
                    EverySet.member NasalFlaring acuteFindingsValue.signsRespiratory

                severeWheezing =
                    EverySet.member SevereWheezing acuteFindingsValue.signsRespiratory

                subCostalRetractions =
                    EverySet.member SubCostalRetractions acuteFindingsValue.signsRespiratory

                stabbingChestPain =
                    symptomAppearsAtSymptomsDict StabbingChestPain symptomsRespiratoryDict

                shortnessOfBreath =
                    symptomAppearsAtSymptomsDict ShortnessOfBreath symptomsRespiratoryDict
            in
            stridor
                || nasalFlaring
                || severeWheezing
                || subCostalRetractions
                || stabbingChestPain
                || shortnessOfBreath
        )
        measurements.symptomsRespiratory
        measurements.acuteFindings
        |> Maybe.withDefault False


coughForMoreThan2Weeks : AcuteIllnessMeasurements -> Bool
coughForMoreThan2Weeks =
    .symptomsRespiratory
        >> getMeasurementValueFunc
        >> Maybe.andThen
            (Dict.get Cough
                >> Maybe.map
                    -- For more than 2 weeks, value is set to
                    -- max duration of a symptom.
                    ((==) symptomMaxDuration)
            )
        >> Maybe.withDefault False


gastrointestinalInfectionDangerSignsPresent : Bool -> AcuteIllnessMeasurements -> Bool
gastrointestinalInfectionDangerSignsPresent fever measurements =
    Maybe.map
        (\symptomsGI ->
            let
                symptomsGIDict =
                    Tuple.second symptomsGI |> .value |> .signs

                bloodyDiarrhea =
                    symptomAppearsAtSymptomsDict BloodyDiarrhea symptomsGIDict

                nonBloodyDiarrhea =
                    symptomAppearsAtSymptomsDict NonBloodyDiarrhea symptomsGIDict
            in
            if fever then
                bloodyDiarrhea || nonBloodyDiarrhea

            else
                let
                    symptomsGISet =
                        Tuple.second symptomsGI |> .value |> .derivedSigns

                    intractableVomiting =
                        symptomAppearsAtSymptomsDict Vomiting symptomsGIDict
                            && EverySet.member IntractableVomiting symptomsGISet
                in
                bloodyDiarrhea || (nonBloodyDiarrhea && intractableVomiting)
        )
        measurements.symptomsGI
        |> Maybe.withDefault False


mildGastrointestinalInfectionSymptomsPresent : AcuteIllnessMeasurements -> Bool
mildGastrointestinalInfectionSymptomsPresent measurements =
    Maybe.map
        (\symptomsGI ->
            let
                symptomsGIDict =
                    Tuple.second symptomsGI |> .value |> .signs
            in
            symptomAppearsAtSymptomsDict SymptomGIAbdominalPain symptomsGIDict
                || symptomAppearsAtSymptomsDict Nausea symptomsGIDict
                || symptomAppearsAtSymptomsDict Vomiting symptomsGIDict
        )
        measurements.symptomsGI
        |> Maybe.withDefault False


nonBloodyDiarrheaAtSymptoms : AcuteIllnessMeasurements -> Bool
nonBloodyDiarrheaAtSymptoms measurements =
    getMeasurementValueFunc measurements.symptomsGI
        |> Maybe.map (.signs >> symptomAppearsAtSymptomsDict NonBloodyDiarrhea)
        |> Maybe.withDefault False


vomitingAtSymptoms : AcuteIllnessMeasurements -> Bool
vomitingAtSymptoms measurements =
    getMeasurementValueFunc measurements.symptomsGI
        |> Maybe.map (.signs >> symptomAppearsAtSymptomsDict Vomiting)
        |> Maybe.withDefault False


bloodPressureIndicatesSevereCovid19 : AcuteIllnessMeasurements -> Bool
bloodPressureIndicatesSevereCovid19 measurements =
    getMeasurementValueFunc measurements.vitals
        |> Maybe.andThen
            (\value ->
                Maybe.map2
                    (\sys dia ->
                        sys < 90 || dia < 60
                    )
                    value.sys
                    value.dia
            )
        |> Maybe.withDefault False


bloodPressureIndicatesCovid19WithPneumonia : AcuteIllnessMeasurements -> Bool
bloodPressureIndicatesCovid19WithPneumonia measurements =
    getMeasurementValueFunc measurements.vitals
        |> Maybe.andThen
            (\value ->
                Maybe.map (\sys -> sys <= 100) value.sys
            )
        |> Maybe.withDefault False


lethargyAtSymptoms : AcuteIllnessMeasurements -> Bool
lethargyAtSymptoms measurements =
    getMeasurementValueFunc measurements.symptomsGeneral
        |> Maybe.map (symptomAppearsAtSymptomsDict Lethargy)
        |> Maybe.withDefault False


lethargicOrUnconsciousAtAcuteFindings : AcuteIllnessMeasurements -> Bool
lethargicOrUnconsciousAtAcuteFindings measurements =
    getMeasurementValueFunc measurements.acuteFindings
        |> Maybe.map (.signsGeneral >> EverySet.member LethargicOrUnconscious)
        |> Maybe.withDefault False


cracklesAtCoreExam : AcuteIllnessMeasurements -> Bool
cracklesAtCoreExam measurements =
    getMeasurementValueFunc measurements.coreExam
        |> Maybe.map (.lungs >> EverySet.member Crackles)
        |> Maybe.withDefault False


acuteFindinsgRespiratoryDangerSignPresent : AcuteIllnessMeasurements -> Bool
acuteFindinsgRespiratoryDangerSignPresent measurements =
    getMeasurementValueFunc measurements.acuteFindings
        |> Maybe.map
            (.signsRespiratory
                >> EverySet.toList
                >> List.filter ((/=) NoAcuteFindingsRespiratorySigns)
                >> List.isEmpty
                >> not
            )
        |> Maybe.withDefault False


contactsTracingFormWithDefault : ContactsTracingForm -> Maybe (List ContactTraceItem) -> ContactsTracingForm
contactsTracingFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\_ ->
                { state = form.state
                , contacts = or form.contacts (generateContactsFromTraceItems saved)
                , finished = form.finished
                }
            )


generateContactsFromTraceItems : Maybe (List ContactTraceItem) -> Maybe (Dict PersonId ContactTraceItem)
generateContactsFromTraceItems items =
    Maybe.map
        (List.map (\item -> ( item.personId, item ))
            >> Dict.fromList
        )
        items


toContactsTracingValueWithDefault : Maybe (List ContactTraceItem) -> ContactsTracingForm -> Maybe (List ContactTraceItem)
toContactsTracingValueWithDefault saved form =
    contactsTracingFormWithDefault form saved
        |> toContactsTracingValue


toContactsTracingValue : ContactsTracingForm -> Maybe (List ContactTraceItem)
toContactsTracingValue form =
    Maybe.map Dict.values form.contacts


followUpFormWithDefault : FollowUpForm -> Maybe AcuteIllnessFollowUpValue -> FollowUpForm
followUpFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { option = or form.option (EverySet.toList value.options |> List.head)
                , diagnosis = or form.diagnosis value.diagnosis
                , resolutionDate = or form.resolutionDate value.resolutionDate
                }
            )


toFollowUpValueWithDefault : Maybe AcuteIllnessFollowUpValue -> FollowUpForm -> Maybe AcuteIllnessFollowUpValue
toFollowUpValueWithDefault saved form =
    followUpFormWithDefault form saved
        |> toFollowUpValue


toFollowUpValue : FollowUpForm -> Maybe AcuteIllnessFollowUpValue
toFollowUpValue form =
    Maybe.map
        (\options ->
            AcuteIllnessFollowUpValue options form.resolutionDate form.diagnosis
        )
        (Maybe.map (List.singleton >> EverySet.fromList) form.option)



-- HELPER FUNCTIONS


symptomAppearsAtSymptomsDict : a -> Dict a Int -> Bool
symptomAppearsAtSymptomsDict symptom dict =
    Dict.get symptom dict
        |> Maybe.map (\value -> value > 0)
        |> Maybe.withDefault False


resolvePreviousValue : AssembledData -> (AcuteIllnessMeasurements -> Maybe ( id, AcuteIllnessMeasurement a )) -> (a -> b) -> Maybe b
resolvePreviousValue assembled measurementFunc valueFunc =
    assembled.previousEncountersData
        |> List.filterMap
            (.measurements
                >> measurementFunc
                >> Maybe.map (Tuple.second >> .value >> valueFunc)
            )
        |> List.reverse
        |> List.head


resolvePreviousMaybeValue : AssembledData -> (AcuteIllnessMeasurements -> Maybe ( id, AcuteIllnessMeasurement a )) -> (a -> Maybe b) -> Maybe b
resolvePreviousMaybeValue assembled measurementFunc valueFunc =
    assembled.previousEncountersData
        |> List.filterMap
            (.measurements
                >> measurementFunc
                >> Maybe.andThen (Tuple.second >> .value >> valueFunc)
            )
        |> List.reverse
        |> List.head


symptomMaxDuration : Int
symptomMaxDuration =
    14


coughLessThan2WeeksConstant : Int
coughLessThan2WeeksConstant =
    7
