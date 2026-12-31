module Pages.WellChild.Activity.Utils exposing (activityCompleted, albendazoleAdministrationFormConfig, dangerSignsTasksCompletedFromTotal, earlierVisitsAfterRemoval, earlierVisitsRecords, earlierVisitsToSave, ecdSigns6To12MonthsMajors, ecdSignsFrom13Weeks, ecdSignsFrom5Weeks, expectActivity, expectEarlierVisits, expectImmunisationTask, expectMedicationByAge, expectMedicationTask, expectNextStepsTask, expectedECDSignsOnMilestone, firstStandardPediatricVisitDate, generateASAPImmunisationDate, generateCompletedECDSigns, generateNextDateForImmunisationVisit, generateNextVisitDates, generateNutritionAssessment, generateRemianingECDSignsAfterCurrentEncounter, generateRemianingECDSignsBeforeCurrentEncounter, generateVitalsFormConfig, getFormByVaccineTypeFunc, getMeasurementByVaccineTypeFunc, headCircumferenceFormAndTasks, headCircumferenceFormWithDefault, headCircumferenceOutOfRange, immunisationTasks, immunisationTasksCompletedFromTotal, mandatoryDangerSignsTasksCompleted, mandatoryNutritionAssessmentTasksCompleted, mebendezoleAdministrationFormConfig, medicationTasksCompletedFromTotal, nextStepsTasks, nextStepsTasksCompletedFromTotal, nextVisitFormWithDefault, nutritionAssessmentRewrites, nutritionAssessmentTaskCompleted, nutritionAssessmentTasksCompletedFromTotal, nutritionAssessmentTasksOnDisplay, otherEarlierVisitsDates, pregnancySummaryFormWithDefault, pregnancySummaryMeasurementsOutOfRange, refreshNextVisitValue, resolveFirstEncounterDateAfterMilestone, resolveHeightLabel, resolveNextDateForECDVisit, resolveNextDateForImmunisationVisit, resolveNextDateForMedicationVisitUnderSixMonths, resolvePreviousMaybeValue, symptomsReviewFormInputsAndTasks, symptomsReviewFormWithDefault, toHeadCircumferenceValueWithDefault, toNextVisitValueWithDefault, toPregnancySummaryValueWithDefault, toSymptomsReviewValueWithDefault, toWellChildECDValueWithDefault, updateVaccinationFormByVaccineType, vaccinationFormDynamicContentAndTasks, validateEarlierVisit, vitaminAAdministrationFormConfig, wellChildECDFormWithDefault, wellChildEncountersLoaded)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (WellChildEarlierVisitsId, WellChildFollowUpId, WellChildNutritionId)
import Backend.Measurement.Model exposing (..)
import Backend.Measurement.Utils
    exposing
        ( expectNCDAActivity
        , getMeasurementValueFunc
        , headCircumferenceIndication
        , headCircumferenceValueFunc
        , weightValueFunc
        )
import Backend.Model exposing (ModelIndexedDb)
import Backend.NutritionEncounter.Utils
import Backend.Person.Model exposing (Person)
import Backend.Person.Utils exposing (ageInMonthsReached, personAgeInMonthsReached)
import Backend.Utils exposing (healthyStartEnabled, resolveIndividualParticipantWithDuplicates)
import Backend.WellChildActivity.Model exposing (WellChildActivity(..))
import Backend.WellChildEncounter.Model exposing (WellChildEncounterType(..))
import Date exposing (Unit(..))
import EverySet exposing (EverySet)
import Gizra.Html exposing (showMaybe)
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import List.Extra
import Maybe.Extra exposing (andMap, isJust, isNothing, or, unwrap)
import Measurement.Model exposing (HeightLabel(..), ImmunisationTask(..), InvokationModule(..), MedicationAdministrationFormConfig, RangedMeasurement(..), VitalsFormConfig, VitalsFormMode(..))
import Measurement.Utils exposing (behindOnVaccinationsByHistory, contributingFactorsFormWithDefault, expectVaccineDoseForPerson, generateFutureVaccinationsData, getAllDosesForVaccine, getIntervalForVaccine, getPreviousMeasurements, healthEducationFormWithDefault, heightFormWithDefault, immunisationTaskToVaccineType, initialOpvAdministeredOnVaccinationForm, initialVaccinationDateByBirthDate, isBehindOnVaccinationsByProgress, measurementOutOfRange, medicationAdministrationFormInputsAndTasks, medicationAdministrationFormWithDefault, muacFormWithDefault, nextVaccinationDataForVaccine, nutritionFollowUpFormWithDefault, nutritionFormWithDefault, outOfRange, sendToHCFormWithDefault, vaccinationFormWithDefault, vaccineDoseToComparable, vitalsFormWithDefault, weightFormWithDefault)
import Measurement.View
    exposing
        ( contributingFactorsFormInputsAndTasks
        , followUpFormInputsAndTasks
        , healthEducationFormInputsAndTasks
        , heightFormAndTasks
        , nutritionFormInputsAndTasks
        , referToProgramFormInputsAndTasks
        , sendToFacilityInputsAndTasks
        , viewColorAlertIndication
        , vitalsFormInputsAndTasks
        , weightFormAndTasks
        )
import Pages.Utils
    exposing
        ( ifEverySetEmpty
        , ifNullableTrue
        , ifTrue
        , maybeToBoolTask
        , maybeValueConsideringIsDirtyField
        , resolveTasksCompletedFromTotal
        , taskAnyCompleted
        , valueConsideringIsDirtyField
        , viewCheckBoxMultipleSelectInput
        , viewCustomLabel
        , viewLabel
        , viewMeasurementInput
        , viewPreviousMeasurement
        , viewQuestionLabel
        )
import Pages.WellChild.Activity.Model exposing (DangerSignsData, EarlierVisitForm, HeadCircumferenceForm, ImmunisationData, MedicationData, Msg(..), NextStepsData, NextVisitForm, NutritionAssessmentData, PregnancySummaryForm, SymptomsReviewForm, WellChildECDForm, WellChildVaccinationForm, medicationTasks)
import Pages.WellChild.Activity.Types exposing (DangerSignsTask(..), EarlierVisitError(..), MedicationTask(..), NextStepsTask(..), NutritionAssessmentTask(..))
import Pages.WellChild.Encounter.Model exposing (AssembledData)
import RemoteData
import SyncManager.Model exposing (Site(..), SiteFeature)
import Translate exposing (translate)
import Translate.Model exposing (Language(..))
import Utils.NominalDate exposing (sortByDate)
import ZScore.Model
import ZScore.Utils exposing (viewZScore)


generateNutritionAssessment : NominalDate -> ZScore.Model.Model -> ModelIndexedDb -> AssembledData -> List NutritionAssessment
generateNutritionAssessment currentDate zscores db assembled =
    let
        measurements =
            assembled.measurements

        muacValue =
            getMeasurementValueFunc measurements.muac

        nutritionValue =
            getMeasurementValueFunc measurements.nutrition
                |> Maybe.map .signs

        weightValue =
            Maybe.map
                (Tuple.second
                    >> .value
                    >> weightValueFunc
                )
                measurements.weight
    in
    Backend.NutritionEncounter.Utils.generateNutritionAssessment currentDate zscores assembled.participant.person muacValue nutritionValue weightValue False db


activityCompleted :
    NominalDate
    -> ZScore.Model.Model
    -> Site
    -> EverySet SiteFeature
    -> Bool
    -> AssembledData
    -> ModelIndexedDb
    -> WellChildActivity
    -> Bool
activityCompleted currentDate zscores site features isChw assembled db activity =
    let
        measurements =
            assembled.measurements

        activityExpected =
            expectActivity currentDate zscores site features isChw assembled db
    in
    case activity of
        WellChildPregnancySummary ->
            (not <| activityExpected WellChildPregnancySummary)
                || isJust measurements.pregnancySummary

        WellChildDangerSigns ->
            (not <| activityExpected WellChildDangerSigns)
                || (isJust measurements.symptomsReview && isJust measurements.vitals)

        WellChildNutritionAssessment ->
            mandatoryNutritionAssessmentTasksCompleted currentDate assembled

        WellChildECD ->
            (not <| activityExpected WellChildECD) || isJust measurements.ecd

        WellChildMedication ->
            (not <| activityExpected WellChildMedication)
                || List.all (medicationTaskCompleted currentDate site assembled) medicationTasks

        WellChildImmunisation ->
            (not <| activityExpected WellChildImmunisation)
                || List.all (immunisationTaskCompleted currentDate site assembled) immunisationVaccinationTasks

        WellChildNextSteps ->
            List.all (nextStepsTaskCompleted currentDate zscores site features isChw assembled db) nextStepsTasks

        WellChildPhoto ->
            (not <| activityExpected WellChildPhoto) || isJust measurements.photo

        WellChildNCDA ->
            (not <| activityExpected WellChildNCDA) || isJust measurements.ncda

        WellChildHomeVisit ->
            (not <| activityExpected WellChildHomeVisit)
                || (isJust measurements.caring
                        && isJust measurements.feeding
                        && isJust measurements.hygiene
                        && isJust measurements.foodSecurity
                   )


expectActivity :
    NominalDate
    -> ZScore.Model.Model
    -> Site
    -> EverySet SiteFeature
    -> Bool
    -> AssembledData
    -> ModelIndexedDb
    -> WellChildActivity
    -> Bool
expectActivity currentDate zscores site features isChw assembled db activity =
    case activity of
        WellChildPregnancySummary ->
            assembled.encounter.encounterType == NewbornExam

        WellChildDangerSigns ->
            assembled.encounter.encounterType /= NewbornExam

        WellChildNutritionAssessment ->
            True

        WellChildImmunisation ->
            behindOnVaccinationsByHistory currentDate
                site
                assembled.person
                assembled.vaccinationHistory
                assembled.vaccinationProgress

        WellChildECD ->
            (assembled.encounter.encounterType == PediatricCare)
                && (generateRemianingECDSignsBeforeCurrentEncounter currentDate assembled
                        |> List.isEmpty
                        |> not
                   )

        WellChildMedication ->
            (assembled.encounter.encounterType == PediatricCare)
                && (List.filter (expectMedicationTask currentDate site assembled) medicationTasks
                        |> List.isEmpty
                        |> not
                   )

        WellChildNextSteps ->
            List.filter (expectNextStepsTask currentDate zscores site features isChw assembled db) nextStepsTasks
                |> List.isEmpty
                |> not

        WellChildPhoto ->
            True

        WellChildNCDA ->
            -- For nurses only, show if child is below age of 24 months.
            (assembled.encounter.encounterType == PediatricCare)
                && expectNCDAActivity currentDate features isChw assembled.person

        WellChildHomeVisit ->
            assembled.encounter.encounterType == PediatricCareChw


{-| The measurements on the newborn exam that hold a value outside their range.

Only what the form asks for is checked. Each of the Apgar scores and the birth
length is behind a question of its own, and its input is not drawn when the
answer is no - stopping on one that is nowhere to be seen would leave the form
impossible to save.

The birth weight is asked for every time, so it is checked every time.

-}
pregnancySummaryMeasurementsOutOfRange : Site -> PregnancySummaryForm -> List RangedMeasurement
pregnancySummaryMeasurementsOutOfRange site form =
    let
        asked available value =
            if available == Just True then
                value

            else
                Nothing

        apgar =
            -- The score is out of 10, so a number that could not be one is
            -- almost always something else typed into the box. Asked first,
            -- because that is where the form asks for them.
            [ ( MeasurementApgarOneMinute, asked form.apgarScoresAvailable form.apgarOneMin )
            , ( MeasurementApgarFiveMinutes, asked form.apgarScoresAvailable form.apgarFiveMin )
            ]
    in
    List.filterMap
        (\( measurement, value ) ->
            if measurementOutOfRange site measurement value then
                Just measurement

            else
                Nothing
        )
        (apgar
            ++ [ ( MeasurementBirthWeight
                 , Maybe.map (\(WeightInGrm weight) -> weight) form.birthWeight
                 )
               , ( MeasurementBirthLength
                 , asked form.birthLengthAvailable form.birthLength
                    |> Maybe.map (\(HeightInCm length) -> length)
                 )
               ]
        )


pregnancySummaryFormWithDefault : PregnancySummaryForm -> Maybe PregnancySummaryValue -> PregnancySummaryForm
pregnancySummaryFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                let
                    savedDeliveryComplications =
                        EverySet.toList value.deliveryComplications

                    savedBirthDefects =
                        EverySet.toList value.birthDefects

                    -- The checklist when the form holds none. "No" holds only
                    -- the "none" entry. A "Yes" the nurse gave, or kept after
                    -- unticking everything, stays an open task.
                    resolvedChecklist present noneEntry savedList =
                        case present of
                            Just False ->
                                Just [ noneEntry ]

                            Just True ->
                                Nothing

                            Nothing ->
                                Just savedList

                    signsFromValue =
                        EverySet.toList value.signs

                    -- A record can hold a measurement without the sign that
                    -- says it was asked for: the two are stored apart, and the
                    -- signs fall back to none when they cannot be read. Asking
                    -- the value as well as the sign makes what is stored
                    -- visible, so the nurse can correct or confirm it and the
                    -- range check can reach it. Were only the sign asked, the
                    -- input would stay hidden while the measurement it holds
                    -- was written back out on every save.
                    asked sign values =
                        List.member sign signsFromValue
                            || List.any isJust values
                in
                { expectedDateConcluded = or form.expectedDateConcluded (Just value.expectedDateConcluded)
                , dateSelectorPopupState = form.dateSelectorPopupState
                , deliveryComplicationsPresent =
                    or form.deliveryComplicationsPresent
                        (listNotEmptyWithException NoDeliveryComplications savedDeliveryComplications |> Just)
                , deliveryComplications =
                    or form.deliveryComplications
                        (resolvedChecklist form.deliveryComplicationsPresent NoDeliveryComplications savedDeliveryComplications)
                , apgarScoresAvailable =
                    or form.apgarScoresAvailable
                        (asked ApgarScores [ value.apgarOneMin, value.apgarFiveMin ] |> Just)
                , apgarOneMin = maybeValueConsideringIsDirtyField form.apgarDirty form.apgarOneMin (Maybe.andThen .apgarOneMin saved)
                , apgarFiveMin = maybeValueConsideringIsDirtyField form.apgarDirty form.apgarFiveMin (Maybe.andThen .apgarFiveMin saved)
                , apgarDirty = form.apgarDirty
                , birthWeight = maybeValueConsideringIsDirtyField form.birthWeightDirty form.birthWeight (Maybe.andThen .birthWeight saved)
                , birthWeightDirty = form.birthWeightDirty
                , birthLengthAvailable =
                    or form.birthLengthAvailable
                        (asked BirthLength [ Maybe.map (\(HeightInCm length) -> length) value.birthLength ] |> Just)
                , birthLength = maybeValueConsideringIsDirtyField form.birthLengthDirty form.birthLength (Maybe.andThen .birthLength saved)
                , birthLengthDirty = form.birthLengthDirty
                , birthDefectsPresent =
                    or form.birthDefectsPresent
                        (listNotEmptyWithException NoBirthDefects savedBirthDefects |> Just)
                , birthDefects =
                    or form.birthDefects
                        (resolvedChecklist form.birthDefectsPresent NoBirthDefects savedBirthDefects)
                }
            )


toPregnancySummaryValueWithDefault : Maybe PregnancySummaryValue -> PregnancySummaryForm -> Maybe PregnancySummaryValue
toPregnancySummaryValueWithDefault saved form =
    pregnancySummaryFormWithDefault form saved
        |> toPregnancySummaryValue


toPregnancySummaryValue : PregnancySummaryForm -> Maybe PregnancySummaryValue
toPregnancySummaryValue form =
    let
        -- A "Yes" with nothing ticked gives no value, so it is never
        -- stored as "none".
        storedChecklist present selected noneEntry =
            case ( present, selected ) of
                ( Just True, Nothing ) ->
                    Nothing

                _ ->
                    Maybe.map EverySet.fromList selected
                        |> Maybe.withDefault (EverySet.singleton noneEntry)
                        |> Just

        deliveryComplications =
            storedChecklist form.deliveryComplicationsPresent form.deliveryComplications NoDeliveryComplications

        signs =
            [ ifNullableTrue ApgarScores form.apgarScoresAvailable
            , ifNullableTrue BirthLength form.birthLengthAvailable
            ]
                |> Maybe.Extra.combine
                |> Maybe.map (List.foldl EverySet.union EverySet.empty >> ifEverySetEmpty NoPregnancySummarySigns)

        birthDefects =
            storedChecklist form.birthDefectsPresent form.birthDefects NoBirthDefects
    in
    Maybe.map PregnancySummaryValue form.expectedDateConcluded
        |> andMap deliveryComplications
        |> andMap signs
        |> andMap (Just form.apgarOneMin)
        |> andMap (Just form.apgarFiveMin)
        |> andMap (Just form.birthWeight)
        |> andMap (Just form.birthLength)
        |> andMap birthDefects


listNotEmptyWithException : a -> List a -> Bool
listNotEmptyWithException exception list =
    if List.isEmpty list then
        False

    else
        list /= [ exception ]


nutritionAssessmentTaskCompleted : NominalDate -> AssembledData -> NutritionAssessmentTask -> Bool
nutritionAssessmentTaskCompleted currentDate assembled task =
    let
        measurements =
            assembled.measurements

        taskExpected =
            expectNutritionAssessmentTask currentDate assembled
    in
    case task of
        TaskEarlierVisits ->
            earlierVisitsRecords assembled
                |> List.any (Tuple.second >> .value >> List.isEmpty >> not)

        TaskHeadCircumference ->
            (not <| taskExpected TaskHeadCircumference) || isJust measurements.headCircumference

        TaskHeight ->
            (not <| taskExpected TaskHeight)
                || isJust measurements.height
                || EverySet.member SkippedHeight assembled.encounter.skippedForms

        TaskMuac ->
            (not <| taskExpected TaskMuac) || isJust measurements.muac

        TaskNutrition ->
            (not <| taskExpected TaskNutrition) || isJust measurements.nutrition

        TaskWeight ->
            (not <| taskExpected TaskWeight)
                || isJust measurements.weight
                || EverySet.member SkippedWeight assembled.encounter.skippedForms


{-| The word to show for the child's height on the given date. Healthy Start
sites say "Length" for children under 24 months.
-}
resolveHeightLabel : EverySet SiteFeature -> Maybe NominalDate -> NominalDate -> HeightLabel
resolveHeightLabel features birthDate date =
    if healthyStartEnabled features && unwrap False (isUnderTwoYears date) birthDate then
        LabelLength

    else
        LabelHeight


isUnderTwoYears : NominalDate -> NominalDate -> Bool
isUnderTwoYears date birthDate =
    ageInMonthsReached birthDate date < 24


{-| Whether to offer the list of visits made outside E-Heza.
-}
expectEarlierVisits : NominalDate -> EverySet SiteFeature -> AssembledData -> Bool
expectEarlierVisits currentDate features assembled =
    (assembled.encounter.encounterType == PediatricCare)
        && healthyStartEnabled features
        && unwrap False (isUnderTwoYears currentDate) assembled.person.birthDate


{-| The day of the child's first Standard Pediatric Visit, or the given date when
there is none. Newborn exams and CHW visits do not count.
-}
firstStandardPediatricVisitDate : NominalDate -> ModelIndexedDb -> AssembledData -> NominalDate
firstStandardPediatricVisitDate currentDate db assembled =
    resolveIndividualParticipantWithDuplicates assembled.encounter.participant db
        |> List.concatMap (Backend.NutritionEncounter.Utils.getWellChildEncountersForParticipant db)
        |> List.map Tuple.second
        |> (::) assembled.encounter
        |> List.filter (.encounterType >> (==) PediatricCare)
        |> List.map .startDate
        |> List.Extra.minimumWith Date.compare
        |> Maybe.withDefault currentDate


{-| Whether all the child's Well Child encounters are loaded. Until they are, the
first Standard Pediatric Visit is not known.
-}
wellChildEncountersLoaded : ModelIndexedDb -> AssembledData -> Bool
wellChildEncountersLoaded db assembled =
    let
        loaded key =
            Dict.get key >> unwrap False RemoteData.isSuccess
    in
    loaded assembled.participant.person db.individualParticipantsByPerson
        && (resolveIndividualParticipantWithDuplicates assembled.encounter.participant db
                |> List.all (\participantId -> loaded participantId db.wellChildEncountersByParticipant)
           )


{-| The earlier visit a form holds, or what is wrong with it. `otherDates` are
the dates of the child's other earlier visits.
-}
validateEarlierVisit :
    Site
    -> { birthDate : NominalDate, firstVisitDate : NominalDate, otherDates : List NominalDate }
    -> EarlierVisitForm
    -> Result (List EarlierVisitError) EarlierVisit
validateEarlierVisit site { birthDate, firstVisitDate, otherDates } form =
    let
        dateErrors =
            case form.date of
                Nothing ->
                    [ EarlierVisitDateMissing ]

                Just date ->
                    if Date.compare date birthDate == LT then
                        [ EarlierVisitDateBeforeBirth ]

                    else if Date.compare date firstVisitDate /= LT then
                        [ EarlierVisitDateNotBeforeFirstVisit ]

                    else if List.member date otherDates then
                        [ EarlierVisitDateTaken ]

                    else
                        []

        valueErrors =
            if List.all isNothing [ form.weight, form.height, form.headCircumference ] then
                [ EarlierVisitNoValues ]

            else
                case
                    outOfRange site MeasurementWeight form.weight
                        ++ outOfRange site MeasurementHeight form.height
                        ++ outOfRange site MeasurementHeadCircumference form.headCircumference
                of
                    [] ->
                        []

                    measurements ->
                        [ EarlierVisitOutOfRange measurements ]
    in
    case ( form.date, dateErrors ++ valueErrors ) of
        ( Just date, [] ) ->
            Ok
                { date = date
                , weight = Maybe.map WeightInKg form.weight
                , height = Maybe.map HeightInCm form.height
                , headCircumference = Maybe.map HeadCircumferenceInCm form.headCircumference
                }

        ( _, errors ) ->
            Err errors


{-| The records of the child's earlier visits, from this visit and those before.
-}
earlierVisitsRecords : AssembledData -> List ( WellChildEarlierVisitsId, WellChildEarlierVisits )
earlierVisitsRecords assembled =
    assembled.measurements
        :: getPreviousMeasurements assembled.previousMeasurementsWithDates
        |> List.filterMap .earlierVisits


{-| The dates a visit may not take. Two devices can record the same visit, so
the date of the corrected entry stays allowed even when another record holds it.
-}
otherEarlierVisitsDates :
    Maybe ( WellChildEarlierVisitsId, NominalDate )
    -> List ( WellChildEarlierVisitsId, WellChildEarlierVisits )
    -> List NominalDate
otherEarlierVisitsDates editing records =
    List.concatMap (Tuple.second >> .value >> List.map .date) records
        |> List.filter (\date -> Maybe.map Tuple.second editing /= Just date)


{-| The record to save the visit in, and the visits it then holds, one per date.
The record is the corrected visit's one, or else the oldest.
-}
earlierVisitsToSave :
    Maybe ( WellChildEarlierVisitsId, NominalDate )
    -> List ( WellChildEarlierVisitsId, WellChildEarlierVisits )
    -> EarlierVisit
    -> ( Maybe ( WellChildEarlierVisitsId, WellChildEarlierVisits ), List EarlierVisit )
earlierVisitsToSave editing records visit =
    let
        recordHoldingEdited =
            Maybe.andThen (\edited -> recordWithoutVisit edited records) editing

        oldestRecord =
            List.sortWith (sortByDate (Tuple.second >> .dateMeasured)) records
                |> List.head
                |> Maybe.map (\record -> ( record, (Tuple.second record).value ))
    in
    or recordHoldingEdited oldestRecord
        |> unwrap ( Nothing, [ visit ] )
            (\( record, otherVisits ) ->
                ( Just record
                , List.filter (.date >> (/=) visit.date) otherVisits
                    |> (::) visit
                    |> List.sortWith (sortByDate .date)
                )
            )


{-| The record to save once a visit is removed from it, and the visits it then
holds. Nothing when the record does not hold the visit.
-}
earlierVisitsAfterRemoval :
    ( WellChildEarlierVisitsId, NominalDate )
    -> List ( WellChildEarlierVisitsId, WellChildEarlierVisits )
    -> Maybe ( ( WellChildEarlierVisitsId, WellChildEarlierVisits ), List EarlierVisit )
earlierVisitsAfterRemoval removed records =
    recordWithoutVisit removed records
        |> Maybe.Extra.filter (\( ( _, record ), visits ) -> visits /= record.value)


{-| The record with the given id, and its visits except the one on that date.
-}
recordWithoutVisit :
    ( WellChildEarlierVisitsId, NominalDate )
    -> List ( WellChildEarlierVisitsId, WellChildEarlierVisits )
    -> Maybe ( ( WellChildEarlierVisitsId, WellChildEarlierVisits ), List EarlierVisit )
recordWithoutVisit ( recordId, date ) records =
    List.Extra.find (Tuple.first >> (==) recordId) records
        |> Maybe.map (\record -> ( record, List.filter (.date >> (/=) date) (Tuple.second record).value ))


expectNutritionAssessmentTask : NominalDate -> AssembledData -> NutritionAssessmentTask -> Bool
expectNutritionAssessmentTask currentDate assembled task =
    case task of
        -- Show for children that are up to 3 years old.
        TaskHeadCircumference ->
            personAgeInMonthsReached currentDate assembled.person
                |> Maybe.map (\ageMonths -> ageMonths < 36)
                |> Maybe.withDefault False

        -- Show for children that are at least 6 month old.
        TaskMuac ->
            personAgeInMonthsReached currentDate assembled.person
                |> Maybe.map (\ageMonths -> ageMonths > 5)
                |> Maybe.withDefault False

        -- View any other task.
        _ ->
            True


{-| Once every mandatory nutrition assessment task is done, the assessment and
the stored copies to rewrite with it. Nothing while a mandatory task is missing.
-}
nutritionAssessmentRewrites :
    NominalDate
    -> ZScore.Model.Model
    -> ModelIndexedDb
    -> AssembledData
    -> Maybe (NutritionAssessmentRewrites WellChildNutritionId WellChildFollowUpId)
nutritionAssessmentRewrites currentDate zscores db assembled =
    if mandatoryNutritionAssessmentTasksCompleted currentDate assembled then
        Just <|
            Backend.NutritionEncounter.Utils.assessmentRewritesFor
                (Dict.get assembled.id db.wellChildEncounterRequests
                    |> Maybe.Extra.unwrap False (.saveFollowUp >> RemoteData.isLoading)
                )
                (generateNutritionAssessment currentDate zscores db assembled)
                assembled.measurements.nutrition
                assembled.measurements.followUp

    else
        Nothing


mandatoryNutritionAssessmentTasksCompleted : NominalDate -> AssembledData -> Bool
mandatoryNutritionAssessmentTasksCompleted currentDate assembled =
    resolveMandatoryNutritionAssessmentTasks currentDate assembled
        |> List.filter (not << nutritionAssessmentTaskCompleted currentDate assembled)
        |> List.isEmpty


resolveMandatoryNutritionAssessmentTasks : NominalDate -> AssembledData -> List NutritionAssessmentTask
resolveMandatoryNutritionAssessmentTasks currentDate assembled =
    List.filter (expectNutritionAssessmentTask currentDate assembled) <|
        case assembled.encounter.encounterType of
            NewbornExam ->
                -- Height and Muac are not here, because Newborn Exam
                -- is done for children that are less than 2 months old.
                [ TaskHeadCircumference, TaskNutrition, TaskWeight ]

            _ ->
                [ TaskHeight, TaskHeadCircumference, TaskMuac, TaskNutrition, TaskWeight ]


{-| The tasks shown in Nutrition Assessment, in the order of their row.
-}
nutritionAssessmentTasksOnDisplay : NominalDate -> EverySet SiteFeature -> AssembledData -> List NutritionAssessmentTask
nutritionAssessmentTasksOnDisplay currentDate features assembled =
    let
        measurementTasks =
            resolveMandatoryNutritionAssessmentTasks currentDate assembled
    in
    if expectEarlierVisits currentDate features assembled then
        measurementTasks ++ [ TaskEarlierVisits ]

    else
        measurementTasks


nutritionAssessmentTasksCompletedFromTotal :
    NominalDate
    -> ZScore.Model.Model
    -> Site
    -> Bool
    -> AssembledData
    -> NutritionAssessmentData
    -> NutritionAssessmentTask
    -> ( Int, Int )
nutritionAssessmentTasksCompletedFromTotal currentDate zscores site isChw assembled data task =
    let
        measurements =
            assembled.measurements

        ( _, tasks ) =
            case task of
                TaskEarlierVisits ->
                    ( [], [] )

                TaskHeadCircumference ->
                    getMeasurementValueFunc measurements.headCircumference
                        |> headCircumferenceFormWithDefault data.headCircumferenceForm
                        |> headCircumferenceFormAndTasks English
                            Nothing
                            Nothing

                TaskHeight ->
                    getMeasurementValueFunc measurements.height
                        |> heightFormWithDefault assembled.encounter.skippedForms data.heightForm
                        -- Only the tasks are used, so the label is not shown.
                        |> heightFormAndTasks English
                            LabelHeight
                            currentDate
                            zscores
                            isChw
                            assembled.person
                            Nothing
                            SetHeight
                            SetHeightNotTaken

                TaskMuac ->
                    getMeasurementValueFunc measurements.muac
                        |> muacFormWithDefault data.muacForm
                        |> Measurement.View.muacFormInputsAndTasks English
                            currentDate
                            SiteRwanda
                            assembled.person
                            Nothing
                            Pages.WellChild.Activity.Model.SetMuac
                            True

                TaskNutrition ->
                    getMeasurementValueFunc measurements.nutrition
                        |> nutritionFormWithDefault data.nutritionForm
                        |> nutritionFormInputsAndTasks English
                            Pages.WellChild.Activity.Model.SetNutritionSign

                TaskWeight ->
                    getMeasurementValueFunc measurements.weight
                        |> weightFormWithDefault assembled.encounter.skippedForms data.weightForm
                        |> weightFormAndTasks English
                            currentDate
                            zscores
                            site
                            isChw
                            assembled.person
                            Nothing
                            Nothing
                            False
                            Pages.WellChild.Activity.Model.SetWeight
                            Pages.WellChild.Activity.Model.SetWeightNotTaken
    in
    resolveTasksCompletedFromTotal tasks


headCircumferenceFormAndTasks :
    Language
    -> Maybe Float
    -> Maybe Float
    -> HeadCircumferenceForm
    -> ( List (Html Msg), List (Maybe Bool) )
headCircumferenceFormAndTasks language zscore previousValue form =
    let
        inputSection =
            if measurementNotTakenChecked then
                []

            else
                let
                    zScoreText =
                        Maybe.map viewZScore zscore
                            |> Maybe.withDefault (translate language Translate.NotAvailable)
                in
                [ div [ class "ui grid" ]
                    [ div [ class "eleven wide column" ]
                        [ viewMeasurementInput
                            language
                            form.headCircumference
                            SetHeadCircumference
                            "head-circumference"
                            Translate.UnitCentimeter
                        ]
                    , div
                        [ class "five wide column" ]
                        [ showMaybe <|
                            Maybe.map (HeadCircumferenceInCm >> headCircumferenceIndication >> viewColorAlertIndication language) zscore
                        ]
                    ]
                , viewPreviousMeasurement language previousValue Translate.UnitCentimeter
                , div [ class "ui large header z-score age" ]
                    [ text <| translate language Translate.ZScoreHeadCircumferenceForAge
                    , span [ class "sub header" ]
                        [ text zScoreText ]
                    ]
                ]

        measurementNotTakenChecked =
            form.measurementNotTaken == Just True
    in
    ( [ div [ class "ui form head-circumference" ] <|
            [ viewLabel language <| Translate.NutritionAssessmentTask TaskHeadCircumference
            , p [ class "activity-helper" ] [ text <| translate language Translate.HeadCircumferenceHelper ]
            ]
                ++ inputSection
      , div
            [ class "ui checkbox activity"
            , onClick ToggleHeadCircumferenceNotTaken
            ]
            [ input
                [ type_ "checkbox"
                , checked measurementNotTakenChecked
                , classList [ ( "checked", measurementNotTakenChecked ) ]
                ]
                []
            , label [] [ text <| translate language Translate.HeadCircumferenceNotTakenLabel ]
            ]
      ]
    , [ maybeToBoolTask form.headCircumference ]
    )


symptomsReviewFormWithDefault : SymptomsReviewForm -> Maybe (EverySet WellChildSymptom) -> SymptomsReviewForm
symptomsReviewFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { symptoms = or form.symptoms (EverySet.toList value |> Just) }
            )


toSymptomsReviewValueWithDefault : Maybe (EverySet WellChildSymptom) -> SymptomsReviewForm -> Maybe (EverySet WellChildSymptom)
toSymptomsReviewValueWithDefault saved form =
    symptomsReviewFormWithDefault form saved
        |> toSymptomsReviewValue


toSymptomsReviewValue : SymptomsReviewForm -> Maybe (EverySet WellChildSymptom)
toSymptomsReviewValue form =
    Maybe.map (EverySet.fromList >> ifEverySetEmpty NoWellChildSymptoms) form.symptoms


wellChildECDFormWithDefault : WellChildECDForm -> Maybe (EverySet ECDSign) -> WellChildECDForm
wellChildECDFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\signs ->
                { followMothersEyes = or form.followMothersEyes (EverySet.member FollowMothersEyes signs |> Just)
                , moveArmsAndLegs = or form.moveArmsAndLegs (EverySet.member MoveArmsAndLegs signs |> Just)
                , raiseHandsUp = or form.raiseHandsUp (EverySet.member RaiseHandsUp signs |> Just)
                , smile = or form.smile (EverySet.member Smile signs |> Just)
                , rollSideways = or form.rollSideways (EverySet.member RollSideways signs |> Just)
                , bringHandsToMouth = or form.bringHandsToMouth (EverySet.member BringHandsToMouth signs |> Just)
                , holdHeadWithoutSupport = or form.holdHeadWithoutSupport (EverySet.member HoldHeadWithoutSupport signs |> Just)
                , holdAndShakeToys = or form.holdAndShakeToys (EverySet.member HoldAndShakeToys signs |> Just)
                , reactToSuddenSounds = or form.reactToSuddenSounds (EverySet.member ReactToSuddenSounds signs |> Just)
                , useConsonantSounds = or form.useConsonantSounds (EverySet.member UseConsonantSounds signs |> Just)
                , respondToSoundWithSound = or form.respondToSoundWithSound (EverySet.member RespondToSoundWithSound signs |> Just)
                , turnHeadWhenCalled = or form.turnHeadWhenCalled (EverySet.member TurnHeadWhenCalled signs |> Just)
                , sitWithoutSupport = or form.sitWithoutSupport (EverySet.member SitWithoutSupport signs |> Just)
                , smileBack = or form.smileBack (EverySet.member SmileBack signs |> Just)
                , rollTummyToBack = or form.rollTummyToBack (EverySet.member RollTummyToBack signs |> Just)
                , reachForToys = or form.reachForToys (EverySet.member ReachForToys signs |> Just)
                , useSimpleGestures = or form.useSimpleGestures (EverySet.member UseSimpleGestures signs |> Just)
                , standOnTheirOwn = or form.standOnTheirOwn (EverySet.member StandOnTheirOwn signs |> Just)
                , copyDuringPlay = or form.copyDuringPlay (EverySet.member CopyDuringPlay signs |> Just)
                , sayMamaDada = or form.sayMamaDada (EverySet.member SayMamaDada signs |> Just)
                , canHoldSmallObjects = or form.canHoldSmallObjects (EverySet.member CanHoldSmallObjects signs |> Just)
                , looksWhenPointedAt = or form.looksWhenPointedAt (EverySet.member LooksWhenPointedAt signs |> Just)
                , useSingleWords = or form.useSingleWords (EverySet.member UseSingleWords signs |> Just)
                , walkWithoutHelp = or form.walkWithoutHelp (EverySet.member WalkWithoutHelp signs |> Just)
                , playPretend = or form.playPretend (EverySet.member PlayPretend signs |> Just)
                , pointToThingsOfInterest = or form.pointToThingsOfInterest (EverySet.member PointToThingsOfInterest signs |> Just)
                , useShortPhrases = or form.useShortPhrases (EverySet.member UseShortPhrases signs |> Just)
                , interestedInOtherChildren = or form.interestedInOtherChildren (EverySet.member InterestedInOtherChildren signs |> Just)
                , followSimlpeInstructions = or form.followSimlpeInstructions (EverySet.member FollowSimpleInstructions signs |> Just)
                , kickBall = or form.kickBall (EverySet.member KickBall signs |> Just)
                , pointAtNamedObjects = or form.pointAtNamedObjects (EverySet.member PointAtNamedObjects signs |> Just)
                , dressThemselves = or form.dressThemselves (EverySet.member DressThemselves signs |> Just)
                , washHandsGoToToiled = or form.washHandsGoToToiled (EverySet.member WashHandsGoToToiled signs |> Just)
                , knowsColorsAndNumbers = or form.knowsColorsAndNumbers (EverySet.member KnowsColorsAndNumbers signs |> Just)
                , useMediumPhrases = or form.useMediumPhrases (EverySet.member UseMediumPhrases signs |> Just)
                , playMakeBelieve = or form.playMakeBelieve (EverySet.member PlayMakeBelieve signs |> Just)
                , followThreeStepInstructions = or form.followThreeStepInstructions (EverySet.member FollowThreeStepInstructions signs |> Just)
                , standOnOneFootFiveSeconds = or form.standOnOneFootFiveSeconds (EverySet.member StandOnOneFootFiveSeconds signs |> Just)
                , useLongPhrases = or form.useLongPhrases (EverySet.member UseLongPhrases signs |> Just)
                , shareWithOtherChildren = or form.shareWithOtherChildren (EverySet.member ShareWithOtherChildren signs |> Just)
                , countToTen = or form.countToTen (EverySet.member CountToTen signs |> Just)
                }
            )


toWellChildECDValueWithDefault : Maybe (EverySet ECDSign) -> WellChildECDForm -> Maybe (EverySet ECDSign)
toWellChildECDValueWithDefault saved form =
    wellChildECDFormWithDefault form saved
        |> toWellChildECDValue


toWellChildECDValue : WellChildECDForm -> Maybe (EverySet ECDSign)
toWellChildECDValue form =
    [ ifNullableTrue FollowMothersEyes form.followMothersEyes
    , ifNullableTrue MoveArmsAndLegs form.moveArmsAndLegs
    , ifNullableTrue RaiseHandsUp form.raiseHandsUp
    , ifNullableTrue Smile form.smile
    , ifNullableTrue RollSideways form.rollSideways
    , ifNullableTrue BringHandsToMouth form.bringHandsToMouth
    , ifNullableTrue HoldHeadWithoutSupport form.holdHeadWithoutSupport
    , ifNullableTrue HoldAndShakeToys form.holdAndShakeToys
    , ifNullableTrue ReactToSuddenSounds form.reactToSuddenSounds
    , ifNullableTrue UseConsonantSounds form.useConsonantSounds
    , ifNullableTrue RespondToSoundWithSound form.respondToSoundWithSound
    , ifNullableTrue TurnHeadWhenCalled form.turnHeadWhenCalled
    , ifNullableTrue SitWithoutSupport form.sitWithoutSupport
    , ifNullableTrue SmileBack form.smileBack
    , ifNullableTrue RollTummyToBack form.rollTummyToBack
    , ifNullableTrue ReachForToys form.reachForToys
    , ifNullableTrue UseSimpleGestures form.useSimpleGestures
    , ifNullableTrue StandOnTheirOwn form.standOnTheirOwn
    , ifNullableTrue CopyDuringPlay form.copyDuringPlay
    , ifNullableTrue SayMamaDada form.sayMamaDada
    , ifNullableTrue CanHoldSmallObjects form.canHoldSmallObjects
    , ifNullableTrue LooksWhenPointedAt form.looksWhenPointedAt
    , ifNullableTrue UseSingleWords form.useSingleWords
    , ifNullableTrue WalkWithoutHelp form.walkWithoutHelp
    , ifNullableTrue PlayPretend form.playPretend
    , ifNullableTrue PointToThingsOfInterest form.pointToThingsOfInterest
    , ifNullableTrue UseShortPhrases form.useShortPhrases
    , ifNullableTrue InterestedInOtherChildren form.interestedInOtherChildren
    , ifNullableTrue FollowSimpleInstructions form.followSimlpeInstructions
    , ifNullableTrue KickBall form.kickBall
    , ifNullableTrue PointAtNamedObjects form.pointAtNamedObjects
    , ifNullableTrue DressThemselves form.dressThemselves
    , ifNullableTrue WashHandsGoToToiled form.washHandsGoToToiled
    , ifNullableTrue KnowsColorsAndNumbers form.knowsColorsAndNumbers
    , ifNullableTrue UseMediumPhrases form.useMediumPhrases
    , ifNullableTrue PlayMakeBelieve form.playMakeBelieve
    , ifNullableTrue FollowThreeStepInstructions form.followThreeStepInstructions
    , ifNullableTrue StandOnOneFootFiveSeconds form.standOnOneFootFiveSeconds
    , ifNullableTrue UseLongPhrases form.useLongPhrases
    , ifNullableTrue ShareWithOtherChildren form.shareWithOtherChildren
    , ifNullableTrue CountToTen form.countToTen
    ]
        |> Maybe.Extra.combine
        |> Maybe.map (List.foldl EverySet.union EverySet.empty >> ifEverySetEmpty NoECDSigns)


headCircumferenceFormWithDefault : HeadCircumferenceForm -> Maybe HeadCircumferenceValue -> HeadCircumferenceForm
headCircumferenceFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { headCircumference = valueConsideringIsDirtyField form.headCircumferenceDirty form.headCircumference (headCircumferenceValueFunc value.headCircumference)
                , headCircumferenceDirty = form.headCircumferenceDirty
                , measurementNotTaken = or form.measurementNotTaken (EverySet.member NoteNotTaken value.notes |> Just)
                }
            )


{-| The head circumference, when it was taken and is outside the range it can
take. "Not taken" is stored as 0 cm, and is not out of range.
-}
headCircumferenceOutOfRange : Site -> HeadCircumferenceForm -> List RangedMeasurement
headCircumferenceOutOfRange site form =
    if form.measurementNotTaken == Just True then
        []

    else
        outOfRange site MeasurementHeadCircumference form.headCircumference


toHeadCircumferenceValueWithDefault : Maybe HeadCircumferenceValue -> HeadCircumferenceForm -> Maybe HeadCircumferenceValue
toHeadCircumferenceValueWithDefault saved form =
    headCircumferenceFormWithDefault form saved
        |> toHeadCircumferenceValue


toHeadCircumferenceValue : HeadCircumferenceForm -> Maybe HeadCircumferenceValue
toHeadCircumferenceValue form =
    let
        headCircumference =
            Maybe.map (\cm -> HeadCircumferenceInCm cm) form.headCircumference

        notes =
            [ Maybe.map (ifTrue NoteNotTaken) form.measurementNotTaken ]
                |> Maybe.Extra.combine
                |> Maybe.map (List.foldl EverySet.union EverySet.empty >> ifEverySetEmpty NoMeasurementNotes)
    in
    Maybe.map HeadCircumferenceValue headCircumference
        |> andMap notes


dangerSignsTaskCompleted : AssembledData -> DangerSignsTask -> Bool
dangerSignsTaskCompleted assembled task =
    let
        measurements =
            assembled.measurements
    in
    case task of
        TaskSymptomsReview ->
            isJust measurements.symptomsReview

        TaskVitals ->
            isJust measurements.vitals


dangerSignsTasksCompletedFromTotal : NominalDate -> Bool -> AssembledData -> DangerSignsData -> DangerSignsTask -> ( Int, Int )
dangerSignsTasksCompletedFromTotal currentDate isChw assembled data task =
    let
        measurements =
            assembled.measurements

        ( _, tasks ) =
            case task of
                TaskSymptomsReview ->
                    getMeasurementValueFunc measurements.symptomsReview
                        |> symptomsReviewFormWithDefault data.symptomsReviewForm
                        |> symptomsReviewFormInputsAndTasks English

                TaskVitals ->
                    let
                        formConfig =
                            generateVitalsFormConfig isChw assembled
                    in
                    getMeasurementValueFunc measurements.vitals
                        |> vitalsFormWithDefault data.vitalsForm
                        |> vitalsFormInputsAndTasks English currentDate formConfig
    in
    resolveTasksCompletedFromTotal tasks


mandatoryDangerSignsTasksCompleted : AssembledData -> Bool
mandatoryDangerSignsTasksCompleted assembled =
    dangerSignsTaskCompleted assembled TaskSymptomsReview
        && dangerSignsTaskCompleted assembled TaskVitals


symptomsReviewFormInputsAndTasks : Language -> SymptomsReviewForm -> ( List (Html Msg), List (Maybe Bool) )
symptomsReviewFormInputsAndTasks language form =
    ( [ viewQuestionLabel language Translate.PatientGotAnySymptoms
      , viewCustomLabel language Translate.CheckAllThatApply "." "helper"
      , viewCheckBoxMultipleSelectInput language
            [ SymptomBreathingProblems
            , SymptomConvulsions
            , SymptomLethargyOrUnresponsiveness
            , SymptomDiarrhea
            , SymptomVomiting
            , SymptomUmbilicalCordRedness
            , SymptomStiffNeckOrBulgingFontanelle
            , SymptomSevereEdema
            , SymptomPalmoplantarPallor
            , SymptomHistoryOfFever
            , SymptomBabyTiresQuicklyWhenFeeding
            , SymptomCoughingOrTearingWhileFeeding
            , SymptomRigidMusclesOrJawClenchingPreventingFeeding
            , ExcessiveSweatingWhenFeeding
            ]
            []
            (Maybe.withDefault [] form.symptoms)
            (Just NoWellChildSymptoms)
            SetSymptom
            Translate.WellChildSymptom
      ]
    , [ maybeToBoolTask form.symptoms ]
    )


generateVitalsFormConfig : Bool -> AssembledData -> VitalsFormConfig Msg
generateVitalsFormConfig isChw assembled =
    { setIntInputMsg = SetVitalsIntInput
    , setFloatInputMsg = SetVitalsFloatInput
    , setRespiratoryRateNotTakenMsg = SetRespiratoryRateNotTaken
    , setBodyTemperatureNotTakenMsg = SetBodyTemperatureNotTaken
    , sysBloodPressurePreviousValue = Nothing
    , diaBloodPressurePreviousValue = Nothing
    , heartRatePreviousValue = Nothing
    , respiratoryRatePreviousValue =
        resolvePreviousMaybeValue assembled .vitals .respiratoryRate
            |> Maybe.map toFloat
    , bodyTemperaturePreviousValue = resolvePreviousMaybeValue assembled .vitals .bodyTemperature
    , birthDate = assembled.person.birthDate
    , formClass = "vitals"
    , mode = VitalsFormBasic
    , invokationModule = InvokationModuleWellChild
    , allowSkipping = isChw
    }


immunisationTaskCompleted : NominalDate -> Site -> AssembledData -> Measurement.Model.ImmunisationTask -> Bool
immunisationTaskCompleted currentDate site data task =
    let
        measurements =
            data.measurements

        taskExpected =
            expectImmunisationTask currentDate site data
    in
    case task of
        TaskBCG ->
            (not <| taskExpected TaskBCG) || isJust measurements.bcgImmunisation

        TaskDTP ->
            (not <| taskExpected TaskDTP) || isJust measurements.dtpImmunisation

        TaskDTPStandalone ->
            (not <| taskExpected TaskDTPStandalone) || isJust measurements.dtpStandaloneImmunisation

        TaskHPV ->
            (not <| taskExpected TaskHPV) || isJust measurements.hpvImmunisation

        TaskIPV ->
            (not <| taskExpected TaskIPV) || isJust measurements.ipvImmunisation

        TaskMR ->
            (not <| taskExpected TaskMR) || isJust measurements.mrImmunisation

        TaskOPV ->
            (not <| taskExpected TaskOPV) || isJust measurements.opvImmunisation

        TaskPCV13 ->
            (not <| taskExpected TaskPCV13) || isJust measurements.pcv13Immunisation

        TaskRotarix ->
            (not <| taskExpected TaskRotarix) || isJust measurements.rotarixImmunisation

        TaskOverview ->
            not <| taskExpected TaskOverview


expectImmunisationTask : NominalDate -> Site -> AssembledData -> Measurement.Model.ImmunisationTask -> Bool
expectImmunisationTask currentDate site assembled task =
    let
        futureVaccinations =
            generateFutureVaccinationsData currentDate
                site
                assembled.person.birthDate
                assembled.person.gender
                False
                assembled.vaccinationHistory
                |> Dict.fromList

        isTaskExpected vaccineType =
            Dict.get vaccineType futureVaccinations
                |> Maybe.Extra.join
                |> Maybe.map (\( _, date ) -> not <| Date.compare date currentDate == GT)
                |> Maybe.withDefault False
    in
    immunisationTaskToVaccineType task
        |> Maybe.map isTaskExpected
        -- Only task that is not converted to vaccine type
        -- is 'Overview', which we always show.
        |> Maybe.withDefault True


immunisationVaccinationTasks : List ImmunisationTask
immunisationVaccinationTasks =
    [ TaskBCG
    , TaskOPV
    , TaskDTP
    , TaskDTPStandalone
    , TaskPCV13
    , TaskRotarix
    , TaskIPV
    , TaskMR
    , TaskHPV
    ]


immunisationTasks : List ImmunisationTask
immunisationTasks =
    immunisationVaccinationTasks ++ [ TaskOverview ]


getFormByVaccineTypeFunc : WellChildVaccineType -> (ImmunisationData -> WellChildVaccinationForm)
getFormByVaccineTypeFunc vaccineType =
    case vaccineType of
        VaccineBCG ->
            .bcgForm

        VaccineDTP ->
            .dtpForm

        VaccineDTPStandalone ->
            .dtpStandaloneForm

        VaccineHPV ->
            .hpvForm

        VaccineIPV ->
            .ipvForm

        VaccineMR ->
            .mrForm

        VaccineOPV ->
            .opvForm

        VaccinePCV13 ->
            .pcv13Form

        VaccineRotarix ->
            .rotarixForm


updateVaccinationFormByVaccineType : WellChildVaccineType -> WellChildVaccinationForm -> ImmunisationData -> ImmunisationData
updateVaccinationFormByVaccineType vaccineType form data =
    case vaccineType of
        VaccineBCG ->
            { data | bcgForm = form }

        VaccineDTP ->
            { data | dtpForm = form }

        VaccineDTPStandalone ->
            { data | dtpStandaloneForm = form }

        VaccineHPV ->
            { data | hpvForm = form }

        VaccineIPV ->
            { data | ipvForm = form }

        VaccineMR ->
            { data | mrForm = form }

        VaccineOPV ->
            { data | opvForm = form }

        VaccinePCV13 ->
            { data | pcv13Form = form }

        VaccineRotarix ->
            { data | rotarixForm = form }


getMeasurementByVaccineTypeFunc : WellChildVaccineType -> WellChildMeasurements -> Maybe VaccinationValue
getMeasurementByVaccineTypeFunc vaccineType measurements =
    case vaccineType of
        VaccineBCG ->
            measurements.bcgImmunisation
                |> getMeasurementValueFunc

        VaccineDTP ->
            measurements.dtpImmunisation
                |> getMeasurementValueFunc

        VaccineDTPStandalone ->
            measurements.dtpStandaloneImmunisation
                |> getMeasurementValueFunc

        VaccineHPV ->
            measurements.hpvImmunisation
                |> getMeasurementValueFunc

        VaccineIPV ->
            measurements.ipvImmunisation
                |> getMeasurementValueFunc

        VaccineMR ->
            measurements.mrImmunisation
                |> getMeasurementValueFunc

        VaccineOPV ->
            measurements.opvImmunisation
                |> getMeasurementValueFunc

        VaccinePCV13 ->
            measurements.pcv13Immunisation
                |> getMeasurementValueFunc

        VaccineRotarix ->
            measurements.rotarixImmunisation
                |> getMeasurementValueFunc


generateRemianingECDSignsBeforeCurrentEncounter : NominalDate -> AssembledData -> List ECDSign
generateRemianingECDSignsBeforeCurrentEncounter currentDate assembled =
    getPreviousMeasurements assembled.previousMeasurementsWithDates
        |> generateRemianingECDSigns currentDate assembled


generateRemianingECDSignsAfterCurrentEncounter : NominalDate -> AssembledData -> List ECDSign
generateRemianingECDSignsAfterCurrentEncounter currentDate assembled =
    (assembled.measurements :: getPreviousMeasurements assembled.previousMeasurementsWithDates)
        |> generateRemianingECDSigns currentDate assembled


generateRemianingECDSigns : NominalDate -> AssembledData -> List WellChildMeasurements -> List ECDSign
generateRemianingECDSigns currentDate assembled measurementsData =
    let
        completed =
            generateCompletedECDSigns measurementsData
    in
    expectedECDSignsByAge currentDate assembled
        |> List.filter (\sign -> not <| List.member sign completed)


generateCompletedECDSigns : List WellChildMeasurements -> List ECDSign
generateCompletedECDSigns measurementsData =
    measurementsData
        |> List.concatMap
            (\measurements ->
                measurements.ecd
                    |> Maybe.map (Tuple.second >> .value >> EverySet.toList)
                    |> Maybe.withDefault []
            )
        |> List.filter ((/=) NoECDSigns)
        -- Eliminate duplicate occurances.
        |> Pages.Utils.unique


expectedECDSignsByAge : NominalDate -> AssembledData -> List ECDSign
expectedECDSignsByAge currentDate assembled =
    assembled.person.birthDate
        |> Maybe.map
            (\birthDate ->
                let
                    ageWeeks =
                        Date.diff Weeks birthDate currentDate

                    ageMonths =
                        ageInMonthsReached birthDate currentDate

                    groupedSigns =
                        ageInMonthsAtLastAssessment assembled
                            |> groupedECDSigns ageMonths
                in
                ecdSignsFromGroupedSignsByAge ageWeeks ageMonths groupedSigns
            )
        |> Maybe.withDefault []


{-| The earliest WellChild encounter date strictly after the given milestone
date. Used to bound the ECD assessment window (measurements up to and including
that encounter). Nothing if no encounter falls after the milestone.
-}
resolveFirstEncounterDateAfterMilestone : NominalDate -> List NominalDate -> Maybe NominalDate
resolveFirstEncounterDateAfterMilestone milestoneDate encounterDates =
    encounterDates
        |> List.filter (\date -> Date.compare milestoneDate date == LT)
        |> List.sortWith Date.compare
        |> List.head


expectedECDSignsOnMilestone : NominalDate -> NominalDate -> Maybe NominalDate -> List ECDSign
expectedECDSignsOnMilestone birthDate milestoneDate firstEncounterDateAfterMilestone =
    let
        ageWeeks =
            Date.diff Weeks birthDate milestoneDate

        ageMonths =
            ageInMonthsReached birthDate milestoneDate

        groupedSigns =
            Maybe.map (ageInMonthsReached birthDate) firstEncounterDateAfterMilestone
                |> groupedECDSigns ageMonths
    in
    ecdSignsFromGroupedSignsByAge ageWeeks ageMonths groupedSigns


ecdSignsFromGroupedSignsByAge : Int -> Int -> List (List ECDSign) -> List ECDSign
ecdSignsFromGroupedSignsByAge ageWeeks ageMonths groupedSigns =
    if ageWeeks < 5 then
        []

    else if ageWeeks < 13 then
        List.Extra.splitAt 1 groupedSigns
            |> Tuple.first
            |> List.concat

    else if ageMonths < 6 then
        List.Extra.splitAt 2 groupedSigns
            |> Tuple.first
            |> List.concat

    else if ageMonths < 15 then
        List.Extra.splitAt 3 groupedSigns
            |> Tuple.first
            |> List.concat

    else if ageMonths < 18 then
        List.Extra.splitAt 4 groupedSigns
            |> Tuple.first
            |> List.concat

    else if ageMonths < 24 then
        List.Extra.splitAt 5 groupedSigns
            |> Tuple.first
            |> List.concat

    else if ageMonths < 36 then
        List.Extra.splitAt 6 groupedSigns
            |> Tuple.first
            |> List.concat

    else if ageMonths < 48 then
        List.Extra.splitAt 7 groupedSigns
            |> Tuple.first
            |> List.concat

    else
        List.concat groupedSigns


groupedECDSigns : Int -> Maybe Int -> List (List ECDSign)
groupedECDSigns ageMonths ageMonthsAtLastAssessment =
    let
        ( from5Weeks, from13Weeks ) =
            Maybe.map
                (\ageMonthsLastAssessment ->
                    if ageMonthsLastAssessment >= 6 then
                        ( [], [] )

                    else
                        ( ecdSignsFrom5Weeks, ecdSignsFrom13Weeks )
                )
                ageMonthsAtLastAssessment
                |> Maybe.withDefault ( ecdSignsFrom5Weeks, ecdSignsFrom13Weeks )

        ecdSigns6To12Months =
            Maybe.map
                (\ageMonthsLastAssessment ->
                    if ageMonthsLastAssessment > 12 then
                        []

                    else if ageMonthsLastAssessment >= 9 then
                        ecdSigns6To12MonthsMajors

                    else if ageMonthsLastAssessment >= 6 then
                        if ageMonths > 12 then
                            []

                        else if ageMonths >= 9 then
                            ecdSigns6To12MonthsMajors

                        else
                            ecdSigns6To12MonthsMinors ++ ecdSigns6To12MonthsMajors

                    else
                        ecdSigns6To12MonthsMinors ++ ecdSigns6To12MonthsMajors
                )
                ageMonthsAtLastAssessment
                |> Maybe.withDefault (ecdSigns6To12MonthsMinors ++ ecdSigns6To12MonthsMajors)
    in
    [ from5Weeks
    , from13Weeks
    , ecdSigns6To12Months
    , ecdSignsFrom15Months
    , ecdSignsFrom18Months
    , ecdSignsFrom2Years
    , ecdSignsFrom3Years
    , ecdSignsFrom4Years
    ]


ageInMonthsAtLastAssessment : AssembledData -> Maybe Int
ageInMonthsAtLastAssessment assembled =
    assembled.person.birthDate
        |> Maybe.andThen
            (\birthDate ->
                let
                    lastECDAssessmentDate =
                        assembled.previousMeasurementsWithDates
                            |> List.filterMap
                                (\( date, ( _, measurements ) ) ->
                                    if isJust measurements.ecd then
                                        Just date

                                    else
                                        Nothing
                                )
                            |> List.head
                in
                Maybe.map
                    (ageInMonthsReached birthDate)
                    lastECDAssessmentDate
            )


ecdSignsFrom5Weeks : List ECDSign
ecdSignsFrom5Weeks =
    [ FollowMothersEyes
    , MoveArmsAndLegs
    ]


ecdSignsFrom13Weeks : List ECDSign
ecdSignsFrom13Weeks =
    [ RaiseHandsUp
    , Smile
    , RollSideways
    ]


ecdSigns6To12MonthsMinors : List ECDSign
ecdSigns6To12MonthsMinors =
    [ BringHandsToMouth
    , HoldHeadWithoutSupport
    , HoldAndShakeToys
    , ReactToSuddenSounds
    , UseConsonantSounds
    ]


ecdSigns6To12MonthsMajors : List ECDSign
ecdSigns6To12MonthsMajors =
    [ RespondToSoundWithSound
    , TurnHeadWhenCalled
    , SitWithoutSupport
    , SmileBack
    , RollTummyToBack
    , ReachForToys
    ]


ecdSignsFrom15Months : List ECDSign
ecdSignsFrom15Months =
    [ UseSimpleGestures
    , StandOnTheirOwn
    , CopyDuringPlay
    , SayMamaDada
    , CanHoldSmallObjects
    ]


ecdSignsFrom18Months : List ECDSign
ecdSignsFrom18Months =
    [ LooksWhenPointedAt
    , UseSingleWords
    , WalkWithoutHelp
    , PlayPretend
    , PointToThingsOfInterest
    ]


ecdSignsFrom2Years : List ECDSign
ecdSignsFrom2Years =
    [ UseShortPhrases
    , InterestedInOtherChildren
    , FollowSimpleInstructions
    , KickBall
    , PointAtNamedObjects
    ]


ecdSignsFrom3Years : List ECDSign
ecdSignsFrom3Years =
    [ DressThemselves
    , WashHandsGoToToiled
    , KnowsColorsAndNumbers
    , UseMediumPhrases
    , PlayMakeBelieve
    ]


ecdSignsFrom4Years : List ECDSign
ecdSignsFrom4Years =
    [ FollowThreeStepInstructions
    , StandOnOneFootFiveSeconds
    , UseLongPhrases
    , ShareWithOtherChildren
    , CountToTen
    ]


medicationTaskCompleted : NominalDate -> Site -> AssembledData -> MedicationTask -> Bool
medicationTaskCompleted currentDate site assembled task =
    let
        measurements =
            assembled.measurements

        taskExpected =
            expectMedicationTask currentDate site assembled
    in
    case task of
        TaskAlbendazole ->
            (not <| taskExpected TaskAlbendazole) || isJust measurements.albendazole

        TaskMebendezole ->
            (not <| taskExpected TaskMebendezole) || isJust measurements.mebendezole

        TaskVitaminA ->
            (not <| taskExpected TaskVitaminA) || isJust measurements.vitaminA


expectMedicationTask : NominalDate -> Site -> AssembledData -> MedicationTask -> Bool
expectMedicationTask currentDate site assembled task =
    let
        nextAdmnistrationData =
            getPreviousMeasurements assembled.previousMeasurementsWithDates
                |> nextMedicationAdmnistrationData currentDate site assembled.person
    in
    Dict.get task nextAdmnistrationData
        |> Maybe.map
            (\nextDate ->
                let
                    compare =
                        Date.compare nextDate currentDate
                in
                compare == LT || compare == EQ
            )
        |> Maybe.withDefault False


nextMedicationAdmnistrationData : NominalDate -> Site -> Person -> List WellChildMeasurements -> Dict MedicationTask NominalDate
nextMedicationAdmnistrationData currentDate site person measurements =
    List.filter (expectMedicationByAge currentDate site person) medicationTasks
        |> List.map
            (\medication ->
                case medication of
                    TaskAlbendazole ->
                        List.filterMap .albendazole measurements
                            |> latestAdministrationDateForMedicine
                            |> Maybe.map (\date -> ( TaskAlbendazole, Date.add Months 6 date ))
                            |> Maybe.withDefault ( TaskAlbendazole, currentDate )

                    TaskMebendezole ->
                        List.filterMap .mebendezole measurements
                            |> latestAdministrationDateForMedicine
                            |> Maybe.map (\date -> ( TaskMebendezole, Date.add Months 6 date ))
                            |> Maybe.withDefault ( TaskMebendezole, currentDate )

                    TaskVitaminA ->
                        List.filterMap .vitaminA measurements
                            |> latestAdministrationDateForMedicine
                            |> Maybe.map (\date -> ( TaskVitaminA, Date.add Months 6 date ))
                            |> Maybe.withDefault ( TaskVitaminA, currentDate )
            )
        |> Dict.fromList


expectMedicationByAge : NominalDate -> Site -> Person -> MedicationTask -> Bool
expectMedicationByAge currentDate site person task =
    personAgeInMonthsReached currentDate person
        |> Maybe.map
            (\ageMonths ->
                case site of
                    SiteBurundi ->
                        case task of
                            -- 6 months to 12 years.
                            TaskAlbendazole ->
                                ageMonths >= 6 && ageMonths < (12 * 12)

                            -- Never.
                            TaskMebendezole ->
                                False

                            -- 6 months to 6 years.
                            TaskVitaminA ->
                                ageMonths >= 6 && ageMonths < (6 * 12)

                    _ ->
                        case task of
                            -- 6 years to 12 years.
                            TaskAlbendazole ->
                                ageMonths >= (6 * 12) && ageMonths < (12 * 12)

                            -- 1 year to 6 years.
                            TaskMebendezole ->
                                ageMonths >= 12 && ageMonths < (6 * 12)

                            -- 6 months to 6 years.
                            TaskVitaminA ->
                                ageMonths >= 6 && ageMonths < (6 * 12)
            )
        |> Maybe.withDefault False


latestAdministrationDateForMedicine : List ( id, { a | value : AdministrationNote, dateMeasured : NominalDate } ) -> Maybe NominalDate
latestAdministrationDateForMedicine measurements =
    List.filterMap
        (Tuple.second
            >> (\measurement ->
                    if measurement.value == AdministeredToday then
                        Just measurement.dateMeasured

                    else
                        Nothing
               )
        )
        measurements
        |> List.head


medicationTasksCompletedFromTotal : NominalDate -> Site -> AssembledData -> MedicationData -> MedicationTask -> ( Int, Int )
medicationTasksCompletedFromTotal currentDate site assembled data task =
    let
        measurements =
            assembled.measurements

        ( _, tasks ) =
            case task of
                TaskAlbendazole ->
                    getMeasurementValueFunc measurements.albendazole
                        |> medicationAdministrationFormWithDefault data.albendazoleForm
                        |> medicationAdministrationFormInputsAndTasks English
                            currentDate
                            assembled.person
                            (albendazoleAdministrationFormConfig site)

                TaskMebendezole ->
                    getMeasurementValueFunc measurements.mebendezole
                        |> medicationAdministrationFormWithDefault data.mebendezoleForm
                        |> medicationAdministrationFormInputsAndTasks English
                            currentDate
                            assembled.person
                            (mebendezoleAdministrationFormConfig site)

                TaskVitaminA ->
                    getMeasurementValueFunc measurements.vitaminA
                        |> medicationAdministrationFormWithDefault data.vitaminAForm
                        |> medicationAdministrationFormInputsAndTasks English
                            currentDate
                            assembled.person
                            (vitaminAAdministrationFormConfig site)
    in
    resolveTasksCompletedFromTotal tasks


albendazoleAdministrationFormConfig : Site -> MedicationAdministrationFormConfig Msg
albendazoleAdministrationFormConfig site =
    { medication = Albendazole
    , setMedicationAdministeredMsg = SetAlbendazoleAdministered
    , setReasonForNonAdministration = SetAlbendazoleReasonForNonAdministration
    , resolveDosageAndIconFunc = resolveAlbendazoleDosageAndIcon site
    }


mebendezoleAdministrationFormConfig : Site -> MedicationAdministrationFormConfig Msg
mebendezoleAdministrationFormConfig site =
    { medication = Mebendezole
    , setMedicationAdministeredMsg = SetMebendezoleAdministered
    , setReasonForNonAdministration = SetMebendezoleReasonForNonAdministration
    , resolveDosageAndIconFunc = resolveMebendezoleDosageAndIcon site
    }


vitaminAAdministrationFormConfig : Site -> MedicationAdministrationFormConfig Msg
vitaminAAdministrationFormConfig site =
    { medication = VitaminA
    , setMedicationAdministeredMsg = SetVitaminAAdministered
    , setReasonForNonAdministration = SetVitaminAReasonForNonAdministration
    , resolveDosageAndIconFunc = resolveVitaminADosageAndIcon site
    }


resolveAlbendazoleDosageAndIcon : Site -> Language -> NominalDate -> Person -> Maybe ( String, String, String )
resolveAlbendazoleDosageAndIcon site language currentDate person =
    let
        helper =
            translate language Translate.AdministerAlbendazoleHelper
    in
    case site of
        SiteBurundi ->
            personAgeInMonthsReached currentDate person
                |> Maybe.map
                    (\ageMonths ->
                        if ageMonths < 24 then
                            ( "200 mg", "icon-pills", helper )

                        else
                            ( "400 mg", "icon-pills", helper )
                    )

        _ ->
            Just ( "400 mg", "icon-pills", helper )


resolveMebendezoleDosageAndIcon : Site -> Language -> NominalDate -> Person -> Maybe ( String, String, String )
resolveMebendezoleDosageAndIcon site language _ _ =
    case site of
        SiteBurundi ->
            Nothing

        _ ->
            Just ( "500 mg", "icon-pills", translate language Translate.AdministerMebendezoleHelper )


resolveVitaminADosageAndIcon : Site -> Language -> NominalDate -> Person -> Maybe ( String, String, String )
resolveVitaminADosageAndIcon site language currentDate person =
    personAgeInMonthsReached currentDate person
        |> Maybe.map
            (\ageMonths ->
                let
                    helper =
                        translate language Translate.AdministerVitaminAHelperPrenatal

                    bluePill =
                        ( "100,000 IU", "icon-capsule blue", helper )

                    redPill =
                        ( "200,000 IU", "icon-capsule red", helper )
                in
                case site of
                    SiteBurundi ->
                        if ageMonths < 12 then
                            bluePill

                        else
                            redPill

                    _ ->
                        if ageMonths < 18 then
                            bluePill

                        else
                            redPill
            )


nextStepsTaskCompleted :
    NominalDate
    -> ZScore.Model.Model
    -> Site
    -> EverySet SiteFeature
    -> Bool
    -> AssembledData
    -> ModelIndexedDb
    -> Pages.WellChild.Activity.Types.NextStepsTask
    -> Bool
nextStepsTaskCompleted currentDate zscores site features isChw data db task =
    let
        measurements =
            data.measurements

        taskExpected =
            expectNextStepsTask currentDate zscores site features isChw data db
    in
    case task of
        TaskContributingFactors ->
            (not <| taskExpected TaskContributingFactors) || isJust measurements.contributingFactors

        TaskHealthEducation ->
            (not <| taskExpected TaskHealthEducation) || isJust measurements.healthEducation

        TaskFollowUp ->
            (not <| taskExpected TaskFollowUp) || isJust measurements.followUp

        TaskSendToHC ->
            (not <| taskExpected TaskSendToHC) || isJust measurements.sendToHC

        TaskNextVisit ->
            (not <| taskExpected TaskNextVisit)
                || isJust measurements.nextVisit


expectNextStepsTask :
    NominalDate
    -> ZScore.Model.Model
    -> Site
    -> EverySet SiteFeature
    -> Bool
    -> AssembledData
    -> ModelIndexedDb
    -> Pages.WellChild.Activity.Types.NextStepsTask
    -> Bool
expectNextStepsTask currentDate zscores site features isChw assembled db task =
    case task of
        TaskContributingFactors ->
            if mandatoryNutritionAssessmentTasksCompleted currentDate assembled then
                -- Any assesment requires Next Steps tasks.
                generateNutritionAssessment currentDate zscores db assembled
                    |> List.isEmpty
                    |> not

            else
                False

        TaskHealthEducation ->
            expectNextStepsTask currentDate zscores site features isChw assembled db TaskContributingFactors
                || -- CHW should provide health education, if child is behind on vaccinatons.
                   ((assembled.encounter.encounterType /= PediatricCare)
                        && activityCompleted currentDate zscores site features isChw assembled db WellChildImmunisation
                        && isBehindOnVaccinationsByProgress currentDate site assembled.participant.person db
                   )

        TaskFollowUp ->
            expectNextStepsTask currentDate zscores site features isChw assembled db TaskContributingFactors

        TaskSendToHC ->
            expectNextStepsTask currentDate zscores site features isChw assembled db TaskContributingFactors
                || -- CHW should send patient to HC, if child is behind on vaccinatons.
                   ((assembled.encounter.encounterType /= PediatricCare)
                        && activityCompleted currentDate zscores site features isChw assembled db WellChildImmunisation
                        && isBehindOnVaccinationsByProgress currentDate site assembled.participant.person db
                   )

        TaskNextVisit ->
            activityCompleted currentDate zscores site features isChw assembled db WellChildNutritionAssessment
                -- Activities that affect determinating next visit date are
                -- either completed, or not shown at current visit.
                && activityCompleted currentDate zscores site features isChw assembled db WellChildImmunisation
                && activityCompleted currentDate zscores site features isChw assembled db WellChildECD
                && activityCompleted currentDate zscores site features isChw assembled db WellChildMedication
                && nextVisitRequired currentDate site assembled


immunisationTasksCompletedFromTotal :
    Language
    -> NominalDate
    -> Site
    -> AssembledData
    -> ImmunisationData
    -> Measurement.Model.ImmunisationTask
    -> ( Int, Int )
immunisationTasksCompletedFromTotal language currentDate site assembled data task =
    immunisationTaskToVaccineType task
        |> Maybe.map
            (\vaccineType ->
                let
                    form =
                        case vaccineType of
                            VaccineBCG ->
                                assembled.measurements.bcgImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.bcgForm

                            VaccineDTP ->
                                assembled.measurements.dtpImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.dtpForm

                            VaccineDTPStandalone ->
                                assembled.measurements.dtpStandaloneImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.dtpStandaloneForm

                            VaccineHPV ->
                                assembled.measurements.hpvImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.hpvForm

                            VaccineIPV ->
                                assembled.measurements.ipvImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.ipvForm

                            VaccineMR ->
                                assembled.measurements.mrImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.mrForm

                            VaccineOPV ->
                                assembled.measurements.opvImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.opvForm

                            VaccinePCV13 ->
                                assembled.measurements.pcv13Immunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.pcv13Form

                            VaccineRotarix ->
                                assembled.measurements.rotarixImmunisation
                                    |> getMeasurementValueFunc
                                    |> vaccinationFormWithDefault data.rotarixForm

                    ( _, tasksActive, tasksCompleted ) =
                        vaccinationFormDynamicContentAndTasks language currentDate site assembled vaccineType form
                in
                ( tasksActive, tasksCompleted )
            )
        |> Maybe.withDefault ( 0, 0 )


vaccinationFormDynamicContentAndTasks :
    Language
    -> NominalDate
    -> Site
    -> AssembledData
    -> WellChildVaccineType
    -> WellChildVaccinationForm
    -> ( List (Html Msg), Int, Int )
vaccinationFormDynamicContentAndTasks language currentDate site assembled vaccineType form =
    Maybe.map
        (\birthDate ->
            let
                config =
                    { birthDate = birthDate
                    , expectedDoses = expectedDoses
                    , dosesFromPreviousEncountersData = dosesFromPreviousEncountersData
                    , dosesFromCurrentEncounterData = dosesFromCurrentEncounterData
                    , setVaccinationFormViewModeMsg = SetVaccinationFormViewMode vaccineType
                    , setUpdatePreviousVaccinesMsg = SetUpdatePreviousVaccines vaccineType
                    , setWillReceiveVaccineTodayMsg = SetWillReceiveVaccineToday vaccineType
                    , setAdministrationNoteMsg = SetAdministrationNote vaccineType
                    , setVaccinationUpdateDateSelectorStateMsg = SetVaccinationUpdateDateSelectorState vaccineType
                    , setVaccinationUpdateDateMsg = SetVaccinationUpdateDate vaccineType
                    , saveVaccinationUpdateDateMsg = SaveVaccinationUpdateDate vaccineType
                    , deleteVaccinationUpdateDateMsg = DeleteVaccinationUpdateDate vaccineType
                    , nextVaccinationDataForVaccine = nextVaccinationDataForVaccine site assembled.person.birthDate vaccineType initialOpvAdministered
                    , getIntervalForVaccine = always (getIntervalForVaccine site vaccineType)
                    , firstDoseExpectedFrom =
                        initialVaccinationDateByBirthDate site
                            birthDate
                            initialOpvAdministered
                            assembled.vaccinationProgress
                            ( vaccineType, VaccineDoseFirst )

                    -- Only nurses at HC can administer vaccinations.
                    -- CHWs only record previous vaccinations given by nurses.
                    , suggestDoseToday = assembled.encounter.encounterType == PediatricCare
                    }

                initialOpvAdministered =
                    initialOpvAdministeredOnVaccinationForm birthDate assembled.vaccinationHistory assembled.vaccinationProgress form

                expectedDoses =
                    getAllDosesForVaccine site initialOpvAdministered vaccineType
                        |> List.filter
                            (\dose ->
                                expectVaccineDoseForPerson currentDate
                                    site
                                    assembled.person
                                    initialOpvAdministered
                                    assembled.vaccinationProgress
                                    ( vaccineType, dose )
                            )

                dosesFromPreviousEncountersData =
                    Dict.get vaccineType assembled.vaccinationHistory
                        |> Maybe.withDefault Dict.empty
                        |> Dict.toList

                dosesFromCurrentEncounterData =
                    Maybe.map2
                        (\doses dates ->
                            let
                                orderedDoses =
                                    EverySet.toList doses
                                        |> List.sortBy vaccineDoseToComparable

                                orderedDates =
                                    EverySet.toList dates
                                        |> List.sortWith Date.compare
                            in
                            List.Extra.zip orderedDoses orderedDates
                        )
                        form.administeredDoses
                        form.administrationDates
                        |> Maybe.withDefault []
            in
            Measurement.Utils.vaccinationFormDynamicContentAndTasks language
                currentDate
                site
                config
                (WellChildVaccine vaccineType)
                form
        )
        assembled.person.birthDate
        |> Maybe.withDefault ( [], 0, 1 )


nextStepsTasksCompletedFromTotal : Bool -> WellChildMeasurements -> NextStepsData -> Pages.WellChild.Activity.Types.NextStepsTask -> ( Int, Int )
nextStepsTasksCompletedFromTotal isChw measurements data task =
    case task of
        TaskContributingFactors ->
            let
                ( _, tasks ) =
                    getMeasurementValueFunc measurements.contributingFactors
                        |> contributingFactorsFormWithDefault data.contributingFactorsForm
                        |> contributingFactorsFormInputsAndTasks English
                            Pages.WellChild.Activity.Model.SetContributingFactorsSign
            in
            resolveTasksCompletedFromTotal tasks

        TaskHealthEducation ->
            let
                ( _, tasks ) =
                    getMeasurementValueFunc measurements.healthEducation
                        |> healthEducationFormWithDefault data.healthEducationForm
                        |> healthEducationFormInputsAndTasks English
                            Pages.WellChild.Activity.Model.SetProvidedEducationForDiagnosis
                            Pages.WellChild.Activity.Model.SetReasonForNotProvidingHealthEducation
            in
            resolveTasksCompletedFromTotal tasks

        TaskFollowUp ->
            let
                ( _, tasks ) =
                    getMeasurementValueFunc measurements.followUp
                        |> nutritionFollowUpFormWithDefault data.followUpForm
                        |> followUpFormInputsAndTasks English
                            []
                            Pages.WellChild.Activity.Model.SetFollowUpOption
            in
            resolveTasksCompletedFromTotal tasks

        TaskSendToHC ->
            let
                form =
                    getMeasurementValueFunc measurements.sendToHC
                        |> sendToHCFormWithDefault data.sendToHCForm

                ( _, tasks ) =
                    if isChw then
                        sendToFacilityInputsAndTasks English
                            FacilityHealthCenter
                            Pages.WellChild.Activity.Model.SetReferToHealthCenter
                            Pages.WellChild.Activity.Model.SetReasonForNonReferral
                            Pages.WellChild.Activity.Model.SetHandReferralForm
                            Nothing
                            form

                    else
                        referToProgramFormInputsAndTasks English
                            Pages.WellChild.Activity.Model.SetEnrollToNutritionProgram
                            Pages.WellChild.Activity.Model.SetReferToNutritionProgram
                            form
            in
            resolveTasksCompletedFromTotal tasks

        TaskNextVisit ->
            let
                form =
                    getMeasurementValueFunc measurements.nextVisit
                        |> nextVisitFormWithDefault data.nextVisitForm
            in
            ( taskAnyCompleted [ form.immunisationDate, form.pediatricVisitDate ]
            , 1
            )


nextStepsTasks : List Pages.WellChild.Activity.Types.NextStepsTask
nextStepsTasks =
    [ TaskContributingFactors, TaskHealthEducation, TaskSendToHC, TaskFollowUp, TaskNextVisit ]


nextVisitRequired : NominalDate -> Site -> AssembledData -> Bool
nextVisitRequired currentDate site assembled =
    let
        ( nextDateForImmunisationVisit, nextDateForPediatricVisit ) =
            generateNextVisitDates currentDate site assembled
    in
    isJust nextDateForImmunisationVisit || isJust nextDateForPediatricVisit


generateNextVisitDates : NominalDate -> Site -> AssembledData -> ( Maybe NominalDate, Maybe NominalDate )
generateNextVisitDates currentDate site assembled =
    let
        nextVisitDateForECD =
            generateNextDateForECDVisit currentDate assembled

        nextVisitDateForMedication =
            generateNextDateForMedicationVisit currentDate site assembled
    in
    ( generateNextDateForImmunisationVisit currentDate site assembled
    , Maybe.Extra.values [ nextVisitDateForECD, nextVisitDateForMedication ]
        |> List.sortWith Date.compare
        |> List.head
    )


generateNextDateForECDVisit : NominalDate -> AssembledData -> Maybe NominalDate
generateNextDateForECDVisit currentDate assembled =
    assembled.person.birthDate
        |> Maybe.andThen
            (\birthDate ->
                let
                    noRemainingSigns =
                        List.isEmpty <| generateRemianingECDSignsAfterCurrentEncounter currentDate assembled
                in
                resolveNextDateForECDVisit currentDate birthDate noRemainingSigns
            )


{-| Resolves the date for the next ECD visit from the child's birth date and
whether the current milestone's signs are all done. Extracted from
generateNextDateForECDVisit so the ladder can be unit tested without an
AssembledData value.

Each rung matches an ECD sign group that becomes assessable at that age.

-}
resolveNextDateForECDVisit : NominalDate -> NominalDate -> Bool -> Maybe NominalDate
resolveNextDateForECDVisit currentDate birthDate noRemainingSigns =
    let
        ageWeeks =
            Date.diff Weeks birthDate currentDate
    in
    if ageWeeks < 6 then
        -- Since 6 weeks question appear from age of 5 weeks,
        -- we check if they were completed then.
        -- If so, we schedule next ECD visit to following
        -- milestone, which is at 14 weeks.
        if ageWeeks == 5 && noRemainingSigns then
            Just <| Date.add Weeks 14 birthDate

        else
            Just <| Date.add Weeks 6 birthDate

    else
        let
            sixMonths =
                Date.add Months 6 birthDate
        in
        if ageWeeks < 14 then
            -- Since 14 weeks question appear from age of 13 weeks,
            -- we check if they were completed then.
            -- If so, we schedule next ECD visit to following
            -- milestone, which is at 6 months.
            if ageWeeks == 13 && noRemainingSigns then
                Just sixMonths

            else
                Just <| Date.add Weeks 14 birthDate

        else
            let
                afterLastMilestone =
                    if noRemainingSigns then
                        Nothing

                    else
                        Just <| Date.add Months 6 currentDate
            in
            [ sixMonths
            , Date.add Months 15 birthDate
            , Date.add Months 18 birthDate
            , Date.add Years 2 birthDate
            , Date.add Years 3 birthDate
            , Date.add Years 4 birthDate
            ]
                |> List.Extra.find (isBeforeMilestone currentDate)
                |> Maybe.Extra.orElse afterLastMilestone


{-| Compares dates rather than ages. On a month-end day a child can reach a
milestone while their age, counted in whole months, is still one short.
-}
isBeforeMilestone : NominalDate -> NominalDate -> Bool
isBeforeMilestone currentDate milestone =
    Date.compare currentDate milestone == LT


generateNextDateForMedicationVisit : NominalDate -> Site -> AssembledData -> Maybe NominalDate
generateNextDateForMedicationVisit currentDate site assembled =
    assembled.person.birthDate
        |> Maybe.andThen
            (\birthDate ->
                resolveNextDateForMedicationVisitUnderSixMonths currentDate birthDate
                    |> Maybe.Extra.orElseLazy
                        (\() ->
                            let
                                measurements =
                                    assembled.measurements :: getPreviousMeasurements assembled.previousMeasurementsWithDates

                                nextDate =
                                    nextMedicationAdmnistrationData currentDate site assembled.person measurements
                                        |> Dict.values
                                        |> List.sortWith Date.compare
                                        |> List.reverse
                                        |> List.head
                            in
                            Maybe.map
                                (\date ->
                                    let
                                        compared =
                                            Date.compare date currentDate
                                    in
                                    if compared == LT || compared == EQ then
                                        -- Next date already passed, or, it's due today.
                                        -- Per requirements, we schedule next date as if medication
                                        -- was administered today.
                                        Date.add Months 6 currentDate

                                    else
                                        date
                                )
                                nextDate
                        )
            )


{-| When a child is younger than 6 months, the visit is set to the age of
6 months. Nothing means the child has reached that age.
-}
resolveNextDateForMedicationVisitUnderSixMonths : NominalDate -> NominalDate -> Maybe NominalDate
resolveNextDateForMedicationVisitUnderSixMonths currentDate birthDate =
    let
        sixMonths =
            Date.add Months 6 birthDate
    in
    if isBeforeMilestone currentDate sixMonths then
        Just sixMonths

    else
        Nothing


generateNextDateForImmunisationVisit : NominalDate -> Site -> AssembledData -> Maybe NominalDate
generateNextDateForImmunisationVisit currentDate site assembled =
    generateFutureVaccinationsData currentDate site assembled.person.birthDate assembled.person.gender True assembled.vaccinationProgress
        |> resolveNextDateForImmunisationVisit currentDate


{-| Resolves the date for next immunisation visit from the pending
vaccinations data (as generated by generateFutureVaccinationsData).
Extracted from generateNextDateForImmunisationVisit so the selection
logic can be unit tested.
-}
resolveNextDateForImmunisationVisit : NominalDate -> List ( WellChildVaccineType, Maybe ( VaccineDose, NominalDate ) ) -> Maybe NominalDate
resolveNextDateForImmunisationVisit currentDate futureVaccinationsData =
    let
        -- If there're only 6 months interval vaccines (which are given at older age),
        -- we'll suggested most recent date.
        -- Otherwise, there's a vaccine with 28 days interval, so, per requirements,
        -- when there are several vaccines, we select the latest date - to be able to
        -- administer all in a single encounter.
        -- We do not want to wait 6 months, if we need to administer a vaccine
        -- that needs only 28 days interval.
        ( longIntervalVaccinesData, shortIntervalVaccinesData ) =
            List.partition
                (\( vaccineType, _ ) ->
                    List.member vaccineType [ VaccineMR, VaccineHPV ]
                )
                futureVaccinationsData

        -- Emptiness is decided on the extracted dates, and not on the
        -- partitioned tuples: generateFutureVaccinationsData emits a
        -- (vaccineType, Nothing) tuple for every completed vaccine cycle,
        -- so the tuple lists are never empty.
        longIntervalVaccinesDates =
            List.filterMap (Tuple.second >> Maybe.map Tuple.second) longIntervalVaccinesData

        shortIntervalVaccinesDates =
            List.filterMap (Tuple.second >> Maybe.map Tuple.second) shortIntervalVaccinesData

        ( nextVisitDate, interval, unit ) =
            if List.isEmpty shortIntervalVaccinesDates then
                ( longIntervalVaccinesDates
                    |> List.sortWith Date.compare
                    -- Get the earliest of all dates.
                    |> List.head
                , 6
                , Months
                )

            else
                let
                    -- There can be a situation where IPV vaccine is to
                    -- be administered on a later date (first given at 14 weeks).
                    -- We avoid this situation, and consider only dates that
                    -- are due within a month.
                    datesDueWithinMonth =
                        List.filter
                            (\administrationDate ->
                                Date.diff Days currentDate administrationDate < 30
                            )
                            shortIntervalVaccinesDates
                in
                if List.isEmpty datesDueWithinMonth then
                    -- No pending dose is due within a month. Fall back to the
                    -- earliest pending dose (short or long interval), so the
                    -- visit is suggested for when the first vaccine becomes due.
                    List.map (\date -> ( date, 28, Days )) shortIntervalVaccinesDates
                        ++ List.map (\date -> ( date, 6, Months )) longIntervalVaccinesDates
                        |> List.sortWith (\( date1, _, _ ) ( date2, _, _ ) -> Date.compare date1 date2)
                        |> List.head
                        |> Maybe.map (\( date, fallbackInterval, fallbackUnit ) -> ( Just date, fallbackInterval, fallbackUnit ))
                        |> Maybe.withDefault ( Nothing, 28, Days )

                else
                    ( datesDueWithinMonth
                        |> List.sortWith Date.compare
                        -- Get the latest of all dates.
                        |> List.reverse
                        |> List.head
                    , 28
                    , Days
                    )
    in
    -- If we see that next suggested date already passed, or is set for today,
    -- per requirements, we set next visit to 1 vaccine interval from current date.
    Maybe.map
        (\nextDate ->
            if Date.compare nextDate currentDate /= GT then
                Date.add unit interval currentDate

            else
                nextDate
        )
        nextVisitDate


{-| A saved Next Visit with its dates worked out again from the encounter's
current measurements, after one of them was corrected.
-}
refreshNextVisitValue : NominalDate -> Site -> AssembledData -> NextVisitValue -> NextVisitValue
refreshNextVisitValue currentDate site assembled value =
    let
        ( immunisationDate, pediatricVisitDate ) =
            generateNextVisitDates currentDate site assembled
    in
    { value
        | immunisationDate = immunisationDate
        , asapImmunisationDate = generateASAPImmunisationDate currentDate site assembled
        , pediatricVisitDate = pediatricVisitDate
    }


{-| The purpose here is to find ou if patient is behind on immunisations.
If so, what was the date from which the lag started.
If not, on which date we'll need to administer next vaccination (of any type).
-}
generateASAPImmunisationDate : NominalDate -> Site -> AssembledData -> Maybe NominalDate
generateASAPImmunisationDate currentDate site assembled =
    generateFutureVaccinationsData currentDate
        site
        assembled.person.birthDate
        assembled.person.gender
        False
        assembled.vaccinationProgress
        |> List.filterMap (Tuple.second >> Maybe.map Tuple.second)
        |> List.sortWith Date.compare
        -- Get the most recent of all dates.
        |> List.head


nextVisitFormWithDefault : NextVisitForm -> Maybe NextVisitValue -> NextVisitForm
nextVisitFormWithDefault form saved =
    saved
        |> unwrap
            form
            (\value ->
                { immunisationDate = or form.immunisationDate value.immunisationDate
                , asapImmunisationDate = or form.asapImmunisationDate value.asapImmunisationDate
                , pediatricVisitDate = or form.pediatricVisitDate value.pediatricVisitDate
                , resolutionDate = or form.resolutionDate value.resolutionDate
                }
            )


toNextVisitValueWithDefault : Maybe NextVisitValue -> NextVisitForm -> Maybe NextVisitValue
toNextVisitValueWithDefault saved form =
    nextVisitFormWithDefault form saved
        |> toNextVisitValue


toNextVisitValue : NextVisitForm -> Maybe NextVisitValue
toNextVisitValue form =
    Just <|
        NextVisitValue
            form.immunisationDate
            form.asapImmunisationDate
            form.pediatricVisitDate
            form.resolutionDate



-- HELPER FUNCTIONS


resolvePreviousMaybeValue : AssembledData -> (WellChildMeasurements -> Maybe ( id, WellChildMeasurement a )) -> (a -> Maybe b) -> Maybe b
resolvePreviousMaybeValue assembled measurementFunc valueFunc =
    -- previousMeasurementsWithDates is sorted most recent first, so the head is
    -- the latest previous encounter where the value was recorded.
    assembled.previousMeasurementsWithDates
        |> List.filterMap
            (Tuple.second
                >> Tuple.second
                >> measurementFunc
                >> Maybe.andThen (Tuple.second >> .value >> valueFunc)
            )
        |> List.head
