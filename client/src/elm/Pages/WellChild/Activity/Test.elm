module Pages.WellChild.Activity.Test exposing (all)

import App.Model
import AssocList as Dict
import Backend.Entities exposing (WellChildEarlierVisitsId)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..))
import Backend.Measurement.Model
    exposing
        ( AdministrationNote(..)
        , BirthDefect(..)
        , ChildNutritionSign(..)
        , DeliveryComplication(..)
        , ECDSign(..)
        , HeadCircumferenceInCm(..)
        , HeightInCm(..)
        , MeasurementNote(..)
        , MuacInCm(..)
        , NutritionAssessment(..)
        , PregnancySummarySign(..)
        , PregnancySummaryValue
        , VaccinationValue
        , VaccineDose(..)
        , WeightInGrm(..)
        , WeightInKg(..)
        , WellChildEarlierVisits
        , WellChildVaccineType(..)
        )
import Backend.Measurement.Utils exposing (getMeasurementValueFunc, mergeEarlierVisits)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.NutritionEncounter.Utils exposing (resolvePreviousValuesSetForChild)
import Backend.Person.Model exposing (Person)
import Backend.Person.Utils exposing (ageInMonthsReached)
import Backend.WellChildActivity.Model exposing (WellChildActivity(..))
import Backend.WellChildEncounter.Model exposing (WellChildEncounterType(..))
import Date exposing (Date)
import EverySet exposing (EverySet)
import Expect
import Html exposing (div)
import Http
import Json.Encode
import List.Extra
import Measurement.Model exposing (HeightLabel(..), ImmunisationTask(..), RangedMeasurement(..), emptyHeightForm, emptyMuacForm, emptyVaccinationForm, emptyWeightForm)
import Measurement.Utils exposing (toVaccinationValueWithDefault, vaccinationFormWithDefault)
import Pages.Report.Utils exposing (earlierVisitsChartData)
import Pages.Utils exposing (maybeToBoolTask, resolveTasksCompletedFromTotal)
import Pages.WellChild.Activity.Model exposing (Model, Msg(..), PregnancySummaryForm, WarningPopupType(..), emptyEarlierVisitForm, emptyModel, emptyPregnancySummaryForm)
import Pages.WellChild.Activity.Types exposing (EarlierVisitError(..), MedicationTask(..), NutritionAssessmentTask(..))
import Pages.WellChild.Activity.Update exposing (update)
import Pages.WellChild.Activity.Utils
    exposing
        ( activityCompleted
        , earlierVisitsAfterRemoval
        , earlierVisitsToSave
        , expectEarlierVisits
        , expectMedicationByAge
        , expectedECDSignsOnMilestone
        , firstStandardPediatricVisitDate
        , generateASAPImmunisationDate
        , generateNextDateForImmunisationVisit
        , generateNextVisitDates
        , generateNutritionAssessment
        , headCircumferenceFormAndTasks
        , headCircumferenceFormWithDefault
        , immunisationTasksCompletedFromTotal
        , mandatoryNutritionAssessmentTasksCompleted
        , nextVisitFormWithDefault
        , nutritionAssessmentTaskCompleted
        , nutritionAssessmentTasksCompletedFromTotal
        , nutritionAssessmentTasksOnDisplay
        , pregnancySummaryFormWithDefault
        , pregnancySummaryMeasurementsOutOfRange
        , refreshNextVisitValue
        , resolveFirstEncounterDateAfterMilestone
        , resolveHeightLabel
        , resolveNextDateForECDVisit
        , resolveNextDateForMedicationVisitUnderSixMonths
        , resolvePreviousMaybeValue
        , toHeadCircumferenceValueWithDefault
        , toPregnancySummaryValueWithDefault
        , validateEarlierVisit
        )
import Pages.WellChild.Activity.View
import Pages.WellChild.Encounter.Model exposing (AssembledData)
import Pages.WellChild.Encounter.Utils exposing (allowEndingEncounter, generateAssembledData)
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..), SiteFeature(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, classes, containing, tag, text)
import TestFixtures
    exposing
        ( WeightPlace(..)
        , childWeight
        , dbWithChildWeights
        , dbWithWellChildVisits
        , earlierVisit
        , earlierVisitsRecord
        , emptyNutritionAssessmentVisit
        , emptyWellChildMeasurements
        , expectDoseInHistory
        , expectSaveEnabled
        , expectYesAnswerSends
        , followUpRecordId
        , followUpRewritten
        , linearWeightForAgeZScores
        , rewritesOutcome
        , signsRecordId
        , signsRewritten
        , testChild
        , testParticipant
        , testPerson
        , vaccinationQuestionPrevious
        , vaccinationQuestionToday
        , visitFollowUpValue
        , visitSignsValue
        , vitalsValueWith
        , wrapMeasurement
        , wrapMeasurementWithId
        )
import Time
import Translate
import Translate.Model exposing (Language(..))
import ZScore.Model
import ZScore.Test
import ZScore.Utils


all : Test
all =
    describe "Pages.WellChild.Activity"
        [ ageInMonthsReachedTests
        , resolveFirstEncounterDateAfterMilestoneTests
        , resolveNextDateForECDVisitTests
        , nextECDVisitOnMonthEndTests
        , nextECDVisitWeekMilestonesTests
        , resolveNextDateForMedicationVisitUnderSixMonthsTests
        , pregnancySummaryFormWithDefaultTests
        , pregnancySummaryChecklistTests
        , pregnancySummaryOpenChecklistTests
        , pregnancySummaryMeasurementsOutOfRangeTests
        , nutritionAssessmentGateTests
        , dtpStandaloneSaveTests
        , resolvePreviousMaybeValueTests
        , previousHeadCircumferenceTests
        , headCircumferenceNotTakenTests
        , doseFallingDueTodayTests
        , nextVisitAfterCorrectionTests
        , nutritionAssessmentRewritesTests
        , wellChildAssessedAsTodayTests
        , heightLabelTests
        , heightWordingOnScreenTests
        , expectEarlierVisitsTests
        , validateEarlierVisitTests
        , firstStandardPediatricVisitDateTests
        , earlierVisitsToSaveTests
        , fourEarlierVisitsTests
        , earlierVisitsTaskInRowTests
        , earlierVisitsTaskIsOptionalTests
        , earlierVisitsTaskOnScreenTests
        , earlierVisitsAfterRemovalTests
        , correctOrRemoveEarlierVisitTests
        , earlierVisitsBeforeFirstVisitTests
        ]


{-| The head circumference form shows the child's last measured value. A
visit where it was not taken stores 0 cm with a note, and is skipped.
-}
previousHeadCircumferenceTests : Test
previousHeadCircumferenceTests =
    let
        currentDate =
            Date.fromCalendarDate 2026 Time.Jul 27

        childId =
            toEntityUuid "child"

        participantId =
            toEntityUuid "participant"

        dateMonthsAgo monthsAgo =
            Date.add Date.Months -monthsAgo currentDate

        encounterId monthsAgo =
            toEntityUuid ("encounter-" ++ String.fromInt monthsAgo)

        -- Each visit is (months ago, cm, notes).
        previousHeadCircumference visits =
            { emptyModelIndexedDb
                | individualParticipantsByPerson =
                    Dict.singleton childId
                        (Success <|
                            Dict.singleton participantId (testParticipant (dateMonthsAgo 12) WellChildEncounter)
                        )
                , wellChildEncountersByParticipant =
                    Dict.singleton participantId
                        (Success <|
                            Dict.fromList <|
                                List.map
                                    (\( monthsAgo, _, _ ) ->
                                        ( encounterId monthsAgo
                                        , Backend.WellChildEncounter.Model.emptyWellChildEncounter participantId
                                            (dateMonthsAgo monthsAgo)
                                            Backend.WellChildEncounter.Model.PediatricCare
                                            Nothing
                                        )
                                    )
                                    visits
                        )
                , wellChildMeasurements =
                    Dict.fromList <|
                        List.map
                            (\( monthsAgo, cm, notes ) ->
                                ( encounterId monthsAgo
                                , Success
                                    { emptyWellChildMeasurements
                                        | headCircumference =
                                            wrapMeasurement (dateMonthsAgo monthsAgo)
                                                { headCircumference = HeadCircumferenceInCm cm
                                                , notes = EverySet.fromList notes
                                                }
                                    }
                                )
                            )
                            visits
            }
                |> resolvePreviousValuesSetForChild currentDate SiteRwanda childId
                |> .headCircumference
    in
    describe "previous head circumference"
        [ test "is the last measured value" <|
            \_ ->
                previousHeadCircumference [ ( 2, 44, [ NoMeasurementNotes ] ), ( 1, 45, [ NoMeasurementNotes ] ) ]
                    |> Expect.equal (Just 45)
        , test "skips a later visit where it was not taken" <|
            \_ ->
                previousHeadCircumference [ ( 2, 44, [ NoMeasurementNotes ] ), ( 1, 0, [ NoteNotTaken ] ) ]
                    |> Expect.equal (Just 44)
        , test "is empty when it was never taken" <|
            \_ ->
                previousHeadCircumference [ ( 1, 0, [ NoteNotTaken ] ) ]
                    |> Expect.equal Nothing
        ]


{-| Taps on the head circumference "not taken" box, on the page of a visit
where the measurement was saved earlier, or not saved yet. "Not taken" is
stored as 0 cm with a note.
-}
headCircumferenceNotTakenTests : Test
headCircumferenceNotTakenTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Dec 21

        encounterId =
            toEntityUuid "encounter"

        savedNotTaken =
            Just { headCircumference = HeadCircumferenceInCm 0, notes = EverySet.singleton NoteNotTaken }

        savedTaken =
            Just { headCircumference = HeadCircumferenceInCm 44, notes = EverySet.singleton NoMeasurementNotes }

        dbWith saved =
            { emptyModelIndexedDb
                | wellChildMeasurements =
                    Dict.singleton encounterId
                        (Success { emptyWellChildMeasurements | headCircumference = Maybe.andThen (wrapMeasurement today) saved })
            }

        -- The page's own form after the given messages, from a fresh page.
        formAfter saved msgs =
            List.foldl
                (\msg model ->
                    let
                        ( updated, _, _ ) =
                            update today SiteRwanda encounterId (dbWith saved) msg model
                    in
                    updated
                )
                emptyModel
                msgs
                |> .nutritionAssessmentData
                |> .headCircumferenceForm

        shownAfter saved msgs =
            headCircumferenceFormWithDefault (formAfter saved msgs) saved

        -- Whether the box is ticked, and the value the form holds.
        stateAfter saved msgs =
            shownAfter saved msgs
                |> (\form -> ( form.measurementNotTaken == Just True, form.headCircumference ))

        storedAfter saved msgs =
            toHeadCircumferenceValueWithDefault saved (formAfter saved msgs)

        renderedAfter saved msgs =
            shownAfter saved msgs
                |> headCircumferenceFormAndTasks English Nothing Nothing
                |> Tuple.first
                |> div []
                |> Query.fromHtml

        inputs =
            Query.findAll [ class "form-input", class "head-circumference" ]
    in
    describe "the head circumference \"not taken\" box"
        [ describe "On a reopened Well Child head circumference saved as \"not taken\", the first tap on the box clears it and a value can be entered"
            [ test "the box is ticked and there is no input before the first tap" <|
                \_ ->
                    Expect.all
                        [ \_ -> stateAfter savedNotTaken [] |> Expect.equal ( True, Just 0 )
                        , \_ -> renderedAfter savedNotTaken [] |> inputs |> Query.count (Expect.equal 0)
                        ]
                        ()
            , test "the first tap clears the box and leaves no value" <|
                \_ ->
                    stateAfter savedNotTaken [ ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal ( False, Nothing )
            , test "the first tap brings the input on screen" <|
                \_ ->
                    renderedAfter savedNotTaken [ ToggleHeadCircumferenceNotTaken ]
                        |> inputs
                        |> Query.count (Expect.equal 1)
            , test "after the first tap there is nothing to save until a value is entered" <|
                \_ ->
                    storedAfter savedNotTaken [ ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal Nothing
            , test "a value entered after the first tap is saved as taken" <|
                \_ ->
                    storedAfter savedNotTaken [ ToggleHeadCircumferenceNotTaken, SetHeadCircumference "45.5" ]
                        |> Expect.equal (Just { headCircumference = HeadCircumferenceInCm 45.5, notes = EverySet.singleton NoMeasurementNotes })
            , test "a second tap ticks the box again" <|
                \_ ->
                    stateAfter savedNotTaken [ ToggleHeadCircumferenceNotTaken, ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal ( True, Just 0 )
            , test "saved again without a tap, it is still \"not taken\"" <|
                \_ ->
                    storedAfter savedNotTaken []
                        |> Expect.equal savedNotTaken
            ]
        , describe "saved with a value"
            [ test "the first tap ticks the box, and \"not taken\" is saved" <|
                \_ ->
                    Expect.all
                        [ \_ -> stateAfter savedTaken [ ToggleHeadCircumferenceNotTaken ] |> Expect.equal ( True, Just 0 )
                        , \_ -> storedAfter savedTaken [ ToggleHeadCircumferenceNotTaken ] |> Expect.equal savedNotTaken
                        ]
                        ()
            , test "the second tap clears the box, and the old value does not come back" <|
                \_ ->
                    stateAfter savedTaken [ ToggleHeadCircumferenceNotTaken, ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal ( False, Nothing )
            ]
        , describe "not saved yet"
            [ test "the first tap ticks the box" <|
                \_ ->
                    stateAfter Nothing [ ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal ( True, Just 0 )
            , test "the second tap clears it" <|
                \_ ->
                    stateAfter Nothing [ ToggleHeadCircumferenceNotTaken, ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal ( False, Nothing )
            , test "a tap after a value was typed ticks the box" <|
                \_ ->
                    stateAfter Nothing [ SetHeadCircumference "45", ToggleHeadCircumferenceNotTaken ]
                        |> Expect.equal ( True, Just 0 )
            ]
        ]


resolvePreviousMaybeValueTests : Test
resolvePreviousMaybeValueTests =
    let
        currentDate =
            Date.fromCalendarDate 2026 Time.Jul 27

        dateMonthsAgo monthsAgo =
            Date.add Date.Months -monthsAgo currentDate

        rowAt monthsAgo measurements =
            ( dateMonthsAgo monthsAgo
            , ( toEntityUuid ("prev-encounter-" ++ String.fromInt monthsAgo), measurements )
            )

        withTemperature temperature =
            let
                vitalsValue =
                    vitalsValueWith 120 80
            in
            { emptyWellChildMeasurements
                | vitals = wrapMeasurement currentDate { vitalsValue | bodyTemperature = Just temperature }
            }

        -- The history is passed most recent first, the order
        -- generatePreviousMeasurements produces.
        resolveTemperatureWith previous =
            resolvePreviousMaybeValue
                { id = toEntityUuid "current-encounter"
                , encounter =
                    Backend.WellChildEncounter.Model.emptyWellChildEncounter
                        (toEntityUuid "participant")
                        currentDate
                        Backend.WellChildEncounter.Model.PediatricCare
                        Nothing
                , participant = testParticipant currentDate WellChildEncounter
                , person = testPerson
                , measurements = emptyWellChildMeasurements
                , previousMeasurementsWithDates = previous
                , vaccinationHistory = Dict.empty
                , vaccinationProgress = Dict.empty
                }
                .vitals
                .bodyTemperature
    in
    describe "resolvePreviousMaybeValue"
        [ test "the previous value is the most recent recorded one" <|
            \_ ->
                resolveTemperatureWith
                    [ rowAt 1 (withTemperature 37.5)
                    , rowAt 2 (withTemperature 36.5)
                    ]
                    |> Expect.equal (Just 37.5)
        , test "an encounter where the value was not recorded is skipped" <|
            \_ ->
                resolveTemperatureWith
                    [ rowAt 1 { emptyWellChildMeasurements | vitals = wrapMeasurement (dateMonthsAgo 1) (vitalsValueWith 120 80) }
                    , rowAt 2 (withTemperature 36.5)
                    ]
                    |> Expect.equal (Just 36.5)
        ]


{-| What the Save action of a Nutrition Assessment task does with a measurement
that is outside the range it can take.

The measurement is named on a popup and nothing is saved. The task is left as it
is, so the measurement can be entered again.

-}
nutritionAssessmentGateTests : Test
nutritionAssessmentGateTests =
    let
        modelWith height muac weight =
            let
                data =
                    emptyModel.nutritionAssessmentData
            in
            { emptyModel
                | nutritionAssessmentData =
                    { data
                        | heightForm = { emptyHeightForm | height = height }
                        , muacForm = { emptyMuacForm | muac = muac }
                        , weightForm = { emptyWeightForm | weight = weight }
                    }
            }

        encounterId =
            toEntityUuid "encounter"

        run model msg =
            update (Date.fromCalendarDate 2026 Time.Jul 27)
                SiteRwanda
                encounterId
                emptyModelIndexedDb
                msg
                model

        preSave model msg =
            let
                ( updatedModel, _, appMsgs ) =
                    run model msg
            in
            ( updatedModel.warningPopupState, List.isEmpty appMsgs )

        encounterMsgs model msg =
            let
                ( _, _, appMsgs ) =
                    run model msg
            in
            appMsgs

        encounterMsg =
            Backend.Model.MsgWellChildEncounter encounterId
                >> App.Model.MsgIndexedDb

        person =
            toEntityUuid "person"

        withHeadCircumference headCircumference notTaken =
            let
                data =
                    emptyModel.nutritionAssessmentData

                form =
                    data.headCircumferenceForm
            in
            { emptyModel
                | nutritionAssessmentData =
                    { data
                        | headCircumferenceForm =
                            { form | headCircumference = Just headCircumference, measurementNotTaken = Just notTaken }
                    }
            }
    in
    describe "the Nutrition Assessment save gate"
        [ test "a height outside the range names it and saves nothing" <|
            \_ ->
                preSave (modelWith (Just 1050) Nothing Nothing)
                    (PreSaveHeight EverySet.empty person Nothing Nothing)
                    |> Expect.equal ( Just (PopupMeasurementOutOfRange [ MeasurementHeight ]), True )
        , test "a weight outside the range names it and saves nothing" <|
            \_ ->
                preSave (modelWith Nothing Nothing (Just 850))
                    (PreSaveWeight EverySet.empty person Nothing Nothing)
                    |> Expect.equal ( Just (PopupMeasurementOutOfRange [ MeasurementWeight ]), True )
        , test "a MUAC outside the range names it and saves nothing" <|
            \_ ->
                preSave (modelWith Nothing (Just 125) Nothing)
                    (PreSaveMuac person Nothing Nothing)
                    |> Expect.equal ( Just (PopupMeasurementOutOfRange [ MeasurementMuac ]), True )
        , test "a height within the range shows no popup and goes on to save" <|
            \_ ->
                preSave (modelWith (Just 105) Nothing Nothing)
                    (PreSaveHeight EverySet.empty person Nothing Nothing)
                    |> Expect.equal ( Nothing, False )
        , test "a MUAC within the range shows no popup and goes on to save" <|
            \_ ->
                preSave (modelWith Nothing (Just 12.5) Nothing)
                    (PreSaveMuac person Nothing Nothing)
                    |> Expect.equal ( Nothing, False )
        , test "a head circumference typed as 0 names it and saves nothing" <|
            \_ ->
                preSave (withHeadCircumference 0 False)
                    (PreSaveHeadCircumference person (Just -30) Nothing Nothing)
                    |> Expect.equal ( Just (PopupMeasurementOutOfRange [ MeasurementHeadCircumference ]), True )
        , test "a head circumference in millimetres names it and saves nothing" <|
            \_ ->
                preSave (withHeadCircumference 450 False)
                    (PreSaveHeadCircumference person (Just 200) Nothing Nothing)
                    |> Expect.equal ( Just (PopupMeasurementOutOfRange [ MeasurementHeadCircumference ]), True )
        , test "a head circumference not taken shows no popup and goes on to save" <|
            \_ ->
                preSave (withHeadCircumference 0 True)
                    (PreSaveHeadCircumference person Nothing Nothing Nothing)
                    |> Expect.equal ( Nothing, False )
        , test "a head circumference within the range shows no popup and goes on to save" <|
            \_ ->
                preSave (withHeadCircumference 45 False)
                    (PreSaveHeadCircumference person (Just 0.2) Nothing Nothing)
                    |> Expect.equal ( Nothing, False )
        , test "a head circumference with a normal z-score clears the cephaly warnings" <|
            \_ ->
                encounterMsgs (withHeadCircumference 45 False)
                    (PreSaveHeadCircumferenceWarning person (Just 0.2) Nothing Nothing)
                    |> List.member (encounterMsg Backend.WellChildEncounter.Model.ClearHeadCircumferenceWarnings)
                    |> Expect.equal True
        , test "a head circumference with a high z-score clears nothing" <|
            \_ ->
                encounterMsgs (withHeadCircumference 55 False)
                    (PreSaveHeadCircumferenceWarning person (Just 3.5) Nothing Nothing)
                    |> List.member (encounterMsg Backend.WellChildEncounter.Model.ClearHeadCircumferenceWarnings)
                    |> Expect.equal False
        ]


pregnancySummaryMeasurementsOutOfRangeTests : Test
pregnancySummaryMeasurementsOutOfRangeTests =
    let
        lengthForm available length =
            { emptyPregnancySummaryForm
                | birthLengthAvailable = available
                , birthLength = Maybe.map HeightInCm length
            }

        apgarForm available one five =
            { emptyPregnancySummaryForm
                | apgarScoresAvailable = available
                , apgarOneMin = one
                , apgarFiveMin = five
            }

        outOfRange =
            pregnancySummaryMeasurementsOutOfRange SiteRwanda
    in
    describe "pregnancySummaryMeasurementsOutOfRange"
        [ describe "the birth length"
            -- A newborn's length is around 50cm. The height range used elsewhere
            -- runs to 250cm, which is a grown adult, so birth length has its own.
            [ test "an ordinary birth length is in range" <|
                \_ ->
                    outOfRange (lengthForm (Just True) (Just 50))
                        |> Expect.equal []
            , test "a length entered in metres is out of range" <|
                \_ ->
                    outOfRange (lengthForm (Just True) (Just 0.5))
                        |> Expect.equal [ MeasurementBirthLength ]
            , test "a length entered in millimetres is out of range" <|
                \_ ->
                    outOfRange (lengthForm (Just True) (Just 500))
                        |> Expect.equal [ MeasurementBirthLength ]
            , test "the ends of the range are accepted" <|
                \_ ->
                    ( outOfRange (lengthForm (Just True) (Just 15))
                    , outOfRange (lengthForm (Just True) (Just 60))
                    )
                        |> Expect.equal ( [], [] )
            , test "just outside either end is refused" <|
                \_ ->
                    ( outOfRange (lengthForm (Just True) (Just 14))
                    , outOfRange (lengthForm (Just True) (Just 61))
                    )
                        |> Expect.equal ( [ MeasurementBirthLength ], [ MeasurementBirthLength ] )
            , test "a length that has not been entered is not reported" <|
                \_ ->
                    outOfRange (lengthForm (Just True) Nothing)
                        |> Expect.equal []
            , test "a length is not reported when the form does not ask for one" <|
                -- The input is hidden then, so stopping on it would leave the
                -- form with nothing on screen to correct.
                \_ ->
                    outOfRange (lengthForm (Just False) (Just 0.5))
                        |> Expect.equal []
            ]
        , describe "the Apgar scores"
            -- A score out of 10. A quarter of the scores already stored are not
            -- one: they run to 36, 246, and 30000.
            [ test "an ordinary pair of scores is in range" <|
                \_ ->
                    outOfRange (apgarForm (Just True) (Just 8) (Just 9))
                        |> Expect.equal []
            , test "the ends of the range are accepted" <|
                \_ ->
                    outOfRange (apgarForm (Just True) (Just 0) (Just 10))
                        |> Expect.equal []
            , test "a score above 10 is refused, and says which one" <|
                \_ ->
                    outOfRange (apgarForm (Just True) (Just 36) (Just 9))
                        |> Expect.equal [ MeasurementApgarOneMinute ]
            , test "the five minute score is named on its own" <|
                \_ ->
                    outOfRange (apgarForm (Just True) (Just 8) (Just 30000))
                        |> Expect.equal [ MeasurementApgarFiveMinutes ]
            , test "both are named when both are wrong" <|
                \_ ->
                    outOfRange (apgarForm (Just True) (Just 11) (Just 246))
                        |> Expect.equal [ MeasurementApgarOneMinute, MeasurementApgarFiveMinutes ]
            , test "a score below zero is refused" <|
                \_ ->
                    outOfRange (apgarForm (Just True) (Just -1) (Just 9))
                        |> Expect.equal [ MeasurementApgarOneMinute ]
            , test "scores that have not been entered are not reported" <|
                \_ ->
                    outOfRange (apgarForm (Just True) Nothing Nothing)
                        |> Expect.equal []
            , test "scores are not reported when the form does not ask for them" <|
                -- The inputs are hidden then, the same as the birth length.
                \_ ->
                    outOfRange (apgarForm (Just False) (Just 36) (Just 30000))
                        |> Expect.equal []
            ]
        , describe "the birth weight, which is asked for every time"
            [ test "a weight in grams is in range" <|
                \_ ->
                    outOfRange { emptyPregnancySummaryForm | birthWeight = Just (WeightInGrm 3200) }
                        |> Expect.equal []
            , test "a weight in kilograms is refused, though no question guards it" <|
                \_ ->
                    outOfRange { emptyPregnancySummaryForm | birthWeight = Just (WeightInGrm 3) }
                        |> Expect.equal [ MeasurementBirthWeight ]
            ]
        , test "every measurement that is wrong is named, in the order the form asks them" <|
            -- So that the nurse corrects them together rather than being sent
            -- back once for each.
            \_ ->
                outOfRange
                    { emptyPregnancySummaryForm
                        | birthWeight = Just (WeightInGrm 3)
                        , apgarScoresAvailable = Just True
                        , apgarOneMin = Just 36
                        , apgarFiveMin = Just 36
                        , birthLengthAvailable = Just True
                        , birthLength = Just (HeightInCm 0.5)
                    }
                    |> Expect.equal
                        [ MeasurementApgarOneMinute
                        , MeasurementApgarFiveMinutes
                        , MeasurementBirthWeight
                        , MeasurementBirthLength
                        ]
        ]


resolveFirstEncounterDateAfterMilestoneTests : Test
resolveFirstEncounterDateAfterMilestoneTests =
    describe "resolveFirstEncounterDateAfterMilestone"
        [ test "picks the earliest encounter strictly AFTER the milestone, not an earlier one before it" <|
            \_ ->
                let
                    milestone =
                        Date.fromCalendarDate 2024 Time.Jul 1
                in
                resolveFirstEncounterDateAfterMilestone milestone
                    [ Date.fromCalendarDate 2024 Time.Apr 1
                    , Date.fromCalendarDate 2024 Time.Jun 20
                    , Date.fromCalendarDate 2024 Time.Jul 15
                    , Date.fromCalendarDate 2024 Time.Sep 1
                    ]
                    |> Expect.equal (Just (Date.fromCalendarDate 2024 Time.Jul 15))
        , test "returns Nothing when every encounter is on or before the milestone" <|
            \_ ->
                let
                    milestone =
                        Date.fromCalendarDate 2024 Time.Jul 1
                in
                resolveFirstEncounterDateAfterMilestone milestone
                    [ Date.fromCalendarDate 2024 Time.Apr 1
                    , Date.fromCalendarDate 2024 Time.Jun 20
                    , Date.fromCalendarDate 2024 Time.Jul 1
                    ]
                    |> Expect.equal Nothing
        , test "treats an encounter exactly on the milestone date as not after it" <|
            \_ ->
                resolveFirstEncounterDateAfterMilestone (Date.fromCalendarDate 2024 Time.Jul 1)
                    [ Date.fromCalendarDate 2024 Time.Jul 1 ]
                    |> Expect.equal Nothing
        ]


{-| The ECD sign group starting at 18 months means a child seen between 15 and
17 months should return at 18 months, not skip to 24 months.
-}
resolveNextDateForECDVisitTests : Test
resolveNextDateForECDVisitTests =
    let
        birthDate =
            Date.fromCalendarDate 2024 Time.Jan 1

        resolve current =
            resolveNextDateForECDVisit current birthDate True
    in
    describe "resolveNextDateForECDVisit"
        [ test "a 15-month-old is scheduled for the 18-month visit, not 24 months" <|
            \_ ->
                resolve (Date.fromCalendarDate 2025 Time.Apr 1)
                    |> Expect.equal (Just (Date.fromCalendarDate 2025 Time.Jul 1))
        , test "a 17-month-old is still scheduled for the 18-month visit" <|
            \_ ->
                resolve (Date.fromCalendarDate 2025 Time.Jun 1)
                    |> Expect.equal (Just (Date.fromCalendarDate 2025 Time.Jul 1))
        , test "an 18-month-old moves on to the 24-month visit" <|
            \_ ->
                resolve (Date.fromCalendarDate 2025 Time.Jul 1)
                    |> Expect.equal (Just (Date.fromCalendarDate 2026 Time.Jan 1))
        , test "the 15-month rung is unchanged for a younger child" <|
            \_ ->
                resolve (Date.fromCalendarDate 2024 Time.Nov 1)
                    |> Expect.equal (Just (Date.fromCalendarDate 2025 Time.Apr 1))
        , test "the years ladder is unchanged for a two-year-old" <|
            \_ ->
                resolve (Date.fromCalendarDate 2026 Time.Jan 1)
                    |> Expect.equal (Just (Date.fromCalendarDate 2027 Time.Jan 1))
        ]


dateOn : Int -> Time.Month -> Int -> Date
dateOn year month day =
    Date.fromCalendarDate year month day


{-| A child born late in a month has a milestone that falls on the last day of
a shorter month: born 31 March, the 6-month date is 30 September. On that day
the child has reached the milestone, so the next visit is the following rung.
The next visit must never be the day of the visit itself.

From 6 months up the ladder does not look at whether the current signs are
done, so every case here is checked with both answers.

-}
nextECDVisitOnMonthEndTests : Test
nextECDVisitOnMonthEndTests =
    let
        expectNext name bornOn seenOn expected =
            test name <|
                \_ ->
                    List.map (resolveNextDateForECDVisit seenOn bornOn) [ True, False ]
                        |> Expect.equal [ Just expected, Just expected ]
    in
    describe "resolveNextDateForECDVisit around month-end"
        [ describe "a milestone on a shorter month's last day counts as reached that day"
            [ expectNext "Born 31 Mar 2025, seen 30 Sep 2025: the next ECD visit is the 15-month date, 30 Jun 2026"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Sep 30)
                (dateOn 2026 Time.Jun 30)
            , expectNext "Born 31 Aug 2025, seen 28 Feb 2026: the next ECD visit is 30 Nov 2026"
                (dateOn 2025 Time.Aug 31)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2026 Time.Nov 30)
            , expectNext "Born 30 Nov 2024, seen 28 Feb 2026: the next ECD visit is the 18-month date, 30 May 2026"
                (dateOn 2024 Time.Nov 30)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2026 Time.May 30)
            , expectNext "Born 29 Feb 2024, seen 28 Feb 2026: the next ECD visit is the 3-year date, 28 Feb 2027"
                (dateOn 2024 Time.Feb 29)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2027 Time.Feb 28)
            , expectNext "6-month date on the 29th of a leap February moves on to the 15-month date"
                (dateOn 2023 Time.Aug 31)
                (dateOn 2024 Time.Feb 29)
                (dateOn 2024 Time.Nov 30)
            , expectNext "born on the 30th, 6-month date on 28 Feb moves on to the 15-month date"
                (dateOn 2025 Time.Aug 30)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2026 Time.Nov 30)
            , expectNext "born on the 29th, 6-month date on 28 Feb moves on to the 15-month date"
                (dateOn 2025 Time.Aug 29)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2026 Time.Nov 29)
            , expectNext "15-month date on the 30th moves on to the 18-month date"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2026 Time.Jun 30)
                (dateOn 2026 Time.Sep 30)
            , expectNext "18-month date on 28 Feb moves on to the 2-year date"
                (dateOn 2024 Time.Aug 31)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2026 Time.Aug 31)
            , expectNext "3-year date on 28 Feb moves on to the 4-year date"
                (dateOn 2024 Time.Feb 29)
                (dateOn 2027 Time.Feb 28)
                (dateOn 2028 Time.Feb 29)
            ]
        , describe "the day before a milestone still schedules that milestone"
            [ expectNext "Born 15 Mar 2025, seen 14 Sep 2025 (one day before the milestone): still 15 Sep 2025"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2025 Time.Sep 14)
                (dateOn 2025 Time.Sep 15)

            -- The visit is on a month's last day, but the milestone is tomorrow.
            , expectNext "born on the 1st, seen on the last day of the month before the 6-month date"
                (dateOn 2025 Time.Apr 1)
                (dateOn 2025 Time.Sep 30)
                (dateOn 2025 Time.Oct 1)
            , expectNext "born on the 31st, seen the day before a 6-month date on the 30th"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Sep 29)
                (dateOn 2025 Time.Sep 30)
            , expectNext "born on the 31st, seen the day before a 6-month date on 28 Feb"
                (dateOn 2025 Time.Aug 31)
                (dateOn 2026 Time.Feb 27)
                (dateOn 2026 Time.Feb 28)

            -- In a leap year 28 February is not the last day of the month.
            , expectNext "28 Feb of a leap year is the day before a 6-month date on the 29th"
                (dateOn 2023 Time.Aug 31)
                (dateOn 2024 Time.Feb 28)
                (dateOn 2024 Time.Feb 29)
            , expectNext "born on the 30th, seen the day before a 15-month date on 28 Feb"
                (dateOn 2024 Time.Nov 30)
                (dateOn 2026 Time.Feb 27)
                (dateOn 2026 Time.Feb 28)
            , expectNext "born 29 Feb, seen the day before a 2-year date on 28 Feb"
                (dateOn 2024 Time.Feb 29)
                (dateOn 2026 Time.Feb 27)
                (dateOn 2026 Time.Feb 28)
            , expectNext "born 29 Feb, seen the day before the 4-year date on 29 Feb"
                (dateOn 2024 Time.Feb 29)
                (dateOn 2028 Time.Feb 28)
                (dateOn 2028 Time.Feb 29)
            ]
        , describe "month-end days that are not such a milestone are unchanged"
            [ expectNext "the day after a 6-month date on the 30th moves on to the 15-month date"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Oct 1)
                (dateOn 2026 Time.Jun 30)

            -- The birth day exists in the milestone month, so the milestone
            -- date is the true anniversary and was always counted as reached.
            , expectNext "born on the 30th, seen on a 6-month date that is the 30th"
                (dateOn 2025 Time.Mar 30)
                (dateOn 2025 Time.Sep 30)
                (dateOn 2026 Time.Jun 30)
            , expectNext "born on the 28th, seen on a 6-month date that is 28 Feb"
                (dateOn 2025 Time.Aug 28)
                (dateOn 2026 Time.Feb 28)
                (dateOn 2026 Time.Nov 28)

            -- 5, 8 and 13 months are not rungs of the ladder, so reaching them
            -- on a month's last day does not move the child on.
            , expectNext "reaching 5 months on a month's last day still schedules the 6-month date"
                (dateOn 2025 Time.Jan 31)
                (dateOn 2025 Time.Jun 30)
                (dateOn 2025 Time.Jul 31)
            , expectNext "reaching 8 months on a month's last day still schedules the 15-month date"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Nov 30)
                (dateOn 2026 Time.Jun 30)
            , expectNext "reaching 13 months on a month's last day still schedules the 15-month date"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2026 Time.Apr 30)
                (dateOn 2026 Time.Jun 30)
            ]
        , describe "Visits away from month-end are unchanged"
            [ expectNext "Visits away from month-end: before 6 months schedules the 6-month date"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2025 Time.Aug 10)
                (dateOn 2025 Time.Sep 15)
            , expectNext "Visits away from month-end: on the 6-month date schedules the 15-month date"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2025 Time.Sep 15)
                (dateOn 2026 Time.Jun 15)
            , expectNext "Visits away from month-end: the day before the 15-month date schedules it"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2026 Time.Jun 14)
                (dateOn 2026 Time.Jun 15)
            ]
        , describe "past the 4-year date the signs decide"
            -- The 4-year rung is the last one, so this is the only place from
            -- 6 months up where the answer depends on the signs.
            [ test "signs done on the 4-year date: no further ECD visit" <|
                \_ ->
                    resolveNextDateForECDVisit (dateOn 2028 Time.Feb 29) (dateOn 2024 Time.Feb 29) True
                        |> Expect.equal Nothing
            , test "signs outstanding on the 4-year date: 6 months from the visit" <|
                \_ ->
                    resolveNextDateForECDVisit (dateOn 2028 Time.Feb 29) (dateOn 2024 Time.Feb 29) False
                        |> Expect.equal (Just (dateOn 2028 Time.Aug 29))
            ]
        ]


{-| The 6-week and 14-week milestones count whole weeks, so they do not depend
on the length of any month. Signs for each appear one week early, which is why
5 and 13 weeks depend on whether the signs are done.

The month-end cases pin that a visit on a month's last day is not treated as
having reached a week milestone that is still a day away.

-}
nextECDVisitWeekMilestonesTests : Test
nextECDVisitWeekMilestonesTests =
    let
        expectNext name bornOn seenOn signsDone expected =
            test name <|
                \_ ->
                    resolveNextDateForECDVisit seenOn bornOn signsDone
                        |> Expect.equal (Just expected)

        bornJan1 =
            dateOn 2025 Time.Jan 1

        sixWeeks =
            dateOn 2025 Time.Feb 12

        fourteenWeeks =
            dateOn 2025 Time.Apr 9

        sixMonths =
            dateOn 2025 Time.Jul 1
    in
    describe "resolveNextDateForECDVisit: the 6-week and 14-week milestones are unchanged"
        [ expectNext "4 weeks old with signs done schedules the 6-week date"
            bornJan1
            (dateOn 2025 Time.Feb 4)
            True
            sixWeeks
        , expectNext "5 weeks old with signs done schedules the 14-week date"
            bornJan1
            (dateOn 2025 Time.Feb 5)
            True
            fourteenWeeks
        , expectNext "5 weeks old with signs outstanding schedules the 6-week date"
            bornJan1
            (dateOn 2025 Time.Feb 5)
            False
            sixWeeks
        , expectNext "on the 6-week date schedules the 14-week date"
            bornJan1
            sixWeeks
            False
            fourteenWeeks
        , expectNext "13 weeks old with signs done schedules the 6-month date"
            bornJan1
            (dateOn 2025 Time.Apr 8)
            True
            sixMonths
        , expectNext "13 weeks old with signs outstanding schedules the 14-week date"
            bornJan1
            (dateOn 2025 Time.Apr 8)
            False
            fourteenWeeks
        , expectNext "on the 14-week date schedules the 6-month date"
            bornJan1
            fourteenWeeks
            False
            sixMonths
        , describe "visits on a month's last day"
            [ expectNext "exactly 6 weeks old on the 30th schedules the 14-week date"
                (dateOn 2025 Time.Aug 19)
                (dateOn 2025 Time.Sep 30)
                False
                (dateOn 2025 Time.Nov 25)
            , expectNext "a day under 6 weeks on the 30th, signs outstanding, schedules the 6-week date"
                (dateOn 2025 Time.Aug 20)
                (dateOn 2025 Time.Sep 30)
                False
                (dateOn 2025 Time.Oct 1)
            , expectNext "a day under 6 weeks on the 30th, signs done, schedules the 14-week date"
                (dateOn 2025 Time.Aug 20)
                (dateOn 2025 Time.Sep 30)
                True
                (dateOn 2025 Time.Nov 26)
            , expectNext "exactly 14 weeks old on the 30th schedules the 6-month date"
                (dateOn 2025 Time.Jun 24)
                (dateOn 2025 Time.Sep 30)
                False
                (dateOn 2025 Time.Dec 24)
            , expectNext "a day under 14 weeks on the 30th, signs outstanding, schedules the 14-week date"
                (dateOn 2025 Time.Jun 25)
                (dateOn 2025 Time.Sep 30)
                False
                (dateOn 2025 Time.Oct 1)
            , expectNext "a day under 14 weeks on the 30th, signs done, schedules the 6-month date"
                (dateOn 2025 Time.Jun 25)
                (dateOn 2025 Time.Sep 30)
                True
                (dateOn 2025 Time.Dec 25)

            -- Reaching 3 months on a month's last day is 13 weeks, and 3
            -- months is not a rung.
            , expectNext "13 weeks old on a month-end 3-month date, signs outstanding, schedules the 14-week date"
                (dateOn 2025 Time.Aug 31)
                (dateOn 2025 Time.Nov 30)
                False
                (dateOn 2025 Time.Dec 7)
            , expectNext "13 weeks old on a month-end 3-month date, signs done, schedules the 6-month date"
                (dateOn 2025 Time.Aug 31)
                (dateOn 2025 Time.Nov 30)
                True
                (dateOn 2026 Time.Feb 28)
            ]
        ]


{-| Under 6 months the medication visit is set to the 6-month date. On a 6-month
date that is the last day of a shorter month the child has reached it, so the
result is Nothing and the regular medication schedule takes over; otherwise
Next Visit would show the day of the visit.
-}
resolveNextDateForMedicationVisitUnderSixMonthsTests : Test
resolveNextDateForMedicationVisitUnderSixMonthsTests =
    let
        expectResult name bornOn seenOn expected =
            test name <|
                \_ ->
                    resolveNextDateForMedicationVisitUnderSixMonths seenOn bornOn
                        |> Expect.equal expected
    in
    describe "resolveNextDateForMedicationVisitUnderSixMonths"
        [ describe "On such a day a child under the 6-month medication date is treated as having reached it, so Next Visit doesn't show today"
            [ expectResult "born 31 Mar 2025, seen 30 Sep 2025"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Sep 30)
                Nothing
            , expectResult "born 31 Aug 2025, seen 28 Feb 2026"
                (dateOn 2025 Time.Aug 31)
                (dateOn 2026 Time.Feb 28)
                Nothing
            , expectResult "born 30 Aug 2025, seen 28 Feb 2026"
                (dateOn 2025 Time.Aug 30)
                (dateOn 2026 Time.Feb 28)
                Nothing
            , expectResult "born 31 Aug 2023, seen 29 Feb 2024 of a leap year"
                (dateOn 2023 Time.Aug 31)
                (dateOn 2024 Time.Feb 29)
                Nothing
            ]
        , describe "a child who has not reached the 6-month date is scheduled for it"
            [ expectResult "born 15 Mar 2025, seen 14 Sep 2025 (one day before)"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2025 Time.Sep 14)
                (Just (dateOn 2025 Time.Sep 15))
            , expectResult "born on the 1st, seen on the last day of the month before the 6-month date"
                (dateOn 2025 Time.Apr 1)
                (dateOn 2025 Time.Sep 30)
                (Just (dateOn 2025 Time.Oct 1))
            , expectResult "born on the 31st, seen the day before a 6-month date on the 30th"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Sep 29)
                (Just (dateOn 2025 Time.Sep 30))
            , expectResult "28 Feb of a leap year is the day before a 6-month date on the 29th"
                (dateOn 2023 Time.Aug 31)
                (dateOn 2024 Time.Feb 28)
                (Just (dateOn 2024 Time.Feb 29))
            , expectResult "seen on the day of birth"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2025 Time.Mar 15)
                (Just (dateOn 2025 Time.Sep 15))
            ]
        , describe "a child who has reached the 6-month date is unchanged"
            [ expectResult "seen on a mid-month 6-month date"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2025 Time.Sep 15)
                Nothing
            , expectResult "born on the 28th, seen on a 6-month date that is 28 Feb"
                (dateOn 2025 Time.Aug 28)
                (dateOn 2026 Time.Feb 28)
                Nothing
            , expectResult "the day after a 6-month date on the 30th"
                (dateOn 2025 Time.Mar 31)
                (dateOn 2025 Time.Oct 1)
                Nothing
            , expectResult "well past 6 months"
                (dateOn 2025 Time.Mar 15)
                (dateOn 2026 Time.Mar 15)
                Nothing
            ]
        ]


{-| A saved Pregnancy Summary with every numeric filled in, so the tests can
check what happens when the nurse clears one and re-opens the encounter.
-}
savedPregnancySummary : PregnancySummaryValue
savedPregnancySummary =
    { expectedDateConcluded = Date.fromCalendarDate 2024 Time.Jan 1
    , deliveryComplications = EverySet.empty
    , signs = EverySet.fromList [ ApgarScores, BirthLength ]
    , apgarOneMin = Just 8
    , apgarFiveMin = Just 9
    , birthWeight = Just (WeightInGrm 3000)
    , birthLength = Just (HeightInCm 50)
    , birthDefects = EverySet.empty
    }


{-| The same record with its signs lost, which is what a decoder that cannot
read them leaves behind. The measurements are still there.
-}
savedWithoutSigns : PregnancySummaryValue
savedWithoutSigns =
    { savedPregnancySummary | signs = EverySet.singleton NoPregnancySummarySigns }


{-| Clearing a value (for example answering "Apgar scores available? No", which
empties the scores and marks them dirty) must stay cleared when the form is
rebuilt from the saved value. An untouched field still loads from the saved
value.
-}
pregnancySummaryFormWithDefaultTests : Test
pregnancySummaryFormWithDefaultTests =
    let
        resolve form =
            pregnancySummaryFormWithDefault form (Just savedPregnancySummary)
    in
    describe "pregnancySummaryFormWithDefault"
        [ test "cleared Apgar scores stay cleared when the field is dirty" <|
            \_ ->
                let
                    resolved =
                        resolve { emptyPregnancySummaryForm | apgarDirty = True }
                in
                ( resolved.apgarOneMin, resolved.apgarFiveMin )
                    |> Expect.equal ( Nothing, Nothing )
        , test "untouched Apgar scores load from the saved value" <|
            \_ ->
                let
                    resolved =
                        resolve emptyPregnancySummaryForm
                in
                ( resolved.apgarOneMin, resolved.apgarFiveMin )
                    |> Expect.equal ( Just 8, Just 9 )
        , test "an edited Apgar score wins over the saved value" <|
            \_ ->
                resolve { emptyPregnancySummaryForm | apgarDirty = True, apgarOneMin = Just 5 }
                    |> .apgarOneMin
                    |> Expect.equal (Just 5)
        , test "a cleared birth weight stays cleared when the field is dirty" <|
            \_ ->
                resolve { emptyPregnancySummaryForm | birthWeightDirty = True }
                    |> .birthWeight
                    |> Expect.equal Nothing
        , test "an untouched birth weight loads from the saved value" <|
            \_ ->
                resolve emptyPregnancySummaryForm
                    |> .birthWeight
                    |> Expect.equal (Just (WeightInGrm 3000))
        , test "a cleared birth length stays cleared when the field is dirty" <|
            \_ ->
                resolve { emptyPregnancySummaryForm | birthLengthDirty = True }
                    |> .birthLength
                    |> Expect.equal Nothing
        , describe "a record whose signs were lost"
            -- The measurement and the sign that says it was asked for are
            -- stored apart, and the signs fall back to none when they cannot be
            -- read. The measurement is then live but its input is not drawn: it
            -- is written back out on every save, and the range check cannot
            -- reach it because the check asks only for what the form shows.
            [ test "still asks for the birth length it holds" <|
                \_ ->
                    pregnancySummaryFormWithDefault emptyPregnancySummaryForm (Just savedWithoutSigns)
                        |> (\resolved -> ( resolved.birthLengthAvailable, resolved.birthLength ))
                        |> Expect.equal ( Just True, Just (HeightInCm 50) )
            , test "still asks for the Apgar scores it holds" <|
                \_ ->
                    pregnancySummaryFormWithDefault emptyPregnancySummaryForm (Just savedWithoutSigns)
                        |> (\resolved -> ( resolved.apgarScoresAvailable, resolved.apgarOneMin, resolved.apgarFiveMin ))
                        |> Expect.equal ( Just True, Just 8, Just 9 )
            , test "asks for the Apgar scores when it holds only one of them" <|
                \_ ->
                    pregnancySummaryFormWithDefault emptyPregnancySummaryForm
                        (Just { savedWithoutSigns | apgarOneMin = Nothing })
                        |> .apgarScoresAvailable
                        |> Expect.equal (Just True)
            , test "asks for nothing it does not hold" <|
                -- Otherwise the form would show empty inputs it never asked
                -- for, and count them as tasks still to be done.
                \_ ->
                    pregnancySummaryFormWithDefault emptyPregnancySummaryForm
                        (Just
                            { savedWithoutSigns
                                | apgarOneMin = Nothing
                                , apgarFiveMin = Nothing
                                , birthLength = Nothing
                            }
                        )
                        |> (\resolved -> ( resolved.apgarScoresAvailable, resolved.birthLengthAvailable ))
                        |> Expect.equal ( Just False, Just False )
            , test "a sign with nothing stored is still asked for" <|
                -- The sign is the answer the nurse gave, so it stands on its
                -- own: were only the value asked, answering yes and saving
                -- before entering anything would hide the question again.
                \_ ->
                    pregnancySummaryFormWithDefault emptyPregnancySummaryForm
                        (Just
                            { savedPregnancySummary
                                | apgarOneMin = Nothing
                                , apgarFiveMin = Nothing
                                , birthLength = Nothing
                            }
                        )
                        |> (\resolved -> ( resolved.apgarScoresAvailable, resolved.birthLengthAvailable ))
                        |> Expect.equal ( Just True, Just True )
            , test "the nurse saying no wins over what is stored" <|
                -- She has answered the question in front of her; the value is
                -- cleared alongside the answer.
                \_ ->
                    pregnancySummaryFormWithDefault
                        { emptyPregnancySummaryForm
                            | birthLengthAvailable = Just False
                            , birthLengthDirty = True
                        }
                        (Just savedWithoutSigns)
                        |> (\resolved -> ( resolved.birthLengthAvailable, resolved.birthLength ))
                        |> Expect.equal ( Just False, Nothing )
            , test "and the measurement it holds is then checked, which was the point" <|
                -- A length of 0.5 was being written back out untouched, because
                -- the check only asks for what the form shows.
                \_ ->
                    pregnancySummaryFormWithDefault emptyPregnancySummaryForm
                        (Just { savedWithoutSigns | birthLength = Just (HeightInCm 0.5), apgarFiveMin = Just 30000 })
                        |> pregnancySummaryMeasurementsOutOfRange SiteRwanda
                        |> Expect.equal [ MeasurementApgarFiveMinutes, MeasurementBirthLength ]
            ]
        ]


{-| Once the nurse has answered Yes, an empty checklist stays an open task,
even over a record saved with items ticked, and Save stores nothing for it.
-}
pregnancySummaryOpenChecklistTests : Test
pregnancySummaryOpenChecklistTests =
    let
        savedYes =
            { expectedDateConcluded = Date.fromCalendarDate 2026 Time.Jan 10
            , deliveryComplications = EverySet.singleton ComplicationHiv
            , signs = EverySet.singleton NoPregnancySummarySigns
            , apgarOneMin = Nothing
            , apgarFiveMin = Nothing
            , birthWeight = Nothing
            , birthLength = Nothing
            , birthDefects = EverySet.singleton DefectClubFoot
            }

        complicationsYesNothingTicked =
            { emptyPregnancySummaryForm | deliveryComplicationsPresent = Just True }

        defectsYesNothingTicked =
            { emptyPregnancySummaryForm | birthDefectsPresent = Just True }
    in
    describe "Pregnancy Summary, a Yes with nothing ticked"
        [ test "unticking every saved complication leaves the checklist open" <|
            \_ ->
                pregnancySummaryFormWithDefault complicationsYesNothingTicked (Just savedYes)
                    |> .deliveryComplications
                    |> Expect.equal Nothing
        , test "unticking every saved defect leaves the checklist open" <|
            \_ ->
                pregnancySummaryFormWithDefault defectsYesNothingTicked (Just savedYes)
                    |> .birthDefects
                    |> Expect.equal Nothing
        , test "Save gives no value while the complications checklist is open" <|
            \_ ->
                toPregnancySummaryValueWithDefault (Just savedYes) complicationsYesNothingTicked
                    |> Expect.equal Nothing
        , test "Save gives no value while the birth defects checklist is open" <|
            \_ ->
                toPregnancySummaryValueWithDefault (Just savedYes) defectsYesNothingTicked
                    |> Expect.equal Nothing
        ]


{-| The delivery complications and birth defects questions of the Pregnancy
Summary, each a Yes/No answer followed, on Yes, by a checklist.

The scenarios drive the page through its own `update`, with the messages a tap
sends, against an encounter holding the saved record (if any). Answering a
question sets the answer and clears the checklist on the page's raw form;
ticking a box is applied to the form resolved over the saved record. The tests
then read the form back through `pregnancySummaryFormWithDefault`, as the page
does to draw it and count its tasks, and take what Save writes from
`toPregnancySummaryValueWithDefault`, as Save does.

On the page, a checklist shown under a Yes is one task, complete when the
resolved form holds a list for it (`Just _`) and open when it holds `Nothing`.
Save is enabled only when every task is complete. The saved records below have
every other question answered and every measurement filled in, so these two
questions alone decide the task count and Save.

A record stores "No" for complications as the set holding only
`NoDeliveryComplications` (birth defects: `NoBirthDefects`). An empty set is
read as "No" too, so it is tried as well.

-}
pregnancySummaryChecklistTests : Test
pregnancySummaryChecklistTests =
    describe "Pregnancy Summary, delivery complications and birth defects checklists"
        [ pregnancySummaryChecklistTestsFor "Rwanda" SiteRwanda
        , pregnancySummaryChecklistTestsFor "Burundi" SiteBurundi
        ]


pregnancySummaryChecklistTestsFor : String -> Site -> Test
pregnancySummaryChecklistTestsFor siteName site =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 26

        encounterId =
            toEntityUuid "encounter"

        -- Saved "No" to both questions.
        savedNo =
            { savedPregnancySummary
                | deliveryComplications = EverySet.singleton NoDeliveryComplications
                , birthDefects = EverySet.singleton NoBirthDefects
            }

        -- Saved with nothing stored for either question, which the form reads
        -- as "No".
        savedEmpty =
            { savedPregnancySummary
                | deliveryComplications = EverySet.empty
                , birthDefects = EverySet.empty
            }

        -- Saved "Yes" to both questions, with two of each ticked.
        savedYes =
            { savedPregnancySummary
                | deliveryComplications = EverySet.fromList [ ComplicationHiv, ComplicationPreeclampsia ]
                , birthDefects = EverySet.fromList [ DefectCleftPalate, DefectClubFoot ]
            }

        dbWith saved =
            { emptyModelIndexedDb
                | wellChildMeasurements =
                    Dict.singleton encounterId
                        (Success { emptyWellChildMeasurements | pregnancySummary = Maybe.andThen (wrapMeasurement today) saved })
            }

        -- The page's raw form after the given taps, starting from a fresh page
        -- over an encounter holding `saved`.
        afterTaps saved msgs =
            List.foldl
                (\msg model ->
                    let
                        ( updated, _, _ ) =
                            update today site encounterId (dbWith saved) msg model
                    in
                    updated
                )
                emptyModel
                msgs
                |> .pregnancySummaryForm

        -- The form the page draws and counts tasks from.
        resolvedAfter saved msgs =
            pregnancySummaryFormWithDefault (afterTaps saved msgs) saved

        -- What Save writes.
        storedAfter saved msgs =
            toPregnancySummaryValueWithDefault saved (afterTaps saved msgs)

        -- The taps on the Yes/No questions, as the page sends them.
        answerComplications answer =
            SetPregnancySummaryBoolInput
                (\value form ->
                    { form
                        | deliveryComplicationsPresent = Just value
                        , deliveryComplications = Nothing
                    }
                )
                answer

        answerDefects answer =
            SetPregnancySummaryBoolInput
                (\value form ->
                    { form
                        | birthDefectsPresent = Just value
                        , birthDefects = Nothing
                    }
                )
                answer

        -- The tasks of the two questions, as the page counts them: the answer,
        -- and on Yes the checklist.
        checklistTasksCount : PregnancySummaryForm -> ( Int, Int )
        checklistTasksCount form =
            let
                section answer checklist =
                    answer
                        :: (if answer == Just True then
                                [ maybeToBoolTask checklist ]

                            else
                                []
                           )
            in
            section form.deliveryComplicationsPresent form.deliveryComplications
                ++ section form.birthDefectsPresent form.birthDefects
                |> resolveTasksCompletedFromTotal

        saveEnabled form =
            let
                ( completed, total ) =
                    checklistTasksCount form
            in
            completed == total

        -- The complications (defects) held, in the order the type declares
        -- them. Two sets holding the same ones then compare equal, whatever
        -- order they were ticked in.
        asComplications list =
            List.filter (\complication -> List.member complication list)
                [ ComplicationGestationalDiabetes
                , ComplicationEmergencyCSection
                , ComplicationPreeclampsia
                , ComplicationMaternalHemorrhage
                , ComplicationHiv
                , ComplicationMaternalDeath
                , ComplicationOther
                , NoDeliveryComplications
                ]

        asDefects list =
            List.filter (\defect -> List.member defect list)
                [ DefectBirthInjury
                , DefectCleftLipWithCleftPalate
                , DefectCleftPalate
                , DefectClubFoot
                , DefectMacrocephaly
                , DefectGastroschisis
                , DefectHearingLoss
                , DefectUndescendedTestes
                , DefectHypospadias
                , DefectInguinalHernia
                , DefectMicrocephaly
                , DefectNeuralTubes
                , DefectDownSyndrome
                , DefectCongenitalHeart
                , DefectVentricalSeptal
                , DefectPulmonaryValveAtresiaAndStenosis
                , NoBirthDefects
                ]

        storedComplications value =
            EverySet.toList value.deliveryComplications |> asComplications

        storedDefects value =
            EverySet.toList value.birthDefects |> asDefects

        complicationsOf form =
            ( form.deliveryComplicationsPresent, Maybe.map asComplications form.deliveryComplications )

        defectsOf form =
            ( form.birthDefectsPresent, Maybe.map asDefects form.birthDefects )

        -- A new record also needs the date and the Apgar and length questions
        -- answered before Save can write anything.
        newRecordBasics =
            [ SetExpectedDateConcluded (Date.fromCalendarDate 2026 Time.Nov 20)
            , SetPregnancySummaryBoolInput (\value form -> { form | apgarScoresAvailable = Just value }) False
            , SetPregnancySummaryBoolInput (\value form -> { form | birthLengthAvailable = Just value }) False
            , answerComplications False
            , answerDefects False
            ]
    in
    describe siteName
        [ describe "delivery complications, editing a Pregnancy Summary saved with No"
            [ test "the saved No is read as No" <|
                \_ ->
                    resolvedAfter (Just savedNo) []
                        |> complicationsOf
                        |> Expect.equal ( Just False, Just (asComplications [ NoDeliveryComplications ]) )
            , test "switching it to Yes: the complications checklist shows as an open task" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerComplications True ]
                        |> complicationsOf
                        |> Expect.equal ( Just True, Nothing )
            , test "while it is open, the task count shows it unfinished and Save stays disabled" <|
                -- Complications: the Yes is answered, the checklist is open.
                -- Birth defects: the saved No stands, with no checklist.
                \_ ->
                    resolvedAfter (Just savedNo) [ answerComplications True ]
                        |> (\form -> ( checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( 2, 3 ), False )
            , test "the checklist stays open until at least one complication is ticked, then counts as done" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerComplications True, SetDeliveryComplication ComplicationHiv ]
                        |> (\form -> ( complicationsOf form, checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Just (asComplications [ ComplicationHiv ]) ), ( 3, 3 ), True )
            , test "ticking a complication and saving stores Yes with that complication" <|
                \_ ->
                    storedAfter (Just savedNo) [ answerComplications True, SetDeliveryComplication ComplicationHiv ]
                        |> Maybe.map storedComplications
                        |> Expect.equal (Just (asComplications [ ComplicationHiv ]))
            , test "ticking two complications and saving stores both" <|
                \_ ->
                    storedAfter (Just savedNo)
                        [ answerComplications True
                        , SetDeliveryComplication ComplicationHiv
                        , SetDeliveryComplication ComplicationMaternalHemorrhage
                        ]
                        |> Maybe.map storedComplications
                        |> Expect.equal (Just (asComplications [ ComplicationHiv, ComplicationMaternalHemorrhage ]))
            , test "unticking the only ticked complication opens the checklist again" <|
                \_ ->
                    resolvedAfter (Just savedNo)
                        [ answerComplications True
                        , SetDeliveryComplication ComplicationHiv
                        , SetDeliveryComplication ComplicationHiv
                        ]
                        |> (\form -> ( complicationsOf form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Nothing ), False )
            , test "switching back to No closes the checklist and saving stores No" <|
                \_ ->
                    storedAfter (Just savedNo) [ answerComplications True, answerComplications False ]
                        |> Maybe.map storedComplications
                        |> Expect.equal (Just (asComplications [ NoDeliveryComplications ]))
            , test "the birth defects answer is left as saved" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerComplications True ]
                        |> defectsOf
                        |> Expect.equal ( Just False, Just (asDefects [ NoBirthDefects ]) )
            ]
        , describe "birth defects, editing a Pregnancy Summary saved with No"
            [ test "the saved No is read as No" <|
                \_ ->
                    resolvedAfter (Just savedNo) []
                        |> defectsOf
                        |> Expect.equal ( Just False, Just (asDefects [ NoBirthDefects ]) )
            , test "switching it to Yes: the birth defects checklist shows as an open task" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerDefects True ]
                        |> defectsOf
                        |> Expect.equal ( Just True, Nothing )
            , test "while it is open, the task count shows it unfinished and Save stays disabled" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerDefects True ]
                        |> (\form -> ( checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( 2, 3 ), False )
            , test "the checklist stays open until at least one defect is ticked, then counts as done" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerDefects True, SetBirthDefect DefectClubFoot ]
                        |> (\form -> ( defectsOf form, checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Just (asDefects [ DefectClubFoot ]) ), ( 3, 3 ), True )
            , test "ticking a defect and saving stores Yes with that defect" <|
                \_ ->
                    storedAfter (Just savedNo) [ answerDefects True, SetBirthDefect DefectClubFoot ]
                        |> Maybe.map storedDefects
                        |> Expect.equal (Just (asDefects [ DefectClubFoot ]))
            , test "ticking two defects and saving stores both" <|
                \_ ->
                    storedAfter (Just savedNo)
                        [ answerDefects True
                        , SetBirthDefect DefectClubFoot
                        , SetBirthDefect DefectHearingLoss
                        ]
                        |> Maybe.map storedDefects
                        |> Expect.equal (Just (asDefects [ DefectClubFoot, DefectHearingLoss ]))
            , test "unticking the only ticked defect opens the checklist again" <|
                \_ ->
                    resolvedAfter (Just savedNo)
                        [ answerDefects True
                        , SetBirthDefect DefectClubFoot
                        , SetBirthDefect DefectClubFoot
                        ]
                        |> (\form -> ( defectsOf form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Nothing ), False )
            , test "switching back to No closes the checklist and saving stores No" <|
                \_ ->
                    storedAfter (Just savedNo) [ answerDefects True, answerDefects False ]
                        |> Maybe.map storedDefects
                        |> Expect.equal (Just (asDefects [ NoBirthDefects ]))
            , test "the delivery complications answer is left as saved" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerDefects True ]
                        |> complicationsOf
                        |> Expect.equal ( Just False, Just (asComplications [ NoDeliveryComplications ]) )
            ]
        , describe "both, editing a Pregnancy Summary saved with No"
            [ test "switching both to Yes opens both checklists, and Save stays disabled" <|
                \_ ->
                    resolvedAfter (Just savedNo) [ answerComplications True, answerDefects True ]
                        |> (\form -> ( ( complicationsOf form, defectsOf form ), checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( ( Just True, Nothing ), ( Just True, Nothing ) ), ( 2, 4 ), False )
            , test "ticking one of each and saving stores both answers as Yes with what was ticked" <|
                \_ ->
                    storedAfter (Just savedNo)
                        [ answerComplications True
                        , answerDefects True
                        , SetDeliveryComplication ComplicationPreeclampsia
                        , SetBirthDefect DefectCleftPalate
                        ]
                        |> Maybe.map (\value -> ( storedComplications value, storedDefects value ))
                        |> Expect.equal
                            (Just ( asComplications [ ComplicationPreeclampsia ], asDefects [ DefectCleftPalate ] ))
            ]
        , describe "editing a Pregnancy Summary that stores nothing for either question"
            -- Nothing stored reads as "No" on the form, so switching it to
            -- "Yes" must open the checklist just like a stored "No".
            [ test "it is read as No" <|
                \_ ->
                    resolvedAfter (Just savedEmpty) []
                        |> (\form -> ( form.deliveryComplicationsPresent, form.birthDefectsPresent ))
                        |> Expect.equal ( Just False, Just False )
            , test "switching complications to Yes: the checklist shows as an open task and Save stays disabled" <|
                \_ ->
                    resolvedAfter (Just savedEmpty) [ answerComplications True ]
                        |> (\form -> ( complicationsOf form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Nothing ), False )
            , test "switching birth defects to Yes: the checklist shows as an open task and Save stays disabled" <|
                \_ ->
                    resolvedAfter (Just savedEmpty) [ answerDefects True ]
                        |> (\form -> ( defectsOf form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Nothing ), False )
            ]
        , describe "a Pregnancy Summary saved with complications and defects ticked"
            [ test "reopens with the complications ticked" <|
                \_ ->
                    resolvedAfter (Just savedYes) []
                        |> complicationsOf
                        |> Expect.equal ( Just True, Just (asComplications [ ComplicationHiv, ComplicationPreeclampsia ]) )
            , test "reopens with the defects ticked" <|
                \_ ->
                    resolvedAfter (Just savedYes) []
                        |> defectsOf
                        |> Expect.equal ( Just True, Just (asDefects [ DefectCleftPalate, DefectClubFoot ]) )
            , test "reopens with every task complete" <|
                \_ ->
                    resolvedAfter (Just savedYes) []
                        |> (\form -> ( checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( 4, 4 ), True )
            , test "saving it unchanged stores what was ticked" <|
                \_ ->
                    storedAfter (Just savedYes) []
                        |> Maybe.map (\value -> ( storedComplications value, storedDefects value ))
                        |> Expect.equal (Just ( storedComplications savedYes, storedDefects savedYes ))
            , test "ticking one more complication and saving stores all three" <|
                \_ ->
                    storedAfter (Just savedYes) [ SetDeliveryComplication ComplicationMaternalDeath ]
                        |> Maybe.map storedComplications
                        |> Expect.equal
                            (Just (asComplications [ ComplicationHiv, ComplicationMaternalDeath, ComplicationPreeclampsia ]))
            , test "switching complications from Yes to No and saving stores No" <|
                \_ ->
                    storedAfter (Just savedYes) [ answerComplications False ]
                        |> Maybe.map storedComplications
                        |> Expect.equal (Just (asComplications [ NoDeliveryComplications ]))
            , test "switching birth defects from Yes to No and saving stores No" <|
                \_ ->
                    storedAfter (Just savedYes) [ answerDefects False ]
                        |> Maybe.map storedDefects
                        |> Expect.equal (Just (asDefects [ NoBirthDefects ]))
            , test "after switching both to No, every task is complete" <|
                \_ ->
                    resolvedAfter (Just savedYes) [ answerComplications False, answerDefects False ]
                        |> (\form -> ( checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( 2, 2 ), True )
            ]
        , describe "a new Pregnancy Summary"
            [ test "answering Yes to complications shows the checklist as an open task" <|
                \_ ->
                    resolvedAfter Nothing (newRecordBasics ++ [ answerComplications True ])
                        |> (\form -> ( complicationsOf form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Nothing ), False )
            , test "answering Yes to birth defects shows the checklist as an open task" <|
                \_ ->
                    resolvedAfter Nothing (newRecordBasics ++ [ answerDefects True ])
                        |> (\form -> ( defectsOf form, saveEnabled form ))
                        |> Expect.equal ( ( Just True, Nothing ), False )
            , test "ticking a complication and a defect and saving stores both" <|
                \_ ->
                    storedAfter Nothing
                        (newRecordBasics
                            ++ [ answerComplications True
                               , answerDefects True
                               , SetDeliveryComplication ComplicationEmergencyCSection
                               , SetBirthDefect DefectHypospadias
                               ]
                        )
                        |> Maybe.map (\value -> ( storedComplications value, storedDefects value ))
                        |> Expect.equal
                            (Just ( asComplications [ ComplicationEmergencyCSection ], asDefects [ DefectHypospadias ] ))
            , test "answering No to both and saving stores No to both" <|
                \_ ->
                    storedAfter Nothing newRecordBasics
                        |> Maybe.map (\value -> ( storedComplications value, storedDefects value ))
                        |> Expect.equal
                            (Just ( asComplications [ NoDeliveryComplications ], asDefects [ NoBirthDefects ] ))
            , test "answering No to both completes their tasks" <|
                \_ ->
                    resolvedAfter Nothing newRecordBasics
                        |> (\form -> ( checklistTasksCount form, saveEnabled form ))
                        |> Expect.equal ( ( 2, 2 ), True )
            ]
        ]


{-| The DTP-standalone task keeps its own form (`dtpStandaloneForm`), separate
from the DTP form (`dtpForm`). Saving it must store what `dtpStandaloneForm`
holds.
-}
dtpStandaloneSaveTests : Test
dtpStandaloneSaveTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Aug 31

        enteredDoses =
            EverySet.singleton VaccineDoseFirst

        enteredDates =
            EverySet.singleton today

        encounterId =
            toEntityUuid "encounter"

        personId =
            toEntityUuid "person"

        saveMsgs form saved =
            let
                data =
                    emptyModel.immunisationData

                ( _, _, appMsgs ) =
                    update today
                        SiteRwanda
                        encounterId
                        emptyModelIndexedDb
                        (SaveDTPStandaloneImmunisation personId saved Nothing)
                        { emptyModel | immunisationData = { data | dtpStandaloneForm = form } }
            in
            appMsgs

        expectedSaveMsg measurementId value =
            App.Model.MsgIndexedDb
                (Backend.Model.MsgWellChildEncounter encounterId
                    (Backend.WellChildEncounter.Model.SaveDTPStandaloneImmunisation personId measurementId value)
                )
    in
    describe "the DTP-standalone save"
        [ test "stores the doses, dates and note entered on the DTP-standalone form" <|
            \_ ->
                saveMsgs
                    { emptyVaccinationForm
                        | administeredDoses = Just enteredDoses
                        , administrationDates = Just enteredDates
                        , administrationNote = Just AdministeredToday
                    }
                    Nothing
                    |> Expect.equal
                        [ expectedSaveMsg Nothing
                            (VaccinationValue enteredDoses enteredDates AdministeredToday)
                        ]
        , test "on edit, takes doses and dates from the saved measurement and saves under its id" <|
            \_ ->
                let
                    measurementId =
                        toEntityUuid "measurement"

                    savedDoses =
                        EverySet.singleton VaccineDoseSecond

                    savedDates =
                        EverySet.singleton (Date.fromCalendarDate 2026 Time.Aug 24)

                    measurement =
                        { dateMeasured = today
                        , nurse = Nothing
                        , healthCenter = Nothing
                        , participantId = personId
                        , deleted = False
                        , encounterId = Just encounterId
                        , value = VaccinationValue savedDoses savedDates AdministeredPreviously
                        }
                in
                saveMsgs
                    { emptyVaccinationForm
                        | administrationNote = Just AdministeredToday
                        , administrationNoteDirty = True
                    }
                    (Just ( measurementId, measurement ))
                    |> Expect.equal
                        [ expectedSaveMsg (Just measurementId)
                            (VaccinationValue savedDoses savedDates AdministeredToday)
                        ]
        ]


ageInMonthsReachedTests : Test
ageInMonthsReachedTests =
    let
        march31 =
            Date.fromCalendarDate 2025 Time.Mar 31

        sep30 =
            Date.fromCalendarDate 2025 Time.Sep 30

        child =
            { testPerson | birthDate = Just march31 }

        expectVitaminA date =
            expectMedicationByAge date SiteRwanda child TaskVitaminA
    in
    describe "ageInMonthsReached"
        [ test "a month-end day that a milestone falls on completes the month" <|
            \_ ->
                ageInMonthsReached march31 sep30 |> Expect.equal 6
        , test "the day before stays one month short" <|
            \_ ->
                ageInMonthsReached march31 (Date.fromCalendarDate 2025 Time.Sep 29) |> Expect.equal 5
        , test "a mid-month birthday counts as usual" <|
            \_ ->
                ageInMonthsReached (Date.fromCalendarDate 2025 Time.Mar 15) (Date.fromCalendarDate 2025 Time.Sep 15)
                    |> Expect.equal 6
        , test "a month-end day of a birthday that exists in that month is not bumped" <|
            \_ ->
                ageInMonthsReached march31 (Date.fromCalendarDate 2025 Time.Aug 31) |> Expect.equal 5
        , test "Vitamin A is offered on the month-end day the child reaches 6 months" <|
            \_ ->
                expectVitaminA sep30 |> Expect.equal True
        , test "the signs of a milestone that falls on a month-end day are those of that age" <|
            \_ ->
                expectedECDSignsOnMilestone march31 sep30 Nothing
                    |> Expect.equal
                        (expectedECDSignsOnMilestone
                            (Date.fromCalendarDate 2025 Time.Mar 15)
                            (Date.fromCalendarDate 2025 Time.Sep 15)
                            Nothing
                        )
        , test "Vitamin A is not offered the day before" <|
            \_ ->
                expectVitaminA (Date.fromCalendarDate 2025 Time.Sep 29) |> Expect.equal False
        ]


{-| The immunisation form on the day a dose falls due.

The scenarios drive the form through the page's own `update`, with the
messages a tap sends, and then read it through the same function the page
and the encounter's task count use. Save is enabled when the form's tasks
completed equal its tasks active.

  - BCG for a child born today: the first dose falls due on the birth day,
    and it is the only BCG dose.
  - DTP for a 30-week-old catch-up child whose first dose was given four
    weeks ago: the second dose falls due today. The third is expected by age,
    but it is due four weeks after the second.

"Recorded as given previously with today's date" is: "Administered
previously?" Yes, pick today in the date picker (the only day it offers for
a dose that falls due today), save the date.

The nurse (Pediatric Care) is asked "will receive today?"; the CHW
(Pediatric Care CHW) is not.

-}
doseFallingDueTodayTests : Test
doseFallingDueTodayTests =
    describe "Immunisation form, a dose that falls due today"
        [ doseFallingDueTodayTestsFor "Well Child nurse" SiteRwanda PediatricCare
        , doseFallingDueTodayTestsFor "Well Child CHW" SiteRwanda PediatricCareChw
        , doseFallingDueTodayTestsFor "Well Child nurse, Burundi" SiteBurundi PediatricCare
        , doseFallingDueTodayTestsFor "Well Child CHW, Burundi" SiteBurundi PediatricCareChw
        ]


doseFallingDueTodayTestsFor : String -> Site -> WellChildEncounterType -> Test
doseFallingDueTodayTestsFor hostName site encounterType =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 10

        isNurse =
            encounterType == PediatricCare

        encounterId =
            toEntityUuid "encounter"

        -- The page model after the given taps, starting from a fresh page.
        afterTaps msgs =
            List.foldl
                (\msg model ->
                    let
                        ( updated, _, _ ) =
                            update today site encounterId emptyModelIndexedDb msg model
                    in
                    updated
                )
                emptyModel
                msgs
                |> .immunisationData

        assembled birthDate history measurements =
            { id = encounterId
            , encounter = Backend.WellChildEncounter.Model.emptyWellChildEncounter (toEntityUuid "participant") today encounterType Nothing
            , participant = testParticipant today WellChildEncounter
            , person = TestFixtures.testChild birthDate
            , measurements = measurements
            , previousMeasurementsWithDates = []
            , vaccinationHistory = history
            , vaccinationProgress = history
            }

        formOf vaccineType birthDate history form =
            Pages.WellChild.Activity.Utils.vaccinationFormDynamicContentAndTasks English
                today
                site
                (assembled birthDate history emptyWellChildMeasurements)
                vaccineType
                form

        inputsOf ( inputs, _, _ ) =
            inputs

        -- What the page saves for the form, as Save does on a new measurement.
        savedValue form =
            toVaccinationValueWithDefault Nothing form

        -- BCG, child born today.
        bcgHistory =
            Dict.empty

        bcgForm data =
            formOf VaccineBCG today bcgHistory data.bcgForm

        bcgRecordedPreviouslyToday =
            afterTaps
                [ SetUpdatePreviousVaccines VaccineBCG VaccineDoseFirst True
                , SetVaccinationUpdateDate VaccineBCG today
                , SaveVaccinationUpdateDate VaccineBCG VaccineDoseFirst
                ]

        bcgGivenToday =
            afterTaps
                [ SetUpdatePreviousVaccines VaccineBCG VaccineDoseFirst False
                , SetWillReceiveVaccineToday VaccineBCG VaccineDoseFirst True
                ]

        -- DTP, catch-up child, dose 1 given four weeks ago, dose 2 due today.
        dtpBirthDate =
            Date.add Date.Weeks -30 today

        dtpFirstDoseDate =
            Date.add Date.Weeks -4 today

        dtpHistory =
            Dict.singleton VaccineDTP (Dict.singleton VaccineDoseFirst dtpFirstDoseDate)

        dtpForm data =
            formOf VaccineDTP dtpBirthDate dtpHistory data.dtpForm

        dtpRecordedPreviouslyToday =
            afterTaps
                [ SetUpdatePreviousVaccines VaccineDTP VaccineDoseSecond True
                , SetVaccinationUpdateDate VaccineDTP today
                , SaveVaccinationUpdateDate VaccineDTP VaccineDoseSecond
                ]

        asQuery inputs =
            Query.fromHtml (div [] inputs)

        notAskedAbout inputs =
            asQuery inputs
                |> Expect.all
                    [ Query.hasNot [ text vaccinationQuestionPrevious ]
                    , Query.hasNot [ text vaccinationQuestionToday ]
                    ]

        askedAbout question inputs =
            asQuery inputs
                |> Query.has [ text question ]

        nurseOnly tests =
            if isNurse then
                tests

            else
                []

        chwOnly tests =
            if isNurse then
                []

            else
                tests
    in
    describe hostName
        (List.concat
            [ [ describe "A dose that falls due today, recorded as given previously with today's date, shows in the dose history and is not asked about again"
                    [ test "on the form, once the date is saved" <|
                        \_ ->
                            bcgForm bcgRecordedPreviouslyToday
                                |> inputsOf
                                |> Expect.all
                                    [ expectDoseInHistory 1 today
                                    , notAskedAbout
                                    ]
                    , test "once the measurement is saved and the form is opened again" <|
                        \_ ->
                            vaccinationFormWithDefault emptyVaccinationForm (savedValue bcgRecordedPreviouslyToday.bcgForm)
                                |> formOf VaccineBCG today bcgHistory
                                |> inputsOf
                                |> Expect.all
                                    [ expectDoseInHistory 1 today
                                    , notAskedAbout
                                    ]
                    , test "once the measurement is saved and the form is revisited in the same session" <|
                        \_ ->
                            vaccinationFormWithDefault bcgRecordedPreviouslyToday.bcgForm (savedValue bcgRecordedPreviouslyToday.bcgForm)
                                |> formOf VaccineBCG today bcgHistory
                                |> Expect.all
                                    [ inputsOf >> expectDoseInHistory 1 today
                                    , inputsOf >> notAskedAbout
                                    , expectSaveEnabled
                                    ]
                    , test "for a catch-up dose (DTP dose 2, four weeks after dose 1)" <|
                        \_ ->
                            dtpForm dtpRecordedPreviouslyToday
                                |> inputsOf
                                |> Expect.all
                                    [ expectDoseInHistory 1 dtpFirstDoseDate
                                    , expectDoseInHistory 2 today
                                    , notAskedAbout
                                    ]
                    , test "the encounter counts the saved immunisation task as completed" <|
                        \_ ->
                            let
                                measurements =
                                    { emptyWellChildMeasurements
                                        | bcgImmunisation =
                                            savedValue bcgRecordedPreviouslyToday.bcgForm
                                                |> Maybe.andThen (TestFixtures.wrapMeasurement today)
                                    }

                                ( completed, active ) =
                                    immunisationTasksCompletedFromTotal English
                                        today
                                        site
                                        (assembled today bcgHistory measurements)
                                        emptyModel.immunisationData
                                        TaskBCG
                            in
                            Expect.equal active completed
                    ]
              , describe "After saving that date, the next dose is not asked about (it is not due yet), and Save is enabled"
                    [ test "DTP dose 3, expected by age, is due four weeks after dose 2" <|
                        \_ ->
                            dtpForm dtpRecordedPreviouslyToday
                                |> Expect.all
                                    [ inputsOf >> notAskedAbout
                                    , expectSaveEnabled
                                    ]
                    , test "BCG, which has no next dose" <|
                        \_ ->
                            bcgForm bcgRecordedPreviouslyToday
                                |> Expect.all
                                    [ inputsOf >> notAskedAbout
                                    , expectSaveEnabled
                                    ]
                    , test "once the measurement is saved and the form is opened again" <|
                        \_ ->
                            vaccinationFormWithDefault emptyVaccinationForm (savedValue dtpRecordedPreviouslyToday.dtpForm)
                                |> formOf VaccineDTP dtpBirthDate dtpHistory
                                |> Expect.all
                                    [ inputsOf >> notAskedAbout
                                    , expectSaveEnabled
                                    ]
                    ]
              ]
            , nurseOnly
                [ describe "A dose given today (\"will receive today: Yes\") keeps its questions on the form, answered, and Save is enabled, as today"
                    [ test "on the form" <|
                        \_ ->
                            bcgForm bcgGivenToday
                                |> Expect.all
                                    [ inputsOf >> expectDoseInHistory 1 today
                                    , inputsOf >> askedAbout vaccinationQuestionToday
                                    , expectSaveEnabled
                                    , \( _, _, active ) -> Expect.atLeast 1 active
                                    ]
                    , test "once the measurement is saved and the form is opened again" <|
                        \_ ->
                            vaccinationFormWithDefault emptyVaccinationForm (savedValue bcgGivenToday.bcgForm)
                                |> formOf VaccineBCG today bcgHistory
                                |> Expect.all
                                    [ inputsOf >> expectDoseInHistory 1 today
                                    , inputsOf >> askedAbout vaccinationQuestionToday
                                    , expectSaveEnabled
                                    , \( _, _, active ) -> Expect.atLeast 1 active
                                    ]
                    , test "a catch-up dose given today keeps the question about that dose, and the next dose is not asked about" <|
                        \_ ->
                            afterTaps
                                [ SetUpdatePreviousVaccines VaccineDTP VaccineDoseSecond False
                                , SetWillReceiveVaccineToday VaccineDTP VaccineDoseSecond True
                                ]
                                |> dtpForm
                                |> Expect.all
                                    [ inputsOf >> expectDoseInHistory 2 today
                                    , inputsOf >> askedAbout vaccinationQuestionToday
                                    , inputsOf >> expectYesAnswerSends 0 (SetWillReceiveVaccineToday VaccineDTP VaccineDoseSecond True)
                                    , expectSaveEnabled
                                    ]
                    ]
                ]
            , [ describe "A dose that falls due today and has not been recorded is still asked about"
                    ([ test "\"administered previously?\", about that dose, with Save disabled until it is answered" <|
                        \_ ->
                            bcgForm emptyModel.immunisationData
                                |> Expect.all
                                    [ inputsOf >> askedAbout vaccinationQuestionPrevious
                                    , inputsOf >> expectYesAnswerSends 0 (SetUpdatePreviousVaccines VaccineBCG VaccineDoseFirst True)
                                    , \( _, completed, active ) -> Expect.notEqual active completed
                                    ]
                     , test "\"administered previously?\", for a catch-up dose (DTP dose 2)" <|
                        \_ ->
                            dtpForm emptyModel.immunisationData
                                |> inputsOf
                                |> Expect.all
                                    [ askedAbout vaccinationQuestionPrevious
                                    , expectYesAnswerSends 0 (SetUpdatePreviousVaccines VaccineDTP VaccineDoseSecond True)
                                    ]
                     ]
                        ++ nurseOnly
                            [ test "for a nurse, \"will receive today?\" once \"administered previously?\" is answered No" <|
                                \_ ->
                                    afterTaps [ SetUpdatePreviousVaccines VaccineBCG VaccineDoseFirst False ]
                                        |> bcgForm
                                        |> inputsOf
                                        |> Expect.all
                                            [ askedAbout vaccinationQuestionToday
                                            , expectYesAnswerSends 1 (SetWillReceiveVaccineToday VaccineBCG VaccineDoseFirst True)
                                            ]
                            ]
                        ++ chwOnly
                            [ test "a CHW is not asked \"will receive today?\", and No enables Save" <|
                                \_ ->
                                    afterTaps [ SetUpdatePreviousVaccines VaccineBCG VaccineDoseFirst False ]
                                        |> bcgForm
                                        |> Expect.all
                                            [ inputsOf >> asQuery >> Query.hasNot [ text vaccinationQuestionToday ]
                                            , expectSaveEnabled
                                            ]
                            ]
                    )
              , describe "A dose given previously on an earlier day behaves as today"
                    [ test "BCG recorded on the birth day, three days ago: in the history, deletable, not asked about, Save enabled" <|
                        \_ ->
                            let
                                birthDate =
                                    Date.add Date.Days -3 today
                            in
                            afterTaps
                                [ SetUpdatePreviousVaccines VaccineBCG VaccineDoseFirst True
                                , SetVaccinationUpdateDate VaccineBCG birthDate
                                , SaveVaccinationUpdateDate VaccineBCG VaccineDoseFirst
                                ]
                                |> .bcgForm
                                |> formOf VaccineBCG birthDate bcgHistory
                                |> Expect.all
                                    [ inputsOf >> expectDoseInHistory 1 birthDate
                                    , inputsOf >> asQuery >> Query.find [ class "history" ] >> Query.has [ class "delete" ]
                                    , inputsOf >> notAskedAbout
                                    , expectSaveEnabled
                                    ]
                    , test "DTP dose 2 recorded two weeks ago: the next dose, due in two weeks, is not asked about, Save enabled" <|
                        \_ ->
                            let
                                firstDoseDate =
                                    Date.add Date.Weeks -8 today

                                secondDoseDate =
                                    Date.add Date.Weeks -2 today

                                history =
                                    Dict.singleton VaccineDTP (Dict.singleton VaccineDoseFirst firstDoseDate)
                            in
                            afterTaps
                                [ SetUpdatePreviousVaccines VaccineDTP VaccineDoseSecond True
                                , SetVaccinationUpdateDate VaccineDTP secondDoseDate
                                , SaveVaccinationUpdateDate VaccineDTP VaccineDoseSecond
                                ]
                                |> .dtpForm
                                |> formOf VaccineDTP dtpBirthDate history
                                |> Expect.all
                                    [ inputsOf >> expectDoseInHistory 2 secondDoseDate
                                    , inputsOf >> notAskedAbout
                                    , expectSaveEnabled
                                    ]
                    ]
              ]
            ]
        )


{-| The nurse saves Next Steps > Next Visit, then reopens an activity from the
encounter's Completed tab and changes an answer. Once the correction is saved,
refreshNextVisitValue takes the saved Next Visit and returns it with its dates
worked out again from the encounter's current data.

Every scenario happens on one day, 15 July 2026, which is also the encounter's
start date. The saved Next Visit holds the dates Next Visit took when it was
saved, from the answers given before the correction (`savedBefore`).

The next pediatric visit date is the earlier of the next ECD visit and the next
medication visit:

  - ECD: under 6 weeks of age the next ECD visit is at 6 weeks, or at 14 weeks
    once the 5-week signs are all answered Yes; at 13 weeks it is at 14 weeks,
    or at 6 months once the 13-week signs are all answered Yes.
  - Medication: under 6 months it is at 6 months of age. Otherwise every
    medication expected by age is due 6 months after it was last given today
    (or today when never given), the latest of those is taken, and a date that
    is today or past becomes today + 6 months.

So a medication correction only moves the date when another medication was
given more recently: a child of 2 years had one medication given 2 months ago
(due again on 15 Nov 2026), and the one corrected today is due on 15 Jan 2027
when given today, or today (so 15 Nov 2026 is the latest) when not given.

-}
nextVisitAfterCorrectionTests : Test
nextVisitAfterCorrectionTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Jul 15

        assembled birthDate previous measurements progress =
            { id = toEntityUuid "encounter-today"
            , encounter = Backend.WellChildEncounter.Model.emptyWellChildEncounter (toEntityUuid "participant") today PediatricCare Nothing
            , participant = testParticipant birthDate WellChildEncounter
            , person = TestFixtures.testChild birthDate
            , measurements = measurements
            , previousMeasurementsWithDates = previous
            , vaccinationHistory = Dict.empty
            , vaccinationProgress = progress
            }

        -- What Next Visit saved, from the answers before the correction.
        savedBefore site before =
            let
                ( immunisationDate, pediatricVisitDate ) =
                    generateNextVisitDates today site before
            in
            { immunisationDate = immunisationDate
            , asapImmunisationDate = generateASAPImmunisationDate today site before
            , pediatricVisitDate = pediatricVisitDate
            , resolutionDate = Nothing
            }

        -- The saved Next Visit once the correction is saved.
        refreshed site before after =
            refreshNextVisitValue today site after (savedBefore site before)

        -- ECD: a child aged 5 weeks on a first visit (no earlier ECD answers),
        -- asked the two 5-week signs.
        fiveWeeksBirthDate =
            Date.fromCalendarDate 2026 Time.Jun 10

        fiveWeeksECD signs =
            assembled fiveWeeksBirthDate
                []
                { emptyWellChildMeasurements | ecd = wrapMeasurement today (EverySet.fromList signs) }
                Dict.empty

        fiveWeeksAllYes =
            fiveWeeksECD [ FollowMothersEyes, MoveArmsAndLegs ]

        fiveWeeksOneNo =
            fiveWeeksECD [ FollowMothersEyes ]

        -- All answers No is stored as NoECDSigns.
        fiveWeeksAllNo =
            fiveWeeksECD [ NoECDSigns ]

        -- 6 and 14 weeks of age.
        sixWeeks =
            Date.fromCalendarDate 2026 Time.Jul 22

        fourteenWeeks =
            Date.fromCalendarDate 2026 Time.Sep 16

        -- ECD: a child aged 13 weeks on a subsequent visit; the 5-week signs
        -- were all answered Yes at the 5-week visit, today the 13-week signs
        -- are asked.
        thirteenWeeksBirthDate =
            Date.fromCalendarDate 2026 Time.Apr 15

        thirteenWeeksECD signs =
            let
                fiveWeekVisit =
                    Date.fromCalendarDate 2026 Time.May 20
            in
            assembled thirteenWeeksBirthDate
                [ ( fiveWeekVisit
                  , ( toEntityUuid "encounter-five-weeks"
                    , { emptyWellChildMeasurements
                        | ecd = wrapMeasurement fiveWeekVisit (EverySet.fromList [ FollowMothersEyes, MoveArmsAndLegs ])
                      }
                    )
                  )
                ]
                { emptyWellChildMeasurements | ecd = wrapMeasurement today (EverySet.fromList signs) }
                Dict.empty

        thirteenWeeksAllYes =
            thirteenWeeksECD [ RaiseHandsUp, Smile, RollSideways ]

        thirteenWeeksOneNo =
            thirteenWeeksECD [ RaiseHandsUp, Smile ]

        -- 14 weeks and 6 months of age for the child born on 15 April.
        thirteenWeeksNextECD =
            Date.fromCalendarDate 2026 Time.Jul 22

        sixMonths =
            Date.fromCalendarDate 2026 Time.Oct 15

        -- Medication: a child aged 2 years (next ECD visit at 3 years, on 15
        -- Jul 2027) whose previous visit, 2 months ago, gave one medication;
        -- today the other medication is answered.
        twoMonthsAgo =
            Date.fromCalendarDate 2026 Time.May 15

        medicationChild birthDate previousMeasurements todayMeasurements =
            assembled birthDate
                [ ( twoMonthsAgo, ( toEntityUuid "encounter-previous", previousMeasurements ) ) ]
                todayMeasurements
                Dict.empty

        twoYearsBirthDate =
            Date.fromCalendarDate 2024 Time.Jul 15

        -- In Rwanda, Mebendazole (1 to 6 years) and Vitamin A (6 months to 6
        -- years) are expected at 2 years.
        mebendazoleToday note =
            medicationChild twoYearsBirthDate
                { emptyWellChildMeasurements | vitaminA = wrapMeasurement twoMonthsAgo AdministeredToday }
                { emptyWellChildMeasurements | mebendezole = wrapMeasurement today note }

        vitaminAToday note =
            medicationChild twoYearsBirthDate
                { emptyWellChildMeasurements | mebendezole = wrapMeasurement twoMonthsAgo AdministeredToday }
                { emptyWellChildMeasurements | vitaminA = wrapMeasurement today note }

        -- In Burundi, Albendazole (6 months to 12 years) and Vitamin A are
        -- expected at 2 years; Mebendazole never is. In Rwanda Albendazole
        -- starts at 6 years, where it is the only medication expected.
        albendazoleToday note =
            medicationChild twoYearsBirthDate
                { emptyWellChildMeasurements | vitaminA = wrapMeasurement twoMonthsAgo AdministeredToday }
                { emptyWellChildMeasurements | albendazole = wrapMeasurement today note }

        -- Due 6 months after today's administration.
        sixMonthsFromToday =
            Date.fromCalendarDate 2027 Time.Jan 15

        -- Due 6 months after the administration 2 months ago.
        fourMonthsFromToday =
            Date.fromCalendarDate 2026 Time.Nov 15

        -- A child aged 14 months, whose next ECD visit (15 months, on 15 Aug
        -- 2026) comes before either medication date.
        fourteenMonthsMebendazoleToday note =
            medicationChild (Date.fromCalendarDate 2025 Time.May 15)
                { emptyWellChildMeasurements | vitaminA = wrapMeasurement twoMonthsAgo AdministeredToday }
                { emptyWellChildMeasurements | mebendezole = wrapMeasurement today note }

        fifteenMonths =
            Date.fromCalendarDate 2026 Time.Aug 15

        -- Immunisation: a child born 2 weeks ago, given BCG and OPV today;
        -- the correction says BCG was not given. ECD and medication answers
        -- do not change.
        newbornBirthDate =
            Date.fromCalendarDate 2026 Time.Jul 1

        newborn vaccines =
            assembled newbornBirthDate
                []
                emptyWellChildMeasurements
                (Dict.fromList <|
                    List.map (\vaccineType -> ( vaccineType, Dict.singleton VaccineDoseFirst today )) vaccines
                )

        newbornBCGAndOPV =
            newborn [ VaccineBCG, VaccineOPV ]

        newbornOPVOnly =
            newborn [ VaccineOPV ]

        newbornSixWeeks =
            Date.fromCalendarDate 2026 Time.Aug 12

        pediatricVisitDateOf =
            .pediatricVisitDate
    in
    describe "Next Visit after a correction from the Completed tab"
        [ describe "Scenario check: the dates Next Visit saved before the correction"
            [ test "ECD at 5 weeks, all Yes: 14 weeks of age" <|
                \_ ->
                    savedBefore SiteRwanda fiveWeeksAllYes
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fourteenWeeks)
            , test "ECD at 5 weeks, one No: 6 weeks of age" <|
                \_ ->
                    savedBefore SiteRwanda fiveWeeksOneNo
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixWeeks)
            , test "ECD at 13 weeks, all Yes: 6 months of age" <|
                \_ ->
                    savedBefore SiteRwanda thirteenWeeksAllYes
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixMonths)
            , test "Mebendazole given today: 6 months from today" <|
                \_ ->
                    savedBefore SiteRwanda (mebendazoleToday AdministeredToday)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixMonthsFromToday)
            , test "Mebendazole not given: when Vitamin A given 2 months ago is due" <|
                \_ ->
                    savedBefore SiteRwanda (mebendazoleToday NonAdministrationLackOfStock)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fourMonthsFromToday)
            ]
        , describe "After Next Visit is saved, correcting an ECD answer from the Completed tab changes the saved next pediatric visit date to the one the corrected answers give"
            [ test "first visit at 5 weeks, a Yes corrected to No: from 14 weeks to 6 weeks of age" <|
                \_ ->
                    refreshed SiteRwanda fiveWeeksAllYes fiveWeeksOneNo
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixWeeks)
            , test "first visit at 5 weeks, a No corrected to Yes: from 6 weeks to 14 weeks of age" <|
                \_ ->
                    refreshed SiteRwanda fiveWeeksOneNo fiveWeeksAllYes
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fourteenWeeks)
            , test "first visit at 5 weeks, every Yes corrected to No (stored as no signs): from 14 weeks to 6 weeks of age" <|
                \_ ->
                    refreshed SiteRwanda fiveWeeksAllYes fiveWeeksAllNo
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixWeeks)
            , test "subsequent visit at 13 weeks, a Yes corrected to No: from 6 months to 14 weeks of age" <|
                \_ ->
                    refreshed SiteRwanda thirteenWeeksAllYes thirteenWeeksOneNo
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just thirteenWeeksNextECD)
            , test "the same correction in Burundi: from 14 weeks to 6 weeks of age" <|
                \_ ->
                    refreshed SiteBurundi fiveWeeksAllYes fiveWeeksOneNo
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixWeeks)
            ]
        , describe "The same holds after correcting an Albendazole, Mebendazole or Vitamin A answer"
            [ test "Mebendazole, given today corrected to not given: from 6 months to 4 months from today" <|
                \_ ->
                    refreshed SiteRwanda (mebendazoleToday AdministeredToday) (mebendazoleToday NonAdministrationLackOfStock)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fourMonthsFromToday)
            , test "Mebendazole, not given corrected to given today: from 4 months to 6 months from today" <|
                \_ ->
                    refreshed SiteRwanda (mebendazoleToday NonAdministrationLackOfStock) (mebendazoleToday AdministeredToday)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just sixMonthsFromToday)
            , test "Vitamin A, given today corrected to not given: from 6 months to 4 months from today" <|
                \_ ->
                    refreshed SiteRwanda (vitaminAToday AdministeredToday) (vitaminAToday NonAdministrationPatientDeclined)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fourMonthsFromToday)
            , test "Albendazole in Burundi, given today corrected to not given: from 6 months to 4 months from today" <|
                \_ ->
                    refreshed SiteBurundi (albendazoleToday AdministeredToday) (albendazoleToday NonAdministrationKnownAllergy)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fourMonthsFromToday)
            , test "a medication correction keeps the date when the next ECD visit comes first (14 months: 15 months of age)" <|
                \_ ->
                    refreshed SiteRwanda (fourteenMonthsMebendazoleToday AdministeredToday) (fourteenMonthsMebendazoleToday NonAdministrationLackOfStock)
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just fifteenMonths)
            ]
        , test "The progress report's Next Appointment pane shows the corrected date (it shows the saved Next Visit's pediatric visit date)" <|
            \_ ->
                -- The pane reads the latest encounter's saved Next Visit and
                -- shows its pediatricVisitDate; the pane function itself is
                -- not exposed.
                refreshed SiteRwanda fiveWeeksAllYes fiveWeeksOneNo
                    |> wrapMeasurement today
                    |> getMeasurementValueFunc
                    |> Maybe.andThen .pediatricVisitDate
                    |> Expect.equal (Just sixWeeks)
        , describe "Reopening Next Visit shows the corrected date"
            [ test "after an ECD correction" <|
                \_ ->
                    Just (refreshed SiteRwanda fiveWeeksAllYes fiveWeeksOneNo)
                        |> nextVisitFormWithDefault emptyModel.nextStepsData.nextVisitForm
                        |> .pediatricVisitDate
                        |> Expect.equal (Just sixWeeks)
            , test "after a medication correction" <|
                \_ ->
                    Just (refreshed SiteRwanda (mebendazoleToday AdministeredToday) (mebendazoleToday NonAdministrationLackOfStock))
                        |> nextVisitFormWithDefault emptyModel.nextStepsData.nextVisitForm
                        |> .pediatricVisitDate
                        |> Expect.equal (Just fourMonthsFromToday)
            ]
        , describe "The next immunisation date is worked out again after a vaccination correction, as today"
            [ test "BCG given today corrected to not given: the immunisation dates are those the corrected vaccinations give" <|
                \_ ->
                    refreshed SiteRwanda newbornBCGAndOPV newbornOPVOnly
                        |> Expect.all
                            [ .immunisationDate >> Expect.equal (generateNextDateForImmunisationVisit today SiteRwanda newbornOPVOnly)
                            , .asapImmunisationDate >> Expect.equal (generateASAPImmunisationDate today SiteRwanda newbornOPVOnly)

                            -- The correction does move a date, so the
                            -- scenario tells a refresh from no refresh.
                            , \value ->
                                ( value.immunisationDate, value.asapImmunisationDate )
                                    |> Expect.notEqual
                                        (savedBefore SiteRwanda newbornBCGAndOPV
                                            |> (\saved -> ( saved.immunisationDate, saved.asapImmunisationDate ))
                                        )
                            ]
            , test "a vaccination correction keeps the pediatric visit date the unchanged ECD answers give (6 weeks of age)" <|
                \_ ->
                    refreshed SiteRwanda newbornBCGAndOPV newbornOPVOnly
                        |> pediatricVisitDateOf
                        |> Expect.equal (Just newbornSixWeeks)
            , test "an ECD correction keeps the immunisation dates the unchanged vaccinations give" <|
                \_ ->
                    refreshed SiteRwanda fiveWeeksAllYes fiveWeeksOneNo
                        |> (\value -> ( value.immunisationDate, value.asapImmunisationDate ))
                        |> Expect.equal
                            ( generateNextDateForImmunisationVisit today SiteRwanda fiveWeeksOneNo
                            , generateASAPImmunisationDate today SiteRwanda fiveWeeksOneNo
                            )
            ]
        , describe "A correction made before Next Visit is saved changes nothing extra; Next Visit takes the current answers when it is saved, as today"
            [ test "Next Visit saved after an ECD correction takes the corrected answers" <|
                \_ ->
                    generateNextVisitDates today SiteRwanda fiveWeeksOneNo
                        |> Tuple.second
                        |> Expect.equal (Just sixWeeks)
            , test "Next Visit saved after a medication correction takes the corrected answers" <|
                \_ ->
                    generateNextVisitDates today SiteRwanda (mebendazoleToday NonAdministrationLackOfStock)
                        |> Tuple.second
                        |> Expect.equal (Just fourMonthsFromToday)
            ]
        , test "A correction keeps the saved resolution date" <|
            \_ ->
                -- The resolution date is not worked out from the encounter's
                -- answers, so a refresh carries it over unchanged.
                savedBefore SiteRwanda fiveWeeksAllYes
                    |> (\saved -> { saved | resolutionDate = Just today })
                    |> refreshNextVisitValue today SiteRwanda fiveWeeksOneNo
                    |> .resolutionDate
                    |> Expect.equal (Just today)
        ]


{-| What is saved once a nutrition assessment task of a Well Child visit is
saved: `nutritionAssessmentRewrites` gives the assessment and says which
stored copies of it to rewrite.

There are two stored copies: the one stored with the nutrition signs, and the
one on the follow-up. The copy stored with the signs is worked out when the
signs are saved, from the measurements saved before them, so it can be stale
("none") once the tasks are complete.

The app passes the database and the visit as they were before the save and as
they are after. The "before" ones are to go away, so every scenario carries
its meaning in the "after" visit: what each record stores there. The "before"
visit is the realistic one, the "after" one less the measurement just saved
(or with its old value, for an edit).

MUAC decides the assessment in these scenarios (normal 13.5, moderate 12,
severe 11), with the signs. Weight never does: there are no growth charts
loaded. For a child of 12 months Height, Head Circumference, MUAC, Nutrition
signs and Weight are mandatory; at a Newborn Exam, Head Circumference,
Nutrition signs and Weight.

-}
nutritionAssessmentRewritesTests : Test
nutritionAssessmentRewritesTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 20

        childId =
            toEntityUuid "child"

        measurementsOf visit =
            { emptyWellChildMeasurements
                | height = Maybe.andThen (HeightInCm >> wrapMeasurementWithId "height" today) visit.height
                , headCircumference =
                    Maybe.andThen
                        (\cm ->
                            wrapMeasurementWithId "head-circumference"
                                today
                                { headCircumference = HeadCircumferenceInCm cm, notes = EverySet.singleton NoMeasurementNotes }
                        )
                        visit.headCircumference
                , muac = Maybe.andThen (MuacInCm >> wrapMeasurementWithId "muac" today) visit.muac
                , nutrition = Maybe.andThen (visitSignsValue >> wrapMeasurementWithId signsRecordId today) visit.signs
                , weight = Maybe.andThen (WeightInKg >> wrapMeasurementWithId "weight" today) visit.weight
                , followUp = Maybe.andThen (visitFollowUpValue >> wrapMeasurementWithId followUpRecordId today) visit.followUp
            }

        assembledFor encounterType person visit =
            let
                participant =
                    testParticipant today WellChildEncounter
            in
            { id = toEntityUuid "encounter"
            , encounter = Backend.WellChildEncounter.Model.emptyWellChildEncounter (toEntityUuid "participant") today encounterType Nothing
            , participant = { participant | person = childId }
            , person = person
            , measurements = measurementsOf visit
            , previousMeasurementsWithDates = []
            , vaccinationHistory = Dict.empty
            , vaccinationProgress = Dict.empty
            }

        rewritesWithRequests requests encounterType ageInMonths after =
            let
                person =
                    testChild (Date.add Date.Months -ageInMonths today)

                db =
                    { emptyModelIndexedDb
                        | people = Dict.singleton childId (Success person)
                        , wellChildEncounterRequests = Dict.singleton (toEntityUuid "encounter") requests
                    }
            in
            Pages.WellChild.Activity.Utils.nutritionAssessmentRewrites today
                ZScore.Model.emptyModel
                db
                (assembledFor encounterType person after)
                |> rewritesOutcome

        rewritesAt =
            rewritesWithRequests noSaves

        rewrites =
            rewritesAt PediatricCare 12

        noSaves =
            Backend.WellChildEncounter.Model.emptyModel

        -- A severe MUAC and no danger signs, in the order the popup is
        -- compared in (by name).
        severe =
            [ AssesmentDangerSignsNotPresent, AssesmentAcuteMalnutritionSevere ]

        -- Every mandatory task done; the signs (edema) were saved with
        -- "none", worked out before them.
        edemaFirstSaved =
            { emptyNutritionAssessmentVisit
                | height = Just 75
                , headCircumference = Just 45
                , muac = Just 13.5
                , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                , weight = Just 9
            }

        edemaRewritten =
            Just
                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                , followUp = Nothing
                }
    in
    describe "nutritionAssessmentRewrites (Well Child)"
        [ describe "in any activity order"
            [ test "Well Child visit: entering Height, Head Circumference, MUAC, Nutrition signs, then Weight, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    rewrites edemaFirstSaved
                        |> Expect.equal edemaRewritten
            , test "Well Child visit: entering Height, MUAC, Nutrition signs, Weight, then Head Circumference, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    rewrites edemaFirstSaved
                        |> Expect.equal edemaRewritten

            -- MUAC last changes the assessment, from the signs alone to a
            -- severe MUAC.
            , test "Well Child visit: entering Height, Head Circumference, Nutrition signs, Weight, then MUAC, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { edemaFirstSaved | muac = Just 11 }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentDangerSignsPresent, AssesmentAcuteMalnutritionSevere ]
                                , nutrition = signsRewritten [ Edema ] [ "danger-signs-present", "malnutrition-severe" ]
                                , followUp = Nothing
                                }
                            )

            -- A one month old at a Newborn Exam: no Height or MUAC.
            , test "Well Child Newborn Exam: entering Head Circumference, Nutrition signs, then Weight, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | headCircumference = Just 36
                                , signs = Just ( [ Apathy ], [ NoNutritionAssessment ] )
                                , weight = Just 4
                            }
                    in
                    rewritesAt NewbornExam 1 after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Apathy ] ]
                                , nutrition = signsRewritten [ Apathy ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )
            ]

        -- MUAC was 12 (moderate) when the signs were saved, then corrected
        -- to 13.5 before Weight; nothing is rewritten while a mandatory task
        -- is missing.
        , test "Well Child visit: when there is no assessment, the copy stored with the signs means \"no assessment\": a stale assessment is replaced" <|
            \_ ->
                let
                    after =
                        { edemaFirstSaved | signs = Just ( [ NormalChildNutrition ], [ AssesmentAcuteMalnutritionModerate, AssesmentDangerSignsNotPresent ] ) }
                in
                rewrites after
                    |> Expect.equal
                        (Just
                            { popup = []
                            , nutrition = signsRewritten [ NormalChildNutrition ] [ "none" ]
                            , followUp = Nothing
                            }
                        )

        -- Both copies store the severe assessment. MUAC is corrected from
        -- 11 to 13.5: no assessment any more.
        , test "Well Child visit: editing a measurement so the assessment changes still updates both stored copies" <|
            \_ ->
                let
                    after =
                        { edemaFirstSaved
                            | signs = Just ( [ NormalChildNutrition ], severe )
                            , followUp = Just severe
                        }
                in
                rewrites after
                    |> Expect.equal
                        (Just
                            { popup = []
                            , nutrition = signsRewritten [ NormalChildNutrition ] [ "none" ]
                            , followUp = followUpRewritten [ "none" ]
                            }
                        )

        -- Weight is corrected; both copies already store the severe
        -- assessment.
        , test "Well Child visit: when the stored copy already matches, nothing is saved again" <|
            \_ ->
                let
                    after =
                        { edemaFirstSaved
                            | muac = Just 11
                            , signs = Just ( [ NormalChildNutrition ], severe )
                            , weight = Just 9.2
                            , followUp = Just severe
                        }
                in
                rewrites after
                    |> Expect.equal (Just { popup = severe, nutrition = Nothing, followUp = Nothing })

        -- The follow-up was saved from Next Steps with the right
        -- assessment; the copy stored with the signs is still "none". Height
        -- is corrected. Only the stale copy is saved.
        , test "Well Child visit: when the follow-up's copy already matches, only the copy stored with the signs is saved" <|
            \_ ->
                let
                    after =
                        { edemaFirstSaved
                            | height = Just 76
                            , followUp = Just [ AssesmentMalnutritionSigns [ Edema ] ]
                        }
                in
                rewrites after
                    |> Expect.equal edemaRewritten
        , describe "a save still on its way"
            [ -- The follow-up was saved with the old assessment, and its new
              -- save is still on its way.
              test "Well Child visit: while the follow-up's save is on its way, it is not saved again" <|
                \_ ->
                    let
                        after =
                            { edemaFirstSaved
                                | signs = Just ( [ Edema ], [ AssesmentMalnutritionSigns [ Edema ] ] )
                                , followUp = Just severe
                            }
                    in
                    rewritesWithRequests { noSaves | saveFollowUp = Loading } PediatricCare 12 after
                        |> Expect.equal (Just { popup = [ AssesmentMalnutritionSigns [ Edema ] ], nutrition = Nothing, followUp = Nothing })
            , test "Well Child visit: while the signs' own save is on its way, the copy stored with them is still rewritten" <|
                \_ ->
                    rewritesWithRequests { noSaves | saveNutrition = Loading } PediatricCare 12 edemaFirstSaved
                        |> Expect.equal edemaRewritten
            ]
        , test "Well Child visit: while a mandatory task is missing, there is nothing to save" <|
            \_ ->
                rewrites { edemaFirstSaved | weight = Nothing }
                    |> Expect.equal Nothing
        ]


{-| A Well Child encounter's nutrition assessment is made as of today, also
for an encounter that started on an earlier day. Today is June 1 2020; the
encounter started on April 1. The child, born November 1 2019, was 5 months
old on April 1 and is 7 months old today.

With `linearWeightForAgeZScores` the z-score is the weight minus 10: 7.5 kg is
moderate underweight. Under 6 months a moderate weight alone is moderate
underweight. From 6 months it needs a moderate earlier visit, and a Well
Child encounter does not compare with earlier visits.

-}
wellChildAssessedAsTodayTests : Test
wellChildAssessedAsTodayTests =
    describe "Well Child encounters are assessed as today"
        [ test "Well Child encounters are assessed as today: the child's age is taken today for an encounter started on an earlier day" <|
            \_ ->
                let
                    childId =
                        toEntityUuid "child"

                    encounter =
                        "well-child-encounter"

                    -- The Well Child encounter of April 1, weighing 7.5 kg.
                    db =
                        dbWithChildWeights childId
                            (testChild (Date.fromCalendarDate 2019 Time.Nov 1))
                            [ childWeight WellChildEncounterWeight encounter (Date.fromCalendarDate 2020 Time.Apr 1) 7.5 ]
                in
                Pages.WellChild.Encounter.Utils.generateAssembledData SiteRwanda (toEntityUuid encounter) db
                    |> RemoteData.toMaybe
                    |> Maybe.map
                        (generateNutritionAssessment (Date.fromCalendarDate 2020 Time.Jun 1) linearWeightForAgeZScores db
                            >> List.member AssesmentUnderweightModerate
                        )
                    |> Expect.equal (Just False)
        ]


{-| WHO calls the measurement length while the child is measured lying down,
which is until 24 months of age, and height from then on. Only sites with
HealthyStart make the distinction.
-}
heightLabelTests : Test
heightLabelTests =
    let
        birthDate =
            Date.fromCalendarDate 2024 Time.Mar 15

        monthsOld months =
            Date.add Date.Months months birthDate

        dayBefore =
            Date.add Date.Days -1

        healthyStart =
            EverySet.singleton FeatureHealthyStart

        labelOn features date =
            resolveHeightLabel features (Just birthDate) date

        word =
            Translate.HeightLabel >> Translate.translate English
    in
    describe "the word for the child's height"
        [ test "a child of 23 months is measured for Length" <|
            \_ ->
                labelOn healthyStart (monthsOld 23)
                    |> Expect.equal LabelLength
        , test "a child of 24 months is measured for Height" <|
            \_ ->
                labelOn healthyStart (monthsOld 24)
                    |> Expect.equal LabelHeight
        , test "the day before the child is 24 months, it is still Length" <|
            \_ ->
                labelOn healthyStart (dayBefore (monthsOld 24))
                    |> Expect.equal LabelLength
        , test "on the day of birth it is Length" <|
            \_ ->
                labelOn healthyStart birthDate
                    |> Expect.equal LabelLength
        , test "a child of 5 years is measured for Height" <|
            \_ ->
                labelOn healthyStart (monthsOld 60)
                    |> Expect.equal LabelHeight
        , test "Length is used when HealthyStart is one of several features of the site" <|
            \_ ->
                labelOn (EverySet.fromList [ FeatureNCDA, FeatureHealthyStart, FeatureStockManagementHC ]) (monthsOld 23)
                    |> Expect.equal LabelLength
        , test "sites without healthy_start still say Height, with no features at all" <|
            \_ ->
                List.map (labelOn EverySet.empty) [ birthDate, monthsOld 23, monthsOld 24 ]
                    |> Expect.equal [ LabelHeight, LabelHeight, LabelHeight ]
        , test "sites without healthy_start still say Height, with other features on" <|
            \_ ->
                labelOn (EverySet.fromList [ FeatureNCDA, FeatureGroupEducation ]) (monthsOld 23)
                    |> Expect.equal LabelHeight
        , test "a child whose birth date is unknown is not known to be under 24 months, so it is Height" <|
            \_ ->
                resolveHeightLabel healthyStart Nothing (monthsOld 23)
                    |> Expect.equal LabelHeight
        , -- One child, on four dates. The word depends only on the child's age
          -- on the date given.
          test "the word follows the child's age on the date given: Length at 6 and 23 months, Height at 24 and 30" <|
            \_ ->
                [ monthsOld 6, monthsOld 23, monthsOld 24, monthsOld 30 ]
                    |> List.map (labelOn healthyStart)
                    |> Expect.equal [ LabelLength, LabelLength, LabelHeight, LabelHeight ]
        , test "the words shown are Length and Height" <|
            \_ ->
                List.map word [ LabelLength, LabelHeight ]
                    |> Expect.equal [ "Length", "Height" ]
        ]


{-| The Nutrition Assessment page of a Standard Pediatric Visit, with the height
task open and 84 cm typed in. The visit starts today and holds only a weight, so
the height is still to be saved.
-}
heightWordingOnScreenTests : Test
heightWordingOnScreenTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Jul 27

        childId =
            toEntityUuid "child"

        visit =
            "well-child-encounter"

        encounterId =
            toEntityUuid visit

        healthyStart =
            EverySet.singleton FeatureHealthyStart

        birthDateAt ageMonths =
            Date.add Date.Months -ageMonths today

        db ageMonths =
            dbWithChildWeights childId
                (testChild (birthDateAt ageMonths))
                [ childWeight WellChildEncounterWeight visit today 11 ]

        nutritionAssessmentData =
            emptyModel.nutritionAssessmentData

        model =
            { emptyModel
                | nutritionAssessmentData =
                    { nutritionAssessmentData
                        | activeTask = Just TaskHeight
                        , heightForm = { emptyHeightForm | height = Just 84, heightDirty = True }
                    }
            }

        page features ageMonths popup =
            Pages.WellChild.Activity.View.view English
                today
                ZScore.Test.testModel
                SiteRwanda
                features
                encounterId
                False
                WellChildNutritionAssessment
                (db ageMonths)
                { model | warningPopupState = popup }
                |> Query.fromHtml

        outOfRangePopup =
            Just (PopupMeasurementOutOfRange [ MeasurementHeight ])

        -- The four places that name the measurement. The page as a whole is
        -- checked too, for the other word left behind anywhere else on it.
        places =
            [ ( "task", Nothing, Query.find [ classes [ "link-section", "active" ] ] )
            , ( "form", Nothing, Query.find [ classes [ "ui", "form", "height" ] ] >> Query.find [ class "label" ] )
            , ( "z-score label", Nothing, Query.find [ classes [ "z-score", "age" ] ] )
            , ( "out-of-range message", outOfRangePopup, Query.find [ class "out-of-range-measurement" ] )
            ]

        saysOnly shown notShown features ageMonths =
            places
                |> List.map
                    (\( place, popup, findPlace ) ->
                        test (place ++ " says " ++ shown) <|
                            \_ ->
                                page features ageMonths popup
                                    |> findPlace
                                    |> Expect.all
                                        [ Query.has [ text shown ]
                                        , Query.hasNot [ text notShown ]
                                        ]
                    )
                |> (::)
                    (test ("nothing on the page says " ++ notShown) <|
                        \_ ->
                            page features ageMonths outOfRangePopup
                                |> Query.hasNot [ text notShown ]
                    )

        zScoreAt ageMonths =
            ZScore.Utils.zScoreLengthHeightForAge ZScore.Test.testModel
                (ZScore.Utils.diffDays (birthDateAt ageMonths) today)
                testPerson.gender
                (ZScore.Model.Centimetres 84)
                |> Maybe.map ZScore.Utils.viewZScore

        expectZScoreShown features ageMonths =
            case zScoreAt ageMonths of
                Just zScore ->
                    page features ageMonths Nothing
                        |> Query.find [ classes [ "z-score", "age" ] ]
                        |> Query.find [ class "sub" ]
                        |> Query.has [ text zScore ]

                Nothing ->
                    Expect.fail "84 cm should have a z-score at this age"
    in
    describe "the height task of a Standard Pediatric Visit"
        [ describe "for a child of 23 months, with healthy_start" <|
            saysOnly "Length" "Height" healthyStart 23
        , describe "for a child of 24 months, with healthy_start" <|
            saysOnly "Height" "Length" healthyStart 24
        , describe "for a child of 23 months, on a site without healthy_start" <|
            saysOnly "Height" "Length" EverySet.empty 23
        , describe "saved values and z-scores are unchanged"
            [ test "the z-score shown at 23 months, with healthy_start" <|
                \_ -> expectZScoreShown healthyStart 23
            , test "the z-score shown at 23 months, without healthy_start" <|
                \_ -> expectZScoreShown EverySet.empty 23
            , test "the z-score shown at 24 months, with healthy_start" <|
                \_ -> expectZScoreShown healthyStart 24
            , test "84 cm entered at 23 months is saved as a height of 84 cm" <|
                \_ ->
                    let
                        ( _, _, appMsgs ) =
                            update today
                                SiteRwanda
                                encounterId
                                (db 23)
                                (SaveHeight EverySet.empty childId Nothing Nothing)
                                model
                    in
                    appMsgs
                        |> List.member
                            (Backend.WellChildEncounter.Model.SaveHeight childId Nothing (HeightInCm 84)
                                |> Backend.Model.MsgWellChildEncounter encounterId
                                |> App.Model.MsgIndexedDb
                            )
                        |> Expect.equal True
            ]
        ]


{-| The data of an encounter of the given type, on the given day, with nothing
measured and no encounters before it.
-}
assembledOn : Date -> WellChildEncounterType -> Person -> AssembledData
assembledOn date encounterType person =
    { id = toEntityUuid "encounter"
    , encounter =
        Backend.WellChildEncounter.Model.emptyWellChildEncounter
            (toEntityUuid "participant")
            date
            encounterType
            Nothing
    , participant = testParticipant date WellChildEncounter
    , person = person
    , measurements = emptyWellChildMeasurements
    , previousMeasurementsWithDates = []
    , vaccinationHistory = Dict.empty
    , vaccinationProgress = Dict.empty
    }


{-| The page's model with the given Nutrition Assessment task selected.
-}
modelWithActiveTask : Maybe NutritionAssessmentTask -> Model
modelWithActiveTask activeTask =
    let
        data =
            emptyModel.nutritionAssessmentData
    in
    { emptyModel | nutritionAssessmentData = { data | activeTask = activeTask } }


{-| Earlier visits are offered at a nurse's Standard Pediatric Visit, on a site
with healthy\_start, for a child under 24 months.
-}
expectEarlierVisitsTests : Test
expectEarlierVisitsTests =
    let
        birthDate =
            Date.fromCalendarDate 2024 Time.Mar 15

        healthyStart =
            EverySet.singleton FeatureHealthyStart

        offeredOn date features encounterType person =
            assembledOn date encounterType person
                |> expectEarlierVisits date features

        tenWeeksOld =
            Date.add Date.Weeks 10 birthDate

        offeredBornOn birth date =
            offeredOn date healthyStart PediatricCare (testChild birth)

        turns24Months =
            Date.add Date.Months 24 birthDate

        record =
            earlierVisitsRecord "record" tenWeeksOld [ earlierVisit (Date.add Date.Days 7 birthDate) (Just 3.2) Nothing Nothing ]

        page features =
            Pages.WellChild.Activity.View.view English
                tenWeeksOld
                ZScore.Test.testModel
                SiteRwanda
                features
                (toEntityUuid "visit")
                False
                WellChildNutritionAssessment
                (dbWithChildWeights (toEntityUuid "child")
                    (testChild birthDate)
                    [ childWeight WellChildEncounterWeight "visit" tenWeeksOld 5 ]
                )
                (modelWithActiveTask (Just TaskEarlierVisits))
                |> Query.fromHtml
                |> Query.findAll [ class "earlier-visits" ]
    in
    describe "offering earlier visits"
        [ test "they are offered at a 10-week Standard Pediatric Visit, with healthy_start" <|
            \_ ->
                offeredOn tenWeeksOld healthyStart PediatricCare (testChild birthDate)
                    |> Expect.equal True
        , test "they are offered when healthy_start is one of several features of the site" <|
            \_ ->
                offeredOn tenWeeksOld (EverySet.fromList [ FeatureNCDA, FeatureHealthyStart ]) PediatricCare (testChild birthDate)
                    |> Expect.equal True
        , test "nothing changes on sites without healthy_start" <|
            \_ ->
                [ EverySet.empty, EverySet.fromList [ FeatureNCDA, FeatureGroupEducation ] ]
                    |> List.map (\features -> offeredOn tenWeeksOld features PediatricCare (testChild birthDate))
                    |> Expect.equal [ False, False ]
        , test "they are not offered at a CHW visit or a newborn exam" <|
            \_ ->
                [ PediatricCareChw, NewbornExam ]
                    |> List.map (\encounterType -> offeredOn tenWeeksOld healthyStart encounterType (testChild birthDate))
                    |> Expect.equal [ False, False ]
        , test "they are offered until the day before the child is 24 months" <|
            \_ ->
                [ Date.add Date.Months 23 birthDate, Date.add Date.Days -1 turns24Months ]
                    |> List.map (offeredBornOn birthDate)
                    |> Expect.equal [ True, True ]
        , test "they are not offered from the day the child is 24 months" <|
            \_ ->
                [ turns24Months, Date.add Date.Days 1 turns24Months, Date.add Date.Months 60 birthDate ]
                    |> List.map (offeredBornOn birthDate)
                    |> Expect.equal [ False, False, False ]
        , test "a child born on February 29 is 24 months on February 28" <|
            \_ ->
                [ dateOn 2026 Time.Feb 27, dateOn 2026 Time.Feb 28 ]
                    |> List.map (offeredBornOn (dateOn 2024 Time.Feb 29))
                    |> Expect.equal [ True, False ]
        , test "a child with no birth date is not offered them" <|
            \_ ->
                offeredOn tenWeeksOld healthyStart PediatricCare { testPerson | birthDate = Nothing }
                    |> Expect.equal False
        , test "they are still offered once some were entered, during the same visit or a later one" <|
            \_ ->
                let
                    assembled =
                        assembledOn tenWeeksOld PediatricCare (testChild birthDate)

                    withRecord =
                        { emptyWellChildMeasurements | earlierVisits = Just record }
                in
                [ { assembled | measurements = withRecord }
                , { assembled | previousMeasurementsWithDates = [ ( Date.add Date.Weeks 6 birthDate, ( toEntityUuid "previous", withRecord ) ) ] }
                ]
                    |> List.map (expectEarlierVisits tenWeeksOld healthyStart)
                    |> Expect.equal [ True, True ]
        , test "with their task selected, the page shows the earlier visits section with healthy_start" <|
            \_ -> page healthyStart |> Query.count (Expect.equal 1)
        , test "with their task selected, the page does not show the earlier visits section without healthy_start" <|
            \_ -> page EverySet.empty |> Query.count (Expect.equal 0)
        ]


{-| The checks on an earlier visit, for a child born on 2026-10-15 whose
first Standard Pediatric Visit was at 10 weeks, on 2026-12-24.
-}
validateEarlierVisitTests : Test
validateEarlierVisitTests =
    let
        birthDate =
            dateOn 2026 Time.Oct 15

        firstVisitDate =
            dateOn 2026 Time.Dec 24

        dayBefore =
            Date.add Date.Days -1

        dayAfter =
            Date.add Date.Days 1

        visitDate =
            dateOn 2026 Time.Oct 22

        validateAt site otherDates =
            validateEarlierVisit site { birthDate = birthDate, firstVisitDate = firstVisitDate, otherDates = otherDates }

        validate =
            validateAt SiteRwanda

        formOn date weight height headCircumference =
            { emptyEarlierVisitForm
                | date = Just date
                , weight = weight
                , height = height
                , headCircumference = headCircumference
            }

        weightOn date =
            formOn date (Just 3.2) Nothing Nothing

        accepted date =
            Ok (earlierVisit date (Just 3.2) Nothing Nothing)

        errorsOf result =
            case result of
                Ok _ ->
                    []

                Err errors ->
                    errors

        isDateError error =
            List.member error
                [ EarlierVisitDateBeforeBirth, EarlierVisitDateMissing, EarlierVisitDateNotBeforeFirstVisit, EarlierVisitDateTaken ]

        outOfRangeOf result =
            errorsOf result
                |> List.concatMap
                    (\error ->
                        case error of
                            EarlierVisitOutOfRange measurements ->
                                measurements

                            _ ->
                                []
                    )

        -- The range of one measurement, entered as the visit's only value.
        limitTest name toForm measurement ( low, high ) =
            describe name
                [ test "the ends of the range are accepted" <|
                    \_ ->
                        [ low, high ]
                            |> List.map (toForm >> validate [] >> isAccepted)
                            |> Expect.equal [ True, True ]
                , test "just outside either end is refused" <|
                    \_ ->
                        [ low - 0.1, high + 0.1 ]
                            |> List.map (toForm >> validate [])
                            |> Expect.equal
                                [ Err [ EarlierVisitOutOfRange [ measurement ] ]
                                , Err [ EarlierVisitOutOfRange [ measurement ] ]
                                ]
                , test "0 is out of range, not a value left empty" <|
                    \_ ->
                        validate [] (toForm 0)
                            |> Expect.equal (Err [ EarlierVisitOutOfRange [ measurement ] ])
                ]

        isAccepted result =
            case result of
                Ok _ ->
                    True

                Err _ ->
                    False
    in
    describe "checking an earlier visit"
        [ test "a visit with a date and all three values is accepted as entered" <|
            \_ ->
                validate [] (formOn visitDate (Just 3.2) (Just 50) (Just 35))
                    |> Expect.equal (Ok (earlierVisit visitDate (Just 3.2) (Just 50) (Just 35)))
        , describe "a date is required, on or after the birth date and before the first Standard Pediatric Visit"
            [ test "a date is required" <|
                \_ ->
                    validate [] { emptyEarlierVisitForm | weight = Just 3.2 }
                        |> Expect.equal (Err [ EarlierVisitDateMissing ])
            , test "the birth date is accepted" <|
                \_ -> validate [] (weightOn birthDate) |> Expect.equal (accepted birthDate)
            , test "the day before the birth date is refused" <|
                \_ ->
                    validate [] (weightOn (dayBefore birthDate))
                        |> Expect.equal (Err [ EarlierVisitDateBeforeBirth ])
            , test "the day before the first Standard Pediatric Visit is accepted" <|
                \_ -> validate [] (weightOn (dayBefore firstVisitDate)) |> Expect.equal (accepted (dayBefore firstVisitDate))
            , test "the day of the first Standard Pediatric Visit and the day after it are refused" <|
                \_ ->
                    [ firstVisitDate, dayAfter firstVisitDate ]
                        |> List.map (weightOn >> validate [])
                        |> Expect.equal [ Err [ EarlierVisitDateNotBeforeFirstVisit ], Err [ EarlierVisitDateNotBeforeFirstVisit ] ]
            ]
        , describe "two earlier visits cannot have the same date"
            [ test "a date of another earlier visit is refused" <|
                \_ ->
                    validate [ birthDate, visitDate ] (weightOn visitDate)
                        |> Expect.equal (Err [ EarlierVisitDateTaken ])
            , test "the days next to another earlier visit are accepted" <|
                \_ ->
                    [ dayBefore visitDate, dayAfter visitDate ]
                        |> List.map (weightOn >> validate [ visitDate ])
                        |> Expect.equal [ accepted (dayBefore visitDate), accepted (dayAfter visitDate) ]
            , test "a corrected visit can keep its date, but not take the date of another" <|
                \_ ->
                    let
                        form =
                            weightOn visitDate

                        editing =
                            { form | editing = Just ( toEntityUuid "record", visitDate ) }
                    in
                    [ editing, { editing | date = Just birthDate } ]
                        |> List.map (validate [ birthDate ])
                        |> Expect.equal [ accepted visitDate, Err [ EarlierVisitDateTaken ] ]
            , test "one date error is given when a date is wrong in two ways" <|
                \_ ->
                    [ dayBefore birthDate, firstVisitDate ]
                        |> List.map
                            (\date ->
                                validate [ date ] (weightOn date)
                                    |> errorsOf
                                    |> List.filter isDateError
                                    |> List.length
                            )
                        |> Expect.equal [ 1, 1 ]
            ]
        , describe "at least one value is required"
            [ test "a visit with only a date is refused" <|
                \_ ->
                    validate [] (formOn visitDate Nothing Nothing Nothing)
                        |> Expect.equal (Err [ EarlierVisitNoValues ])
            , test "any one of the three values is enough" <|
                \_ ->
                    [ formOn visitDate (Just 3.2) Nothing Nothing
                    , formOn visitDate Nothing (Just 50) Nothing
                    , formOn visitDate Nothing Nothing (Just 35)
                    ]
                        |> List.map (validate [])
                        |> Expect.equal
                            [ Ok (earlierVisit visitDate (Just 3.2) Nothing Nothing)
                            , Ok (earlierVisit visitDate Nothing (Just 50) Nothing)
                            , Ok (earlierVisit visitDate Nothing Nothing (Just 35))
                            ]
            , test "an empty form is told about both the date and the values" <|
                \_ ->
                    validate [] emptyEarlierVisitForm
                        |> errorsOf
                        |> Expect.all
                            [ List.length >> Expect.equal 2
                            , List.member EarlierVisitDateMissing >> Expect.equal True
                            , List.member EarlierVisitNoValues >> Expect.equal True
                            ]
            ]
        , describe "E-Heza's current limits for each measurement apply"
            [ limitTest "weight, 0.5 to 200 kg" (\value -> formOn visitDate (Just value) Nothing Nothing) MeasurementWeight ( 0.5, 200 )
            , limitTest "length, 25 to 250 cm" (\value -> formOn visitDate Nothing (Just value) Nothing) MeasurementHeight ( 25, 250 )
            , limitTest "head circumference, 20 to 70 cm" (\value -> formOn visitDate Nothing Nothing (Just value)) MeasurementHeadCircumference ( 20, 70 )
            , test "every measurement out of range is named, in one error" <|
                \_ ->
                    let
                        result =
                            validate [] (formOn visitDate (Just 3200) (Just 500) (Just 350))
                    in
                    Expect.all
                        [ \_ -> errorsOf result |> List.length |> Expect.equal 1
                        , \_ -> outOfRangeOf result |> List.length |> Expect.equal 3
                        , \_ ->
                            [ MeasurementHeadCircumference, MeasurementHeight, MeasurementWeight ]
                                |> List.filter (\measurement -> not (List.member measurement (outOfRangeOf result)))
                                |> Expect.equal []
                        ]
                        ()
            , test "a measurement within its range is not named with one that is not" <|
                \_ ->
                    validate [] (formOn visitDate (Just 3.2) (Just 500) (Just 35))
                        |> Expect.equal (Err [ EarlierVisitOutOfRange [ MeasurementHeight ] ])
            , test "a wrong date and a value out of range are both told" <|
                \_ ->
                    validate [] (formOn firstVisitDate (Just 3200) Nothing Nothing)
                        |> errorsOf
                        |> Expect.all
                            [ List.length >> Expect.equal 2
                            , List.member EarlierVisitDateNotBeforeFirstVisit >> Expect.equal True
                            , List.member (EarlierVisitOutOfRange [ MeasurementWeight ]) >> Expect.equal True
                            ]
            , test "the limits are the same at every site" <|
                \_ ->
                    -- MUAC is the measurement whose unit depends on the site,
                    -- and it is not part of an earlier visit.
                    [ SiteBurundi, SiteRwanda, SiteSomalia, SiteUnknown ]
                        |> List.map
                            (\site ->
                                ( validateAt site [] (formOn visitDate (Just 200) (Just 250) (Just 70)) |> isAccepted
                                , validateAt site [] (formOn visitDate Nothing Nothing (Just 350))
                                )
                            )
                        |> Expect.equal (List.repeat 4 ( True, Err [ EarlierVisitOutOfRange [ MeasurementHeadCircumference ] ] ))
            ]
        ]


{-| A child's Well Child visit: its name, the day it started, its type, and the
record of earlier visits saved at it. The visit in progress is named "today".
-}
type alias TypedVisit =
    { name : String
    , date : Date
    , encounterType : WellChildEncounterType
    , earlierVisits : Maybe ( WellChildEarlierVisitsId, WellChildEarlierVisits )
    }


typedVisit : String -> Date -> WellChildEncounterType -> TypedVisit
typedVisit name date encounterType =
    { name = name, date = date, encounterType = encounterType, earlierVisits = Nothing }


{-| A child with the given Well Child visits, each of its own type.
-}
dbWithTypedVisits : Date -> List TypedVisit -> ModelIndexedDb
dbWithTypedVisits birthDate visits =
    let
        db =
            dbWithWellChildVisits (toEntityUuid "child")
                (testChild birthDate)
                (List.map (\visit -> ( visit.name, visit.date, { emptyWellChildMeasurements | earlierVisits = visit.earlierVisits } )) visits)
                []

        types =
            List.map (\visit -> ( toEntityUuid visit.name, visit.encounterType )) visits
                |> Dict.fromList

        withType id encounter =
            { encounter | encounterType = Dict.get id types |> Maybe.withDefault encounter.encounterType }
    in
    { db
        | wellChildEncounters = Dict.map (\id -> RemoteData.map (withType id)) db.wellChildEncounters
        , wellChildEncountersByParticipant =
            Dict.map (\_ -> RemoteData.map (Dict.map withType)) db.wellChildEncountersByParticipant
    }


{-| The day of the child's first Standard Pediatric Visit, for a child born on
2026-01-01. The visit in progress is on 2026-12-01 unless a test says otherwise.
-}
firstStandardPediatricVisitDateTests : Test
firstStandardPediatricVisitDateTests =
    let
        birthDate =
            dateOn 2026 Time.Jan 1

        today =
            dateOn 2026 Time.Dec 1

        inProgress =
            typedVisit "today" today PediatricCare

        firstVisitDateIn currentDate db =
            generateAssembledData SiteRwanda (toEntityUuid "today") db
                |> RemoteData.toMaybe
                |> Maybe.map (firstStandardPediatricVisitDate currentDate db)

        firstVisitDate visits =
            dbWithTypedVisits birthDate visits
                |> firstVisitDateIn today

        expectForAnyOrder expected visits =
            [ visits, List.reverse visits, List.drop 1 visits ++ List.take 1 visits ]
                |> List.map firstVisitDate
                |> Expect.equal (List.repeat 3 (Just expected))
    in
    describe "the date of the child's first Standard Pediatric Visit"
        [ test "it is the visit in progress when the child has no other visit" <|
            \_ -> firstVisitDate [ inProgress ] |> Expect.equal (Just today)
        , test "it is the day the visit in progress started, when that visit is still open the day after" <|
            \_ ->
                dbWithTypedVisits birthDate [ inProgress ]
                    |> firstVisitDateIn (dateOn 2026 Time.Dec 2)
                    |> Expect.equal (Just today)
        , test "first visit on 01/11/2026, visit in progress on 01/12/2026: it is 01/11/2026" <|
            \_ ->
                [ typedVisit "first" (dateOn 2026 Time.Nov 1) PediatricCare, inProgress ]
                    |> expectForAnyOrder (dateOn 2026 Time.Nov 1)
        , test "with several visits before the one in progress it is the earliest, whatever their order" <|
            \_ ->
                [ typedVisit "second" (dateOn 2026 Time.Jul 3) PediatricCare
                , typedVisit "first" (dateOn 2026 Time.Feb 15) PediatricCare
                , inProgress
                , typedVisit "third" (dateOn 2026 Time.Oct 2) PediatricCare
                ]
                    |> expectForAnyOrder (dateOn 2026 Time.Feb 15)
        , test "a newborn exam and a CHW visit before the first Standard Pediatric Visit do not count" <|
            \_ ->
                [ typedVisit "exam" (dateOn 2026 Time.Jan 2) NewbornExam
                , typedVisit "chw" (dateOn 2026 Time.Feb 20) PediatricCareChw
                , typedVisit "first" (dateOn 2026 Time.Apr 9) PediatricCare
                , inProgress
                ]
                    |> expectForAnyOrder (dateOn 2026 Time.Apr 9)
        , test "a CHW visit between two Standard Pediatric Visits does not count" <|
            \_ ->
                [ typedVisit "first" (dateOn 2026 Time.Apr 9) PediatricCare
                , typedVisit "chw" (dateOn 2026 Time.Jun 20) PediatricCareChw
                , inProgress
                ]
                    |> expectForAnyOrder (dateOn 2026 Time.Apr 9)
        , test "it is the visit in progress when only a newborn exam, only a CHW visit, or both came before it" <|
            \_ ->
                let
                    exam =
                        typedVisit "exam" (dateOn 2026 Time.Jan 2) NewbornExam

                    chw =
                        typedVisit "chw" (dateOn 2026 Time.Feb 20) PediatricCareChw
                in
                [ [ exam, inProgress ], [ chw, inProgress ], [ exam, chw, inProgress ] ]
                    |> List.map firstVisitDate
                    |> Expect.equal (List.repeat 3 (Just today))
        , test "it is today when the child has no Standard Pediatric Visit at all" <|
            \_ ->
                [ typedVisit "exam" (dateOn 2026 Time.Jan 2) NewbornExam
                , typedVisit "today" today PediatricCareChw
                ]
                    |> firstVisitDate
                    |> Expect.equal (Just today)
        , test "a first visit kept under a duplicate Well Child participant of the child counts" <|
            \_ ->
                let
                    -- Two offline devices each created a participant for the
                    -- child, so the visits are split between the two.
                    db =
                        dbWithTypedVisits birthDate [ inProgress ]

                    duplicateId =
                        toEntityUuid "duplicate-participant"

                    emptyParticipant =
                        testParticipant birthDate WellChildEncounter

                    duplicate =
                        { emptyParticipant | person = toEntityUuid "child" }

                    firstDate =
                        dateOn 2026 Time.Nov 1

                    firstId =
                        toEntityUuid "first"

                    firstEncounter =
                        Backend.WellChildEncounter.Model.emptyWellChildEncounter duplicateId firstDate PediatricCare Nothing
                in
                { db
                    | individualParticipants =
                        Dict.insert duplicateId (Success duplicate) db.individualParticipants
                    , individualParticipantsByPerson =
                        Dict.map (\_ -> RemoteData.map (Dict.insert duplicateId duplicate)) db.individualParticipantsByPerson
                    , wellChildEncounters =
                        Dict.insert firstId (Success firstEncounter) db.wellChildEncounters
                    , wellChildEncountersByParticipant =
                        Dict.insert duplicateId (Success (Dict.singleton firstId firstEncounter)) db.wellChildEncountersByParticipant
                    , wellChildMeasurements =
                        Dict.insert firstId (Success emptyWellChildMeasurements) db.wellChildMeasurements
                }
                    |> firstVisitDateIn today
                    |> Expect.equal (Just firstDate)
        ]


{-| Which record an earlier visit is saved in, and what that record then holds.
-}
earlierVisitsToSaveTests : Test
earlierVisitsToSaveTests =
    let
        november day =
            dateOn 2026 Time.Nov day

        visitOn day =
            earlierVisit (november day) (Just (3 + toFloat day / 10)) (Just 50) Nothing

        december day =
            dateOn 2026 Time.Dec day

        firstRecord =
            earlierVisitsRecord "first" (december 1) [ visitOn 20, visitOn 2 ]

        secondRecord =
            earlierVisitsRecord "second" (december 10) [ visitOn 9, visitOn 5 ]

        editing ( recordId, _ ) day =
            Just ( recordId, november day )
    in
    describe "saving an earlier visit"
        [ describe "a new visit"
            [ test "the child's first one creates a record" <|
                \_ ->
                    earlierVisitsToSave Nothing [] (visitOn 9)
                        |> Expect.equal ( Nothing, [ visitOn 9 ] )
            , test "the next one is added to the same record, oldest visit first" <|
                \_ ->
                    [ visitOn 1, visitOn 9, visitOn 25 ]
                        |> List.map (earlierVisitsToSave Nothing [ firstRecord ])
                        |> Expect.equal
                            [ ( Just firstRecord, [ visitOn 1, visitOn 2, visitOn 20 ] )
                            , ( Just firstRecord, [ visitOn 2, visitOn 9, visitOn 20 ] )
                            , ( Just firstRecord, [ visitOn 2, visitOn 20, visitOn 25 ] )
                            ]
            , test "a record holding no visits is used, rather than creating a second one" <|
                \_ ->
                    let
                        emptyRecord =
                            earlierVisitsRecord "empty" (december 1) []
                    in
                    earlierVisitsToSave Nothing [ emptyRecord ] (visitOn 9)
                        |> Expect.equal ( Just emptyRecord, [ visitOn 9 ] )
            , test "with two records it goes to the one measured earliest, whatever their order" <|
                \_ ->
                    [ [ firstRecord, secondRecord ], [ secondRecord, firstRecord ] ]
                        |> List.map (\records -> earlierVisitsToSave Nothing records (visitOn 12))
                        |> Expect.equal
                            [ ( Just firstRecord, [ visitOn 2, visitOn 12, visitOn 20 ] )
                            , ( Just firstRecord, [ visitOn 2, visitOn 12, visitOn 20 ] )
                            ]
            ]
        , describe "an earlier visit can be corrected"
            [ test "its values, leaving the other visits as they were" <|
                \_ ->
                    let
                        corrected =
                            earlierVisit (november 2) (Just 4.4) Nothing (Just 36)
                    in
                    earlierVisitsToSave (editing firstRecord 2) [ firstRecord ] corrected
                        |> Expect.equal ( Just firstRecord, [ corrected, visitOn 20 ] )
            , test "its date, and the visits are put in order again" <|
                \_ ->
                    earlierVisitsToSave (editing firstRecord 2) [ firstRecord ] (visitOn 25)
                        |> Expect.equal ( Just firstRecord, [ visitOn 20, visitOn 25 ] )
            , test "the only visit of a record" <|
                \_ ->
                    let
                        record =
                            earlierVisitsRecord "only" (december 1) [ visitOn 2 ]
                    in
                    earlierVisitsToSave (editing record 2) [ record ] (visitOn 3)
                        |> Expect.equal ( Just record, [ visitOn 3 ] )
            , test "with two records it stays in the one that holds it, whatever their order" <|
                \_ ->
                    [ [ firstRecord, secondRecord ], [ secondRecord, firstRecord ] ]
                        |> List.map (\records -> earlierVisitsToSave (editing secondRecord 5) records (visitOn 12))
                        |> Expect.equal
                            [ ( Just secondRecord, [ visitOn 9, visitOn 12 ] )
                            , ( Just secondRecord, [ visitOn 9, visitOn 12 ] )
                            ]
            , test "when both records hold a visit on that date, only the one chosen is corrected" <|
                \_ ->
                    let
                        -- Entered on two offline devices.
                        sameDateRecord =
                            earlierVisitsRecord "same-date" (december 10) [ visitOn 2 ]

                        corrected =
                            earlierVisit (november 2) (Just 4.4) Nothing Nothing
                    in
                    earlierVisitsToSave (editing sameDateRecord 2) [ firstRecord, sameDateRecord ] corrected
                        |> Expect.equal ( Just sameDateRecord, [ corrected ] )
            ]
        ]


{-| The visits a child had in eBuzima before a first Standard Pediatric Visit at
10 weeks: within 72 hours, at 1 week, 2 weeks and 6 weeks. Each is checked and
saved on top of those saved before it, the way the page does.
-}
fourEarlierVisitsTests : Test
fourEarlierVisitsTests =
    let
        birthDate =
            dateOn 2026 Time.Oct 15

        today =
            Date.add Date.Weeks 10 birthDate

        formAged days weight =
            { emptyEarlierVisitForm
                | date = Just (Date.add Date.Days days birthDate)
                , weight = Just weight
            }

        enter form saved =
            let
                otherDates =
                    List.concatMap (Tuple.second >> .value >> List.map .date) saved
            in
            case validateEarlierVisit SiteRwanda { birthDate = birthDate, firstVisitDate = today, otherDates = otherDates } form of
                Ok visit ->
                    let
                        ( record, visits ) =
                            earlierVisitsToSave Nothing saved visit
                    in
                    case record of
                        Just ( recordId, value ) ->
                            List.map
                                (\( id, previousValue ) ->
                                    if id == recordId then
                                        ( id, { value | value = visits } )

                                    else
                                        ( id, previousValue )
                                )
                                saved

                        Nothing ->
                            earlierVisitsRecord ("record-" ++ String.fromInt (List.length saved)) today visits :: saved

                Err _ ->
                    saved

        savedAfter =
            List.foldl enter []

        -- Not entered in the order they took place.
        fourForms =
            [ formAged 42 4.6, formAged 2 3.1, formAged 14 3.5, formAged 7 3.2 ]
    in
    describe "A nurse can enter four earlier visits with their dates during a 10-week visit"
        [ test "all four are kept in one record" <|
            \_ ->
                savedAfter fourForms
                    |> List.map (Tuple.second >> .value >> List.length)
                    |> Expect.equal [ 4 ]
        , test "all four appear at the right ages on the growth chart" <|
            \_ ->
                savedAfter fourForms
                    |> List.map (\record -> { emptyWellChildMeasurements | earlierVisits = Just record })
                    |> mergeEarlierVisits
                    |> earlierVisitsChartData birthDate
                    |> .weightForAge
                    |> List.map (\( ZScore.Model.Days days, _, ZScore.Model.Kilograms kg ) -> ( days, kg ))
                    |> List.sort
                    |> Expect.equal [ ( 2, 3.1 ), ( 7, 3.2 ), ( 14, 3.5 ), ( 42, 4.6 ) ]
        , test "a fifth on the date of one of them is not kept" <|
            \_ ->
                savedAfter (fourForms ++ [ formAged 7 9 ])
                    |> List.concatMap (Tuple.second >> .value)
                    |> List.map .weight
                    |> Expect.equal [ Just (WeightInKg 3.1), Just (WeightInKg 3.2), Just (WeightInKg 3.5), Just (WeightInKg 4.6) ]
        ]


{-| The tasks in the row of Nutrition Assessment. A child under 6 months has no
MUAC task, and one of 3 years or more has no Head Circumference task.
-}
earlierVisitsTaskInRowTests : Test
earlierVisitsTaskInRowTests =
    let
        today =
            dateOn 2026 Time.Dec 24

        healthyStart =
            EverySet.singleton FeatureHealthyStart

        aged unit number =
            testChild (Date.add unit -number today)

        row features encounterType person =
            assembledOn today encounterType person
                |> nutritionAssessmentTasksOnDisplay today features

        withRecord =
            { emptyWellChildMeasurements
                | earlierVisits = Just (earlierVisitsRecord "record" today [ earlierVisit (Date.add Date.Weeks -9 today) (Just 3.2) Nothing Nothing ])
            }
    in
    describe "Earlier visits is the last task of Nutrition Assessment"
        [ test "at 10 weeks, after Length, Head Circumference, Nutrition and Weight" <|
            \_ ->
                row healthyStart PediatricCare (aged Date.Weeks 10)
                    |> Expect.equal [ TaskHeight, TaskHeadCircumference, TaskNutrition, TaskWeight, TaskEarlierVisits ]
        , test "at 10 months, after Length, Head Circumference, MUAC, Nutrition and Weight" <|
            \_ ->
                row healthyStart PediatricCare (aged Date.Months 10)
                    |> Expect.equal [ TaskHeight, TaskHeadCircumference, TaskMuac, TaskNutrition, TaskWeight, TaskEarlierVisits ]
        , test "for a child born today" <|
            \_ ->
                row healthyStart PediatricCare (testChild today)
                    |> List.Extra.last
                    |> Expect.equal (Just TaskEarlierVisits)
        , test "when healthy_start is one of several features of the site" <|
            \_ ->
                row (EverySet.fromList [ FeatureNCDA, FeatureHealthyStart ]) PediatricCare (aged Date.Weeks 10)
                    |> List.Extra.last
                    |> Expect.equal (Just TaskEarlierVisits)
        , test "until the day before the child is 24 months, and not from that day" <|
            \_ ->
                let
                    birthDate =
                        dateOn 2024 Time.Mar 15
                in
                [ dateOn 2026 Time.Mar 14, dateOn 2026 Time.Mar 15 ]
                    |> List.map
                        (\date ->
                            assembledOn date PediatricCare (testChild birthDate)
                                |> nutritionAssessmentTasksOnDisplay date healthyStart
                        )
                    |> Expect.equal
                        [ [ TaskHeight, TaskHeadCircumference, TaskMuac, TaskNutrition, TaskWeight, TaskEarlierVisits ]
                        , [ TaskHeight, TaskHeadCircumference, TaskMuac, TaskNutrition, TaskWeight ]
                        ]
        , test "it stays last once a visit was entered, during the same visit or a later one" <|
            \_ ->
                let
                    assembled =
                        assembledOn today PediatricCare (aged Date.Weeks 10)
                in
                [ { assembled | measurements = withRecord }
                , { assembled | previousMeasurementsWithDates = [ ( Date.add Date.Weeks -4 today, ( toEntityUuid "previous", withRecord ) ) ] }
                ]
                    |> List.map (nutritionAssessmentTasksOnDisplay today healthyStart >> List.Extra.last)
                    |> Expect.equal [ Just TaskEarlierVisits, Just TaskEarlierVisits ]
        , describe "when it is not offered, the row is what it was"
            [ test "on a site without healthy_start" <|
                \_ ->
                    [ EverySet.empty, EverySet.fromList [ FeatureNCDA, FeatureGroupEducation ] ]
                        |> List.map (\features -> row features PediatricCare (aged Date.Months 10))
                        |> Expect.equal
                            (List.repeat 2 [ TaskHeight, TaskHeadCircumference, TaskMuac, TaskNutrition, TaskWeight ])
            , test "at a CHW visit" <|
                \_ ->
                    row healthyStart PediatricCareChw (aged Date.Weeks 10)
                        |> Expect.equal [ TaskHeight, TaskHeadCircumference, TaskNutrition, TaskWeight ]
            , test "at a newborn exam" <|
                \_ ->
                    row healthyStart NewbornExam (aged Date.Weeks 1)
                        |> Expect.equal [ TaskHeadCircumference, TaskNutrition, TaskWeight ]
            , test "for a child of 3 years" <|
                \_ ->
                    row healthyStart PediatricCare (aged Date.Months 36)
                        |> Expect.equal [ TaskHeight, TaskMuac, TaskNutrition, TaskWeight ]
            , test "for a child with no birth date" <|
                \_ ->
                    row healthyStart PediatricCare { testPerson | birthDate = Nothing }
                        |> Expect.equal [ TaskHeight, TaskNutrition, TaskWeight ]
            ]
        ]


{-| A child of 10 months at a Standard Pediatric Visit on a healthy\_start site,
where all six tasks are in the row.
-}
earlierVisitsTaskIsOptionalTests : Test
earlierVisitsTaskIsOptionalTests =
    let
        today =
            dateOn 2026 Time.Dec 24

        healthyStart =
            EverySet.singleton FeatureHealthyStart

        otherTasksDone =
            { emptyWellChildMeasurements
                | height = wrapMeasurement today (HeightInCm 72)
                , headCircumference =
                    wrapMeasurement today
                        { headCircumference = HeadCircumferenceInCm 45, notes = EverySet.singleton NoMeasurementNotes }
                , muac = wrapMeasurement today (MuacInCm 14)
                , nutrition =
                    wrapMeasurement today
                        { signs = EverySet.singleton NormalChildNutrition, assesment = EverySet.empty }
                , weight = wrapMeasurement today (WeightInKg 8.5)
            }

        record visits =
            Just (earlierVisitsRecord "record" today visits)

        aVisit =
            earlierVisit (dateOn 2026 Time.Jun 1) (Just 6) Nothing Nothing

        assembledWith measurements =
            let
                assembled =
                    assembledOn today PediatricCare (testChild (Date.add Date.Months -10 today))
            in
            { assembled | measurements = measurements }

        withPrevious measurementsList assembled =
            { assembled
                | previousMeasurementsWithDates =
                    List.indexedMap
                        (\index measurements ->
                            ( Date.add Date.Months -(index + 1) today
                            , ( toEntityUuid ("previous-" ++ String.fromInt index), measurements )
                            )
                        )
                        measurementsList
            }

        -- None entered, entered at this visit, entered at a previous one, and
        -- a record left with no visits.
        anyEarlierVisits measurements =
            [ assembledWith measurements
            , assembledWith { measurements | earlierVisits = record [ aVisit ] }
            , assembledWith measurements |> withPrevious [ { emptyWellChildMeasurements | earlierVisits = record [ aVisit ] } ]
            , assembledWith { measurements | earlierVisits = record [] }
            ]

        activityDone assembled =
            activityCompleted today
                ZScore.Model.emptyModel
                SiteRwanda
                healthyStart
                False
                assembled
                emptyModelIndexedDb
                WellChildNutritionAssessment

        -- Nutrition Assessment is the only activity that may be pending.
        canEnd assembled =
            allowEndingEncounter today
                (if activityDone assembled then
                    []

                 else
                    [ WellChildNutritionAssessment ]
                )
                assembled

        oneTaskMissing =
            [ { otherTasksDone | height = Nothing }
            , { otherTasksDone | headCircumference = Nothing }
            , { otherTasksDone | muac = Nothing }
            , { otherTasksDone | nutrition = Nothing }
            , { otherTasksDone | weight = Nothing }
            ]

        taskDone assembled =
            nutritionAssessmentTaskCompleted today assembled TaskEarlierVisits

        nutritionAssessmentData =
            emptyModel.nutritionAssessmentData

        count data assembled task =
            nutritionAssessmentTasksCompletedFromTotal today ZScore.Model.emptyModel SiteRwanda False assembled data task
    in
    describe "Nutrition Assessment is complete when its other tasks are, whether or not any earlier visit is entered"
        [ test "the activity is complete once the other tasks are" <|
            \_ ->
                anyEarlierVisits otherTasksDone
                    |> List.map activityDone
                    |> Expect.equal [ True, True, True, True ]
        , test "the mandatory tasks are complete once the other tasks are" <|
            \_ ->
                anyEarlierVisits otherTasksDone
                    |> List.map (mandatoryNutritionAssessmentTasksCompleted today)
                    |> Expect.equal [ True, True, True, True ]
        , test "the visit can be ended once the other tasks are complete" <|
            \_ ->
                anyEarlierVisits otherTasksDone
                    |> List.map canEnd
                    |> Expect.equal [ True, True, True, True ]
        , test "an earlier visit does not stand in for any of the other tasks" <|
            \_ ->
                oneTaskMissing
                    |> List.concatMap anyEarlierVisits
                    |> List.map (\assembled -> ( activityDone assembled, mandatoryNutritionAssessmentTasksCompleted today assembled, canEnd assembled ))
                    |> Expect.equal (List.repeat 20 ( False, False, False ))
        , test "the task adds nothing to the count of tasks completed, or to the total" <|
            \_ ->
                [ nutritionAssessmentData
                , { nutritionAssessmentData | earlierVisitForm = Just emptyEarlierVisitForm }
                ]
                    |> List.concatMap (\data -> List.map (\assembled -> count data assembled TaskEarlierVisits) (anyEarlierVisits otherTasksDone))
                    |> Expect.equal (List.repeat 8 ( 0, 0 ))
        , test "the counts of the other tasks do not depend on earlier visits" <|
            \_ ->
                let
                    counts assembled =
                        List.map (count nutritionAssessmentData assembled)
                            [ TaskHeight, TaskHeadCircumference, TaskMuac, TaskNutrition, TaskWeight ]
                in
                [ emptyWellChildMeasurements, otherTasksDone ]
                    |> List.map
                        (\measurements ->
                            let
                                expected =
                                    counts (assembledWith measurements)
                            in
                            anyEarlierVisits measurements
                                |> List.all (counts >> (==) expected)
                        )
                    |> Expect.equal [ True, True ]
        , describe "the task shows as completed when the child has at least one earlier visit"
            [ test "recorded at this visit" <|
                \_ ->
                    assembledWith { emptyWellChildMeasurements | earlierVisits = record [ aVisit ] }
                        |> taskDone
                        |> Expect.equal True
            , test "recorded at the previous visit, or the one before it" <|
                \_ ->
                    [ [ { emptyWellChildMeasurements | earlierVisits = record [ aVisit ] }, emptyWellChildMeasurements ]
                    , [ emptyWellChildMeasurements, { emptyWellChildMeasurements | earlierVisits = record [ aVisit ] } ]
                    ]
                        |> List.map (\previous -> withPrevious previous (assembledWith emptyWellChildMeasurements) |> taskDone)
                        |> Expect.equal [ True, True ]
            , test "recorded at a previous visit, when the record of this visit has none left" <|
                \_ ->
                    assembledWith { emptyWellChildMeasurements | earlierVisits = record [] }
                        |> withPrevious [ { emptyWellChildMeasurements | earlierVisits = record [ aVisit ] } ]
                        |> taskDone
                        |> Expect.equal True
            , test "it is not completed when the child has none, even with the other tasks done" <|
                \_ ->
                    [ emptyWellChildMeasurements, otherTasksDone ]
                        |> List.map (assembledWith >> withPrevious [ otherTasksDone ] >> taskDone)
                        |> Expect.equal [ False, False ]
            , test "it is not completed when every record has no visits left" <|
                \_ ->
                    assembledWith { otherTasksDone | earlierVisits = record [] }
                        |> withPrevious [ { emptyWellChildMeasurements | earlierVisits = record [] } ]
                        |> taskDone
                        |> Expect.equal False
            ]
        ]


{-| The day of the visit the tests below are made at.
-}
earlierVisitsPageToday : Date
earlierVisitsPageToday =
    dateOn 2026 Time.Dec 24


{-| A child of the given age in months, seen today and three weeks ago, with the
record of earlier visits each of the two holds.
-}
dbWithEarlierVisitsRecords :
    Int
    ->
        { previous : Maybe ( WellChildEarlierVisitsId, WellChildEarlierVisits )
        , today : Maybe ( WellChildEarlierVisitsId, WellChildEarlierVisits )
        }
    -> ModelIndexedDb
dbWithEarlierVisitsRecords ageMonths records =
    dbWithWellChildVisits (toEntityUuid "child")
        (testChild (Date.add Date.Months -ageMonths earlierVisitsPageToday))
        [ ( "previous", Date.add Date.Weeks -3 earlierVisitsPageToday, { emptyWellChildMeasurements | earlierVisits = records.previous } )
        , ( "today", earlierVisitsPageToday, { emptyWellChildMeasurements | earlierVisits = records.today } )
        ]
        []


{-| The Nutrition Assessment page of today's visit.
-}
earlierVisitsPage : EverySet SiteFeature -> ModelIndexedDb -> Model -> Query.Single Msg
earlierVisitsPage =
    earlierVisitsPageOn earlierVisitsPageToday


{-| The same page, when today is the given date.
-}
earlierVisitsPageOn : Date -> EverySet SiteFeature -> ModelIndexedDb -> Model -> Query.Single Msg
earlierVisitsPageOn currentDate features db model =
    Pages.WellChild.Activity.View.view English
        currentDate
        ZScore.Model.emptyModel
        SiteRwanda
        features
        (toEntityUuid "today")
        False
        WellChildNutritionAssessment
        db
        model
        |> Query.fromHtml


{-| What the page shows of earlier visits, by the task that is selected. The
children are under 24 months unless a test says otherwise.
-}
earlierVisitsTaskOnScreenTests : Test
earlierVisitsTaskOnScreenTests =
    let
        healthyStart =
            EverySet.singleton FeatureHealthyStart

        twoVisits =
            Just <|
                earlierVisitsRecord "record"
                    earlierVisitsPageToday
                    [ earlierVisit (dateOn 2026 Time.Jun 1) (Just 6) (Just 60) (Just 40)
                    , earlierVisit (dateOn 2026 Time.Jul 1) (Just 6.5) Nothing Nothing
                    ]

        dbAt ageMonths =
            dbWithEarlierVisitsRecords ageMonths { previous = Nothing, today = twoVisits }

        withOpenForm model =
            let
                data =
                    model.nutritionAssessmentData
            in
            { model | nutritionAssessmentData = { data | earlierVisitForm = Just emptyEarlierVisitForm } }

        page features ageMonths model =
            earlierVisitsPage features (dbAt ageMonths) model

        section =
            Query.findAll [ class "earlier-visits" ]

        -- The section with the task selected, for a child of 10 months.
        list =
            page healthyStart 10 (modelWithActiveTask (Just TaskEarlierVisits))
                |> Query.find [ class "earlier-visits" ]

        row =
            Query.findAll [ class "link-section" ]

        firstInRow =
            row >> Query.first

        lastInRow =
            row >> Query.index -1

        -- The page as it is when the activity was just opened: no task is
        -- selected yet. The first task of the row is the only one shown as
        -- selected, it is the length / height task, and nothing of earlier
        -- visits is on screen. That task is named Length on a site with
        -- healthy_start under 24 months, and Height otherwise.
        expectOpensOnFirstTask label =
            Expect.all
                [ firstInRow >> Query.has [ class "active", class "icon-height", text label ]
                , Query.findAll [ classes [ "link-section", "active" ] ] >> Query.count (Expect.equal 1)
                , expectNoEarlierVisits
                ]

        noneEntered ageMonths =
            dbWithEarlierVisitsRecords ageMonths { previous = Nothing, today = Nothing }

        enteredPreviously ageMonths =
            dbWithEarlierVisitsRecords ageMonths { previous = twoVisits, today = Nothing }

        expectNoEarlierVisits =
            Expect.all
                [ section >> Query.count (Expect.equal 0)
                , Query.hasNot [ text "Add an earlier visit" ]
                ]

        buttons label =
            Query.findAll [ tag "button", containing [ text label ] ]

        otherTasks =
            [ ( "Length", TaskHeight )
            , ( "Head Circumference", TaskHeadCircumference )
            , ( "MUAC", TaskMuac )
            , ( "Nutrition", TaskNutrition )
            , ( "Weight", TaskWeight )
            ]

        withSaveRequest request =
            let
                db =
                    dbAt 10

                noRequests =
                    Backend.WellChildEncounter.Model.emptyModel
            in
            earlierVisitsPage healthyStart
                { db | wellChildEncounterRequests = Dict.singleton (toEntityUuid "today") { noRequests | saveEarlierVisits = request } }
                (modelWithActiveTask (Just TaskEarlierVisits))
                |> Query.find [ class "earlier-visits" ]

        -- Whether a tap on the first button with this label does anything.
        respondsToTap label =
            buttons label
                >> Query.first
                >> Event.simulate Event.click
                >> Event.toResult
                >> resultIsOk

        resultIsOk result =
            case result of
                Ok _ ->
                    True

                Err _ ->
                    False
    in
    describe "earlier visits on the Nutrition Assessment page"
        [ test "the last task in the row is Earlier Visits" <|
            \_ ->
                page healthyStart 10 (modelWithActiveTask (Just TaskWeight))
                    |> lastInRow
                    |> Query.has [ text "Earlier Visits" ]
        , test "in the row it is completed once the child has an earlier visit" <|
            \_ ->
                page healthyStart 10 (modelWithActiveTask (Just TaskWeight))
                    |> lastInRow
                    |> Query.has [ text "Earlier Visits", class "completed" ]
        , test "in the row it is not completed while the child has none" <|
            \_ ->
                earlierVisitsPage healthyStart
                    (noneEntered 10)
                    (modelWithActiveTask (Just TaskWeight))
                    |> lastInRow
                    |> Expect.all [ Query.has [ text "Earlier Visits" ], Query.hasNot [ class "completed" ] ]
        , test "with the task selected, its list is shown" <|
            \_ ->
                page healthyStart 10 (modelWithActiveTask (Just TaskEarlierVisits))
                    |> Expect.all
                        [ Query.find [ classes [ "link-section", "active" ] ] >> Query.has [ text "Earlier Visits" ]
                        , section >> Query.count (Expect.equal 1)
                        , Query.has [ text "Add an earlier visit" ]
                        ]
        , test "with the task selected and the form open, the form is shown" <|
            \_ ->
                page healthyStart 10 (modelWithActiveTask (Just TaskEarlierVisits) |> withOpenForm)
                    |> section
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.first >> Query.findAll [ tag "input" ] >> Query.count (Expect.equal 3)
                        ]
        , describe "Nutrition Assessment opens on its first task"
            [ test "at 10 months, it is Length and not Earlier Visits, with no earlier visit entered, or some at this visit or a previous one" <|
                \_ ->
                    [ noneEntered 10, dbAt 10, enteredPreviously 10 ]
                        |> List.map
                            (\db () ->
                                earlierVisitsPage healthyStart db (modelWithActiveTask Nothing)
                                    |> expectOpensOnFirstTask "Length"
                            )
                        |> (\expectations -> Expect.all expectations ())
            , test "at 2 months, with no MUAC task, it is Length and not Earlier Visits" <|
                \_ ->
                    page healthyStart 2 (modelWithActiveTask Nothing)
                        |> expectOpensOnFirstTask "Length"
            , test "on a site without healthy_start, it is the same task, named Height" <|
                \_ ->
                    [ 2, 10 ]
                        |> List.map
                            (\ageMonths () ->
                                page EverySet.empty ageMonths (modelWithActiveTask Nothing)
                                    |> expectOpensOnFirstTask "Height"
                            )
                        |> (\expectations -> Expect.all expectations ())
            , test "for a child of 24 months, who is not offered earlier visits, it is the same task, named Height" <|
                \_ ->
                    page healthyStart 24 (modelWithActiveTask Nothing)
                        |> expectOpensOnFirstTask "Height"
            ]
        , describe "none of the other tasks shows its list or form" <|
            List.map
                (\( label, task ) ->
                    test label <|
                        \_ ->
                            [ modelWithActiveTask (Just task), modelWithActiveTask (Just task) |> withOpenForm ]
                                |> List.map (page healthyStart 10)
                                |> List.map
                                    (\shown () ->
                                        Expect.all
                                            [ expectNoEarlierVisits
                                            , Query.find [ classes [ "link-section", "active" ] ] >> Query.has [ text label ]
                                            ]
                                            shown
                                    )
                                |> (\expectations -> Expect.all expectations ())
                )
                otherTasks
        , describe "when they are not offered, no selected task shows them" <|
            List.map
                (\( label, features, ageMonths ) ->
                    test label <|
                        \_ ->
                            Nothing
                                :: List.map Just (TaskEarlierVisits :: List.map Tuple.second otherTasks)
                                |> List.concatMap (modelWithActiveTask >> (\model -> [ model, withOpenForm model ]))
                                |> List.map
                                    (\model () ->
                                        page features ageMonths model
                                            |> Expect.all [ expectNoEarlierVisits, Query.hasNot [ text "Earlier Visits" ] ]
                                    )
                                |> (\expectations -> Expect.all expectations ())
                )
                [ ( "on a site without healthy_start", EverySet.empty, 10 )
                , ( "for a child of 24 months", healthyStart, 24 )
                ]
        , describe "The list of earlier visits has a header for each column"
            [ test "Date, Weight, Length and Head Circumference" <|
                \_ ->
                    list
                        |> Query.has [ text "Date", text "Weight", text "Length", text "Head Circumference" ]
            , test "each once, above the two visits rather than in each" <|
                \_ ->
                    [ "Date", "Weight", "Length", "Head Circumference" ]
                        |> List.map (\header () -> list |> Query.findAll [ text header ] |> Query.count (Expect.equal 1))
                        |> (\expectations -> Expect.all expectations ())
            , test "the length column has the word the visit uses under 24 months, not Height" <|
                \_ -> list |> Expect.all [ Query.has [ text "Length" ], Query.hasNot [ text "Height" ] ]
            ]
        , test "each row has an Edit and a Remove button" <|
            \_ ->
                list
                    |> Expect.all
                        [ buttons "Edit" >> Query.count (Expect.equal 2)
                        , buttons "Remove" >> Query.count (Expect.equal 2)
                        ]
        , describe "Add, Edit and Remove are not available while a save is running"
            [ test "while it is running" <|
                \_ ->
                    List.map (\label -> respondsToTap label (withSaveRequest Loading)) [ "Add an earlier visit", "Edit" ]
                        |> Expect.equal [ False, False ]
            , test "Remove, while it is running" <|
                \_ ->
                    withSaveRequest Loading
                        |> Expect.all
                            [ buttons "Remove" >> Query.count (Expect.equal 2)
                            , respondsToTap "Remove" >> Expect.equal False
                            ]
            , test "they are available before a save and once it is done or has failed" <|
                \_ ->
                    [ NotAsked, Success (), Failure Http.NetworkError ]
                        |> List.map
                            (\request ->
                                List.map (\label -> respondsToTap label (withSaveRequest request)) [ "Add an earlier visit", "Edit", "Remove" ]
                            )
                        |> Expect.equal (List.repeat 3 [ True, True, True ])
            ]
        ]


{-| The record an earlier visit is removed from, and what it then holds.
-}
earlierVisitsAfterRemovalTests : Test
earlierVisitsAfterRemovalTests =
    let
        november day =
            dateOn 2026 Time.Nov day

        visitOn day =
            earlierVisit (november day) (Just (3 + toFloat day / 10)) (Just 50) Nothing

        first =
            earlierVisitsRecord "first" (dateOn 2026 Time.Dec 1) [ visitOn 2, visitOn 9, visitOn 20 ]

        second =
            earlierVisitsRecord "second" (dateOn 2026 Time.Dec 10) [ visitOn 5, visitOn 9 ]

        remove ( recordId, _ ) day =
            earlierVisitsAfterRemoval ( recordId, november day )

        -- The child's records once the result is saved.
        recordsAfter record day records =
            case remove record day records of
                Just ( ( savedId, _ ), visits ) ->
                    List.map
                        (\( id, value ) ->
                            if id == savedId then
                                ( id, { value | value = visits } )

                            else
                                ( id, value )
                        )
                        records

                Nothing ->
                    records

        measurementsOf =
            List.map (\record -> { emptyWellChildMeasurements | earlierVisits = Just record })
    in
    describe "removing an earlier visit"
        [ test "takes it out of its record, leaving the record's other visits as they were" <|
            \_ ->
                [ 2, 9, 20 ]
                    |> List.map (\day -> remove first day [ first ])
                    |> Expect.equal
                        [ Just ( first, [ visitOn 9, visitOn 20 ] )
                        , Just ( first, [ visitOn 2, visitOn 20 ] )
                        , Just ( first, [ visitOn 2, visitOn 9 ] )
                        ]
        , test "from the record that holds it, whatever the order of the records" <|
            \_ ->
                [ [ first, second ], [ second, first ] ]
                    |> List.map (remove second 5)
                    |> Expect.equal [ Just ( second, [ visitOn 9 ] ), Just ( second, [ visitOn 9 ] ) ]
        , test "when two records hold a visit on that date, only from the one chosen" <|
            \_ ->
                -- Entered on two offline devices.
                [ remove first 9 [ first, second ], remove second 9 [ first, second ] ]
                    |> Expect.equal
                        [ Just ( first, [ visitOn 2, visitOn 20 ] )
                        , Just ( second, [ visitOn 5 ] )
                        ]
        , test "the last visit of a record leaves the record with no visits" <|
            \_ ->
                let
                    only =
                        earlierVisitsRecord "only" (dateOn 2026 Time.Dec 1) [ visitOn 2 ]
                in
                [ [ only ], [ first, only ] ]
                    |> List.map (remove only 2)
                    |> Expect.equal [ Just ( only, [] ), Just ( only, [] ) ]
        , describe "a visit that is no longer there changes nothing"
            [ test "when its record no longer holds that date" <|
                \_ -> remove first 3 [ first, second ] |> Expect.equal Nothing
            , test "when only another record holds that date" <|
                \_ -> remove first 5 [ first, second ] |> Expect.equal Nothing
            , test "when its record holds no visits" <|
                \_ ->
                    let
                        empty =
                            earlierVisitsRecord "empty" (dateOn 2026 Time.Dec 1) []
                    in
                    remove empty 5 [ empty, second ] |> Expect.equal Nothing
            , test "when its record is not among the child's records" <|
                \_ -> remove first 9 [ second ] |> Expect.equal Nothing
            , test "when the child has no records" <|
                \_ -> remove first 9 [] |> Expect.equal Nothing
            , test "when it was already removed" <|
                \_ ->
                    let
                        afterFirstRemoval =
                            recordsAfter first 2 [ first ]
                    in
                    ( List.map (Tuple.second >> .value) afterFirstRemoval, remove first 2 afterFirstRemoval )
                        |> Expect.equal ( [ [ visitOn 9, visitOn 20 ] ], Nothing )
            ]
        , describe "After removal the visit is gone for every reader"
            [ test "the visits of all the child's records" <|
                \_ ->
                    recordsAfter first 20 [ first, earlierVisitsRecord "other" (dateOn 2026 Time.Dec 10) [ visitOn 5, visitOn 12 ] ]
                        |> measurementsOf
                        |> mergeEarlierVisits
                        |> List.map .date
                        |> Expect.equal [ november 2, november 5, november 9, november 12 ]
            , test "the growth charts" <|
                \_ ->
                    -- Born on November 1.
                    recordsAfter first 20 [ first ]
                        |> measurementsOf
                        |> mergeEarlierVisits
                        |> earlierVisitsChartData (november 1)
                        |> .weightForAge
                        |> List.map (\( ZScore.Model.Days days, _, _ ) -> days)
                        |> Expect.equal [ 1, 8 ]
            , test "the previous measurement, which is then the visit before it, or none after the last removal" <|
                \_ ->
                    [ recordsAfter first 20 [ first ]
                    , recordsAfter first 20 [ first ] |> recordsAfter first 9 |> recordsAfter first 2
                    ]
                        |> List.map
                            (\records ->
                                dbWithEarlierVisitsRecords 10 { previous = Nothing, today = List.head records }
                                    |> resolvePreviousValuesSetForChild earlierVisitsPageToday SiteRwanda (toEntityUuid "child")
                                    |> (\values -> ( values.weight, values.height ))
                            )
                        |> Expect.equal [ ( Just 3.9, Just 50 ), ( Nothing, Nothing ) ]
            ]
        ]


{-| Sends a message through the page's own `update`, on the given day, and adds
what it sends out to what was sent so far.
-}
sendOnEarlierVisitsPage : Date -> ModelIndexedDb -> Msg -> ( Model, List App.Model.Msg ) -> ( Model, List App.Model.Msg )
sendOnEarlierVisitsPage currentDate db msg ( model, sent ) =
    let
        ( updated, _, appMsgs ) =
            update currentDate SiteRwanda (toEntityUuid "today") db msg model
    in
    ( updated, sent ++ appMsgs )


{-| A tap on the button with the given label, inside the given part of the
page; the first one when there are several.
-}
tapOnEarlierVisitsPage :
    Date
    -> ModelIndexedDb
    -> (Query.Single Msg -> Query.Single Msg)
    -> String
    -> Result String ( Model, List App.Model.Msg )
    -> Result String ( Model, List App.Model.Msg )
tapOnEarlierVisitsPage currentDate db findPart label =
    Result.andThen
        (\( model, sent ) ->
            earlierVisitsPageOn currentDate (EverySet.singleton FeatureHealthyStart) db model
                |> findPart
                |> Query.findAll [ tag "button", containing [ text label ] ]
                |> Query.first
                |> Event.simulate Event.click
                |> Event.toResult
                |> Result.map (\msg -> sendOnEarlierVisitsPage currentDate db msg ( model, sent ))
        )


{-| The nurse taps the buttons of the earlier visits task, on the page of
today's visit. Each tap sends its message through the page's own `update`.
-}
correctOrRemoveEarlierVisitTests : Test
correctOrRemoveEarlierVisitTests =
    let
        june =
            earlierVisit (dateOn 2026 Time.Jun 1) (Just 6) (Just 60) (Just 40)

        july =
            earlierVisit (dateOn 2026 Time.Jul 1) (Just 6.5) Nothing Nothing

        record =
            earlierVisitsRecord "record" (Date.add Date.Weeks -3 earlierVisitsPageToday) [ june, july ]

        -- The record was saved at today's visit, or at the previous one.
        scenarios =
            [ ( "during the same visit", dbWithEarlierVisitsRecords 10 { previous = Nothing, today = Just record } )
            , ( "during a later visit", dbWithEarlierVisitsRecords 10 { previous = Just record, today = Nothing } )
            ]

        send =
            sendOnEarlierVisitsPage earlierVisitsPageToday

        tap =
            tapOnEarlierVisitsPage earlierVisitsPageToday

        section =
            Query.find [ class "earlier-visits" ]

        start =
            Ok ( modelWithActiveTask (Just TaskEarlierVisits), [] )

        saveMsg visits =
            Backend.WellChildEncounter.Model.SaveEarlierVisits (toEntityUuid "child") (Just record) visits
                |> Backend.Model.MsgWellChildEncounter (toEntityUuid "today")
                |> App.Model.MsgIndexedDb

        expectSent expected result =
            Result.map Tuple.second result
                |> Expect.equal (Ok expected)

        removalMessage =
            "The earlier visit of 01/06/2026 will be removed."

        expectOnPage db expectation result =
            case result of
                Ok ( model, _ ) ->
                    earlierVisitsPage (EverySet.singleton FeatureHealthyStart) db model
                        |> expectation

                Err error ->
                    Expect.fail error
    in
    describe "An earlier visit can be corrected or removed during the same SPV or a later one"
        (List.map
            (\( name, db ) ->
                describe name
                    [ test "Edit, then Save, saves the corrected visit in its record" <|
                        \_ ->
                            start
                                |> tap db section "Edit"
                                |> Result.map (send db (UpdateEarlierVisitForm (\form -> { form | weight = Just 6.2 })))
                                |> tap db section "Save"
                                |> expectSent [ saveMsg [ { june | weight = Just (WeightInKg 6.2) }, july ] ]
                    , test "Remove asks first, and saves nothing until the nurse confirms" <|
                        \_ ->
                            start
                                |> tap db section "Remove"
                                |> Expect.all
                                    [ expectSent []
                                    , expectOnPage db (Query.has [ text removalMessage ])
                                    ]
                    , test "confirming saves the record without the visit, and closes the question" <|
                        \_ ->
                            start
                                |> tap db section "Remove"
                                |> tap db identity "Continue"
                                |> Expect.all
                                    [ expectSent [ saveMsg [ july ] ]
                                    , expectOnPage db (Query.hasNot [ text removalMessage ])
                                    ]
                    , test "cancelling removes nothing" <|
                        \_ ->
                            start
                                |> tap db section "Remove"
                                |> tap db identity "Cancel"
                                |> Expect.all
                                    [ expectSent []
                                    , expectOnPage db (Query.hasNot [ text removalMessage ])
                                    , expectOnPage db (section >> Query.has [ text "01/06/2026" ])
                                    ]
                    ]
            )
            scenarios
            ++ [ test "a removal that finds the visit gone saves nothing" <|
                    \_ ->
                        let
                            ( recordId, _ ) =
                                record

                            db =
                                dbWithEarlierVisitsRecords 10 { previous = Nothing, today = Just record }
                        in
                        ( modelWithActiveTask (Just TaskEarlierVisits), [] )
                            |> send db (RemoveEarlierVisit (toEntityUuid "child") ( recordId, dateOn 2026 Time.Jun 2 ) [ record ])
                            |> Tuple.second
                            |> Expect.equal []
               ]
        )


{-| The dates the page accepts for an earlier visit, for a child born on
2026-01-01. Unless a test says otherwise, the first Standard Pediatric Visit
was on 2026-11-01 and the visit in progress is on 2026-12-01.
-}
earlierVisitsBeforeFirstVisitTests : Test
earlierVisitsBeforeFirstVisitTests =
    let
        birthDate =
            dateOn 2026 Time.Jan 1

        firstVisitDate =
            dateOn 2026 Time.Nov 1

        today =
            dateOn 2026 Time.Dec 1

        inProgress =
            typedVisit "today" today PediatricCare

        firstVisit =
            typedVisit "first" firstVisitDate PediatricCare

        atFirstVisit =
            dbWithTypedVisits birthDate [ inProgress ]

        atLaterVisit =
            dbWithTypedVisits birthDate [ firstVisit, inProgress ]

        afterOtherEncounters =
            dbWithTypedVisits birthDate
                [ typedVisit "exam" (dateOn 2026 Time.Jan 2) NewbornExam
                , typedVisit "chw" (dateOn 2026 Time.Feb 20) PediatricCareChw
                , firstVisit
                , inProgress
                ]

        june =
            earlierVisit (dateOn 2026 Time.Jun 1) (Just 6) Nothing Nothing

        july =
            earlierVisit (dateOn 2026 Time.Jul 1) (Just 6.5) Nothing Nothing

        recordOf visits =
            earlierVisitsRecord "record" firstVisitDate visits

        -- The visits were recorded at the first Standard Pediatric Visit.
        withRecorded visits =
            dbWithTypedVisits birthDate [ { firstVisit | earlierVisits = Just (recordOf visits) }, inProgress ]

        refusedMessage =
            "The visit must have been before the first Standard Pediatric Visit."

        page db model =
            earlierVisitsPageOn today (EverySet.singleton FeatureHealthyStart) db model

        section =
            Query.find [ class "earlier-visits" ]

        start =
            Ok ( modelWithActiveTask (Just TaskEarlierVisits), [] )

        tap =
            tapOnEarlierVisitsPage today

        openForm db =
            start |> tap db section "Add an earlier visit"

        change db updateFunc =
            Result.map (sendOnEarlierVisitsPage today db (UpdateEarlierVisitForm updateFunc))

        enter db date =
            openForm db
                |> change db (\form -> { form | date = Just date, weight = Just 6 })
                |> tap db section "Save"

        correctDate db date =
            start
                |> tap db section "Edit"
                |> change db (\form -> { form | date = Just date })
                |> tap db section "Save"

        saveMsg record visits =
            Backend.WellChildEncounter.Model.SaveEarlierVisits (toEntityUuid "child") record visits
                |> Backend.Model.MsgWellChildEncounter (toEntityUuid "today")
                |> App.Model.MsgIndexedDb

        expectSent expected result =
            Result.map Tuple.second result
                |> Expect.equal (Ok expected)

        expectOnPage db expectation result =
            case result of
                Ok ( model, _ ) ->
                    page db model |> expectation

                Err error ->
                    Expect.fail error

        -- Nothing is saved, and the form stays open with the message.
        expectRefused db =
            Expect.all
                [ expectSent []
                , expectOnPage db (section >> Query.has [ text refusedMessage ])
                , expectOnPage db (section >> Query.findAll [ tag "input" ] >> Query.count (Expect.equal 3))
                ]

        expectSavedAsNew db date =
            enter db date
                |> expectSent [ saveMsg Nothing [ earlierVisit date (Just 6) Nothing Nothing ] ]

        expectEach toExpectation dates =
            Expect.all (List.map (\date () -> toExpectation date) dates) ()

        expectEachRefused db =
            expectEach (enter db >> expectRefused db)

        -- The form with its date picker open and the given date chosen.
        openPicker db date =
            openForm db
                |> change db (\form -> { form | date = Just date })
                |> Result.andThen
                    (\( model, sent ) ->
                        page db model
                            |> Query.find [ class "form-input", class "date" ]
                            |> Event.simulate Event.click
                            |> Event.toResult
                            |> Result.map (\msg -> sendOnEarlierVisitsPage today db msg ( model, sent ))
                    )

        -- The picker moves a date outside its range to the nearest end of it,
        -- so days far away on either side give the two ends.
        pick db date result =
            result
                |> Result.andThen
                    (\( model, sent ) ->
                        page db model
                            |> Query.find [ class "calendar" ]
                            |> Query.find [ tag "tbody" ]
                            |> Event.simulate
                                (Event.custom "click" <|
                                    Json.Encode.object
                                        [ ( "target", Json.Encode.object [ ( "time", Json.Encode.int (Date.toRataDie date) ) ] ) ]
                                )
                            |> Event.toResult
                            |> Result.map (\msg -> sendOnEarlierVisitsPage today db msg ( model, sent ))
                    )
                |> Result.map (Tuple.first >> .nutritionAssessmentData >> .earlierVisitForm >> Maybe.andThen .date)

        expectPickerRange db from to =
            [ dateOn 2020 Time.Jan 1, dateOn 2030 Time.Jan 1 ]
                |> List.map (\date -> openPicker db (dateOn 2026 Time.Oct 20) |> pick db date)
                |> Expect.equal [ Ok (Just from), Ok (Just to) ]
    in
    describe "An earlier visit must be before the child's first Standard Pediatric Visit"
        [ describe "at a later visit: born 01/01/2026, first visit 01/11/2026, entered on 01/12/2026"
            [ test "dates from 01/01/2026 to 31/10/2026 are saved" <|
                \_ ->
                    [ birthDate, dateOn 2026 Time.Jun 15, dateOn 2026 Time.Oct 31 ]
                        |> expectEach (expectSavedAsNew atLaterVisit)
            , test "the date of the first visit is refused" <|
                \_ -> enter atLaterVisit firstVisitDate |> expectRefused atLaterVisit
            , test "dates between the two visits are refused" <|
                \_ ->
                    [ dateOn 2026 Time.Nov 2, dateOn 2026 Time.Nov 15 ]
                        |> expectEachRefused atLaterVisit
            , test "yesterday, 30/11/2026, is refused" <|
                \_ -> enter atLaterVisit (dateOn 2026 Time.Nov 30) |> expectRefused atLaterVisit
            , test "today and tomorrow are refused" <|
                \_ ->
                    [ today, dateOn 2026 Time.Dec 2 ]
                        |> expectEachRefused atLaterVisit
            , test "a visit is added to those recorded at the first visit" <|
                \_ ->
                    let
                        db =
                            withRecorded [ june ]

                        october =
                            dateOn 2026 Time.Oct 31
                    in
                    enter db october
                        |> expectSent
                            [ saveMsg (Just (recordOf [ june ])) [ june, earlierVisit october (Just 6) Nothing Nothing ] ]
            ]
        , describe "at the first visit"
            [ test "yesterday is saved" <|
                \_ -> expectSavedAsNew atFirstVisit (dateOn 2026 Time.Nov 30)
            , test "today is refused" <|
                \_ -> enter atFirstVisit today |> expectRefused atFirstVisit
            ]
        , describe "a newborn exam and a CHW visit do not move the limit"
            [ test "dates on and after them, before the first Standard Pediatric Visit, are saved" <|
                \_ ->
                    [ dateOn 2026 Time.Jan 2, dateOn 2026 Time.Feb 20, dateOn 2026 Time.Oct 31 ]
                        |> expectEach (expectSavedAsNew afterOtherEncounters)
            , test "the date of the first Standard Pediatric Visit and yesterday are refused" <|
                \_ ->
                    [ firstVisitDate, dateOn 2026 Time.Nov 30 ]
                        |> expectEachRefused afterOtherEncounters
            ]
        , describe "correcting a recorded visit at a later visit"
            [ test "to 31/10/2026 is saved" <|
                \_ ->
                    correctDate (withRecorded [ june, july ]) (dateOn 2026 Time.Oct 31)
                        |> expectSent
                            [ saveMsg (Just (recordOf [ june, july ])) [ july, { june | date = dateOn 2026 Time.Oct 31 } ] ]
            , test "to the date of the first visit, a date between the two visits, or yesterday is refused" <|
                \_ ->
                    let
                        db =
                            withRecorded [ june, july ]
                    in
                    [ firstVisitDate, dateOn 2026 Time.Nov 15, dateOn 2026 Time.Nov 30 ]
                        |> expectEach (correctDate db >> expectRefused db)
            ]
        , describe "a recorded visit dated after the first Standard Pediatric Visit"
            (let
                november =
                    earlierVisit (dateOn 2026 Time.Nov 15) (Just 7) Nothing Nothing

                db =
                    withRecorded [ november ]
             in
             [ test "is still listed" <|
                \_ -> start |> expectOnPage db (section >> Query.has [ text "15/11/2026" ])
             , test "can be removed" <|
                \_ ->
                    start
                        |> tap db section "Remove"
                        |> tap db identity "Continue"
                        |> expectSent [ saveMsg (Just (recordOf [ november ])) [] ]
             , test "can be corrected to a date before the first visit" <|
                \_ ->
                    correctDate db (dateOn 2026 Time.Oct 31)
                        |> expectSent [ saveMsg (Just (recordOf [ november ])) [ { november | date = dateOn 2026 Time.Oct 31 } ] ]
             , test "is refused when corrected without changing its date" <|
                \_ -> correctDate db november.date |> expectRefused db
             ]
            )
        , describe "the date picker offers the birth date to the day before the first Standard Pediatric Visit"
            [ test "at a later visit, 01/01/2026 to 31/10/2026" <|
                \_ -> expectPickerRange atLaterVisit birthDate (dateOn 2026 Time.Oct 31)
            , test "at the first visit, up to yesterday" <|
                \_ -> expectPickerRange atFirstVisit birthDate (dateOn 2026 Time.Nov 30)
            , test "after a newborn exam and a CHW visit, still up to 31/10/2026" <|
                \_ -> expectPickerRange afterOtherEncounters birthDate (dateOn 2026 Time.Oct 31)
            , test "at a later visit, the days of November are greyed out" <|
                \_ ->
                    -- The table for October 2026 ends on Sunday 8 November.
                    openPicker atLaterVisit (dateOn 2026 Time.Oct 20)
                        |> expectOnPage atLaterVisit
                            (Query.find [ class "calendar" ]
                                >> Query.findAll [ tag "td", class "date-selector--disabled" ]
                                >> Query.count (Expect.equal 8)
                            )
            ]
        ]
