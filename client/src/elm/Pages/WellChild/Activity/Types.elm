module Pages.WellChild.Activity.Types exposing (DangerSignsTask(..), EarlierVisitError(..), HomeVisitTask(..), MedicationTask(..), NextStepsTask(..), NutritionAssessmentTask(..))

import Measurement.Model exposing (RangedMeasurement)


type DangerSignsTask
    = TaskSymptomsReview
    | TaskVitals


type EarlierVisitError
    = EarlierVisitDateBeforeBirth
    | EarlierVisitDateMissing
    | EarlierVisitDateNotBeforeFirstVisit
    | EarlierVisitDateTaken
    | EarlierVisitNoValues
    | EarlierVisitOutOfRange (List RangedMeasurement)


type NutritionAssessmentTask
    = TaskEarlierVisits
    | TaskHeadCircumference
    | TaskHeight
    | TaskMuac
    | TaskNutrition
    | TaskWeight


type MedicationTask
    = TaskAlbendazole
    | TaskMebendezole
    | TaskVitaminA


type NextStepsTask
    = TaskContributingFactors
    | TaskHealthEducation
    | TaskSendToHC
    | TaskFollowUp
    | TaskNextVisit


type HomeVisitTask
    = TaskCaring
    | TaskFeeding
    | TaskHygiene
    | TaskFoodSecurity
