module Pages.ProgressReport.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (NutritionEncounterId, WellChildEncounterId)
import Backend.Measurement.Model exposing (ChildMeasurementList, ChildNutritionSign(..), NutritionAssessment(..), NutritionMeasurements, WeightInKg(..), WellChildMeasurements, emptyChildMeasurementList, emptyNutritionValue)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.PatientRecord.Model
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Pages.ChildScoreboard.ProgressReport.Fetch
import Pages.Nutrition.ProgressReport.Fetch
import Pages.PatientRecord.Fetch
import Pages.ProgressReport.Fetch
import Pages.WellChild.ProgressReport.Fetch
import Pages.WellChild.ProgressReport.Model exposing (WellChildProgressReportInitiator(..))
import Pages.WellChild.ProgressReport.View exposing (resolveDateOfLastNutritionAssessment)
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures exposing (emptyNutritionMeasurements, emptyWellChildMeasurements, testChild, visitSignsValue, wrapMeasurement)
import Time


{-| Every progress report renders the Next Appointment pane, which resolves the
health center's name out of `db.healthCenters`. Those are dropped by
CheckDataWanted once they go unwanted for five minutes, so a report page that
never asks for them renders the Location line blank - silently, on a clinical
document that also gets shared over WhatsApp.

Only the WellChild variant used to fetch them. These pin that every page which
renders the report asks for them.

-}
healthCenterFetchTests : Test
healthCenterFetchTests =
    let
        db : ModelIndexedDb
        db =
            emptyModelIndexedDb

        currentDate =
            Date.fromCalendarDate 2026 Time.Jul 14

        asks msgs =
            List.member FetchHealthCenters msgs
    in
    describe "progress report pages fetch the health centers"
        [ test "WellChild (the one that always did)" <|
            \_ ->
                Pages.WellChild.ProgressReport.Fetch.fetch (toEntityUuid "encounter") db
                    |> asks
                    |> Expect.equal True
        , test "Nutrition" <|
            \_ ->
                Pages.Nutrition.ProgressReport.Fetch.fetch (toEntityUuid "encounter") db
                    |> asks
                    |> Expect.equal True
        , test "Child Scoreboard" <|
            \_ ->
                Pages.ChildScoreboard.ProgressReport.Fetch.fetch (toEntityUuid "encounter") db
                    |> asks
                    |> Expect.equal True
        , test "Group (Pages.ProgressReport)" <|
            \_ ->
                Pages.ProgressReport.Fetch.fetch (toEntityUuid "session") (toEntityUuid "child") db
                    |> Tuple.first
                    |> asks
                    |> Expect.equal True
        , test "Patient Record" <|
            \_ ->
                Pages.PatientRecord.Fetch.fetch currentDate (toEntityUuid "person") db
                    |> asks
                    |> Expect.equal True
        ]


{-| The group report reads whether today's activities are complete from the
session's measurements. After a reload or a sync download nothing else on the
page asks for them, and today's assessment shows as resolved.
-}
sessionMeasurementsFetchTest : Test
sessionMeasurementsFetchTest =
    test "the group report asks for the session's measurements" <|
        \_ ->
            let
                sessionId =
                    toEntityUuid "session"
            in
            Pages.ProgressReport.Fetch.fetch sessionId (toEntityUuid "child") emptyModelIndexedDb
                |> Tuple.second
                |> List.member (FetchEditableSessionMeasurements sessionId)
                |> Expect.equal True


{-| Which day's assessment is Active on the group report. "Taken" is whether
the mandatory activities of the session the report was opened from are complete.
-}
lastAssessmentDateTests : Test
lastAssessmentDateTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 9

        lastMonth =
            Date.fromCalendarDate 2026 Time.Oct 10

        nutritionOn date =
            ( toEntityUuid (Date.toIsoString date)
            , { dateMeasured = date
              , nurse = Nothing
              , healthCenter = Nothing
              , participantId = toEntityUuid "child"
              , deleted = False
              , encounterId = Nothing
              , value = emptyNutritionValue
              }
            )

        lastAssessmentDate taken dates =
            resolveDateOfLastNutritionAssessment today
                (InitiatorNutritionGroup (toEntityUuid "session") (toEntityUuid "child"))
                taken
                (testChild (Date.fromCalendarDate 2024 Time.Nov 9))
                []
                []
                []
                []
                { emptyChildMeasurementList | nutritions = Dict.fromList (List.map nutritionOn dates) }
    in
    describe "the assessment day that is Active on the group report"
        [ test "today, when today's activities are complete" <|
            \_ ->
                lastAssessmentDate True [ lastMonth, today ]
                    |> Expect.equal (Just today)
        , test "an earlier day, while today's activities are not complete" <|
            \_ ->
                lastAssessmentDate False [ lastMonth, today ]
                    |> Expect.equal (Just lastMonth)
        , test "the session's own day, when it was held on an earlier day" <|
            \_ ->
                lastAssessmentDate True [ lastMonth ]
                    |> Expect.equal (Just lastMonth)
        , test "today, when an earlier day's session was completed today" <|
            \_ ->
                lastAssessmentDate True [ today ]
                    |> Expect.equal (Just today)
        , test "nothing, for a child with no assessment" <|
            \_ ->
                lastAssessmentDate True []
                    |> Expect.equal Nothing
        ]


{-| Which day's assessment is Active, when the child is seen at Nutrition, Well
Child, group and Child Scoreboard encounters. Assessments of any other day are
listed as "Resolved".

Encounters are given by their start date, oldest first. An assessment carries
its own date, so an encounter can hold one from a later day, or none at all.

-}
latestAssessmentTests : Test
latestAssessmentTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 9

        yesterday =
            Date.fromCalendarDate 2026 Time.Nov 8

        lastWeek =
            Date.fromCalendarDate 2026 Time.Nov 2

        lastMonth =
            Date.fromCalendarDate 2026 Time.Oct 10

        moderate =
            visitSignsValue ( [ NormalChildNutrition ], [ AssesmentAcuteMalnutritionModerate, AssesmentDangerSignsNotPresent ] )

        -- How an assessment that found no malnutrition is stored.
        noMalnutrition =
            visitSignsValue ( [ NormalChildNutrition ], [ NoNutritionAssessment ] )

        nutritionId : NominalDate -> NutritionEncounterId
        nutritionId startDate =
            toEntityUuid ("nutrition-" ++ Date.toIsoString startDate)

        wellChildId : NominalDate -> WellChildEncounterId
        wellChildId startDate =
            toEntityUuid ("well-child-" ++ Date.toIsoString startDate)

        nutritionWith : NominalDate -> NutritionMeasurements -> ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
        nutritionWith startDate measurements =
            ( startDate, ( nutritionId startDate, measurements ) )

        wellChildWith : NominalDate -> WellChildMeasurements -> ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
        wellChildWith startDate measurements =
            ( startDate, ( wellChildId startDate, measurements ) )

        nutritionOn date value =
            nutritionWith date { emptyNutritionMeasurements | nutrition = wrapMeasurement date value }

        wellChildOn date value =
            wellChildWith date { emptyWellChildMeasurements | nutrition = wrapMeasurement date value }

        followUpValue assessment =
            { options = EverySet.empty
            , resolutionDate = Nothing
            , assesment = assessment
            }

        nutritionWithFollowUp assessment =
            nutritionWith lastMonth
                { emptyNutritionMeasurements
                    | nutrition = wrapMeasurement lastMonth moderate
                    , followUp = wrapMeasurement lastWeek (followUpValue assessment)
                }

        groupWithFollowUp =
            let
                group =
                    groupOn lastMonth moderate
            in
            { group
                | followUp =
                    wrapMeasurement lastWeek (followUpValue moderate.assesment)
                        |> Maybe.map (List.singleton >> Dict.fromList)
                        |> Maybe.withDefault Dict.empty
            }

        nutritionLeftEmpty date =
            nutritionWith date emptyNutritionMeasurements

        wellChildLeftEmpty date =
            wellChildWith date emptyWellChildMeasurements

        noGroup : ChildMeasurementList
        noGroup =
            emptyChildMeasurementList

        groupOn date value =
            { emptyChildMeasurementList
                | nutritions =
                    Dict.singleton (toEntityUuid ("group-" ++ Date.toIsoString date))
                        { dateMeasured = date
                        , nurse = Nothing
                        , healthCenter = Nothing
                        , participantId = toEntityUuid "child"
                        , deleted = False
                        , encounterId = Nothing
                        , value = value
                        }
            }

        child =
            testChild (Date.fromCalendarDate 2024 Time.Nov 9)

        nutritionEncounters =
            []

        wellChildEncounters =
            []

        fromChildScoreboard =
            resolveDateOfLastNutritionAssessment today (InitiatorChildScoreboard (toEntityUuid "scoreboard")) True child nutritionEncounters wellChildEncounters

        fromGroup taken =
            resolveDateOfLastNutritionAssessment today (InitiatorNutritionGroup (toEntityUuid "session") (toEntityUuid "child")) taken child nutritionEncounters wellChildEncounters

        fromNutrition taken =
            resolveDateOfLastNutritionAssessment today (InitiatorNutritionIndividual (nutritionId today)) taken child nutritionEncounters wellChildEncounters

        fromPatientRecord =
            resolveDateOfLastNutritionAssessment today
                (InitiatorPatientRecord Backend.PatientRecord.Model.InitiatorParticipantDirectory (toEntityUuid "child"))
                False
                child
                nutritionEncounters
                wellChildEncounters

        fromWellChild taken =
            resolveDateOfLastNutritionAssessment today (InitiatorWellChild (wellChildId today)) taken child nutritionEncounters wellChildEncounters
    in
    describe "the assessment day that is Active"
        [ describe "on the report opened from a Child Scoreboard encounter, the latest assessment is active"
            [ test "found at a Nutrition encounter" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "found at a Well Child encounter" <|
                \_ ->
                    fromChildScoreboard [] [ wellChildOn lastMonth moderate ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "found at a group encounter" <|
                \_ ->
                    fromChildScoreboard [] [] (groupOn lastMonth moderate)
                        |> Expect.equal (Just lastMonth)
            , test "found earlier today, at a Nutrition encounter" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate, nutritionOn today moderate ] [] noGroup
                        |> Expect.equal (Just today)
            , test "nothing, for a child with no assessment" <|
                \_ ->
                    fromChildScoreboard [ nutritionLeftEmpty lastWeek ] [ wellChildLeftEmpty yesterday ] noGroup
                        |> Expect.equal Nothing
            ]
        , describe "an encounter without a nutrition assessment does not change which is the latest"
            [ test "Nutrition encounter, on the Patient Record report" <|
                \_ ->
                    fromPatientRecord [ nutritionOn lastMonth moderate, nutritionLeftEmpty lastWeek ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Well Child encounter, on the Patient Record report" <|
                \_ ->
                    fromPatientRecord [] [ wellChildOn lastMonth moderate, wellChildLeftEmpty lastWeek ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Nutrition and Well Child encounters, on the Child Scoreboard report" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate, nutritionLeftEmpty lastWeek ] [ wellChildLeftEmpty yesterday ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Nutrition encounter after a group assessment" <|
                \_ ->
                    fromPatientRecord [ nutritionLeftEmpty lastWeek ] [] (groupOn lastMonth moderate)
                        |> Expect.equal (Just lastMonth)
            , test "Nutrition encounter where only the weight was taken" <|
                \_ ->
                    fromPatientRecord
                        [ nutritionOn lastMonth moderate
                        , nutritionWith lastWeek { emptyNutritionMeasurements | weight = wrapMeasurement lastWeek (WeightInKg 8.2) }
                        ]
                        []
                        noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Well Child encounter where only the weight was taken" <|
                \_ ->
                    fromPatientRecord []
                        [ wellChildOn lastMonth moderate
                        , wellChildWith lastWeek { emptyWellChildMeasurements | weight = wrapMeasurement lastWeek (WeightInKg 8.2) }
                        ]
                        noGroup
                        |> Expect.equal (Just lastMonth)
            , test "today's empty Well Child encounter, on the report of today's Nutrition encounter that is not complete" <|
                \_ ->
                    fromNutrition False [ nutritionOn lastMonth moderate, nutritionLeftEmpty today ] [ wellChildLeftEmpty today ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "today's empty Nutrition encounter, on the report of today's Well Child encounter that is not complete" <|
                \_ ->
                    fromWellChild False [ nutritionLeftEmpty today ] [ wellChildOn lastMonth moderate, wellChildLeftEmpty today ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "a follow-up with an assessment, saved later than its Nutrition encounter, is the latest" <|
                \_ ->
                    fromPatientRecord [ nutritionWithFollowUp moderate.assesment ] [] noGroup
                        |> Expect.equal (Just lastWeek)
            , test "a follow-up without an assessment does not count" <|
                \_ ->
                    fromPatientRecord [ nutritionWithFollowUp EverySet.empty ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "a follow-up with an assessment, saved later than its group encounter, is the latest" <|
                \_ ->
                    fromPatientRecord [] [] groupWithFollowUp
                        |> Expect.equal (Just lastWeek)
            , test "an assessment is dated by the day it was measured, not by the start of its Nutrition encounter" <|
                \_ ->
                    fromPatientRecord
                        [ nutritionWith lastMonth { emptyNutritionMeasurements | nutrition = wrapMeasurement lastWeek moderate } ]
                        []
                        noGroup
                        |> Expect.equal (Just lastWeek)
            , test "an assessment is dated by the day it was measured, not by the start of its Well Child encounter" <|
                \_ ->
                    fromPatientRecord []
                        [ wellChildWith lastMonth { emptyWellChildMeasurements | nutrition = wrapMeasurement lastWeek moderate } ]
                        noGroup
                        |> Expect.equal (Just lastWeek)
            ]
        , describe "when a later assessment finds no malnutrition, the earlier one is not active"
            [ test "later Nutrition encounter, on the Child Scoreboard report" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate, nutritionOn lastWeek noMalnutrition ] [] noGroup
                        |> Expect.equal (Just lastWeek)
            , test "later Well Child encounter, on the Child Scoreboard report" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate ] [ wellChildOn lastWeek noMalnutrition ] noGroup
                        |> Expect.equal (Just lastWeek)
            , test "later group encounter, on the Child Scoreboard report" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate ] [] (groupOn lastWeek noMalnutrition)
                        |> Expect.equal (Just lastWeek)
            , test "later Nutrition encounter, on the Patient Record report" <|
                \_ ->
                    fromPatientRecord [ nutritionOn lastMonth moderate, nutritionOn lastWeek noMalnutrition ] [] noGroup
                        |> Expect.equal (Just lastWeek)
            ]
        , describe "the latest assessment is found among Nutrition, Well Child and group encounters together"
            [ test "Nutrition is the latest" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn yesterday moderate ] [ wellChildOn lastWeek moderate ] (groupOn lastMonth moderate)
                        |> Expect.equal (Just yesterday)
            , test "Well Child is the latest" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastMonth moderate ] [ wellChildOn yesterday moderate ] (groupOn lastWeek moderate)
                        |> Expect.equal (Just yesterday)
            , test "group is the latest" <|
                \_ ->
                    fromChildScoreboard [ nutritionOn lastWeek moderate ] [ wellChildOn lastMonth moderate ] (groupOn yesterday moderate)
                        |> Expect.equal (Just yesterday)
            ]
        , describe "today's encounter counts only once it is complete"
            [ test "Nutrition not complete: the assessment before it" <|
                \_ ->
                    fromNutrition False [ nutritionOn lastMonth moderate, nutritionOn today noMalnutrition ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Nutrition not complete: the assessment before it, from a Well Child encounter" <|
                \_ ->
                    fromNutrition False [ nutritionOn today noMalnutrition ] [ wellChildOn lastMonth moderate ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Nutrition not complete: the assessment before it, not an empty encounter in between" <|
                \_ ->
                    fromNutrition False [ nutritionOn lastMonth moderate, nutritionLeftEmpty lastWeek, nutritionOn today noMalnutrition ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Nutrition complete: today's" <|
                \_ ->
                    fromNutrition True [ nutritionOn lastMonth moderate, nutritionOn today noMalnutrition ] [] noGroup
                        |> Expect.equal (Just today)
            , test "Well Child not complete: the assessment before it" <|
                \_ ->
                    fromWellChild False [] [ wellChildOn lastMonth moderate, wellChildOn today noMalnutrition ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Well Child not complete: the assessment before it, from a Nutrition encounter" <|
                \_ ->
                    fromWellChild False [ nutritionOn lastMonth moderate ] [ wellChildOn today noMalnutrition ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Well Child not complete: the assessment before it, not an empty encounter in between" <|
                \_ ->
                    fromWellChild False [] [ wellChildOn lastMonth moderate, wellChildLeftEmpty lastWeek, wellChildOn today noMalnutrition ] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "Well Child complete: today's" <|
                \_ ->
                    fromWellChild True [] [ wellChildOn lastMonth moderate, wellChildOn today noMalnutrition ] noGroup
                        |> Expect.equal (Just today)
            ]
        , describe "the report of a group encounter works as before, next to individual encounters"
            [ test "today's, when today's activities are complete" <|
                \_ ->
                    fromGroup True [ nutritionOn lastWeek moderate ] [] (groupOn today noMalnutrition)
                        |> Expect.equal (Just today)
            , test "a Nutrition assessment from before, while today's activities are not complete" <|
                \_ ->
                    fromGroup False [ nutritionOn lastWeek moderate ] [] (groupOn today noMalnutrition)
                        |> Expect.equal (Just lastWeek)
            , test "a Well Child assessment that is newer than an earlier day's session" <|
                \_ ->
                    fromGroup True [] [ wellChildOn lastWeek moderate ] (groupOn lastMonth moderate)
                        |> Expect.equal (Just lastWeek)
            ]
        ]


all : Test
all =
    describe "progress report pages"
        [ healthCenterFetchTests
        , lastAssessmentDateTests
        , latestAssessmentTests
        , sessionMeasurementsFetchTest
        ]
