module Pages.ProgressReport.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (NutritionEncounterId, WellChildEncounterId)
import Backend.Measurement.Model exposing (ChildMeasurementList, ChildNutritionSign(..), MuacInCm(..), NutritionAssessment(..), NutritionMeasurements, SkippedForm(..), WeightInKg(..), WellChildMeasurements, emptyChildMeasurementList, emptyNutritionValue)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.NutritionEncounter.Model exposing (NutritionEncounterType(..), emptyNutritionEncounter)
import Backend.PatientRecord.Model
import Backend.WellChildEncounter.Model exposing (WellChildEncounterType(..), emptyWellChildEncounter)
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
import TestFixtures exposing (VisitWithDates, emptyNutritionMeasurements, emptyWellChildMeasurements, finishedVisit, groupMeasurementsOfVisits, nutritionMeasurementsOfVisit, testChild, visitSignsValue, wellChildMeasurementsOfVisit, wrapMeasurement)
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

        -- A record of the session held on the given day.
        recordOn value date =
            ( toEntityUuid (Date.toIsoString date)
            , { dateMeasured = date
              , nurse = Nothing
              , healthCenter = Nothing
              , participantId = toEntityUuid "child"
              , deleted = False
              , encounterId = Just (toEntityUuid ("session-" ++ Date.toIsoString date))
              , value = value
              }
            )

        recordsOn dates value =
            List.map (recordOn value) dates
                |> Dict.fromList

        lastAssessmentDate taken dates =
            resolveDateOfLastNutritionAssessment today
                (InitiatorNutritionGroup (toEntityUuid "session") (toEntityUuid "child"))
                taken
                (testChild (Date.fromCalendarDate 2024 Time.Nov 9))
                []
                []
                []
                []
                { emptyChildMeasurementList
                    | muacs = recordsOn dates (MuacInCm 14)
                    , nutritions = recordsOn dates emptyNutritionValue
                    , weights = recordsOn dates (WeightInKg 12)
                }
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
            nutritionWith date
                { emptyNutritionMeasurements
                    | muac = wrapMeasurement date (MuacInCm 14)
                    , nutrition = wrapMeasurement date value
                    , weight = wrapMeasurement date (WeightInKg 12)
                }

        wellChildOn date value =
            wellChildWith date
                { emptyWellChildMeasurements
                    | muac = wrapMeasurement date (MuacInCm 14)
                    , nutrition = wrapMeasurement date value
                    , weight = wrapMeasurement date (WeightInKg 12)
                }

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
                | followUp = groupRecord lastMonth lastWeek (followUpValue moderate.assesment)
            }

        nutritionLeftEmpty date =
            nutritionWith date emptyNutritionMeasurements

        wellChildLeftEmpty date =
            wellChildWith date emptyWellChildMeasurements

        noGroup : ChildMeasurementList
        noGroup =
            emptyChildMeasurementList

        -- A record of the session held on the given day.
        groupRecord sessionDate date value =
            Dict.singleton (toEntityUuid ("group-" ++ Date.toIsoString sessionDate))
                { dateMeasured = date
                , nurse = Nothing
                , healthCenter = Nothing
                , participantId = toEntityUuid "child"
                , deleted = False
                , encounterId = Just (toEntityUuid ("session-" ++ Date.toIsoString sessionDate))
                , value = value
                }

        groupOn date value =
            { emptyChildMeasurementList
                | muacs = groupRecord date date (MuacInCm 14)
                , nutritions = groupRecord date date value
                , weights = groupRecord date date (WeightInKg 12)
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
            , test "a follow-up with an assessment, saved later than its Nutrition encounter, belongs to the day of the nutrition signs" <|
                \_ ->
                    fromPatientRecord [ nutritionWithFollowUp moderate.assesment ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "a follow-up without an assessment does not count" <|
                \_ ->
                    fromPatientRecord [ nutritionWithFollowUp EverySet.empty ] [] noGroup
                        |> Expect.equal (Just lastMonth)
            , test "a follow-up with an assessment, saved later than its group encounter, belongs to the day of the nutrition signs" <|
                \_ ->
                    fromPatientRecord [] [] groupWithFollowUp
                        |> Expect.equal (Just lastMonth)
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


{-| Which encounters count as an assessment, and of which day, when an
encounter was left unfinished or its follow-up was saved later.

The same visits are given to the report as Nutrition, Well Child and group
encounters. Unless said otherwise the report is opened from the Patient Record,
the child is two years old, and a finished encounter of last month found
moderate malnutrition. "Does not count" therefore means last month's is active.

-}
unfinishedAssessmentTests : Test
unfinishedAssessmentTests =
    describe "an unfinished encounter or a late follow-up, and the assessment day that is Active"
        [ describe "Nutrition" (unfinishedAssessmentTestsOfKind nutritionKind ++ skippedWeightTests nutritionKind)
        , describe "Well Child" (unfinishedAssessmentTestsOfKind wellChildKind ++ skippedWeightTests wellChildKind)
        , describe "group" (unfinishedAssessmentTestsOfKind groupKind)
        , describe "different kinds of encounters on one day" unfinishedAcrossKindsTests
        , test "Well Child, on the month-end day its form starts to ask for MUAC: does not count without MUAC" <|
            \_ ->
                let
                    earlier =
                        finishedVisit (Date.fromCalendarDate 2026 Time.Jan 20)

                    withoutMuac =
                        finishedVisit (Date.fromCalendarDate 2026 Time.Feb 28)
                in
                wellChildKind.activeDay patientRecord
                    False
                    (Date.fromCalendarDate 2025 Time.Aug 31)
                    [ earlier, { withoutMuac | muac = Nothing } ]
                    |> Expect.equal (Just (Date.fromCalendarDate 2026 Time.Jan 20))
        ]


{-| Gives the visits of a child to the report as encounters of one kind.
-}
type alias EncounterKind =
    { activeDay : WellChildProgressReportInitiator -> Bool -> NominalDate -> List VisitWithDates -> Maybe NominalDate }


nutritionKind : EncounterKind
nutritionKind =
    { activeDay = \initiator taken birthDate visits -> activeDayOf initiator taken birthDate { noVisits | nutrition = visits } }


wellChildKind : EncounterKind
wellChildKind =
    { activeDay = \initiator taken birthDate visits -> activeDayOf initiator taken birthDate { noVisits | wellChild = visits } }


groupKind : EncounterKind
groupKind =
    { activeDay = \initiator taken birthDate visits -> activeDayOf initiator taken birthDate { noVisits | group = visits } }


type alias VisitsOfKinds =
    { group : List VisitWithDates
    , nutrition : List VisitWithDates
    , wellChild : List VisitWithDates
    }


noVisits : VisitsOfKinds
noVisits =
    { group = [], nutrition = [], wellChild = [] }


activeDayOf : WellChildProgressReportInitiator -> Bool -> NominalDate -> VisitsOfKinds -> Maybe NominalDate
activeDayOf initiator taken birthDate visits =
    let
        skippedForms visit =
            EverySet.fromList visit.skippedForms

        nutritionEncounter visit =
            let
                encounter =
                    emptyNutritionEncounter (toEntityUuid "participant") visit.startDate NutritionEncounterNurse Nothing
            in
            ( toEntityUuid visit.id, { encounter | skippedForms = skippedForms visit } )

        wellChildEncounter visit =
            let
                encounter =
                    emptyWellChildEncounter (toEntityUuid "participant") visit.startDate PediatricCare Nothing
            in
            ( toEntityUuid visit.id, { encounter | skippedForms = skippedForms visit } )

        withDate toMeasurements visit =
            ( visit.startDate, ( toEntityUuid visit.id, toMeasurements visit ) )
    in
    resolveDateOfLastNutritionAssessment (Date.fromCalendarDate 2026 Time.Nov 9)
        initiator
        taken
        (testChild birthDate)
        (List.map nutritionEncounter visits.nutrition)
        (List.map wellChildEncounter visits.wellChild)
        (List.map (withDate nutritionMeasurementsOfVisit) visits.nutrition)
        (List.map (withDate wellChildMeasurementsOfVisit) visits.wellChild)
        (groupMeasurementsOfVisits visits.group)


patientRecord : WellChildProgressReportInitiator
patientRecord =
    InitiatorPatientRecord Backend.PatientRecord.Model.InitiatorParticipantDirectory (toEntityUuid "child")


{-| The days used below. Today is November 9th, the same as in `activeDayOf`.
-}
days : { lastMonth : NominalDate, lastWeek : NominalDate, yesterday : NominalDate, today : NominalDate }
days =
    { lastMonth = Date.fromCalendarDate 2026 Time.Oct 10
    , lastWeek = Date.fromCalendarDate 2026 Time.Nov 2
    , yesterday = Date.fromCalendarDate 2026 Time.Nov 8
    , today = Date.fromCalendarDate 2026 Time.Nov 9
    }


{-| Birth dates around the age from which MUAC is taken, on the day of last
week's signs. Both children are over 6 months old today.
-}
birthDates : { twoYears : NominalDate, sixMonthsLastWeek : NominalDate, dayShortOfSixMonthsLastWeek : NominalDate }
birthDates =
    { twoYears = Date.fromCalendarDate 2024 Time.Nov 9
    , sixMonthsLastWeek = Date.fromCalendarDate 2026 Time.May 2
    , dayShortOfSixMonthsLastWeek = Date.fromCalendarDate 2026 Time.May 3
    }


moderateAssessment : List NutritionAssessment
moderateAssessment =
    [ AssesmentAcuteMalnutritionModerate, AssesmentDangerSignsNotPresent ]


moderateLastMonth : VisitWithDates
moderateLastMonth =
    let
        visit =
            finishedVisit days.lastMonth
    in
    { visit | signs = Just ( [ NormalChildNutrition ], moderateAssessment ) }


{-| Last week's encounter, which found no malnutrition.
-}
normalLastWeek : VisitWithDates
normalLastWeek =
    finishedVisit days.lastWeek


{-| Left after the nutrition signs were saved.
-}
signsOnly : VisitWithDates -> VisitWithDates
signsOnly visit =
    { visit | weight = Nothing, muac = Nothing, height = Nothing, headCircumference = Nothing }


unfinishedAssessmentTestsOfKind : EncounterKind -> List Test
unfinishedAssessmentTestsOfKind kind =
    let
        activeDay =
            kind.activeDay patientRecord False birthDates.twoYears

        activeDayForBirthDate =
            kind.activeDay patientRecord False

        counts =
            Expect.equal (Just days.lastWeek)

        doesNotCount =
            Expect.equal (Just days.lastMonth)

        followUpSavedOn date visit =
            { visit | followUp = Just ( date, moderateAssessment ) }

        malnutritionAlwaysCounts ( label, assessment ) =
            describe label
                [ test "without weight and MUAC" <|
                    \_ ->
                        activeDay [ moderateLastMonth, signsOnly { normalLastWeek | signs = Just assessment } ]
                            |> counts
                , test "without weight" <|
                    \_ ->
                        activeDay [ moderateLastMonth, { normalLastWeek | signs = Just assessment, weight = Nothing } ]
                            |> counts
                , test "without MUAC" <|
                    \_ ->
                        activeDay [ moderateLastMonth, { normalLastWeek | signs = Just assessment, muac = Nothing } ]
                            |> counts
                ]
    in
    [ describe "nutrition signs with no malnutrition count only when the same encounter also has the weight and the MUAC"
        [ test "with weight and MUAC they count" <|
            \_ ->
                activeDay [ moderateLastMonth, normalLastWeek ]
                    |> counts
        , test "with weight and MUAC of a later day they count, for the day of the signs" <|
            \_ ->
                activeDay [ moderateLastMonth, { normalLastWeek | measuredDate = days.yesterday } ]
                    |> counts
        , test "without weight and MUAC they do not count" <|
            \_ ->
                activeDay [ moderateLastMonth, signsOnly normalLastWeek ]
                    |> doesNotCount
        , test "without weight and MUAC they do not count, when the stored assessment is an empty set" <|
            \_ ->
                activeDay [ moderateLastMonth, signsOnly { normalLastWeek | signs = Just ( [ NormalChildNutrition ], [] ) } ]
                    |> doesNotCount
        , test "without weight they do not count" <|
            \_ ->
                activeDay [ moderateLastMonth, { normalLastWeek | weight = Nothing } ]
                    |> doesNotCount
        , test "without MUAC they do not count" <|
            \_ ->
                activeDay [ moderateLastMonth, { normalLastWeek | muac = Nothing } ]
                    |> doesNotCount
        , test "with weight and MUAC of another encounter of the same day they do not count" <|
            \_ ->
                activeDay
                    [ moderateLastMonth
                    , signsOnly normalLastWeek
                    , { normalLastWeek | id = "same-day", signs = Nothing }
                    ]
                    |> doesNotCount
        , test "an unfinished encounter that is the child's only one gives no assessment" <|
            \_ ->
                activeDay [ signsOnly normalLastWeek ]
                    |> Expect.equal Nothing
        , test "an unfinished encounter of today does not count on the Child Scoreboard report" <|
            \_ ->
                kind.activeDay (InitiatorChildScoreboard (toEntityUuid "scoreboard"))
                    True
                    birthDates.twoYears
                    [ moderateLastMonth, signsOnly (finishedVisit days.today) ]
                    |> doesNotCount
        ]
    , describe "MUAC is not needed for a child younger than 6 months on the day the signs were taken"
        [ test "a day short of 6 months then, 6 months today: counts without MUAC" <|
            \_ ->
                activeDayForBirthDate birthDates.dayShortOfSixMonthsLastWeek
                    [ moderateLastMonth, { normalLastWeek | muac = Nothing } ]
                    |> counts
        , test "6 months on that day: does not count without MUAC" <|
            \_ ->
                activeDayForBirthDate birthDates.sixMonthsLastWeek
                    [ moderateLastMonth, { normalLastWeek | muac = Nothing } ]
                    |> doesNotCount
        , test "6 months on that day: counts with MUAC" <|
            \_ ->
                activeDayForBirthDate birthDates.sixMonthsLastWeek
                    [ moderateLastMonth, normalLastWeek ]
                    |> counts
        , test "a day short of 6 months: does not count without weight" <|
            \_ ->
                activeDayForBirthDate birthDates.dayShortOfSixMonthsLastWeek
                    [ moderateLastMonth, { normalLastWeek | weight = Nothing } ]
                    |> doesNotCount
        , test "a day short of 6 months: does not count without weight and MUAC" <|
            \_ ->
                activeDayForBirthDate birthDates.dayShortOfSixMonthsLastWeek
                    [ moderateLastMonth, signsOnly normalLastWeek ]
                    |> doesNotCount
        ]
    , describe "a missing height or head circumference does not matter"
        [ test "counts without height" <|
            \_ ->
                activeDay [ moderateLastMonth, { normalLastWeek | height = Nothing } ]
                    |> counts
        , test "counts without head circumference" <|
            \_ ->
                activeDay [ moderateLastMonth, { normalLastWeek | headCircumference = Nothing } ]
                    |> counts
        , test "counts without both" <|
            \_ ->
                activeDay [ moderateLastMonth, { normalLastWeek | height = Nothing, headCircumference = Nothing } ]
                    |> counts
        ]
    , describe "an encounter that holds a malnutrition assessment always counts"
        (List.map malnutritionAlwaysCounts
            [ ( "malnutrition signs", ( [ Edema ], [ AssesmentMalnutritionSigns [ Edema ] ] ) )
            , ( "moderate acute malnutrition", ( [ NormalChildNutrition ], moderateAssessment ) )
            , ( "severe underweight", ( [ NormalChildNutrition ], [ AssesmentUnderweightSevere ] ) )
            ]
        )
    , describe "a follow-up belongs to the day of its encounter's nutrition signs"
        [ test "saved after a newer encounter that found no malnutrition: the newer encounter is the latest" <|
            \_ ->
                activeDay [ followUpSavedOn days.yesterday moderateLastMonth, normalLastWeek ]
                    |> Expect.equal (Just days.lastWeek)
        , test "saved today, on the Child Scoreboard report: the newer encounter is the latest" <|
            \_ ->
                kind.activeDay (InitiatorChildScoreboard (toEntityUuid "scoreboard"))
                    True
                    birthDates.twoYears
                    [ followUpSavedOn days.today moderateLastMonth, normalLastWeek ]
                    |> Expect.equal (Just days.lastWeek)
        , test "saved later, with no newer encounter: the day of the signs" <|
            \_ ->
                activeDay [ followUpSavedOn days.yesterday moderateLastMonth ]
                    |> Expect.equal (Just days.lastMonth)
        , test "saved after a newer encounter that was left unfinished: the day of the signs" <|
            \_ ->
                activeDay [ followUpSavedOn days.yesterday moderateLastMonth, signsOnly normalLastWeek ]
                    |> Expect.equal (Just days.lastMonth)
        , test "saved on the day of the signs: that day" <|
            \_ ->
                activeDay [ followUpSavedOn days.lastMonth moderateLastMonth ]
                    |> Expect.equal (Just days.lastMonth)
        , test "without malnutrition, it does not make an unfinished encounter count" <|
            \_ ->
                let
                    unfinished =
                        signsOnly normalLastWeek
                in
                activeDay [ moderateLastMonth, { unfinished | followUp = Just ( days.yesterday, [ NoNutritionAssessment ] ) } ]
                    |> doesNotCount
        ]
    ]


{-| Weight can be skipped at Nutrition and Well Child encounters. A group
session does not record that.
-}
skippedWeightTests : EncounterKind -> List Test
skippedWeightTests kind =
    let
        activeDayForBirthDate =
            kind.activeDay patientRecord False

        activeDay =
            activeDayForBirthDate birthDates.twoYears

        counts =
            Expect.equal (Just days.lastWeek)

        doesNotCount =
            Expect.equal (Just days.lastMonth)

        withoutWeight =
            { normalLastWeek | weight = Nothing }
    in
    [ describe "weight is not needed when the encounter records that it was skipped"
        [ test "weight skipped: counts" <|
            \_ ->
                activeDay [ moderateLastMonth, { withoutWeight | skippedForms = [ SkippedWeight ] } ]
                    |> counts
        , test "weight and height skipped: counts" <|
            \_ ->
                activeDay [ moderateLastMonth, { withoutWeight | height = Nothing, skippedForms = [ SkippedHeight, SkippedWeight ] } ]
                    |> counts
        , test "only height skipped: does not count without weight" <|
            \_ ->
                activeDay [ moderateLastMonth, { withoutWeight | height = Nothing, skippedForms = [ SkippedHeight ] } ]
                    |> doesNotCount
        , test "weight skipped at another encounter: does not count without weight" <|
            \_ ->
                activeDay [ { moderateLastMonth | weight = Nothing, skippedForms = [ SkippedWeight ] }, withoutWeight ]
                    |> doesNotCount
        , test "weight skipped: does not count without MUAC" <|
            \_ ->
                activeDay [ moderateLastMonth, { withoutWeight | muac = Nothing, skippedForms = [ SkippedWeight ] } ]
                    |> doesNotCount
        , test "weight skipped, a day short of 6 months: counts without MUAC" <|
            \_ ->
                activeDayForBirthDate birthDates.dayShortOfSixMonthsLastWeek
                    [ moderateLastMonth, { withoutWeight | muac = Nothing, skippedForms = [ SkippedWeight ] } ]
                    |> counts
        ]
    , test "the age is the one on the day of the signs, not on the day the encounter started" <|
        \_ ->
            activeDayForBirthDate birthDates.sixMonthsLastWeek
                [ moderateLastMonth
                , { normalLastWeek | startDate = Date.fromCalendarDate 2026 Time.Nov 1, muac = Nothing }
                ]
                |> doesNotCount
    ]


unfinishedAcrossKindsTests : List Test
unfinishedAcrossKindsTests =
    let
        activeDay =
            activeDayOf patientRecord False birthDates.twoYears

        unfinished =
            signsOnly normalLastWeek

        measurementsOnly =
            { normalLastWeek | id = "same-day", signs = Nothing }
    in
    [ test "weight and MUAC of a Well Child encounter do not finish a Nutrition encounter" <|
        \_ ->
            activeDay { noVisits | nutrition = [ moderateLastMonth, unfinished ], wellChild = [ measurementsOnly ] }
                |> Expect.equal (Just days.lastMonth)
    , test "weight and MUAC of a group encounter do not finish a Well Child encounter" <|
        \_ ->
            activeDay { noVisits | group = [ measurementsOnly ], wellChild = [ moderateLastMonth, unfinished ] }
                |> Expect.equal (Just days.lastMonth)
    , test "weight and MUAC of a Nutrition encounter do not finish a group encounter" <|
        \_ ->
            activeDay { noVisits | group = [ moderateLastMonth, unfinished ], nutrition = [ measurementsOnly ] }
                |> Expect.equal (Just days.lastMonth)
    , test "the follow-up of a Nutrition encounter, saved after a group encounter that found no malnutrition: the group encounter is the latest" <|
        \_ ->
            activeDay
                { noVisits
                    | group = [ normalLastWeek ]
                    , nutrition = [ { moderateLastMonth | followUp = Just ( days.yesterday, moderateAssessment ) } ]
                }
                |> Expect.equal (Just days.lastWeek)
    ]


all : Test
all =
    describe "progress report pages"
        [ healthCenterFetchTests
        , lastAssessmentDateTests
        , latestAssessmentTests
        , sessionMeasurementsFetchTest
        , unfinishedAssessmentTests
        ]
