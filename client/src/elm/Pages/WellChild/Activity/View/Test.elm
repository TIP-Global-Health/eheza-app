module Pages.WellChild.Activity.View.Test exposing (all)

import AssocList as Dict
import Backend.WellChildActivity.Model exposing (WellChildActivity(..))
import Backend.WellChildEncounter.Model
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Pages.WellChild.Activity.Model exposing (emptyModel)
import Pages.WellChild.Activity.Types exposing (NutritionAssessmentTask(..))
import Pages.WellChild.Activity.View exposing (view)
import RemoteData exposing (RemoteData(..), WebData)
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..), SiteFeature(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, classes, containing, exactText, id, tag, text)
import TestFixtures exposing (dbWithWellChildVisits, earlierVisit, earlierVisitsRecord, emptyWellChildMeasurements, testChild)
import Time exposing (Month(..))
import Translate.Model exposing (Language(..))
import ZScore.Model


all : Test
all =
    describe "Pages.WellChild.Activity.View"
        [ earlierVisitsButtonsTests
        , earlierVisitsColumnsTests
        , nutritionAssessmentOpeningTaskTests
        , nutritionAssessmentTasksRowTests
        ]


{-| Nutrition Assessment at a visit made today, for a child with one earlier
visit at the age of a week, or none when born today.
-}
nutritionAssessment : { features : List SiteFeature, birthDate : NominalDate, activeTask : Maybe NutritionAssessmentTask, saveRequest : WebData () } -> Query.Single Pages.WellChild.Activity.Model.Msg
nutritionAssessment { features, birthDate, activeTask, saveRequest } =
    let
        visits =
            if birthDate == today then
                []

            else
                [ earlierVisit (Date.add Date.Weeks 1 birthDate) (Just 3.2) (Just 50) (Just 35) ]

        db =
            dbWithWellChildVisits (toEntityUuid "child")
                (testChild birthDate)
                [ ( "visit"
                  , today
                  , { emptyWellChildMeasurements | earlierVisits = Just (earlierVisitsRecord "record" today visits) }
                  )
                ]
                []

        noRequests =
            Backend.WellChildEncounter.Model.emptyModel

        nutritionAssessmentData =
            emptyModel.nutritionAssessmentData
    in
    view English
        today
        ZScore.Model.emptyModel
        SiteRwanda
        (EverySet.fromList features)
        (toEntityUuid "visit")
        False
        WellChildNutritionAssessment
        { db | wellChildEncounterRequests = Dict.singleton (toEntityUuid "visit") { noRequests | saveEarlierVisits = saveRequest } }
        { emptyModel | nutritionAssessmentData = { nutritionAssessmentData | activeTask = activeTask } }
        |> Query.fromHtml


today : NominalDate
today =
    Date.fromCalendarDate 2026 Dec 21


bornTenWeeksAgo : NominalDate
bornTenWeeksAgo =
    Date.add Date.Weeks -10 today


{-| The buttons of the earlier visits task, at a visit made today.
-}
earlierVisitsButtonsTests : Test
earlierVisitsButtonsTests =
    let
        section birthDate saveRequest =
            nutritionAssessment
                { features = [ FeatureHealthyStart ]
                , birthDate = birthDate
                , activeTask = Just TaskEarlierVisits
                , saveRequest = saveRequest
                }
                |> Query.find [ class "earlier-visits" ]

        expectButton label state =
            Query.find [ tag "button", containing [ text label ] ]
                >> Query.has [ class state ]

        expectButtons state =
            Expect.all
                [ expectButton "Add an earlier visit" state
                , expectButton "Edit" state
                , expectButton "Remove" state
                ]
    in
    describe "earlier visits task"
        [ test "Add, Edit and Remove are active when nothing is being saved" <|
            \_ ->
                section bornTenWeeksAgo NotAsked
                    |> expectButtons "active"
        , test "Add, Edit and Remove are disabled while a save is running" <|
            \_ ->
                section bornTenWeeksAgo Loading
                    |> expectButtons "disabled"
        , test "Add, Edit and Remove are active again once the save is done" <|
            \_ ->
                section bornTenWeeksAgo (Success ())
                    |> expectButtons "active"
        , test "Add is disabled for a child born today" <|
            \_ ->
                section today NotAsked
                    |> expectButton "Add an earlier visit" "disabled"
        ]


{-| The columns of the list of earlier visits, from left to right.
-}
earlierVisitsColumnsTests : Test
earlierVisitsColumnsTests =
    let
        expectCells rowClass values =
            nutritionAssessment
                { features = [ FeatureHealthyStart ]
                , birthDate = bornTenWeeksAgo
                , activeTask = Just TaskEarlierVisits
                , saveRequest = NotAsked
                }
                |> Query.find [ class rowClass ]
                |> Query.findAll [ class "cell" ]
                |> Expect.all
                    (Query.count (Expect.equal (List.length values))
                        :: List.indexedMap (\index value -> Query.index index >> Query.has [ exactText value ]) values
                    )
    in
    describe "columns of the earlier visits list"
        [ test "the headers are date, weight, length and head circumference" <|
            \_ -> expectCells "earlier-visits-headers" [ "Date", "Weight", "Length", "Head Circumference" ]
        , test "the values of a visit are in the order of the headers" <|
            \_ -> expectCells "earlier-visit" [ "19/10/2026", "3.2 kg", "50 cm", "35 cm" ]
        ]


{-| The task Nutrition Assessment opens on, before any task is selected.
-}
nutritionAssessmentOpeningTaskTests : Test
nutritionAssessmentOpeningTaskTests =
    let
        opened features birthDate =
            nutritionAssessment
                { features = features
                , birthDate = birthDate
                , activeTask = Nothing
                , saveRequest = NotAsked
                }

        expectActiveTask label =
            Query.find [ class "link-section", class "active" ]
                >> Query.has [ text label ]

        expectNoEarlierVisits =
            Query.findAll [ class "earlier-visits" ]
                >> Query.count (Expect.equal 0)
    in
    describe "the task Nutrition Assessment opens on"
        [ test "is Length when Earlier Visits is offered" <|
            \_ ->
                opened [ FeatureHealthyStart ] bornTenWeeksAgo
                    |> Expect.all
                        [ expectActiveTask "Length"
                        , expectNoEarlierVisits
                        , Query.has [ text "Earlier Visits" ]
                        ]
        , test "is Height without healthy_start" <|
            \_ ->
                opened [] bornTenWeeksAgo
                    |> Expect.all [ expectActiveTask "Height", expectNoEarlierVisits ]
        , test "is Height from 24 months" <|
            \_ ->
                opened [ FeatureHealthyStart ] (Date.add Date.Months -24 today)
                    |> Expect.all [ expectActiveTask "Height", expectNoEarlierVisits ]
        ]


{-| The row of tasks, and the count of completed ones under it.
-}
nutritionAssessmentTasksRowTests : Test
nutritionAssessmentTasksRowTests =
    let
        page birthDate activeTask =
            nutritionAssessment
                { features = [ FeatureHealthyStart ]
                , birthDate = birthDate
                , activeTask = Just activeTask
                , saveRequest = NotAsked
                }

        expectTasksCounts expected =
            Query.findAll [ class "tasks-count" ]
                >> Query.count (Expect.equal expected)

        expectRow labels =
            Query.find [ id "tasks-bar", classes [ "ui", "task", "segment" ] ]
                >> Query.find [ classes [ "ui", "five", "column", "grid" ] ]
                >> Query.findAll [ class "link-section" ]
                >> Expect.all
                    (Query.count (Expect.equal (List.length labels))
                        :: List.indexedMap (\index label -> Query.index index >> Query.has [ exactText label ]) labels
                    )
    in
    describe "the row of Nutrition Assessment tasks"
        [ test "has no count of completed tasks under it on Earlier Visits" <|
            \_ ->
                page bornTenWeeksAgo TaskEarlierVisits
                    |> expectTasksCounts 0
        , test "has the count of completed tasks under it on a measurement task" <|
            \_ ->
                page bornTenWeeksAgo TaskWeight
                    |> expectTasksCounts 1
        , test "ends with Earlier Visits, and has the immunisation row's columns" <|
            \_ ->
                page bornTenWeeksAgo TaskEarlierVisits
                    |> expectRow [ "Length", "Head Circumference", "Nutrition", "Weight", "Earlier Visits" ]
        , test "keeps those columns with a sixth task, from 6 months" <|
            \_ ->
                page (Date.add Date.Months -8 today) TaskEarlierVisits
                    |> expectRow [ "Length", "Head Circumference", "MUAC", "Nutrition", "Weight", "Earlier Visits" ]
        ]
