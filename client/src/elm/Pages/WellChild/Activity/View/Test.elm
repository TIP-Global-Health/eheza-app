module Pages.WellChild.Activity.View.Test exposing (all)

import AssocList as Dict
import Backend.WellChildActivity.Model exposing (WellChildActivity(..))
import Backend.WellChildEncounter.Model
import Date
import EverySet
import Expect
import Pages.WellChild.Activity.Model
import Pages.WellChild.Activity.View exposing (view)
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..), SiteFeature(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, tag, text)
import TestFixtures exposing (dbWithWellChildVisits, earlierVisit, earlierVisitsRecord, emptyWellChildMeasurements, testChild)
import Time exposing (Month(..))
import Translate.Model exposing (Language(..))
import ZScore.Model


all : Test
all =
    describe "Pages.WellChild.Activity.View"
        [ earlierVisitsButtonsTests ]


{-| The buttons of the earlier visits section, at a visit made today.
-}
earlierVisitsButtonsTests : Test
earlierVisitsButtonsTests =
    let
        today =
            Date.fromCalendarDate 2026 Dec 21

        bornTenWeeksAgo =
            Date.add Date.Weeks -10 today

        oneWeek =
            earlierVisit (Date.add Date.Weeks 1 bornTenWeeksAgo) (Just 3.2) Nothing Nothing

        section birthDate visits saveRequest =
            let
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
            in
            view English
                today
                ZScore.Model.emptyModel
                SiteRwanda
                (EverySet.singleton FeatureHealthyStart)
                (toEntityUuid "visit")
                False
                WellChildNutritionAssessment
                { db | wellChildEncounterRequests = Dict.singleton (toEntityUuid "visit") { noRequests | saveEarlierVisits = saveRequest } }
                Pages.WellChild.Activity.Model.emptyModel
                |> Query.fromHtml
                |> Query.find [ class "earlier-visits" ]

        expectButton label state =
            Query.find [ tag "button", containing [ text label ] ]
                >> Query.has [ class state ]

        expectAddAndEdit state =
            Expect.all
                [ expectButton "Add an earlier visit" state
                , expectButton "Edit" state
                ]
    in
    describe "earlier visits section"
        [ test "Add and Edit are active when nothing is being saved" <|
            \_ ->
                section bornTenWeeksAgo [ oneWeek ] NotAsked
                    |> expectAddAndEdit "active"
        , test "Add and Edit are disabled while a save is running" <|
            \_ ->
                section bornTenWeeksAgo [ oneWeek ] Loading
                    |> expectAddAndEdit "disabled"
        , test "Add and Edit are active again once the save is done" <|
            \_ ->
                section bornTenWeeksAgo [ oneWeek ] (Success ())
                    |> expectAddAndEdit "active"
        , test "Add is disabled for a child born today" <|
            \_ ->
                section today [] NotAsked
                    |> expectButton "Add an earlier visit" "disabled"
        ]
