module Pages.WellChild.Activity.View.Test exposing (all)

import AssocList as Dict
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..))
import Backend.Measurement.Model exposing (EarlierVisit)
import Backend.Model exposing (ModelIndexedDb)
import Backend.WellChildActivity.Model exposing (WellChildActivity(..))
import Backend.WellChildEncounter.Model
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Http
import Pages.WellChild.Activity.Model exposing (Msg(..), NutritionAssessmentData, emptyEarlierVisitForm, emptyModel)
import Pages.WellChild.Activity.Types exposing (NutritionAssessmentTask(..))
import Pages.WellChild.Activity.View exposing (view)
import RemoteData exposing (RemoteData(..), WebData)
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..), SiteFeature(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, classes, containing, exactText, id, tag, text)
import TestFixtures exposing (dbWithWellChildVisits, earlierVisit, earlierVisitsRecord, emptyWellChildMeasurements, testChild, testParticipant)
import Time exposing (Month(..))
import Translate.Model exposing (Language(..))
import ZScore.Model


all : Test
all =
    describe "Pages.WellChild.Activity.View"
        [ earlierVisitsButtonsTests
        , earlierVisitsColumnsTests
        , earlierVisitsDatesTests
        , earlierVisitsEditTests
        , earlierVisitsLoadingTests
        , earlierVisitsOrderTests
        , nutritionAssessmentOpeningTaskTests
        , nutritionAssessmentTasksRowTests
        ]


{-| Nutrition Assessment at a visit made today, for a child with one earlier
visit at the age of a week, or none when born today.
-}
nutritionAssessment : { features : List SiteFeature, birthDate : NominalDate, activeTask : Maybe NutritionAssessmentTask, saveRequest : WebData () } -> Query.Single Pages.WellChild.Activity.Model.Msg
nutritionAssessment config =
    let
        visits =
            if config.birthDate == today then
                []

            else
                [ earlierVisit (Date.add Date.Weeks 1 config.birthDate) (Just 3.2) (Just 50) (Just 35) ]
    in
    nutritionAssessmentWith [ ( "visit", today, visits ) ] config


{-| Nutrition Assessment at the encounter "visit", for a child with these
encounters. Each has its day, and a record of earlier visits.
-}
nutritionAssessmentWith :
    List ( String, NominalDate, List EarlierVisit )
    -> { features : List SiteFeature, birthDate : NominalDate, activeTask : Maybe NutritionAssessmentTask, saveRequest : WebData () }
    -> Query.Single Pages.WellChild.Activity.Model.Msg
nutritionAssessmentWith encounters config =
    viewWith encounters config (\data -> { data | activeTask = config.activeTask })


{-| The page of the encounter "visit", with its state changed from the empty one.
-}
viewWith :
    List ( String, NominalDate, List EarlierVisit )
    -> { config | features : List SiteFeature, birthDate : NominalDate, saveRequest : WebData () }
    -> (NutritionAssessmentData -> NutritionAssessmentData)
    -> Query.Single Pages.WellChild.Activity.Model.Msg
viewWith =
    viewWithDb identity


{-| `viewWith`, with the stored data changed before it is shown.
-}
viewWithDb :
    (ModelIndexedDb -> ModelIndexedDb)
    -> List ( String, NominalDate, List EarlierVisit )
    -> { config | features : List SiteFeature, birthDate : NominalDate, saveRequest : WebData () }
    -> (NutritionAssessmentData -> NutritionAssessmentData)
    -> Query.Single Pages.WellChild.Activity.Model.Msg
viewWithDb updateDb encounters { features, birthDate, saveRequest } updateData =
    let
        db =
            dbWithWellChildVisits (toEntityUuid "child")
                (testChild birthDate)
                (List.map
                    (\( id, date, visits ) ->
                        ( id
                        , date
                        , { emptyWellChildMeasurements | earlierVisits = Just (earlierVisitsRecord ("record of " ++ id) date visits) }
                        )
                    )
                    encounters
                )
                []

        noRequests =
            Backend.WellChildEncounter.Model.emptyModel
    in
    view English
        today
        ZScore.Model.emptyModel
        SiteRwanda
        (EverySet.fromList features)
        (toEntityUuid "visit")
        False
        WellChildNutritionAssessment
        (updateDb { db | wellChildEncounterRequests = Dict.singleton (toEntityUuid "visit") { noRequests | saveEarlierVisits = saveRequest } })
        { emptyModel | nutritionAssessmentData = updateData emptyModel.nutritionAssessmentData }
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


{-| The list of the Earlier Visits task, for a child of ten weeks with these
encounters.
-}
earlierVisitsListWith : List ( String, NominalDate, List EarlierVisit ) -> Query.Single Pages.WellChild.Activity.Model.Msg
earlierVisitsListWith encounters =
    nutritionAssessmentWith encounters
        { features = [ FeatureHealthyStart ]
        , birthDate = bornTenWeeksAgo
        , activeTask = Just TaskEarlierVisits
        , saveRequest = NotAsked
        }
        |> Query.find [ class "earlier-visits-list" ]


{-| The dates the task offers at a visit two weeks after the first one.
-}
earlierVisitsDatesTests : Test
earlierVisitsDatesTests =
    let
        firstVisitDate =
            Date.add Date.Weeks -2 today

        task birthDate form =
            viewWith [ ( "previous", firstVisitDate, [] ), ( "visit", today, [] ) ]
                { features = [ FeatureHealthyStart ], birthDate = birthDate, saveRequest = NotAsked }
                (\data -> { data | activeTask = Just TaskEarlierVisits, earlierVisitForm = form })

        expectAdd state =
            Query.find [ tag "button", containing [ text "Add an earlier visit" ] ]
                >> Query.has [ class state ]

        -- The calendar of the form, opened by a tap on its date.
        calendarConfig =
            task bornTenWeeksAgo (Just emptyEarlierVisitForm)
                |> Query.find [ classes [ "form-input", "date" ] ]
                |> Event.simulate Event.click
                |> Event.toResult

        expectSelectedDays expected date =
            case calendarConfig of
                Ok (SetEarlierVisitDateSelectorState state) ->
                    task bornTenWeeksAgo (Just { emptyEarlierVisitForm | date = Just date, dateSelectorPopupState = state })
                        |> Query.find [ class "calendar" ]
                        |> Query.findAll [ class "date-selector--selected" ]
                        |> Query.count (Expect.equal expected)

                _ ->
                    Expect.fail "a tap on the date should open the calendar"
    in
    describe "the dates of an earlier visit, at a visit after the first one"
        [ test "Add is active when the child was born before the first visit" <|
            \_ ->
                task (Date.add Date.Days -1 firstVisitDate) Nothing
                    |> expectAdd "active"
        , test "Add is disabled when the first visit was on the birth date" <|
            \_ ->
                task firstVisitDate Nothing
                    |> expectAdd "disabled"
        , test "Add is disabled when the birth date is after the first visit" <|
            \_ ->
                task (Date.add Date.Days 1 firstVisitDate) Nothing
                    |> expectAdd "disabled"
        , test "the calendar goes from the birth date to the day before the first visit" <|
            \_ ->
                case calendarConfig of
                    Ok (SetEarlierVisitDateSelectorState (Just config)) ->
                        ( config.dateFrom, config.dateTo )
                            |> Expect.equal ( bornTenWeeksAgo, Date.add Date.Days -1 firstVisitDate )

                    _ ->
                        Expect.fail "a tap on the date should open the calendar"
        , test "the calendar opens on the date in the form, up to the last one allowed" <|
            \_ -> Date.add Date.Days -1 firstVisitDate |> expectSelectedDays 1
        , test "the calendar opens with no day selected when the date in the form is not allowed" <|
            \_ -> firstVisitDate |> expectSelectedDays 0
        ]


{-| What the form holds when it is opened with Edit.
-}
earlierVisitsEditTests : Test
earlierVisitsEditTests =
    let
        oneWeek =
            Date.add Date.Weeks 1 bornTenWeeksAgo

        expectForm visit form =
            earlierVisitsListWith [ ( "visit", today, [ visit ] ) ]
                |> Query.find [ tag "button", containing [ text "Edit" ] ]
                |> Event.simulate Event.click
                |> Event.expect
                    (SetEarlierVisitForm <|
                        Just { form | date = Just oneWeek, editing = Just ( toEntityUuid "record of visit", oneWeek ) }
                    )
    in
    describe "Edit opens the form with what the visit holds"
        [ test "date, weight, length and head circumference" <|
            \_ ->
                expectForm (earlierVisit oneWeek (Just 3.2) (Just 50) (Just 35))
                    { emptyEarlierVisitForm | weight = Just 3.2, height = Just 50, headCircumference = Just 35 }
        , test "only a weight" <|
            \_ ->
                expectForm (earlierVisit oneWeek (Just 3.2) Nothing Nothing)
                    { emptyEarlierVisitForm | weight = Just 3.2 }
        , test "no weight" <|
            \_ ->
                expectForm (earlierVisit oneWeek Nothing (Just 50) (Just 35))
                    { emptyEarlierVisitForm | height = Just 50, headCircumference = Just 35 }
        ]


{-| The task while the child's encounters, which give the first visit, are not
all loaded.
-}
earlierVisitsLoadingTests : Test
earlierVisitsLoadingTests =
    let
        task updateDb form =
            viewWithDb updateDb
                [ ( "previous", Date.add Date.Weeks -2 today, [] ), ( "visit", today, [] ) ]
                { features = [ FeatureHealthyStart ], birthDate = bornTenWeeksAgo, saveRequest = NotAsked }
                (\data -> { data | activeTask = Just TaskEarlierVisits, earlierVisitForm = form })
                |> Query.find [ class "earlier-visits" ]

        list updateDb =
            task updateDb Nothing

        emptyForm updateDb =
            task updateDb (Just emptyEarlierVisitForm)

        expectButton label state =
            Query.find [ tag "button", containing [ text label ] ]
                >> Query.has [ class state ]

        note =
            [ text "The child's visits are not loaded yet." ]

        tapOnDate =
            Query.find [ classes [ "form-input", "date" ] ]
                >> Event.simulate Event.click
                >> Event.toResult

        expectActive updateDb =
            Expect.all
                [ list >> expectButton "Add an earlier visit" "active"
                , list >> Query.hasNot note
                , emptyForm >> expectButton "Save" "active"
                , emptyForm >> Query.hasNot note
                , emptyForm >> tapOnDate >> Expect.ok
                ]
                updateDb

        expectDisabled updateDb =
            Expect.all
                [ list >> expectButton "Add an earlier visit" "disabled"
                , list >> Query.has note
                , emptyForm >> expectButton "Save" "disabled"
                , emptyForm >> Query.has note
                , emptyForm >> tapOnDate >> Expect.err
                ]
                updateDb

        withEncounters data db =
            { db | wellChildEncountersByParticipant = Dict.map (\_ _ -> data) db.wellChildEncountersByParticipant }

        withParticipants data db =
            { db | individualParticipantsByPerson = Dict.map (\_ _ -> data) db.individualParticipantsByPerson }

        -- The child has a second Well Child participant, whose encounters are these.
        withSecondParticipant data db =
            let
                secondId =
                    toEntityUuid "second-participant"

                participant =
                    testParticipant bornTenWeeksAgo WellChildEncounter
            in
            { db
                | individualParticipantsByPerson =
                    Dict.map
                        (\person -> RemoteData.map (Dict.insert secondId { participant | person = person }))
                        db.individualParticipantsByPerson
                , wellChildEncountersByParticipant =
                    Dict.insert secondId data db.wellChildEncountersByParticipant
            }
    in
    describe "Add, Save and the date of the earlier visits task"
        [ test "are active when the child's encounters are loaded" <|
            \_ -> expectActive identity
        , test "are disabled while the encounters are loading" <|
            \_ -> expectDisabled (withEncounters Loading)
        , test "are disabled when the encounters failed to load" <|
            \_ -> expectDisabled (withEncounters (Failure Http.NetworkError))
        , test "are disabled while the child's participants are loading" <|
            \_ -> expectDisabled (withParticipants Loading)
        , test "are active when the encounters of both participants of the child are loaded" <|
            \_ -> expectActive (withSecondParticipant (Success Dict.empty))
        , test "are disabled while the encounters of the child's other participant are loading" <|
            \_ -> expectDisabled (withSecondParticipant Loading)
        ]


{-| The order of the list, for visits held by two records.
-}
earlierVisitsOrderTests : Test
earlierVisitsOrderTests =
    let
        weighed weeks weight =
            earlierVisit (Date.add Date.Weeks weeks bornTenWeeksAgo) (Just weight) Nothing Nothing

        rows =
            [ ( "19/10/2026", "3.2 kg" ), ( "26/10/2026", "3.6 kg" ), ( "02/11/2026", "4 kg" ), ( "23/11/2026", "4.6 kg" ) ]
    in
    test "visits of two records are listed together, oldest first" <|
        \_ ->
            earlierVisitsListWith
                [ ( "visit", today, [ weighed 1 3.2, weighed 6 4.6 ] )
                , ( "previous", Date.add Date.Weeks -2 today, [ weighed 2 3.6, weighed 3 4 ] )
                ]
                |> Query.findAll [ class "earlier-visit" ]
                |> Expect.all
                    (Query.count (Expect.equal (List.length rows))
                        :: List.indexedMap
                            (\index ( date, weight ) -> Query.index index >> Query.has [ exactText date, exactText weight ])
                            rows
                    )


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
