module Pages.WellChild.Activity.Utils.Test exposing (all)

import Backend.Measurement.Model exposing (SkippedForm(..))
import Date
import EverySet
import Expect
import Pages.WellChild.Activity.Model exposing (emptyEarlierVisitForm)
import Pages.WellChild.Activity.Types exposing (EarlierVisitError(..))
import Pages.WellChild.Activity.Utils exposing (earlierVisitsToSave, mandatoryNutritionAssessmentTasksCompleted, otherEarlierVisitsDates, validateEarlierVisit)
import Pages.WellChild.Encounter.Utils exposing (generateAssembledData)
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures exposing (dbWithWellChildVisits, earlierVisit, earlierVisitsRecord, finishedVisit, testChild, wellChildMeasurementsOfVisit)
import Time exposing (Month(..))


all : Test
all =
    describe "Pages.WellChild.Activity.Utils"
        [ earlierVisitsToSaveTests
        , mandatoryNutritionAssessmentTasksCompletedTests
        , otherEarlierVisitsDatesTests
        ]


earlierVisitsToSaveTests : Test
earlierVisitsToSaveTests =
    let
        october =
            Date.fromCalendarDate 2026 Oct

        weighed day weight =
            earlierVisit (october day) (Just weight) Nothing Nothing

        record =
            earlierVisitsRecord "record" (Date.fromCalendarDate 2026 Dec 21) [ weighed 19 3.2, weighed 26 3.6 ]

        editing id day =
            Just ( toEntityUuid id, october day )
    in
    describe "earlierVisitsToSave"
        [ test "a corrected visit whose record is gone takes the place of the visit on its date" <|
            \_ ->
                earlierVisitsToSave (editing "gone" 19) [ record ] (weighed 19 3.3)
                    |> Expect.equal ( Just record, [ weighed 19 3.3, weighed 26 3.6 ] )
        , test "a corrected visit whose record is gone is added when no visit has its date" <|
            \_ ->
                earlierVisitsToSave (editing "gone" 19) [ record ] (weighed 20 3.3)
                    |> Expect.equal ( Just record, [ weighed 19 3.2, weighed 20 3.3, weighed 26 3.6 ] )
        , test "a new visit is added to those of the record" <|
            \_ ->
                earlierVisitsToSave Nothing [ record ] (weighed 14 3.1)
                    |> Expect.equal ( Just record, [ weighed 14 3.1, weighed 19 3.2, weighed 26 3.6 ] )
        , test "a corrected visit replaces the one it corrects" <|
            \_ ->
                earlierVisitsToSave (editing "record" 19) [ record ] (weighed 20 3.3)
                    |> Expect.equal ( Just record, [ weighed 20 3.3, weighed 26 3.6 ] )
        ]


{-| A child of ten months at a visit where all tasks but one, or two, are done.
-}
mandatoryNutritionAssessmentTasksCompletedTests : Test
mandatoryNutritionAssessmentTasksCompletedTests =
    let
        today =
            Date.fromCalendarDate 2026 Dec 21

        visit =
            finishedVisit today

        withoutHeight =
            { visit | height = Nothing }

        withoutWeight =
            { visit | weight = Nothing }

        withoutBoth =
            { visit | height = Nothing, weight = Nothing }

        completed visit_ skippedForms =
            dbWithWellChildVisits (toEntityUuid "child")
                (testChild (Date.add Date.Months -10 today))
                [ ( "visit", today, wellChildMeasurementsOfVisit visit_ ) ]
                []
                |> generateAssembledData SiteRwanda (toEntityUuid "visit")
                |> RemoteData.map
                    (\assembled ->
                        let
                            encounter =
                                assembled.encounter
                        in
                        mandatoryNutritionAssessmentTasksCompleted today
                            { assembled | encounter = { encounter | skippedForms = EverySet.fromList skippedForms } }
                    )

        expectCompleted expected ( description, visit_, skippedForms ) =
            test description <|
                \_ -> completed visit_ skippedForms |> Expect.equal (Success expected)
    in
    describe "mandatoryNutritionAssessmentTasksCompleted"
        [ describe "a height or weight that could not be taken counts as done" <|
            List.map (expectCompleted True)
                [ ( "height", withoutHeight, [ SkippedHeight ] )
                , ( "weight", withoutWeight, [ SkippedWeight ] )
                , ( "both", withoutBoth, [ SkippedHeight, SkippedWeight ] )
                ]
        , describe "a height or weight that is missing does not" <|
            List.map (expectCompleted False)
                [ ( "height", withoutHeight, [] )
                , ( "weight", withoutWeight, [] )
                , ( "height, when the weight could not be taken", withoutHeight, [ SkippedWeight ] )
                , ( "weight, when the height could not be taken", withoutWeight, [ SkippedHeight ] )
                ]
        ]


otherEarlierVisitsDatesTests : Test
otherEarlierVisitsDatesTests =
    let
        birthDate =
            october 12

        oneWeek =
            october 19

        twoWeeks =
            october 26

        october =
            Date.fromCalendarDate 2026 Oct

        today =
            Date.fromCalendarDate 2026 Dec 21

        weighedOn date =
            earlierVisit date (Just 3.2) Nothing Nothing

        record id dates =
            earlierVisitsRecord id today (List.map weighedOn dates)

        single =
            [ record "first" [ oneWeek, twoWeeks ] ]

        -- The visit at one week was entered on two devices.
        entered =
            [ record "first" [ oneWeek ], record "second" [ oneWeek, twoWeeks ] ]

        form date =
            { emptyEarlierVisitForm | date = Just date, weight = Just 3.3 }

        correcting id editedDate date =
            form date
                |> (\form_ -> { form_ | editing = Just ( toEntityUuid id, editedDate ) })

        dateAccepted records form_ =
            validateEarlierVisit SiteRwanda
                { birthDate = birthDate, firstVisitDate = today, otherDates = otherEarlierVisitsDates form_.editing records }
                form_
                |> Result.map .date

        refused =
            Err [ EarlierVisitDateTaken ]
    in
    describe "otherEarlierVisitsDates"
        [ describe "correcting a visit that two records hold"
            (List.map
                (\id ->
                    test ("it can keep its date, from the " ++ id ++ " record") <|
                        \_ ->
                            correcting id oneWeek oneWeek
                                |> dateAccepted entered
                                |> Expect.equal (Ok oneWeek)
                )
                [ "first", "second" ]
            )
        , test "correcting a visit can keep its date" <|
            \_ ->
                correcting "first" oneWeek oneWeek
                    |> dateAccepted single
                    |> Expect.equal (Ok oneWeek)
        , test "correcting a visit cannot move it to the date of another one" <|
            \_ ->
                correcting "first" oneWeek twoWeeks
                    |> dateAccepted single
                    |> Expect.equal refused
        , test "correcting a visit cannot move it to a date held by another record" <|
            \_ ->
                correcting "first" oneWeek twoWeeks
                    |> dateAccepted entered
                    |> Expect.equal refused
        , test "a new visit cannot take the date of any entry, in any record" <|
            \_ ->
                otherEarlierVisitsDates Nothing entered
                    |> Expect.equal [ oneWeek, oneWeek, twoWeeks ]
        ]
