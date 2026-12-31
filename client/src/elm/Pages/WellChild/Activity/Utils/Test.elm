module Pages.WellChild.Activity.Utils.Test exposing (all)

import Date
import Expect
import Pages.WellChild.Activity.Model exposing (emptyEarlierVisitForm)
import Pages.WellChild.Activity.Types exposing (EarlierVisitError(..))
import Pages.WellChild.Activity.Utils exposing (otherEarlierVisitsDates, validateEarlierVisit)
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures exposing (earlierVisit, earlierVisitsRecord)
import Time exposing (Month(..))


all : Test
all =
    describe "Pages.WellChild.Activity.Utils"
        [ otherEarlierVisitsDatesTests ]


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
                { birthDate = birthDate, currentDate = today, otherDates = otherEarlierVisitsDates form_.editing records }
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
