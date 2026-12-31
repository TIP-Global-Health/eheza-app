module Pages.Report.Utils.Test exposing (all)

import Date
import Expect
import Pages.Report.Utils exposing (growthChartsPlotEarlierVisits)
import Test exposing (Test, describe, test)
import TestFixtures exposing (earlierVisit)
import Time exposing (Month(..))


all : Test
all =
    describe "Pages.Report.Utils"
        [ growthChartsPlotEarlierVisitsTests ]


growthChartsPlotEarlierVisitsTests : Test
growthChartsPlotEarlierVisitsTests =
    let
        visit =
            earlierVisit (Date.fromCalendarDate 2026 Oct 19)

        withWeight =
            visit (Just 3.2) Nothing Nothing

        withLength =
            visit Nothing (Just 50) Nothing

        withHeadCircumference =
            visit Nothing Nothing (Just 35)

        plottedFor underFiveYears =
            List.map (growthChartsPlotEarlierVisits underFiveYears)
    in
    describe "growthChartsPlotEarlierVisits"
        [ test "under five years, any value is on a chart" <|
            \_ ->
                plottedFor True [ [ withWeight ], [ withLength ], [ withHeadCircumference ] ]
                    |> Expect.equal [ True, True, True ]
        , test "from five years, a weight or a length is on no chart" <|
            \_ ->
                plottedFor False [ [ withWeight ], [ withLength ], [ withWeight, withLength ] ]
                    |> Expect.equal [ False, False, False ]
        , test "from five years, a head circumference is on a chart" <|
            \_ ->
                plottedFor False [ [ withHeadCircumference ], [ withWeight, withHeadCircumference ] ]
                    |> Expect.equal [ True, True ]
        , test "with no earlier visits, nothing is on a chart" <|
            \_ ->
                List.map (\underFiveYears -> growthChartsPlotEarlierVisits underFiveYears []) [ True, False ]
                    |> Expect.equal [ False, False ]
        ]
