module Pages.Prenatal.ProgressReport.Svg exposing
    ( viewBMIForEGA
    , viewFundalHeightForEGA
    , viewWeightGainForEGA
    , viewWeightGainForEGAHealthyStart
    )

import Html exposing (Html)
import Pages.Report.Svg exposing (dimensionsPx, drawPoints, drawPolygon, drawPolyline, frame, heightPx, referenceHorizontalLines, referenceHorizontalNumbers, referenceVerticalLines, referenceVerticalNumbers, widthPx, withinRange)
import Svg exposing (..)
import Svg.Attributes exposing (..)
import Translate exposing (Language, translate)


viewBMIForEGA : Language -> List ( Int, Float ) -> Html any
viewBMIForEGA language points =
    let
        verticalParts =
            18

        verticalMin =
            10

        verticalMax =
            46

        verticalStep =
            heightPx / toFloat (verticalMax - verticalMin)

        horizontalMin =
            0

        horizontalMax =
            42

        horizontalStep =
            widthPx / toFloat (horizontalMax - horizontalMin)

        bottomRedPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom )
            , ( dimensionsPx.left, dimensionsPx.bottom - (18.5 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - (18.5 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom )
            , ( dimensionsPx.left, dimensionsPx.bottom )
            ]

        greenPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (18.5 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (25 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - (25 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - (18.5 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (18.5 - verticalMin) * verticalStep )
            ]

        yellowPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (25 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (30 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - (30 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - (25 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (25 - verticalMin) * verticalStep )
            ]

        topRedPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (30 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.top )
            , ( dimensionsPx.right, dimensionsPx.top )
            , ( dimensionsPx.right, dimensionsPx.bottom - (30 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (30 - verticalMin) * verticalStep )
            ]

        measurements =
            points
                |> List.filterMap
                    (\( egaDays, bmi ) ->
                        if
                            withinRange (toFloat egaDays / 7) horizontalMin horizontalMax
                                && withinRange bmi verticalMin verticalMax
                        then
                            let
                                egaGap =
                                    toFloat egaDays / 7 - horizontalMin

                                bmiGap =
                                    bmi - verticalMin
                            in
                            Just ( dimensionsPx.left + egaGap * horizontalStep, dimensionsPx.bottom - bmiGap * verticalStep )

                        else
                            Nothing
                    )
    in
    svg
        [ class "z-score"
        , x "0px"
        , y "0px"
        , viewBox "25 25 841.9 595.3"
        ]
        [ frame
        , g []
            [ text_
                [ transform "matrix(1 0 0 1 373 541)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.EgaWeeks ]
            , text_
                [ transform "matrix(0 -1 1 0 81 350)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.BMI ]
            ]
        , g [] <|
            [ drawPolygon topRedPoints "red-area"
            , drawPolygon yellowPoints "yellow-area"
            , drawPolygon greenPoints "green-area"
            , drawPolygon bottomRedPoints "red-area"
            , drawPolyline measurements "data"
            ]
                ++ drawPoints "#06B9FF" measurements
        , (referenceVerticalLines verticalParts
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.left - 17 |> String.fromFloat)
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.right + 7.5 |> String.fromFloat)
          )
            |> g []
        , referenceHorizontalLines 21 ++ referenceHorizontalNumbers 21 0 2 |> g []
        ]


viewWeightGainForEGA : Language -> ( Float, Float ) -> List ( Int, Float ) -> Html any
viewWeightGainForEGA language ( firstTrimesterTotal, perWeek ) points =
    let
        verticalParts =
            13

        verticalMin =
            0

        verticalMax =
            26

        verticalStep =
            heightPx / toFloat (verticalMax - verticalMin)

        horizontalMin =
            0

        horizontalMax =
            42

        horizontalStep =
            widthPx / toFloat (horizontalMax - horizontalMin)

        firstTrimesterBottomRedPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom )
            , ( dimensionsPx.left, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom )
            , ( dimensionsPx.left, dimensionsPx.bottom )
            ]

        firstTrimesterYellowPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            ]

        firstTrimesterGreenPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            ]

        firstTrimesterTopRedPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.top )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.top )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            ]

        remainingTrimestersBottomRedPoints =
            [ ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - 0.7 * (firstTrimesterTotal + 29 * perWeek) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom )
            ]

        remainingTrimestersYellowPoints =
            [ ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - 0.9 * (firstTrimesterTotal + 29 * perWeek) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - 0.7 * (firstTrimesterTotal + 29 * perWeek) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.7 * firstTrimesterTotal) * verticalStep )
            ]

        remainingTrimestersGreenPoints =
            [ ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - 1.25 * (firstTrimesterTotal + 29 * perWeek) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - 0.9 * (firstTrimesterTotal + 29 * perWeek) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (0.9 * firstTrimesterTotal) * verticalStep )
            ]

        remainingTrimestersTopRedPoints =
            [ ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.top )
            , ( dimensionsPx.right, dimensionsPx.top )
            , ( dimensionsPx.right, dimensionsPx.bottom - 1.25 * (firstTrimesterTotal + 29 * perWeek) * verticalStep )
            , ( dimensionsPx.left + 13 * horizontalStep, dimensionsPx.bottom - (1.25 * firstTrimesterTotal) * verticalStep )
            ]

        measurements =
            List.filterMap
                (\( egaDays, weightGain ) ->
                    if
                        withinRange (toFloat egaDays / 7) horizontalMin horizontalMax
                            && withinRange weightGain verticalMin verticalMax
                    then
                        let
                            egaGap =
                                toFloat egaDays / 7 - horizontalMin

                            weightGainGap =
                                weightGain - verticalMin
                        in
                        Just ( dimensionsPx.left + egaGap * horizontalStep, dimensionsPx.bottom - weightGainGap * verticalStep )

                    else
                        Nothing
                )
                points
    in
    svg
        [ class "z-score"
        , x "0px"
        , y "0px"
        , viewBox "25 25 841.9 595.3"
        ]
        [ frame
        , g []
            [ text_
                [ transform "matrix(1 0 0 1 373 541)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.EgaWeeks ]
            , text_
                [ transform "matrix(0 -1 1 0 81 380)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.WeightGain ]
            ]
        , g [] <|
            [ drawPolygon firstTrimesterBottomRedPoints "red-area"
            , drawPolygon firstTrimesterYellowPoints "yellow-area"
            , drawPolygon firstTrimesterGreenPoints "green-area"
            , drawPolygon firstTrimesterTopRedPoints "red-area"
            , drawPolygon remainingTrimestersBottomRedPoints "red-area"
            , drawPolygon remainingTrimestersYellowPoints "yellow-area"
            , drawPolygon remainingTrimestersGreenPoints "green-area"
            , drawPolygon remainingTrimestersTopRedPoints "red-area"
            , drawPolyline measurements "data"
            ]
                ++ drawPoints "#06B9FF" measurements
        , (referenceVerticalLines verticalParts
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.left - 17 |> String.fromFloat)
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.right + 7.5 |> String.fromFloat)
          )
            |> g []
        , referenceHorizontalLines 21 ++ referenceHorizontalNumbers 21 0 2 |> g []
        ]


{-| The Healthy Start weight gain chart. Its expected-gain line starts at 0 kg on
lineStartDays, the booking day, rising at the given per-day rates.
-}
viewWeightGainForEGAHealthyStart : Language -> ( Float, Float ) -> Int -> List ( Int, Float ) -> Html any
viewWeightGainForEGAHealthyStart language ( perDayFirstTrimester, perDayOtherTrimesters ) lineStartDays points =
    let
        verticalParts =
            13

        verticalMin =
            0

        verticalMax =
            26

        verticalStep =
            heightPx / toFloat (verticalMax - verticalMin)

        horizontalMin =
            0

        horizontalMax =
            42

        horizontalStep =
            widthPx / toFloat (horizontalMax - horizontalMin)

        ( perWeekFirstTrimester, perWeekOtherTrimesters ) =
            ( 7 * perDayFirstTrimester, 7 * perDayOtherTrimesters )

        startWeek =
            clamp horizontalMin horizontalMax (toFloat lineStartDays / 7)

        thirteenWeeks =
            Basics.max startWeek 13

        gainAtThirteenWeeks =
            (thirteenWeeks - startWeek) * perWeekFirstTrimester

        toPx ( week, gain ) =
            ( dimensionsPx.left + (week - horizontalMin) * horizontalStep
            , dimensionsPx.bottom - (gain - verticalMin) * verticalStep
            )

        expectedLine =
            List.map toPx
                [ ( startWeek, 0 )
                , ( thirteenWeeks, gainAtThirteenWeeks )
                , ( horizontalMax, gainAtThirteenWeeks + (horizontalMax - thirteenWeeks) * perWeekOtherTrimesters )
                ]

        startX =
            dimensionsPx.left + (startWeek - horizontalMin) * horizontalStep

        redPoints =
            ( startX, dimensionsPx.bottom ) :: expectedLine ++ [ ( dimensionsPx.right, dimensionsPx.bottom ) ]

        greenPoints =
            expectedLine ++ [ ( dimensionsPx.right, dimensionsPx.top ), ( startX, dimensionsPx.top ) ]

        -- Before booking there is no expected gain, so the plot stays blank.
        beforeBookingPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom )
            , ( startX, dimensionsPx.bottom )
            , ( startX, dimensionsPx.top )
            , ( dimensionsPx.left, dimensionsPx.top )
            ]

        measurements =
            List.filterMap
                (\( egaDays, weightGain ) ->
                    if
                        withinRange (toFloat egaDays / 7) horizontalMin horizontalMax
                            && withinRange weightGain verticalMin verticalMax
                    then
                        let
                            egaGap =
                                toFloat egaDays / 7 - horizontalMin

                            weightGainGap =
                                weightGain - verticalMin
                        in
                        Just ( dimensionsPx.left + egaGap * horizontalStep, dimensionsPx.bottom - weightGainGap * verticalStep )

                    else
                        Nothing
                )
                points
    in
    svg
        [ class "z-score"
        , x "0px"
        , y "0px"
        , viewBox "25 25 841.9 595.3"
        ]
        [ frame
        , g []
            [ text_
                [ transform "matrix(1 0 0 1 373 541)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.EgaWeeks ]
            , text_
                [ transform "matrix(0 -1 1 0 81 380)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.WeightGain ]
            ]
        , g [] <|
            [ drawPolygon beforeBookingPoints "blank-area"
            , drawPolygon redPoints "red-area"
            , drawPolygon greenPoints "green-area"
            , drawPolyline measurements "data"
            ]
                ++ drawPoints "#06B9FF" measurements
        , (referenceVerticalLines verticalParts
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.left - 17 |> String.fromFloat)
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.right + 7.5 |> String.fromFloat)
          )
            |> g []
        , referenceHorizontalLines 21 ++ referenceHorizontalNumbers 21 0 2 |> g []
        ]


viewFundalHeightForEGA : Language -> List ( Int, Float ) -> Html any
viewFundalHeightForEGA language points =
    let
        verticalParts =
            15

        verticalMin =
            16

        verticalMax =
            46

        verticalStep =
            heightPx / toFloat (verticalMax - verticalMin)

        horizontalParts =
            14

        horizontalMin =
            16

        horizontalMax =
            44

        horizontalStep =
            widthPx / toFloat (horizontalMax - horizontalMin)

        bottomRedPoints =
            [ ( dimensionsPx.left + (20 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            , ( dimensionsPx.right, dimensionsPx.bottom - (40 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom )
            , ( dimensionsPx.left + (20 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            ]

        bottomYellowPoints =
            [ ( dimensionsPx.left + (20 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            , ( dimensionsPx.left + (18 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            , ( dimensionsPx.right, dimensionsPx.bottom - (42 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.bottom - (40 - verticalMin) * verticalStep )
            , ( dimensionsPx.left + (20 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            ]

        greenPoints =
            [ ( dimensionsPx.left + (18 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            , ( dimensionsPx.left, dimensionsPx.bottom )
            , ( dimensionsPx.left, dimensionsPx.bottom - (18 - verticalMin) * verticalStep )
            , ( dimensionsPx.right, dimensionsPx.top )
            , ( dimensionsPx.right, dimensionsPx.bottom - (42 - verticalMin) * verticalStep )
            , ( dimensionsPx.left + (18 - horizontalMin) * horizontalStep, dimensionsPx.bottom )
            ]

        topYellowPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (18 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.bottom - (20 - verticalMin) * verticalStep )
            , ( dimensionsPx.left + (42 - horizontalMin) * horizontalStep, dimensionsPx.top )
            , ( dimensionsPx.right, dimensionsPx.top )
            , ( dimensionsPx.left, dimensionsPx.bottom - (18 - verticalMin) * verticalStep )
            ]

        topRedPoints =
            [ ( dimensionsPx.left, dimensionsPx.bottom - (20 - verticalMin) * verticalStep )
            , ( dimensionsPx.left, dimensionsPx.top )
            , ( dimensionsPx.left + (42 - horizontalMin) * horizontalStep, dimensionsPx.top )
            , ( dimensionsPx.left, dimensionsPx.bottom - (20 - verticalMin) * verticalStep )
            ]

        measurements =
            points
                |> List.filterMap
                    (\( egaDays, height ) ->
                        if
                            withinRange (toFloat egaDays / 7) horizontalMin horizontalMax
                                && withinRange height verticalMin verticalMax
                        then
                            let
                                egaGap =
                                    toFloat egaDays / 7 - horizontalMin

                                heightGap =
                                    height - verticalMin
                            in
                            Just ( dimensionsPx.left + egaGap * horizontalStep, dimensionsPx.bottom - heightGap * verticalStep )

                        else
                            Nothing
                    )
    in
    svg
        [ class "z-score"
        , x "0px"
        , y "0px"
        , viewBox "25 25 841.9 595.3"
        ]
        [ frame
        , g []
            [ text_
                [ transform "matrix(1 0 0 1 373 541)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.EgaWeeks ]
            , text_
                [ transform "matrix(0 -1 1 0 81 380)"
                , class "z-score-semibold chart-label"
                ]
                [ text <| translate language Translate.FundalHeight ]
            ]
        , g [] <|
            [ drawPolygon bottomRedPoints "red-area"
            , drawPolygon bottomYellowPoints "yellow-area"
            , drawPolygon greenPoints "green-area"
            , drawPolygon topYellowPoints "yellow-area"
            , drawPolygon topRedPoints "red-area"
            , drawPolyline measurements "data"
            ]
                ++ drawPoints "#06B9FF" measurements
        , (referenceVerticalLines verticalParts
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.left - 17 |> String.fromFloat)
            ++ referenceVerticalNumbers verticalParts verticalMin 2 (dimensionsPx.right + 7.5 |> String.fromFloat)
          )
            |> g []
        , referenceHorizontalLines horizontalParts ++ referenceHorizontalNumbers horizontalParts horizontalMin 2 |> g []
        ]
