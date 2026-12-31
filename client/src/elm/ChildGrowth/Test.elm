module ChildGrowth.Test exposing (all)

{-| Expected numbers come from the WHO growth velocity and arm circumference
for age tables, columns `Median` and `-2 SD`.
-}

import Backend.Measurement.Model exposing (Gender(..))
import ChildGrowth.Model
    exposing
        ( AttainedFlag(..)
        , AttainedGrowth
        , AttainedMeasurements
        , AttainedZScores
        , Child
        , ExpectedGain
        , FlagLevel(..)
        , Gain
        , GrowthMeasure(..)
        , HeadCircumferenceResult(..)
        , IncrementTable(..)
        , ZScoreLabel(..)
        )
import ChildGrowth.Utils
    exposing
        ( classifyAttainedGrowth
        , incrementTableForDays
        , resolveAttainedGrowth
        , resolveAttainedZScores
        , resolveExpectedGain
        , resolveGain
        , resolveGainSincePrevious
        , zScoreLabel
        )
import Date
import Expect exposing (Expectation, FloatingPointTolerance(..))
import Gizra.NominalDate exposing (NominalDate)
import RemoteData
import Test exposing (Test, describe, test)
import TestFixtures exposing (linearWeightForAgeZScores)
import Time
import Utils.AllDict as AllDict
import ZScore.Model exposing (Centimetres(..), Days(..), Height(..), Kilograms(..), Length(..), Months(..), ZScore)
import ZScore.Utils exposing (viewZScore, zScoreMuacForAge)


all : Test
all =
    describe "Child growth tests"
        [ criterionOneTest
        , tableChoiceTest
        , whoTablesTest
        , noTableRowTest
        , ageRowTest
        , poorGrowthAgainstWhoTest
        , twelveMonthSwitchTest
        , weightLossTest
        , fourteenDaysTest
        , gainAgeLimitTest
        , nothingCalculatedTest
        , attainedFlagsTest
        , firstVisitTest
        , attainedAgeLimitsTest
        , attainedZScoresTest
        , headCircumferenceAndMuacForAgeTest
        , muacForAgeZScoreTest
        , zScoreLabelTest
        , datesAndRoundingTest
        , gainFromTwoYearsTest
        , weightForLengthOrHeightTest
        ]



-- FIXTURES


{-| Every child is born on 1 January 2025, so a birthday in months is always the
first day of a month.
-}
girl : Child
girl =
    { birthDate = Date.fromCalendarDate 2025 Time.Jan 1
    , gender = Female
    }


boy : Child
boy =
    { girl | gender = Male }


{-| The day the child completes the given months, plus the given days.
-}
atAge : Int -> Int -> NominalDate
atAge months days =
    girl.birthDate
        |> Date.add Date.Months months
        |> Date.add Date.Days days


{-| Gain between a value on `start` and another one `days` later.
-}
gainOver : GrowthMeasure -> Child -> NominalDate -> Int -> Float -> Float -> Maybe Gain
gainOver measure child start days before after =
    resolveGain measure child ( start, before ) ( Date.add Date.Days days start, after )


expectPoorGrowth : Bool -> Maybe Gain -> Expectation
expectPoorGrowth expected gain =
    Maybe.map .isPoorGrowth gain
        |> Expect.equal (Just expected)


hasExpectedGain : Maybe Gain -> Maybe Bool
hasExpectedGain =
    Maybe.map (.expectedGain >> (/=) Nothing)


expectClose : Float -> Float -> Expectation
expectClose =
    Expect.within (Absolute 0.001)


expectExpectedGain : ExpectedGain -> Maybe ExpectedGain -> Expectation
expectExpectedGain wanted result =
    case result of
        Just gain ->
            Expect.all
                [ .expected >> expectClose wanted.expected
                , .minimum >> expectClose wanted.minimum
                ]
                gain

        Nothing ->
            Expect.fail "No expected gain was given"


expectZScore : Float -> Maybe ZScore -> Expectation
expectZScore wanted result =
    case result of
        Just zScore ->
            Expect.within (Absolute 0.01) wanted zScore

        Nothing ->
            Expect.fail "No z-score was given"


noZScores : AttainedZScores
noZScores =
    { headCircumferenceForAge = Nothing
    , lengthForAge = Nothing
    , muacForAge = Nothing
    , weightForAge = Nothing
    , weightForLength = Nothing
    }


noMeasurements : AttainedMeasurements
noMeasurements =
    { headCircumference = Nothing
    , length = Nothing
    , muac = Nothing
    , weight = Nothing
    }


nothingFlagged : AttainedGrowth
nothingFlagged =
    { flags = []
    , headCircumference = Nothing
    , isMuacForAgeLow = False
    }


{-| The order of the flags has no meaning, so they are compared sorted.
-}
expectFlags : List AttainedFlag -> AttainedGrowth -> Expectation
expectFlags expected growth =
    let
        order flag =
            case flag of
                FlagStunting _ ->
                    0

                FlagUnderweight _ ->
                    1

                FlagWasting _ ->
                    2
    in
    List.sortBy order growth.flags
        |> Expect.equal (List.sortBy order expected)


{-| Tables where each z-score is easy to work out, at any age up to 24 months:

  - weight for age: weight in kg - 10
  - length for age: (length in cm - 100) / 10
  - weight for length, for a length of 75 cm only: (weight in kg - 9) / 0.9
  - head circumference for age: (cm - 40) / 4
  - MUAC for age: (cm - 16) / 1.6

-}
linearZScores : ZScore.Model.Model
linearZScores =
    let
        byDay entry =
            List.range 0 800
                |> List.map (\days -> ( Days days, entry ))
                |> AllDict.fromList (\(Days days) -> days)

        lengthTable =
            { byDay = byDay { l = 1, m = Centimetres 100, s = 0.1 }
            , byMonth = AllDict.empty (\(Months months) -> months)
            }

        weightForLengthTable =
            [ ( Length 75, { l = 1, m = Kilograms 9, s = 0.1 } ) ]
                |> AllDict.fromList (\(Length cm) -> round (cm * 10))

        headCircumferenceTable =
            byDay { l = 1, m = Centimetres 40, s = 0.1 }

        muacTable =
            byDay { l = 1, m = Centimetres 16, s = 0.1 }
    in
    { linearWeightForAgeZScores
        | headCircumferenceForAge = RemoteData.Success { male = headCircumferenceTable, female = headCircumferenceTable }
        , lengthHeightForAge = RemoteData.Success { male = lengthTable, female = lengthTable }
        , muacForAge = RemoteData.Success { male = muacTable, female = muacTable }
        , weightForLength = RemoteData.Success { male = weightForLengthTable, female = weightForLengthTable }
    }



-- EXPECTED AND MINIMUM GAIN


criterionOneTest : Test
criterionOneTest =
    let
        expected =
            { expected = 45 * 1074 / 61
            , minimum = 45 * 528 / 61
            }
    in
    describe "Given two weights 45 days apart for a 3-month-old girl"
        [ test "the expected and minimum gains equal 45 x the 2-month table's per-day median and -2 SD for girls starting at 3 months" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 3 0) 45 6 6.6
                    |> Maybe.andThen .expectedGain
                    |> expectExpectedGain expected
        , test "the same numbers are given for the age and days alone" <|
            \_ ->
                resolveExpectedGain GrowthWeight Female { ageInMonths = 3, days = 45 }
                    |> expectExpectedGain expected
        , test "a boy gets the boys' table" <|
            \_ ->
                gainOver GrowthWeight boy (atAge 3 0) 45 6 6.6
                    |> Maybe.andThen .expectedGain
                    |> expectExpectedGain { expected = 45 * 1145 / 61, minimum = 45 * 543 / 61 }
        , test "the days and the actual gain in grams are given, for weights stored in kg" <|
            \_ ->
                case gainOver GrowthWeight girl (atAge 3 0) 45 6 6.6 of
                    Just gain ->
                        Expect.all
                            [ .days >> Expect.equal 45
                            , .actual >> expectClose 600
                            ]
                            gain

                    Nothing ->
                        Expect.fail "No gain was given"
        , test "the actual length gain is given in cm" <|
            \_ ->
                case gainOver GrowthLength girl (atAge 3 0) 45 60 63.2 of
                    Just gain ->
                        Expect.all
                            [ .days >> Expect.equal 45
                            , .actual >> expectClose 3.2
                            , .expectedGain >> expectExpectedGain { expected = 45 * 4.3 / 61, minimum = 45 * 2.5 / 61 }
                            ]
                            gain

                    Nothing ->
                        Expect.fail "No gain was given"
        ]


tableChoiceTest : Test
tableChoiceTest =
    let
        choice days table =
            test (String.fromInt days ++ " days") <|
                \_ ->
                    incrementTableForDays days
                        |> Expect.equal (Just table)

        -- A girl weighed at 3 months. The median and -2 SD are those of the
        -- table that should be used, with that table's length in days.
        girlAtThreeMonths days median minusTwoSd tableDays =
            test ("a 3-month-old girl weighed again after " ++ String.fromInt days ++ " days") <|
                \_ ->
                    resolveExpectedGain GrowthWeight Female { ageInMonths = 3, days = days }
                        |> expectExpectedGain
                            { expected = toFloat days * median / tableDays
                            , minimum = toFloat days * minusTwoSd / tableDays
                            }
    in
    describe "The WHO increment table is chosen by the days between the measurements"
        [ choice 1 OneMonth
        , choice 30 OneMonth
        , choice 31 TwoMonths
        , choice 61 TwoMonths
        , choice 62 ThreeMonths
        , choice 92 ThreeMonths
        , choice 93 FourMonths
        , choice 123 FourMonths
        , choice 124 SixMonths
        , choice 183 SixMonths
        , choice 400 SixMonths
        , girlAtThreeMonths 30 585 192 30
        , girlAtThreeMonths 31 1074 528 61
        , girlAtThreeMonths 61 1074 528 61
        , girlAtThreeMonths 62 1478 809 92
        , girlAtThreeMonths 92 1478 809 92
        , girlAtThreeMonths 93 1817 1031 123
        , girlAtThreeMonths 123 1817 1031 123
        , girlAtThreeMonths 124 2403 1411 183
        , girlAtThreeMonths 250 2403 1411 183
        ]


{-| Every row of a WHO table, as ( median, -2 SD ), starting from age 0. With as
many days as the table is long, the expected and minimum gains are the row
itself. The age after the last row gives nothing.
-}
whoTable : GrowthMeasure -> Gender -> Int -> String -> List ( Float, Float ) -> Test
whoTable measure gender days label rows =
    let
        resolve ageInMonths =
            resolveExpectedGain measure gender { ageInMonths = ageInMonths, days = days }

        isClose first second =
            abs (first - second) < 0.001

        isRow ( median, minusTwoSd ) gain =
            isClose median gain.expected && isClose minusTwoSd gain.minimum

        wrongRows =
            List.indexedMap Tuple.pair rows
                |> List.filterMap
                    (\( ageInMonths, row ) ->
                        let
                            result =
                                resolve ageInMonths
                        in
                        if Maybe.map (isRow row) result == Just True then
                            Nothing

                        else
                            Just { ageInMonths = ageInMonths, row = row, result = result }
                    )
    in
    test label <|
        \_ ->
            Expect.all
                [ \_ -> Expect.equal [] wrongRows
                , \_ -> Expect.equal Nothing (resolve (List.length rows))
                ]
                ()


whoTablesTest : Test
whoTablesTest =
    describe "Each row of the WHO tables gives its median and -2 SD gain"
        [ whoTable GrowthWeight
            Male
            30
            "boys, weight, 1-month table"
            [ ( 1023, 321 ), ( 1196, 615 ), ( 815, 372 ), ( 617, 219 ), ( 522, 128 ), ( 422, 40 ), ( 357, -21 ), ( 316, -63 ), ( 285, -98 ), ( 259, -128 ), ( 243, -153 ), ( 239, -172 ) ]
        , whoTable GrowthWeight
            Female
            30
            "girls, weight, 1-month table"
            [ ( 879, 358 ), ( 1011, 490 ), ( 718, 297 ), ( 585, 192 ), ( 489, 108 ), ( 401, 31 ), ( 344, -24 ), ( 311, -64 ), ( 273, -101 ), ( 245, -131 ), ( 233, -151 ), ( 232, -166 ) ]
        , whoTable GrowthWeight
            Male
            61
            "boys, weight, 2-month table"
            [ ( 2216, 1285 ), ( 1992, 1165 ), ( 1438, 773 ), ( 1145, 543 ), ( 941, 373 ), ( 778, 242 ), ( 673, 154 ), ( 601, 89 ), ( 544, 32 ), ( 502, -18 ), ( 478, -56 ), ( 458, -91 ), ( 437, -122 ), ( 414, -149 ), ( 401, -168 ), ( 399, -179 ), ( 401, -187 ), ( 398, -195 ), ( 393, -203 ), ( 387, -211 ), ( 382, -218 ), ( 378, -224 ), ( 376, -230 ) ]
        , whoTable GrowthWeight
            Female
            61
            "girls, weight, 2-month table"
            [ ( 1897, 1085 ), ( 1714, 991 ), ( 1307, 709 ), ( 1074, 528 ), ( 883, 367 ), ( 742, 241 ), ( 651, 148 ), ( 581, 75 ), ( 517, 13 ), ( 478, -30 ), ( 458, -60 ), ( 441, -86 ), ( 428, -107 ), ( 420, -125 ), ( 416, -138 ), ( 418, -149 ), ( 417, -159 ), ( 413, -171 ), ( 407, -183 ), ( 402, -194 ), ( 393, -207 ), ( 381, -221 ), ( 367, -234 ) ]
        , whoTable GrowthWeight
            Male
            92
            "boys, weight, 3-month table"
            [ ( 2989, 1899 ), ( 2565, 1565 ), ( 2012, 1139 ), ( 1582, 815 ), ( 1289, 595 ), ( 1096, 446 ), ( 962, 336 ), ( 865, 248 ), ( 793, 173 ), ( 738, 109 ), ( 696, 56 ), ( 665, 13 ), ( 641, -20 ), ( 624, -44 ), ( 611, -61 ), ( 602, -73 ), ( 595, -79 ), ( 590, -82 ), ( 586, -83 ), ( 580, -85 ), ( 571, -89 ), ( 557, -96 ) ]
        , whoTable GrowthWeight
            Female
            92
            "girls, weight, 3-month table"
            [ ( 2604, 1629 ), ( 2254, 1409 ), ( 1819, 1083 ), ( 1478, 809 ), ( 1230, 594 ), ( 1055, 429 ), ( 925, 300 ), ( 824, 201 ), ( 753, 129 ), ( 706, 79 ), ( 677, 43 ), ( 656, 16 ), ( 642, -6 ), ( 634, -22 ), ( 631, -33 ), ( 629, -41 ), ( 625, -49 ), ( 618, -57 ), ( 609, -67 ), ( 598, -77 ), ( 585, -87 ), ( 571, -98 ) ]
        , whoTable GrowthWeight
            Male
            123
            "boys, weight, 4-month table"
            [ ( 3636, 2389 ), ( 3123, 1940 ), ( 2400, 1389 ), ( 1924, 1039 ), ( 1607, 806 ), ( 1371, 627 ), ( 1212, 489 ), ( 1098, 371 ), ( 1026, 281 ), ( 974, 210 ), ( 924, 154 ), ( 871, 105 ), ( 835, 73 ), ( 821, 57 ), ( 815, 49 ), ( 809, 45 ), ( 798, 43 ), ( 785, 42 ), ( 771, 41 ), ( 762, 42 ), ( 757, 44 ) ]
        , whoTable GrowthWeight
            Female
            123
            "girls, weight, 4-month table"
            [ ( 3210, 2120 ), ( 2741, 1775 ), ( 2202, 1354 ), ( 1817, 1031 ), ( 1532, 773 ), ( 1319, 572 ), ( 1164, 424 ), ( 1055, 318 ), ( 980, 241 ), ( 926, 182 ), ( 892, 139 ), ( 869, 107 ), ( 855, 87 ), ( 849, 75 ), ( 844, 69 ), ( 839, 66 ), ( 831, 62 ), ( 821, 57 ), ( 807, 50 ), ( 792, 44 ), ( 776, 37 ) ]
        , whoTable GrowthWeight
            Male
            183
            "boys, weight, 6-month table"
            [ ( 4580, 3151 ), ( 3893, 2538 ), ( 3093, 1905 ), ( 2530, 1467 ), ( 2152, 1166 ), ( 1871, 933 ), ( 1688, 766 ), ( 1553, 637 ), ( 1445, 536 ), ( 1359, 460 ), ( 1301, 409 ), ( 1267, 377 ), ( 1241, 355 ), ( 1222, 340 ), ( 1207, 331 ), ( 1196, 326 ), ( 1184, 322 ), ( 1171, 318 ), ( 1158, 314 ) ]
        , whoTable GrowthWeight
            Female
            183
            "girls, weight, 6-month table"
            [ ( 4079, 2862 ), ( 3462, 2324 ), ( 2878, 1824 ), ( 2403, 1411 ), ( 2052, 1092 ), ( 1799, 852 ), ( 1618, 677 ), ( 1489, 554 ), ( 1400, 470 ), ( 1343, 415 ), ( 1309, 381 ), ( 1288, 362 ), ( 1275, 352 ), ( 1264, 345 ), ( 1253, 338 ), ( 1242, 330 ), ( 1228, 317 ), ( 1210, 301 ), ( 1191, 283 ) ]
        , whoTable GrowthLength
            Male
            61
            "boys, length, 2-month table"
            [ ( 8.5, 6.2 ), ( 7, 5 ), ( 5.6, 3.7 ), ( 4.5, 2.6 ), ( 3.7, 1.9 ), ( 3.2, 1.5 ), ( 3, 1.3 ), ( 2.8, 1.2 ), ( 2.7, 1.1 ), ( 2.6, 1 ), ( 2.5, 0.9 ), ( 2.4, 0.8 ), ( 2.3, 0.7 ), ( 2.2, 0.7 ), ( 2.1, 0.6 ), ( 2.1, 0.5 ), ( 2, 0.4 ), ( 1.9, 0.4 ), ( 1.9, 0.3 ), ( 1.8, 0.3 ), ( 1.8, 0.2 ), ( 1.8, 0.2 ), ( 1.7, 0.1 ) ]
        , whoTable GrowthLength
            Female
            61
            "girls, length, 2-month table"
            [ ( 7.9, 5.7 ), ( 6.4, 4.5 ), ( 5.2, 3.3 ), ( 4.3, 2.5 ), ( 3.6, 1.9 ), ( 3.2, 1.5 ), ( 3, 1.3 ), ( 2.9, 1.2 ), ( 2.7, 1.1 ), ( 2.6, 1.1 ), ( 2.5, 1 ), ( 2.4, 0.9 ), ( 2.4, 0.8 ), ( 2.3, 0.7 ), ( 2.2, 0.7 ), ( 2.2, 0.6 ), ( 2.1, 0.5 ), ( 2, 0.4 ), ( 2, 0.4 ), ( 1.9, 0.3 ), ( 1.9, 0.3 ), ( 1.8, 0.2 ), ( 1.8, 0.2 ) ]
        , whoTable GrowthLength
            Male
            92
            "boys, length, 3-month table"
            [ ( 11.4, 8.9 ), ( 9.5, 7.1 ), ( 7.6, 5.3 ), ( 6.2, 4 ), ( 5.3, 3.2 ), ( 4.7, 2.8 ), ( 4.4, 2.5 ), ( 4.1, 2.3 ), ( 3.9, 2.1 ), ( 3.8, 2 ), ( 3.7, 1.9 ), ( 3.5, 1.8 ), ( 3.4, 1.7 ), ( 3.3, 1.5 ), ( 3.2, 1.4 ), ( 3.1, 1.3 ), ( 3, 1.2 ), ( 2.9, 1.2 ), ( 2.9, 1.1 ), ( 2.8, 1.1 ), ( 2.7, 1 ), ( 2.6, 0.9 ) ]
        , whoTable GrowthLength
            Female
            92
            "girls, length, 3-month table"
            [ ( 10.6, 8.2 ), ( 8.8, 6.5 ), ( 7.1, 5 ), ( 5.9, 3.9 ), ( 5.2, 3.2 ), ( 4.7, 2.8 ), ( 4.4, 2.5 ), ( 4.2, 2.4 ), ( 4, 2.3 ), ( 3.9, 2.1 ), ( 3.7, 2 ), ( 3.6, 1.9 ), ( 3.5, 1.8 ), ( 3.4, 1.7 ), ( 3.3, 1.6 ), ( 3.2, 1.5 ), ( 3.1, 1.4 ), ( 3, 1.3 ), ( 2.9, 1.2 ), ( 2.9, 1.2 ), ( 2.8, 1.1 ), ( 2.7, 1 ) ]
        , whoTable GrowthLength
            Male
            123
            "boys, length, 4-month table"
            [ ( 14, 11.1 ), ( 11.5, 8.7 ), ( 9.3, 6.7 ), ( 7.8, 5.3 ), ( 6.7, 4.4 ), ( 6.1, 3.9 ), ( 5.7, 3.6 ), ( 5.4, 3.4 ), ( 5.2, 3.2 ), ( 5, 3 ), ( 4.8, 2.9 ), ( 4.6, 2.7 ), ( 4.4, 2.6 ), ( 4.3, 2.5 ), ( 4.2, 2.4 ), ( 4.1, 2.3 ), ( 4, 2.2 ), ( 3.9, 2.1 ), ( 3.8, 2 ), ( 3.7, 1.9 ), ( 3.6, 1.8 ) ]
        , whoTable GrowthLength
            Female
            123
            "girls, length, 4-month table"
            [ ( 13, 10.3 ), ( 10.7, 8.1 ), ( 8.7, 6.4 ), ( 7.5, 5.3 ), ( 6.6, 4.5 ), ( 6.1, 4 ), ( 5.7, 3.8 ), ( 5.5, 3.6 ), ( 5.3, 3.4 ), ( 5.1, 3.2 ), ( 4.9, 3.1 ), ( 4.7, 2.9 ), ( 4.6, 2.8 ), ( 4.4, 2.7 ), ( 4.3, 2.6 ), ( 4.2, 2.5 ), ( 4.1, 2.4 ), ( 4, 2.3 ), ( 3.9, 2.2 ), ( 3.8, 2.1 ), ( 3.7, 2 ) ]
        , whoTable GrowthLength
            Male
            183
            "boys, length, 6-month table"
            [ ( 17.7, 14.3 ), ( 14.7, 11.5 ), ( 12.3, 9.3 ), ( 10.6, 7.7 ), ( 9.4, 6.7 ), ( 8.6, 6.1 ), ( 8.1, 5.7 ), ( 7.7, 5.4 ), ( 7.4, 5.2 ), ( 7.2, 5 ), ( 6.9, 4.8 ), ( 6.7, 4.6 ), ( 6.5, 4.5 ), ( 6.3, 4.3 ), ( 6.1, 4.1 ), ( 5.9, 4 ), ( 5.8, 3.9 ), ( 5.6, 3.7 ), ( 5.5, 3.6 ) ]
        , whoTable GrowthLength
            Female
            183
            "girls, length, 6-month table"
            [ ( 16.5, 13.3 ), ( 13.9, 11 ), ( 11.8, 9.1 ), ( 10.3, 7.8 ), ( 9.3, 7 ), ( 8.7, 6.4 ), ( 8.2, 6 ), ( 7.9, 5.7 ), ( 7.6, 5.4 ), ( 7.3, 5.2 ), ( 7.1, 5 ), ( 6.9, 4.8 ), ( 6.7, 4.6 ), ( 6.5, 4.4 ), ( 6.3, 4.3 ), ( 6.1, 4.1 ), ( 6, 4 ), ( 5.8, 3.8 ), ( 5.6, 3.7 ) ]
        ]


noTableRowTest : Test
noTableRowTest =
    let
        none label measure ageInMonths days =
            test label <|
                \_ ->
                    ( resolveExpectedGain measure Female { ageInMonths = ageInMonths, days = days }
                    , -- The same child has a row when measured one month earlier or
                      -- one day later, so the empty result is about this case only.
                      List.any ((/=) Nothing)
                        [ resolveExpectedGain measure Female { ageInMonths = ageInMonths - 1, days = days }
                        , resolveExpectedGain measure Female { ageInMonths = ageInMonths, days = days + 1 }
                        ]
                    )
                        |> Expect.equal ( Nothing, True )
    in
    describe "No expected gain is given when no table row applies"
        [ none "length over 30 days, as WHO has no 1-month length table" GrowthLength 13 30
        , none "weight under 31 days from 12 months, as the 1-month table ends there" GrowthWeight 12 30
        , none "weight over 2 months from 23 months" GrowthWeight 23 61
        , none "weight over 3 months from 22 months" GrowthWeight 22 92
        , none "weight over 4 months from 21 months" GrowthWeight 21 123
        , none "weight over 6 months from 19 months" GrowthWeight 19 183
        , none "length over 6 months from 19 months" GrowthLength 19 183
        ]


ageRowTest : Test
ageRowTest =
    let
        rowUsed label start median =
            test label <|
                \_ ->
                    -- 61 days, so the expected gain is the 2-month row's median.
                    gainOver GrowthWeight girl start 61 6 7
                        |> Maybe.andThen .expectedGain
                        |> Maybe.map .expected
                        |> Maybe.withDefault 0
                        |> expectClose median
    in
    describe "The row is the child's age in full months at the earlier measurement, rounded down"
        [ rowUsed "one day before 3 months uses the row starting at 2 months" (atAge 3 -1) 1307
        , rowUsed "exactly 3 months uses the row starting at 3 months" (atAge 3 0) 1074
        , rowUsed "one day before 4 months uses the row starting at 3 months" (atAge 4 -1) 1074
        , rowUsed "the day of birth uses the row starting at 0" (atAge 0 0) 1897
        ]



-- POOR GROWTH


poorGrowthAgainstWhoTest : Test
poorGrowthAgainstWhoTest =
    describe "A child under 12 months whose weight gain is below the minimum is classified Poor growth"
        [ -- Girl at 6 months, 92 days: the minimum is 300 g.
          test "290 g when the minimum is 300 g is Poor growth" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 6 0) 92 7 7.29
                    |> expectPoorGrowth True
        , test "310 g when the minimum is 300 g is not Poor growth" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 6 0) 92 7 7.31
                    |> expectPoorGrowth False
        , test "a gain that equals the minimum is not below it, whatever the starting weight" <|
            \_ ->
                -- Subtracting two weights in kg can land a hair under 0.3
                -- (7.3 - 7 = 0.2999999999999998), which is still 300 g.
                List.range 60 99
                    |> List.filter
                        (\tenths ->
                            gainOver GrowthWeight girl (atAge 6 0) 92 (toFloat tenths / 10) (toFloat (tenths + 3) / 10)
                                |> Maybe.map .isPoorGrowth
                                |> (/=) (Just False)
                        )
                    |> Expect.equal []
        , test "the boys' minimum is used for a boy" <|
            \_ ->
                -- At 3 months over 61 days: 528 g for girls, 543 g for boys.
                ( gainOver GrowthWeight girl (atAge 3 0) 61 6 6.535 |> Maybe.map .isPoorGrowth
                , gainOver GrowthWeight boy (atAge 3 0) 61 6 6.535 |> Maybe.map .isPoorGrowth
                )
                    |> Expect.equal ( Just False, Just True )
        , test "a small gain is not Poor growth when the WHO minimum is negative" <|
            \_ ->
                -- Girl at 11 months, 30 days: the minimum is -166 g.
                gainOver GrowthWeight girl (atAge 11 0) 30 9 9.01
                    |> expectPoorGrowth False
        , test "a length gain below the minimum is not Poor growth under 12 months" <|
            \_ ->
                -- Girl at 6 months, 183 days: the length does not change.
                gainOver GrowthLength girl (atAge 6 0) 183 66 66
                    |> expectPoorGrowth False
        , -- Boy at 13 months, 92 days: the minimum is 1.5 cm.
          test "a child of 12 months or older whose length gain is below the minimum is classified Poor growth" <|
            \_ ->
                gainOver GrowthLength boy (atAge 13 0) 92 75 76.4
                    |> expectPoorGrowth True
        , test "a child of 12 months or older whose length gain is above the minimum is not" <|
            \_ ->
                gainOver GrowthLength boy (atAge 13 0) 92 75 76.6
                    |> expectPoorGrowth False
        , test "a length gain that equals the minimum is not below it, whatever the starting length" <|
            \_ ->
                -- Girl at 13 months, 92 days: the minimum is 1.7 cm.
                List.range 700 800
                    |> List.filter
                        (\tenths ->
                            gainOver GrowthLength girl (atAge 13 0) 92 (toFloat tenths / 10) (toFloat (tenths + 17) / 10)
                                |> Maybe.map .isPoorGrowth
                                |> (/=) (Just False)
                        )
                    |> Expect.equal []
        ]


{-| Two measurements 183 days apart, starting on the last day before 12 months or
on the day the child completes them. The 6-month minimums for a girl are 362 g
and 4.8 cm from 11 months, and 352 g and 4.6 cm from 12 months.
-}
twelveMonthSwitchTest : Test
twelveMonthSwitchTest =
    let
        slowWeight start =
            gainOver GrowthWeight girl start 183 9 9.1

        slowLength start =
            gainOver GrowthLength girl start 183 72 73
    in
    describe "A child of 12 months or older is checked against WHO by length gain instead of weight gain"
        [ test "weight gain below the minimum, one day before 12 months at the earlier weighing, is Poor growth" <|
            \_ ->
                slowWeight (atAge 12 -1)
                    |> expectPoorGrowth True
        , test "weight gain below the minimum, exactly 12 months at the earlier weighing, is not Poor growth" <|
            \_ ->
                slowWeight (atAge 12 0)
                    |> expectPoorGrowth False
        , test "length gain below the minimum, one day before 12 months at the earlier measurement, is not Poor growth" <|
            \_ ->
                slowLength (atAge 12 -1)
                    |> expectPoorGrowth False
        , test "length gain below the minimum, exactly 12 months at the earlier measurement, is Poor growth" <|
            \_ ->
                slowLength (atAge 12 0)
                    |> expectPoorGrowth True
        , test "the expected gain is given for weight and length on both sides of 12 months" <|
            \_ ->
                [ slowWeight (atAge 12 -1), slowWeight (atAge 12 0), slowLength (atAge 12 -1), slowLength (atAge 12 0) ]
                    |> List.map hasExpectedGain
                    |> Expect.equal (List.repeat 4 (Just True))
        ]


weightLossTest : Test
weightLossTest =
    describe "A child of any age from 14 days whose weight is the same or lower than last time is classified Poor growth"
        [ test "weight loss under 12 months" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 6 0) 45 7 6.9
                    |> expectPoorGrowth True
        , test "weight loss smaller than a negative WHO minimum" <|
            \_ ->
                -- Girl at 11 months, 30 days: the minimum is -166 g.
                gainOver GrowthWeight girl (atAge 11 0) 30 9 8.9
                    |> expectPoorGrowth True
        , test "the same weight, with a negative WHO minimum" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 11 0) 30 9 9
                    |> expectPoorGrowth True
        , test "weight loss from 12 months" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 14 0) 61 9 8.9
                    |> expectPoorGrowth True
        , test "the same weight from 12 months" <|
            \_ ->
                gainOver GrowthWeight girl (atAge 14 0) 61 9 9
                    |> expectPoorGrowth True
        , test "even when no WHO row applies: loss over 20 days at 13 months" <|
            \_ ->
                let
                    gain =
                        gainOver GrowthWeight girl (atAge 13 0) 20 9 8.9
                in
                ( hasExpectedGain gain, Maybe.map .isPoorGrowth gain )
                    |> Expect.equal ( Just False, Just True )
        , test "even when no WHO row applies: the same weight over 130 days from 19 months" <|
            \_ ->
                let
                    gain =
                        gainOver GrowthWeight girl (atAge 19 0) 130 10 10
                in
                ( hasExpectedGain gain, Maybe.map .isPoorGrowth gain )
                    |> Expect.equal ( Just False, Just True )
        , test "a weight gain is not Poor growth when no WHO row applies" <|
            \_ ->
                let
                    gain =
                        gainOver GrowthWeight girl (atAge 13 0) 20 9 9.1
                in
                ( hasExpectedGain gain, Maybe.map .isPoorGrowth gain )
                    |> Expect.equal ( Just False, Just False )
        , test "the same length is not Poor growth when no WHO row applies" <|
            \_ ->
                let
                    gain =
                        gainOver GrowthLength girl (atAge 13 0) 20 75 75
                in
                ( hasExpectedGain gain, Maybe.map .isPoorGrowth gain )
                    |> Expect.equal ( Just False, Just False )
        ]


{-| A newborn weighed at birth and again at 13 or 14 days. The WHO minimum for a
girl over 14 days is 14 x 358 / 30 = 167 g.
-}
fourteenDaysTest : Test
fourteenDaysTest =
    let
        newborn days after =
            gainOver GrowthWeight girl girl.birthDate days 3.2 after
    in
    describe "While the child is under 14 days old, weight gives no Poor growth"
        [ test "weight loss at 13 days is not Poor growth" <|
            \_ ->
                newborn 13 3.1 |> expectPoorGrowth False
        , test "weight loss at 14 days is Poor growth" <|
            \_ ->
                newborn 14 3.1 |> expectPoorGrowth True
        , test "the same weight at 13 days is not Poor growth" <|
            \_ ->
                newborn 13 3.2 |> expectPoorGrowth False
        , test "the same weight at 14 days is Poor growth" <|
            \_ ->
                newborn 14 3.2 |> expectPoorGrowth True
        , test "a gain below the WHO minimum at 13 days is not Poor growth" <|
            \_ ->
                newborn 13 3.25 |> expectPoorGrowth False
        , test "a gain below the WHO minimum at 14 days is Poor growth" <|
            \_ ->
                newborn 14 3.25 |> expectPoorGrowth True
        , test "the age counts on the day of the later weighing, not the days between the two" <|
            \_ ->
                -- Weighed at 10 and at 16 days: only 6 days apart.
                gainOver GrowthWeight girl (atAge 0 10) 6 3.2 3.1
                    |> expectPoorGrowth True
        , test "the expected and minimum gains are still given at 13 days" <|
            \_ ->
                newborn 13 3.1
                    |> Maybe.andThen .expectedGain
                    |> expectExpectedGain { expected = 13 * 879 / 30, minimum = 13 * 358 / 30 }
        ]


{-| The later measurement falls on the last day before 24 months, or on the day
the child completes them. Whether a gain is given at all from 24 months is left
open here: it only must not be Poor growth.
-}
gainAgeLimitTest : Test
gainAgeLimitTest =
    let
        isPoorGrowthOn measure before after date =
            resolveGain measure girl ( atAge 18 0, before ) ( date, after )
                |> Maybe.map .isPoorGrowth
                |> Maybe.withDefault False

        lastDayAndBirthday measure before after =
            ( isPoorGrowthOn measure before after (atAge 24 -1)
            , isPoorGrowthOn measure before after (atAge 24 0)
            )
    in
    describe "Poor growth applies to a child under 24 completed months at the later measurement"
        [ test "weight loss" <|
            \_ ->
                lastDayAndBirthday GrowthWeight 11 10.8
                    |> Expect.equal ( True, False )
        , test "length gain below the minimum" <|
            \_ ->
                lastDayAndBirthday GrowthLength 80 80.5
                    |> Expect.equal ( True, False )
        ]


{-| A measurement marked as not taken never gets into the history, so it shows
here as a visit that is missing from it.
-}
nothingCalculatedTest : Test
nothingCalculatedTest =
    let
        current =
            ( atAge 6 0, 7 )

        since history =
            resolveGainSincePrevious GrowthWeight girl history current

        daysAndGrams =
            Maybe.map (\gain -> ( gain.days, round gain.actual ))
    in
    describe "No gain is calculated for the first measurement"
        [ test "no gain when the history is empty, and a gain as soon as there is an earlier weight" <|
            \_ ->
                ( since [], daysAndGrams (since [ ( atAge 6 -40, 6.5 ) ]) )
                    |> Expect.equal ( Nothing, Just ( 40, 500 ) )
        , test "no gain when the history only holds the current measurement and later ones" <|
            \_ ->
                [ current, ( atAge 6 0, 6.8 ), ( atAge 7 0, 7.5 ) ]
                    |> since
                    |> Expect.equal Nothing
        , test "the previous measurement is the latest earlier one, whatever the order of the history" <|
            \_ ->
                let
                    history =
                        [ ( atAge 6 -100, 5.8 )
                        , ( atAge 6 -40, 6.5 )
                        , current
                        , ( atAge 6 -70, 6.2 )
                        , ( atAge 7 0, 7.5 )
                        ]
                in
                [ history, List.reverse history, List.sortBy Tuple.second history ]
                    |> List.map (since >> daysAndGrams)
                    |> Expect.equal (List.repeat 3 (Just ( 40, 500 )))
        , test "a visit where the measurement was not taken is skipped, and the one before it is used" <|
            \_ ->
                -- Nothing was recorded 40 days ago, only 70 and 100 days ago.
                [ ( atAge 6 -100, 5.8 ), ( atAge 6 -70, 6.2 ) ]
                    |> since
                    |> daysAndGrams
                    |> Expect.equal (Just ( 70, 800 ))
        , test "Poor growth is given against the previous measurement, not an older one" <|
            \_ ->
                [ ( atAge 6 -100, 5.8 ), ( atAge 6 -40, 7.1 ) ]
                    |> since
                    |> expectPoorGrowth True
        , test "length history gives a length gain in cm" <|
            \_ ->
                resolveGainSincePrevious GrowthLength girl [ ( atAge 6 -61, 62 ) ] ( atAge 6 0, 65 )
                    |> daysAndGrams
                    |> Expect.equal (Just ( 61, 3 ))
        ]



-- ATTAINED SIZE


attainedFlagsTest : Test
attainedFlagsTest =
    let
        flagsOf label muac zScores expected =
            test label <|
                \_ ->
                    classifyAttainedGrowth muac zScores
                        |> expectFlags expected

        weightForAge zScore =
            { noZScores | weightForAge = Just zScore }

        lengthForAge zScore =
            { noZScores | lengthForAge = Just zScore }

        weightForLength zScore =
            { noZScores | weightForLength = Just zScore }
    in
    describe "Each attained-size cut-off gives its flag on its own, at the right level"
        [ flagsOf "WAZ of exactly -2.00 gives none" Nothing (weightForAge -2) []
        , flagsOf "WAZ just below -2 gives moderate Underweight" Nothing (weightForAge -2.01) [ FlagUnderweight FlagModerate ]
        , flagsOf "WAZ of exactly -3.00 gives moderate Underweight" Nothing (weightForAge -3) [ FlagUnderweight FlagModerate ]
        , flagsOf "WAZ just below -3 gives severe Underweight" Nothing (weightForAge -3.01) [ FlagUnderweight FlagSevere ]
        , flagsOf "LAZ of exactly -2.00 gives none" Nothing (lengthForAge -2) []
        , flagsOf "LAZ just below -2 gives moderate Stunting" Nothing (lengthForAge -2.01) [ FlagStunting FlagModerate ]
        , flagsOf "LAZ of exactly -3.00 gives moderate Stunting" Nothing (lengthForAge -3) [ FlagStunting FlagModerate ]
        , flagsOf "LAZ just below -3 gives severe Stunting" Nothing (lengthForAge -3.01) [ FlagStunting FlagSevere ]
        , flagsOf "WLZ of exactly -2.00 gives none" Nothing (weightForLength -2) []
        , flagsOf "WLZ just below -2 gives moderate Wasting" Nothing (weightForLength -2.01) [ FlagWasting FlagModerate ]
        , flagsOf "WLZ of exactly -3.00 gives moderate Wasting" Nothing (weightForLength -3) [ FlagWasting FlagModerate ]
        , flagsOf "WLZ just below -3 gives severe Wasting" Nothing (weightForLength -3.01) [ FlagWasting FlagSevere ]
        , flagsOf "MUAC 12.5 gives none" (Just 12.5) noZScores []
        , flagsOf "MUAC 12.4 gives moderate Wasting" (Just 12.4) noZScores [ FlagWasting FlagModerate ]
        , flagsOf "MUAC 11.5 gives moderate Wasting" (Just 11.5) noZScores [ FlagWasting FlagModerate ]
        , flagsOf "MUAC 11.4 gives severe Wasting" (Just 11.4) noZScores [ FlagWasting FlagSevere ]
        , flagsOf "high z-scores give none"
            (Just 18)
            { noZScores | lengthForAge = Just 4, weightForAge = Just 4, weightForLength = Just 4 }
            []
        , flagsOf "a severe MUAC with a moderate WLZ gives Wasting once, as severe"
            (Just 11)
            (weightForLength -2.5)
            [ FlagWasting FlagSevere ]
        , flagsOf "a moderate MUAC with a severe WLZ gives Wasting once, as severe"
            (Just 12)
            (weightForLength -3.5)
            [ FlagWasting FlagSevere ]
        , flagsOf "a normal MUAC does not remove the Wasting of a low WLZ"
            (Just 14)
            (weightForLength -2.5)
            [ FlagWasting FlagModerate ]
        , flagsOf "a child can have all three flags, each at its own level"
            Nothing
            { noZScores | lengthForAge = Just -2.5, weightForAge = Just -3.5, weightForLength = Just -2.5 }
            [ FlagStunting FlagModerate, FlagUnderweight FlagSevere, FlagWasting FlagModerate ]
        , test "nothing is flagged when nothing was measured" <|
            \_ ->
                classifyAttainedGrowth Nothing noZScores
                    |> Expect.equal nothingFlagged
        ]


firstVisitTest : Test
firstVisitTest =
    describe "A 9-month-old at a first Standard Pediatric Visit, with no previous weight"
        [ test "a WAZ of -2.5 is flagged Underweight" <|
            \_ ->
                -- 7.5 kg gives a z-score of -2.5 in this table.
                resolveAttainedGrowth linearWeightForAgeZScores girl (atAge 9 0) { noMeasurements | weight = Just 7.5 }
                    |> expectFlags [ FlagUnderweight FlagModerate ]
        , test "a WAZ of -1.5 is not flagged" <|
            \_ ->
                resolveAttainedGrowth linearWeightForAgeZScores girl (atAge 9 0) { noMeasurements | weight = Just 8.5 }
                    |> Expect.equal nothingFlagged
        , test "a weight that was not taken is not flagged" <|
            \_ ->
                resolveAttainedGrowth linearWeightForAgeZScores girl (atAge 9 0) noMeasurements
                    |> Expect.equal nothingFlagged
        , test "nothing is flagged while the WHO tables are not loaded" <|
            \_ ->
                resolveAttainedGrowth ZScore.Model.emptyModel girl (atAge 9 0) { noMeasurements | weight = Just 7.5 }
                    |> Expect.equal nothingFlagged
        ]


{-| Every measurement is out of range, so each rule that applies shows.
Weight 7.5 kg: WAZ -2.5. Length 75 cm: LAZ -2.5. Weight for length: -1.67.
Head circumference 49 cm: 2.25. MUAC 11 cm: severe, z-score below -3.
-}
attainedAgeLimitsTest : Test
attainedAgeLimitsTest =
    let
        growthOn date =
            resolveAttainedGrowth linearZScores
                girl
                date
                { headCircumference = Just 49
                , length = Just 75
                , muac = Just 11
                , weight = Just 7.5
                }

        expectAllRules growth =
            Expect.all
                [ expectFlags [ FlagStunting FlagModerate, FlagUnderweight FlagModerate, FlagWasting FlagSevere ]
                , .headCircumference >> Expect.equal (Just HeadCircumferenceHigh)
                , .isMuacForAgeLow >> Expect.equal True
                ]
                growth
    in
    describe "Attained size is assessed under 24 months, and MUAC from 6 months"
        [ test "one day before 6 months, MUAC gives nothing and the other rules apply" <|
            \_ ->
                growthOn (atAge 6 -1)
                    |> Expect.all
                        [ expectFlags [ FlagStunting FlagModerate, FlagUnderweight FlagModerate ]
                        , .headCircumference >> Expect.equal (Just HeadCircumferenceHigh)
                        , .isMuacForAgeLow >> Expect.equal False
                        ]
        , test "at exactly 6 months, MUAC gives Wasting and a low MUAC for age" <|
            \_ ->
                growthOn (atAge 6 0) |> expectAllRules
        , test "one day before 24 months, every rule applies" <|
            \_ ->
                growthOn (atAge 24 -1) |> expectAllRules
        , test "at exactly 24 months, nothing is flagged" <|
            \_ ->
                growthOn (atAge 24 0)
                    |> Expect.equal nothingFlagged
        ]


attainedZScoresTest : Test
attainedZScoresTest =
    let
        zScoresOf =
            resolveAttainedZScores linearZScores girl (atAge 9 0)

        allTaken =
            { headCircumference = Just 49
            , length = Just 75
            , muac = Just 13.6
            , weight = Just 7.5
            }
    in
    describe "Each measurement gets its own z-score"
        [ test "all five z-scores when everything was measured" <|
            \_ ->
                zScoresOf allTaken
                    |> Expect.all
                        [ .headCircumferenceForAge >> expectZScore 2.25
                        , .lengthForAge >> expectZScore -2.5
                        , .muacForAge >> expectZScore -1.5
                        , .weightForAge >> expectZScore -2.5
                        , .weightForLength >> expectZScore -1.667
                        ]
        , test "a length that was not taken leaves out length for age and weight for length only" <|
            \_ ->
                zScoresOf { allTaken | length = Nothing }
                    |> Expect.all
                        [ .lengthForAge >> Expect.equal Nothing
                        , .weightForLength >> Expect.equal Nothing
                        , .weightForAge >> expectZScore -2.5
                        , .headCircumferenceForAge >> expectZScore 2.25
                        ]
        , test "a weight that was not taken leaves out weight for age and weight for length only" <|
            \_ ->
                zScoresOf { allTaken | weight = Nothing }
                    |> Expect.all
                        [ .weightForAge >> Expect.equal Nothing
                        , .weightForLength >> Expect.equal Nothing
                        , .lengthForAge >> expectZScore -2.5
                        , .muacForAge >> expectZScore -1.5
                        ]
        , test "no z-scores when nothing was measured" <|
            \_ ->
                zScoresOf noMeasurements
                    |> Expect.equal noZScores
        ]


headCircumferenceAndMuacForAgeTest : Test
headCircumferenceAndMuacForAgeTest =
    let
        headCircumference zScore expected =
            test ("a head circumference z-score of " ++ String.fromFloat zScore) <|
                \_ ->
                    classifyAttainedGrowth Nothing { noZScores | headCircumferenceForAge = Just zScore }
                        |> Expect.equal { nothingFlagged | headCircumference = expected }

        muacForAge zScore expected =
            test ("a MUAC-for-age z-score of " ++ String.fromFloat zScore) <|
                \_ ->
                    -- A MUAC of 13 cm gives no Wasting by itself.
                    classifyAttainedGrowth (Just 13) { noZScores | muacForAge = Just zScore }
                        |> Expect.equal { nothingFlagged | isMuacForAgeLow = expected }
    in
    describe "Head circumference and MUAC-for-age results are given at their cut-offs"
        [ headCircumference -2.01 (Just HeadCircumferenceLow)
        , headCircumference -2 Nothing
        , headCircumference 0 Nothing
        , headCircumference 2 Nothing
        , headCircumference 2.01 (Just HeadCircumferenceHigh)
        , headCircumference -3.5 (Just HeadCircumferenceLow)
        , headCircumference 3.5 (Just HeadCircumferenceHigh)
        , muacForAge -3.5 True
        , muacForAge -2.01 True
        , muacForAge -2 False
        , muacForAge 2.5 False
        ]


{-| WHO arm circumference for age at 274 days, with the circumferences WHO
prints for each standard deviation.
-}
muacForAgeZScoreTest : Test
muacForAgeZScoreTest =
    let
        zscoresWithMuac =
            let
                table entry =
                    [ ( Days 274, entry ) ]
                        |> AllDict.fromList (\(Days days) -> days)

                emptyModel =
                    ZScore.Model.emptyModel
            in
            { emptyModel
                | muacForAge =
                    RemoteData.Success
                        { male = table { l = 0.1925, m = Centimetres 14.5247, s = 0.07665 }
                        , female = table { l = -0.1733, m = Centimetres 14.0666, s = 0.08342 }
                        }
            }

        whoValue gender label cm zScore =
            test (label ++ ", " ++ String.fromFloat cm ++ " cm is " ++ String.fromFloat zScore) <|
                \_ ->
                    zScoreMuacForAge zscoresWithMuac (Days 274) gender (Centimetres cm)
                        |> expectZScore zScore
    in
    describe "The MUAC-for-age z-score matches the WHO table"
        [ whoValue Female "girl" 11.01 -3
        , whoValue Female "girl" 11.933 -2
        , whoValue Female "girl" 14.067 0
        , whoValue Female "girl" 16.662 2
        , whoValue Male "boy" 11.481 -3
        , whoValue Male "boy" 12.432 -2
        , whoValue Male "boy" 14.525 0
        , whoValue Male "boy" 16.894 2
        , -- Beyond 3 SD, WHO keeps the distance between 2 and 3 SD.
          whoValue Female "girl" 10.087 -4
        , whoValue Female "girl" 19.674 4
        , whoValue Male "boy" 10.53 -4
        , whoValue Male "boy" 19.486 4
        , test "no z-score for an age the table does not have" <|
            \_ ->
                zScoreMuacForAge zscoresWithMuac (Days 60) Female (Centimetres 12)
                    |> Expect.equal Nothing
        , test "no z-score while the table is not loaded" <|
            \_ ->
                zScoreMuacForAge ZScore.Model.emptyModel (Days 274) Female (Centimetres 12)
                    |> Expect.equal Nothing
        ]


zScoreLabelTest : Test
zScoreLabelTest =
    let
        labelOf zScore expected =
            test ("a z-score of " ++ String.fromFloat zScore) <|
                \_ ->
                    zScoreLabel zScore
                        |> Expect.equal expected
    in
    describe "Each attained z-score is labelled low, very low, high or very high"
        [ labelOf -3.01 (Just ZScoreVeryLow)
        , labelOf -3 (Just ZScoreLow)
        , labelOf -2.01 (Just ZScoreLow)
        , labelOf -2 Nothing
        , labelOf 0 Nothing
        , labelOf 2 Nothing
        , labelOf 2.01 (Just ZScoreHigh)
        , labelOf 3 (Just ZScoreHigh)
        , labelOf 3.01 (Just ZScoreVeryHigh)
        ]


{-| Month-end birth dates, the order of the weights, and decimals at a limit.
-}
datesAndRoundingTest : Test
datesAndRoundingTest =
    let
        -- Reaches 6 months on 28 February, as February has no 31st.
        bornOnThe31st =
            { girl | birthDate = Date.fromCalendarDate 2024 Time.Aug 31 }

        flagsOnFebruary day =
            resolveAttainedGrowth ZScore.Model.emptyModel
                bornOnThe31st
                (Date.fromCalendarDate 2025 Time.Feb day)
                { noMeasurements | muac = Just 11 }
                |> .flags
    in
    describe "Dates and rounding"
        [ describe "A child born on 31 August reaches 6 months on 28 February"
            [ test "MUAC does not count on 27 February" <|
                \_ ->
                    flagsOnFebruary 27
                        |> Expect.equal []
            , test "MUAC counts on 28 February" <|
                \_ ->
                    flagsOnFebruary 28
                        |> Expect.equal [ FlagWasting FlagSevere ]
            , test "a gain from 28 February uses the row of 6 months" <|
                \_ ->
                    gainOver GrowthWeight bornOnThe31st (Date.fromCalendarDate 2025 Time.Feb 28) 61 7 7.5
                        |> Maybe.andThen .expectedGain
                        |> expectExpectedGain { expected = 651, minimum = 148 }
            ]
        , describe "The second weight has to be from a later day"
            [ test "two weights of the same day give no gain" <|
                \_ ->
                    resolveGain GrowthWeight girl ( atAge 3 0, 6 ) ( atAge 3 0, 6.5 )
                        |> Expect.equal Nothing
            , test "weights in the reversed order give no gain" <|
                \_ ->
                    resolveGain GrowthWeight girl ( atAge 4 0, 6.5 ) ( atAge 3 0, 6 )
                        |> Expect.equal Nothing
            ]
        , describe "A z-score is compared as it is shown, with two decimals"
            [ test "-2.004 is shown as -2.00, and gets no label and no flag" <|
                \_ ->
                    ( viewZScore -2.004
                    , zScoreLabel -2.004
                    , classifyAttainedGrowth Nothing { noZScores | weightForAge = Just -2.004 }
                    )
                        |> Expect.equal ( "-2.00", Nothing, nothingFlagged )
            , test "-2.006 is shown as -2.01, and gets a label and a flag" <|
                \_ ->
                    ( viewZScore -2.006
                    , zScoreLabel -2.006
                    , classifyAttainedGrowth Nothing { noZScores | weightForAge = Just -2.006 }
                    )
                        |> Expect.equal
                            ( "-2.01"
                            , Just ZScoreLow
                            , { nothingFlagged | flags = [ FlagUnderweight FlagModerate ] }
                            )
            ]
        , describe "A minimum gain that is not a whole number"
            [ -- 31 days of the 2-month table at 3 months: 528 * 31 / 61 = 268.33.
              test "268 g is below a minimum of 268.33 g" <|
                \_ ->
                    gainOver GrowthWeight girl (atAge 3 0) 31 6 6.268
                        |> expectPoorGrowth True
            , -- 69 days of the 3-month table at 14 months: 1.6 * 69 / 92 = 1.2.
              -- As decimals in a computer, 71.6 - 70.4 is a little less than 1.2.
              test "1.2 cm is not below a minimum of 1.2 cm" <|
                \_ ->
                    gainOver GrowthLength girl (atAge 14 0) 69 70.4 71.6
                        |> expectPoorGrowth False
            ]
        ]


gainFromTwoYearsTest : Test
gainFromTwoYearsTest =
    let
        onlyActual days actual =
            Just { days = days, actual = actual, expectedGain = Nothing, isPoorGrowth = False }
    in
    describe "From 24 completed months the gain is given, without an expected gain or Poor growth"
        [ test "weight loss up to the day of 24 months" <|
            \_ ->
                resolveGain GrowthWeight girl ( atAge 24 -60, 11 ) ( atAge 24 0, 10.5 )
                    |> Expect.equal (onlyActual 60 -500)
        , test "weight loss after 24 months" <|
            \_ ->
                resolveGain GrowthWeight girl ( atAge 25 0, 11 ) ( atAge 25 40, 10.8 )
                    |> Expect.equal (onlyActual 40 -200)
        , test "no length gain up to the day of 24 months" <|
            \_ ->
                resolveGain GrowthLength girl ( atAge 24 -70, 84 ) ( atAge 24 0, 84 )
                    |> Expect.equal (onlyActual 70 0)
        , test "length gain after 24 months" <|
            \_ ->
                resolveGain GrowthLength girl ( atAge 25 0, 85 ) ( atAge 25 100, 86.5 )
                    |> Expect.equal (onlyActual 100 1.5)
        , test "the day before 24 months still has an expected gain and Poor growth" <|
            \_ ->
                resolveGain GrowthWeight girl ( atAge 24 -61, 11 ) ( atAge 24 -1, 10.5 )
                    |> Maybe.map (\gain -> ( gain.actual, gain.expectedGain /= Nothing, gain.isPoorGrowth ))
                    |> Expect.equal (Just ( -500, True, True ))
        , test "two weights of the same day give no gain" <|
            \_ ->
                resolveGain GrowthWeight girl ( atAge 25 0, 11 ) ( atAge 25 0, 11.5 )
                    |> Expect.equal Nothing
        ]


weightForLengthOrHeightTest : Test
weightForLengthOrHeightTest =
    let
        -- At 75 cm the height table's median is 10 kg, and the length table's 9 kg.
        weightForHeightTable =
            [ ( Height 75, { l = 1, m = Kilograms 10, s = 0.1 } ) ]
                |> AllDict.fromList (\(Height cm) -> round (cm * 10))

        zscores =
            { linearZScores
                | weightForHeight = RemoteData.Success { male = weightForHeightTable, female = weightForHeightTable }
            }

        zScoreAtDays days =
            resolveAttainedZScores zscores girl (atAge 0 days) { noMeasurements | length = Just 75, weight = Just 7.5 }
                |> .weightForLength
    in
    describe "Weight is compared by length up to 730 days of age, and by height from 731 days"
        [ test "by length at 730 days" <|
            \_ ->
                zScoreAtDays 730
                    |> expectZScore -1.667
        , test "by height at 731 days" <|
            \_ ->
                zScoreAtDays 731
                    |> expectZScore -2.5
        ]
