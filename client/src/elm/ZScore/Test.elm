module ZScore.Test exposing (all, testModel)

import Backend.Measurement.Model exposing (Gender(..))
import Backend.Person.Utils exposing (graduatingAgeInMonth)
import Date
import Expect exposing (Expectation, FloatingPointTolerance(..))
import Gizra.NominalDate exposing (diffMonths)
import Http
import Json.Decode exposing (Decoder, decodeString)
import RemoteData exposing (RemoteData(..), WebData)
import Round
import Test exposing (Test, describe, test)
import Time exposing (Month(..))
import Utils.AllDict exposing (AllDict)
import ZScore.Decoder exposing (decodeForAge, decodeForCentimetres)
import ZScore.Fixture.Bfawho2007
import ZScore.Fixture.Bmianthro
import ZScore.Fixture.Hfawho2007
import ZScore.Fixture.Lenanthro
import ZScore.Fixture.Weianthro
import ZScore.Fixture.Wfawho2007
import ZScore.Fixture.Wfhanthro
import ZScore.Fixture.Wflanthro
import ZScore.Model exposing (BMI(..), ByDaysAndMonths, Centimetres(..), Days(..), Height(..), Kilograms(..), Length(..), MaleAndFemale, Model, Months(..), Msg(..), ZScore, ZScoreEntry, emptyModel)
import ZScore.Update exposing (update)
import ZScore.Utils exposing (zScoreBmiForAge, zScoreLengthHeightForAge, zScoreWeightForAge, zScoreWeightForHeight, zScoreWeightForLength)
import ZScore.View exposing (PlotConfig, fromFiveYears, headCircumferenceForAge0To2Config, heightForAgeConfig, heightForAgeConfig5To19, plotChildDataPoints, plotPoints, weightForAge5To10Config, weightForAgeConfig, weightForHeight0To5Config, weightForHeightConfig, xAxisLines, yAxisLines)


type alias MonthsAndDays a =
    { days : a
    , months : a
    }


{-| Record type for test data, replacing the 5-element tuple.
-}
type alias ZScoreTestCase =
    { func : String
    , scale : Float
    , gender : Gender
    , measurement : Float
    , expected : Maybe Float
    }


testModel : Model
testModel =
    { bmiForAge =
        fetchForAge BMI
            { days = ZScore.Fixture.Bmianthro.json
            , months = ZScore.Fixture.Bfawho2007.json
            }
    , lengthHeightForAge =
        fetchForAge Centimetres
            { days = ZScore.Fixture.Lenanthro.json
            , months = ZScore.Fixture.Hfawho2007.json
            }
    , weightForAge =
        fetchForAge Kilograms
            { days = ZScore.Fixture.Weianthro.json
            , months = ZScore.Fixture.Wfawho2007.json
            }
    , weightForHeight = fetchForHeight ZScore.Fixture.Wfhanthro.json
    , weightForLength = fetchForLength ZScore.Fixture.Wflanthro.json
    , headCircumferenceForAge = NotAsked
    , muacForAge = NotAsked
    }


fetchForAge : (Float -> a) -> MonthsAndDays String -> WebData (MaleAndFemale (ByDaysAndMonths a))
fetchForAge wrapper tables =
    RemoteData.map2
        (\days months ->
            { male =
                { byDay = days.male
                , byMonth = months.male
                }
            , female =
                { byDay = days.female
                , byMonth = months.female
                }
            }
        )
        (decodeFixture (decodeForAge Days (\(Days x) -> x) wrapper) tables.days)
        (decodeFixture (decodeForAge Months (\(Months x) -> x) wrapper) tables.months)


fetchForHeight : String -> WebData (MaleAndFemale (AllDict Height (ZScoreEntry Kilograms) Int))
fetchForHeight table =
    decodeFixture (decodeForCentimetres "height" Height (\(Height x) -> x)) table


fetchForLength : String -> WebData (MaleAndFemale (AllDict Length (ZScoreEntry Kilograms) Int))
fetchForLength table =
    decodeFixture (decodeForCentimetres "length" Length (\(Length x) -> x)) table


decodeFixture : Decoder a -> String -> WebData a
decodeFixture decoder input =
    -- The `mapError` isn't really a `BadUrl`, but that's the simplest way to
    -- make this work
    decodeString decoder input
        |> RemoteData.fromResult
        |> RemoteData.mapError (Json.Decode.errorToString >> Http.BadUrl)


{-| This is copied with formatting changes from the server tests, so we can
test both the client and server with essentially the same cases. You
wouldn't do it this way if this was a purely Elm test.

We subdivide because otherwise our list is too long for a literal Elm list.

-}
originalTestData : List ZScoreTestCase
originalTestData =
    [ { func = "lfa", scale = 0, gender = Male, measurement = 40.1, expected = Just -5.17 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 44.1, expected = Just -3.06 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 46.0, expected = Just -2.05 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 47.9, expected = Just -1.05 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 49.5, expected = Just -0.2 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 51.6, expected = Just 0.91 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 53.6, expected = Just 1.96 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 54.0, expected = Just 2.17 }
    , { func = "lfa", scale = 0, gender = Male, measurement = 56.0, expected = Just 3.23 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 44, expected = Just -13.82 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 69, expected = Just -3.82 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 72, expected = Just -2.62 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 74, expected = Just -1.82 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 77, expected = Just -0.62 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 80, expected = Just 0.58 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 82, expected = Just 1.38 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 84, expected = Just 2.18 }
    , { func = "lfa", scale = 440, gender = Male, measurement = 87, expected = Just 3.38 }
    , { func = "lfa", scale = 30000, gender = Male, measurement = 234, expected = Nothing }
    , { func = "lfa", scale = 0, gender = Female, measurement = 40, expected = Just -4.91 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 42, expected = Just -3.84 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 44, expected = Just -2.76 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 46, expected = Just -1.69 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 48, expected = Just -0.61 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 50, expected = Just 0.46 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 52, expected = Just 1.53 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 54, expected = Just 2.6 }
    , { func = "lfa", scale = 0, gender = Female, measurement = 56, expected = Just 3.68 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 65, expected = Just -4.39 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 67, expected = Just -3.65 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 69, expected = Just -2.92 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 72, expected = Just -1.81 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 75, expected = Just -0.7 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 78, expected = Just 0.41 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 80, expected = Just 1.14 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 83, expected = Just 2.25 }
    , { func = "lfa", scale = 440, gender = Female, measurement = 86, expected = Just 3.36 }
    , { func = "lfa", scale = 30000, gender = Female, measurement = 234, expected = Nothing }
    , { func = "wfa", scale = 0, gender = Male, measurement = 1.5, expected = Just -4.53 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 2.0, expected = Just -3.21 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 2.4, expected = Just -2.15 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 2.8, expected = Just -1.18 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 3.3, expected = Just -0.1 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 3.8, expected = Just 0.89 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 4.4, expected = Just 1.97 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 5.0, expected = Just 2.95 }
    , { func = "wfa", scale = 0, gender = Male, measurement = 5.6, expected = Just 3.93 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 6, expected = Just -4.52 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 7, expected = Just -3.36 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 8, expected = Just -2.19 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 9, expected = Just -1.13 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 10, expected = Just -0.17 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 11, expected = Just 0.69 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 12, expected = Just 1.49 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 14, expected = Just 2.91 }
    , { func = "wfa", scale = 440, gender = Male, measurement = 15, expected = Just 3.59 }
    , { func = "wfa", scale = 30000, gender = Male, measurement = 234, expected = Nothing }
    , { func = "wfa", scale = 0, gender = Female, measurement = 1.6, expected = Just -4.2 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 2.0, expected = Just -3.09 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 2.3, expected = Just -2.25 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 2.7, expected = Just -1.23 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 3.2, expected = Just -0.07 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 3.7, expected = Just 0.98 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 4.2, expected = Just 1.94 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 4.7, expected = Just 2.84 }
    , { func = "wfa", scale = 0, gender = Female, measurement = 5.3, expected = Just 3.9 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 5, expected = Just -5.05 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 6, expected = Just -3.81 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 7, expected = Just -2.56 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 8, expected = Just -1.41 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 9, expected = Just -0.43 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 10, expected = Just 0.43 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 12, expected = Just 1.86 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 13, expected = Just 2.47 }
    , { func = "wfa", scale = 440, gender = Female, measurement = 14, expected = Just 3.03 }
    , { func = "wfa", scale = 30000, gender = Female, measurement = 234, expected = Nothing }
    , { func = "wfl", scale = 45, gender = Male, measurement = 1.7, expected = Just -4.06 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 1.8, expected = Just -3.46 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 2.0, expected = Just -2.25 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 2.2, expected = Just -1.15 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 2.4, expected = Just -0.18 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 2.6, expected = Just 0.68 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 2.9, expected = Just 1.82 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 3.2, expected = Just 2.81 }
    , { func = "wfl", scale = 45, gender = Male, measurement = 3.5, expected = Just 3.77 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 10.77, expected = Just -4.01 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 11.69, expected = Just -3.01 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 12.62, expected = Just -2.0 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 13.64, expected = Just -1.01 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 14.78, expected = Just -0.01 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 16.06, expected = Just 1.0 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 17.48, expected = Just 1.99 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 19.09, expected = Just 3.0 }
    , { func = "wfl", scale = 98.6, gender = Male, measurement = 20.6, expected = Just 3.94 }
    , { func = "wfl", scale = 30000, gender = Male, measurement = 234, expected = Nothing }
    , { func = "wfl", scale = 45, gender = Female, measurement = 1.7, expected = Just -4.22 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 1.9, expected = Just -3.01 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 2.0, expected = Just -2.39 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 2.2, expected = Just -1.27 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 2.4, expected = Just -0.27 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 2.6, expected = Just 0.6 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 2.9, expected = Just 1.76 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 3.2, expected = Just 2.77 }
    , { func = "wfl", scale = 45, gender = Female, measurement = 3.5, expected = Just 3.73 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 10.33, expected = Just -4.0 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 11.31, expected = Just -3.01 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 12.29, expected = Just -2.01 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 13.4, expected = Just -1.0 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 14.64, expected = Just 0.0 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 16.04, expected = Just 0.99 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 17.66, expected = Just 2.0 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 19.49, expected = Just 3.0 }
    , { func = "wfl", scale = 98.6, gender = Female, measurement = 21.33, expected = Just 4.0 }
    , { func = "wfl", scale = 30000, gender = Female, measurement = 234, expected = Nothing }
    ]



-- The rest are derived from some sample data run through the WHO
-- calculator. We have to split them up in order to avoid a problem
-- with long static lists in Elm.


wfaTestData : List ZScoreTestCase
wfaTestData =
    [ { func = "wfa", scale = 471, gender = Female, measurement = 10, expected = Just 0.25 }
    , { func = "wfa", scale = 25, gender = Male, measurement = 8, expected = Just 5.35 }
    , { func = "wfa", scale = 603, gender = Female, measurement = 12, expected = Just 0.98 }
    , { func = "wfa", scale = 606, gender = Female, measurement = 12, expected = Just 0.97 }
    , { func = "wfa", scale = 28, gender = Male, measurement = 9, expected = Just 6.4 }
    , { func = "wfa", scale = 606, gender = Female, measurement = 10, expected = Just -0.5 }
    , { func = "wfa", scale = 474, gender = Female, measurement = 11, expected = Just 0.99 }
    , { func = "wfa", scale = 28, gender = Male, measurement = 8, expected = Just 5.08 }
    , { func = "wfa", scale = 475, gender = Female, measurement = 12, expected = Just 1.66 }
    , { func = "wfa", scale = 675, gender = Female, measurement = 9.6, expected = Just -1.2 }
    , { func = "wfa", scale = 555, gender = Male, measurement = 10, expected = Just -0.84 }
    , { func = "wfa", scale = 775, gender = Male, measurement = 6.9, expected = Just -4.8 }
    , { func = "wfa", scale = 138, gender = Female, measurement = 7.5, expected = Just 0.93 }
    , { func = "wfa", scale = 348, gender = Male, measurement = 7.8, expected = Just -1.81 }
    , { func = "wfa", scale = 462, gender = Female, measurement = 9, expected = Just -0.56 }
    , { func = "wfa", scale = 409, gender = Male, measurement = 11.5, expected = Just 1.31 }
    , { func = "wfa", scale = 412, gender = Female, measurement = 8.2, expected = Just -1.03 }
    , { func = "wfa", scale = 442, gender = Male, measurement = 7.9, expected = Just -2.32 }
    , { func = "wfa", scale = 383, gender = Male, measurement = 7, expected = Just -3.03 }
    , { func = "wfa", scale = 638, gender = Male, measurement = 10.7, expected = Just -0.67 }
    , { func = "wfa", scale = 351, gender = Male, measurement = 8.1, expected = Just -1.49 }
    , { func = "wfa", scale = 654, gender = Female, measurement = 8.8, expected = Just -1.83 }
    , { func = "wfa", scale = 515, gender = Female, measurement = 9.1, expected = Just -0.78 }
    , { func = "wfa", scale = 644, gender = Female, measurement = 10.5, expected = Just -0.29 }
    , { func = "wfa", scale = 485, gender = Female, measurement = 8.4, expected = Just -1.28 }
    , { func = "wfa", scale = 422, gender = Female, measurement = 8.1, expected = Just -1.19 }
    , { func = "wfa", scale = 334, gender = Male, measurement = 8.7, expected = Just -0.71 }
    , { func = "wfa", scale = 657, gender = Female, measurement = 11, expected = Just 0.02 }
    , { func = "wfa", scale = 525, gender = Female, measurement = 12.5, expected = Just 1.7 }
    , { func = "wfa", scale = 79, gender = Male, measurement = 8, expected = Just 2.36 }
    , { func = "wfa", scale = 80, gender = Male, measurement = 9, expected = Just 3.4 }
    , { func = "wfa", scale = 619, gender = Male, measurement = 10.1, expected = Just -1.09 }
    , { func = "wfa", scale = 656, gender = Male, measurement = 11.4, expected = Just -0.2 }
    , { func = "wfa", scale = 790, gender = Female, measurement = 9.5, expected = Just -1.86 }
    , { func = "wfa", scale = 790, gender = Male, measurement = 6.8, expected = Just -4.93 }
    , { func = "wfa", scale = 153, gender = Female, measurement = 7.3, expected = Just 0.45 }
    , { func = "wfa", scale = 363, gender = Male, measurement = 7.5, expected = Just -2.27 }
    , { func = "wfa", scale = 398, gender = Male, measurement = 7.1, expected = Just -3 }
    , { func = "wfa", scale = 653, gender = Male, measurement = 10.8, expected = Just -0.66 }
    , { func = "wfa", scale = 366, gender = Male, measurement = 8, expected = Just -1.71 }
    , { func = "wfa", scale = 659, gender = Female, measurement = 11, expected = Just 0.01 }
    , { func = "wfa", scale = 500, gender = Female, measurement = 8.5, expected = Just -1.27 }
    , { func = "wfa", scale = 424, gender = Female, measurement = 8, expected = Just -1.31 }
    , { func = "wfa", scale = 349, gender = Male, measurement = 6.3, expected = Just -3.67 }
    , { func = "wfa", scale = 339, gender = Male, measurement = 11, expected = Just 1.4 }
    , { func = "wfa", scale = 382, gender = Male, measurement = 9, expected = Just -0.75 }
    , { func = "wfa", scale = 667, gender = Female, measurement = 12, expected = Just 0.67 }
    , { func = "wfa", scale = 1680, gender = Male, measurement = 14, expected = Just -1.73 }
    , { func = "wfa", scale = 1666, gender = Male, measurement = 15.8, expected = Just -0.77 }
    , { func = "wfa", scale = 1829, gender = Female, measurement = 15.3, expected = Just -1.22 }
    , { func = "wfa", scale = 1669, gender = Female, measurement = 16.5, expected = Just -0.33 }
    , { func = "wfa", scale = 1853, gender = Male, measurement = 16.4, expected = Just -0.89 }
    , { func = "wfa", scale = 1651, gender = Male, measurement = 15, expected = Just -1.13 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 18.2, expected = Just -0.16 }
    , { func = "wfa", scale = 1597, gender = Male, measurement = 16.5, expected = Just -0.27 }
    , { func = "wfa", scale = 1795, gender = Female, measurement = 18.4, expected = Just 0.13 }
    , { func = "wfa", scale = 1818, gender = Female, measurement = 19.3, expected = Just 0.4 }
    , { func = "wfa", scale = 1631, gender = Female, measurement = 14.9, expected = Just -0.98 }
    , { func = "wfa", scale = 1323, gender = Female, measurement = 13.1, expected = Just -1.15 }
    , { func = "wfa", scale = 1625, gender = Female, measurement = 15.3, expected = Just -0.77 }
    , { func = "wfa", scale = 1673, gender = Female, measurement = 14.4, expected = Just -1.32 }
    , { func = "wfa", scale = 1554, gender = Male, measurement = 16.1, expected = Just -0.36 }
    , { func = "wfa", scale = 1827, gender = Female, measurement = 15.4, expected = Just -1.17 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 22, expected = Just 1.11 }
    , { func = "wfa", scale = 1561, gender = Female, measurement = 17.6, expected = Just 0.38 }
    , { func = "wfa", scale = 1658, gender = Female, measurement = 15.6, expected = Just -0.71 }
    , { func = "wfa", scale = 1806, gender = Female, measurement = 22.1, expected = Just 1.3 }
    , { func = "wfa", scale = 1420, gender = Female, measurement = 17.4, expected = Just 0.68 }
    , { func = "wfa", scale = 1525, gender = Female, measurement = 17.8, expected = Just 0.55 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 17.9, expected = Just -0.27 }
    , { func = "wfa", scale = 1848, gender = Male, measurement = 18.8, expected = Just 0.14 }
    , { func = "wfa", scale = 1724, gender = Female, measurement = 16.9, expected = Just -0.29 }
    , { func = "wfa", scale = 1919, gender = Male, measurement = 16.2, expected = Just -1.19 }
    , { func = "wfa", scale = 1394, gender = Male, measurement = 13.1, expected = Just -1.59 }
    , { func = "wfa", scale = 1427, gender = Female, measurement = 11.7, expected = Just -2.33 }
    , { func = "wfa", scale = 1895, gender = Male, measurement = 19.5, expected = Just 0.31 }
    , { func = "wfa", scale = 1734, gender = Female, measurement = 16.6, expected = Just -0.44 }
    , { func = "wfa", scale = 1569, gender = Male, measurement = 18, expected = Just 0.47 }
    , { func = "wfa", scale = 1816, gender = Female, measurement = 17.6, expected = Just -0.21 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 16.3, expected = Just -0.95 }
    , { func = "wfa", scale = 916, gender = Male, measurement = 13.6, expected = Just 0.18 }
    , { func = "wfa", scale = 1456, gender = Male, measurement = 16.7, expected = Just 0.18 }
    , { func = "wfa", scale = 1814, gender = Male, measurement = 18.4, expected = Just 0.05 }
    , { func = "wfa", scale = 1554, gender = Female, measurement = 15.8, expected = Just -0.36 }
    , { func = "wfa", scale = 1123, gender = Male, measurement = 17.1, expected = Just 1.35 }
    , { func = "wfa", scale = 1230, gender = Female, measurement = 13.2, expected = Just -0.82 }
    , { func = "wfa", scale = 1738, gender = Male, measurement = 16.4, expected = Just -0.64 }
    , { func = "wfa", scale = 1607, gender = Male, measurement = 18.6, expected = Just 0.62 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 17.3, expected = Just -0.52 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 19.1, expected = Just 0.18 }
    , { func = "wfa", scale = 1620, gender = Male, measurement = 17.6, expected = Just 0.17 }
    , { func = "wfa", scale = 1711, gender = Female, measurement = 16.8, expected = Just -0.3 }
    , { func = "wfa", scale = 1535, gender = Male, measurement = 16.6, expected = Just -0.07 }
    , { func = "wfa", scale = 1801, gender = Male, measurement = 18.4, expected = Just 0.08 }
    , { func = "wfa", scale = 1818, gender = Male, measurement = 16, expected = Just -1 }
    , { func = "wfa", scale = 1905, gender = Female, measurement = 17.3, expected = Just -0.49 }
    , { func = "wfa", scale = 1785, gender = Male, measurement = 15.2, expected = Just -1.32 }
    , { func = "wfa", scale = 1919, gender = Male, measurement = 15.1, expected = Just -1.75 }
    , { func = "wfa", scale = 1919, gender = Female, measurement = 17, expected = Just -0.64 }
    , { func = "wfa", scale = 1633, gender = Male, measurement = 15.4, expected = Just -0.89 }
    , { func = "wfa", scale = 579, gender = Male, measurement = 10.2, expected = Just -0.8 }
    , { func = "wfa", scale = 297, gender = Male, measurement = 7.4, expected = Just -1.89 }
    , { func = "wfa", scale = 474, gender = Female, measurement = 8.6, expected = Just -1.02 }
    , { func = "wfa", scale = 387, gender = Male, measurement = 8.3, expected = Just -1.53 }
    , { func = "wfa", scale = 625, gender = Male, measurement = 9.4, expected = Just -1.76 }
    , { func = "wfa", scale = 325, gender = Female, measurement = 9.5, expected = Just 0.76 }
    , { func = "wfa", scale = 584, gender = Male, measurement = 10.1, expected = Just -0.91 }
    , { func = "wfa", scale = 396, gender = Female, measurement = 9.6, expected = Just 0.36 }
    , { func = "wfa", scale = 327, gender = Male, measurement = 7.8, expected = Just -1.66 }
    , { func = "wfa", scale = 753, gender = Male, measurement = 11.3, expected = Just -0.74 }
    , { func = "wfa", scale = 1403, gender = Female, measurement = 13.4, expected = Just -1.2 }
    , { func = "wfa", scale = 1403, gender = Male, measurement = 13.1, expected = Just -1.62 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 16.8, expected = Just -0.43 }
    , { func = "wfa", scale = 1462, gender = Female, measurement = 17, expected = Just 0.4 }
    , { func = "wfa", scale = 1403, gender = Female, measurement = 14.2, expected = Just -0.76 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 15.9, expected = Just -0.82 }
    , { func = "wfa", scale = 1403, gender = Male, measurement = 15.6, expected = Just -0.22 }
    , { func = "wfa", scale = 881, gender = Female, measurement = 15.1, expected = Just 1.46 }
    , { func = "wfa", scale = 461, gender = Female, measurement = 8.2, expected = Just -1.34 }
    , { func = "wfa", scale = 1768, gender = Male, measurement = 14.7, expected = Just -1.55 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 19.7, expected = Just 0.65 }
    , { func = "wfa", scale = 210, gender = Male, measurement = 6.2, expected = Just -2.6 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 13.2, expected = Just -2.18 }
    , { func = "wfa", scale = 173, gender = Female, measurement = 8.3, expected = Just 1.18 }
    , { func = "wfa", scale = 1403, gender = Female, measurement = 16.4, expected = Just 0.3 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 19.5, expected = Just 0.58 }
    , { func = "wfa", scale = 1619, gender = Male, measurement = 18.6, expected = Just 0.59 }
    , { func = "wfa", scale = 1554, gender = Female, measurement = 14.3, expected = Just -1.1 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 13.9, expected = Just -1.8 }
    , { func = "wfa", scale = 1768, gender = Male, measurement = 16.4, expected = Just -0.71 }
    , { func = "wfa", scale = 1403, gender = Female, measurement = 14.5, expected = Just -0.6 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 14.5, expected = Just -1.48 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 15.6, expected = Just -0.96 }
    , { func = "wfa", scale = 1768, gender = Female, measurement = 18.8, expected = Just 0.34 }
    , { func = "wfa", scale = 1849, gender = Male, measurement = 18.4, expected = Just -0.03 }
    , { func = "wfa", scale = 1919, gender = Male, measurement = 17.5, expected = Just -0.58 }
    , { func = "wfa", scale = 1051, gender = Male, measurement = 16, expected = Just 1.05 }
    , { func = "wfa", scale = 1860, gender = Female, measurement = 12.9, expected = Just -2.65 }
    , { func = "wfa", scale = 2285, gender = Male, measurement = 17.3, expected = Just -1.53 }
    , { func = "wfa", scale = 1295, gender = Male, measurement = 14.2, expected = Just -0.68 }
    , { func = "wfa", scale = 1628, gender = Male, measurement = 18.8, expected = Just 0.65 }
    , { func = "wfa", scale = 1662, gender = Female, measurement = 15.4, expected = Just -0.81 }
    , { func = "wfa", scale = 2061, gender = Female, measurement = 18.5, expected = Just -0.34 }
    , { func = "wfa", scale = 1842, gender = Female, measurement = 18.2, expected = Just -0.04 }
    , { func = "wfa", scale = 2176, gender = Female, measurement = 18.5, expected = Just -0.56 }
    , { func = "wfa", scale = 1653, gender = Female, measurement = 15.1, expected = Just -0.93 }
    , { func = "wfa", scale = 1743, gender = Male, measurement = 13.1, expected = Just -2.39 }
    , { func = "wfa", scale = 1847, gender = Female, measurement = 20, expected = Just 0.57 }
    , { func = "wfa", scale = 1893, gender = Female, measurement = 16.5, expected = Just -0.81 }
    , { func = "wfa", scale = 1916, gender = Male, measurement = 16.7, expected = Just -0.94 }
    , { func = "wfa", scale = 1742, gender = Female, measurement = 16.5, expected = Just -0.5 }
    , { func = "wfa", scale = 1874, gender = Male, measurement = 20.2, expected = Just 0.62 }
    , { func = "wfa", scale = 1495, gender = Male, measurement = 15.8, expected = Just -0.36 }
    , { func = "wfa", scale = 1829, gender = Male, measurement = 15.4, expected = Just -1.32 }
    , { func = "wfa", scale = 1767, gender = Female, measurement = 16.8, expected = Just -0.43 }
    , { func = "wfa", scale = 1572, gender = Male, measurement = 18.7, expected = Just 0.75 }
    , { func = "wfa", scale = 1809, gender = Male, measurement = 17.4, expected = Just -0.35 }
    , { func = "wfa", scale = 1178, gender = Male, measurement = 14.8, expected = Just 0 }
    , { func = "wfa", scale = 1848, gender = Female, measurement = 15.9, expected = Just -0.99 }
    , { func = "wfa", scale = 1909, gender = Female, measurement = 15.8, expected = Just -1.16 }
    , { func = "wfa", scale = 1698, gender = Female, measurement = 17.8, expected = Just 0.12 }
    , { func = "wfa", scale = 1648, gender = Female, measurement = 15.3, expected = Just -0.82 }
    , { func = "wfa", scale = 1762, gender = Male, measurement = 19, expected = Just 0.4 }
    , { func = "wfa", scale = 2185, gender = Male, measurement = 18.2, expected = Just -0.9 }
    , { func = "wfa", scale = 1755, gender = Male, measurement = 17.5, expected = Just -0.19 }
    , { func = "wfa", scale = 2022, gender = Female, measurement = 14.6, expected = Just -2.01 }
    , { func = "wfa", scale = 1871, gender = Male, measurement = 16.9, expected = Just -0.74 }
    , { func = "wfa", scale = 1852, gender = Male, measurement = 16.1, expected = Just -1.03 }
    , { func = "wfa", scale = 1768, gender = Male, measurement = 15.3, expected = Just -1.24 }
    , { func = "wfa", scale = 1866, gender = Male, measurement = 14.5, expected = Just -1.95 }
    , { func = "wfa", scale = 1919, gender = Male, measurement = 16.1, expected = Just -1.24 }
    , { func = "wfa", scale = 1963, gender = Male, measurement = 17.9, expected = Just -0.51 }
    , { func = "wfa", scale = 1729, gender = Male, measurement = 17.3, expected = Just -0.22 }
    , { func = "wfa", scale = 1652, gender = Male, measurement = 15.3, expected = Just -0.98 }
    , { func = "wfa", scale = 1936, gender = Female, measurement = 15.1, expected = Just -1.57 }
    , { func = "wfa", scale = 2197, gender = Male, measurement = 19.9, expected = Just -0.24 }
    , { func = "wfa", scale = 2261, gender = Female, measurement = 17.6, expected = Just -1.08 }
    , { func = "wfa", scale = 1592, gender = Female, measurement = 17.3, expected = Just 0.18 }
    , { func = "wfa", scale = 1946, gender = Female, measurement = 17, expected = Just -0.7 }
    , { func = "wfa", scale = 2181, gender = Female, measurement = 20.4, expected = Just 0.1 }
    , { func = "wfa", scale = 1875, gender = Male, measurement = 18.3, expected = Just -0.13 }
    , { func = "wfa", scale = 1513, gender = Female, measurement = 15.8, expected = Just -0.26 }
    , { func = "wfa", scale = 1681, gender = Female, measurement = 13.4, expected = Just -1.88 }
    , { func = "wfa", scale = 1893, gender = Male, measurement = 18, expected = Just -0.3 }
    , { func = "wfa", scale = 1764, gender = Female, measurement = 15.7, expected = Just -0.9 }
    , { func = "wfa", scale = 1599, gender = Male, measurement = 15.2, expected = Just -0.91 }
    , { func = "wfa", scale = 1916, gender = Female, measurement = 17.8, expected = Just -0.31 }
    , { func = "wfa", scale = 1484, gender = Female, measurement = 16.1, expected = Just -0.05 }
    , { func = "wfa", scale = 1468, gender = Male, measurement = 15.2, expected = Just -0.59 }
    , { func = "wfa", scale = 1863, gender = Female, measurement = 19, expected = Just 0.26 }
    , { func = "wfa", scale = 1282, gender = Female, measurement = 18.1, expected = Just 1.36 }
    , { func = "wfa", scale = 1582, gender = Female, measurement = 13.2, expected = Just -1.76 }
    , { func = "wfa", scale = 1507, gender = Female, measurement = 11.8, expected = Just -2.46 }
    , { func = "wfa", scale = 1304, gender = Female, measurement = 13.6, expected = Just -0.81 }
    , { func = "wfa", scale = 1717, gender = Male, measurement = 17.1, expected = Just -0.28 }
    , { func = "wfa", scale = 1849, gender = Female, measurement = 15.6, expected = Just -1.12 }
    , { func = "wfa", scale = 1707, gender = Female, measurement = 15.4, expected = Just -0.91 }
    , { func = "wfa", scale = 1887, gender = Female, measurement = 18, expected = Just -0.17 }
    , { func = "wfa", scale = 1818, gender = Male, measurement = 20.5, expected = Just 0.84 }
    , { func = "wfa", scale = 1562, gender = Female, measurement = 18.8, expected = Just 0.83 }
    , { func = "wfa", scale = 1819, gender = Male, measurement = 17.9, expected = Just -0.16 }
    , { func = "wfa", scale = 1558, gender = Female, measurement = 17.5, expected = Just 0.35 }
    , { func = "wfa", scale = 1920, gender = Male, measurement = 17.3, expected = Just -0.67 }
    , { func = "wfa", scale = 1594, gender = Male, measurement = 18.6, expected = Just 0.65 }
    , { func = "wfa", scale = 1728, gender = Female, measurement = 15, expected = Just -1.15 }
    , { func = "wfa", scale = 1872, gender = Male, measurement = 18.4, expected = Just -0.08 }
    , { func = "wfa", scale = 1877, gender = Female, measurement = 17, expected = Just -0.55 }
    , { func = "wfa", scale = 1911, gender = Female, measurement = 12.9, expected = Just -2.76 }
    , { func = "wfa", scale = 1818, gender = Female, measurement = 18.4, expected = Just 0.08 }
    , { func = "wfa", scale = 1833, gender = Female, measurement = 13.7, expected = Just -2.04 }
    , { func = "wfa", scale = 1920, gender = Female, measurement = 18.3, expected = Just -0.12 }
    , { func = "wfa", scale = 1168, gender = Male, measurement = 14.2, expected = Just -0.31 }
    , { func = "wfa", scale = 1278, gender = Female, measurement = 13.5, expected = Just -0.79 }
    , { func = "wfa", scale = 1394, gender = Male, measurement = 19.9, expected = Just 1.72 }
    , { func = "wfa", scale = 1350, gender = Female, measurement = 13.4, expected = Just -1.05 }
    , { func = "wfa", scale = 1274, gender = Female, measurement = 12.5, expected = Just -1.38 }
    , { func = "wfa", scale = 1366, gender = Female, measurement = 16.4, expected = Just 0.41 }
    , { func = "wfa", scale = 1325, gender = Male, measurement = 11.1, expected = Just -2.77 }
    , { func = "wfa", scale = 702, gender = Female, measurement = 10, expected = Just -0.99 }
    , { func = "wfa", scale = 124, gender = Male, measurement = 10, expected = Just 3.2 }
    , { func = "wfa", scale = 373, gender = Female, measurement = 12, expected = Just 2.27 }
    , { func = "wfa", scale = 725, gender = Male, measurement = 12.5, expected = Just 0.27 }
    , { func = "wfa", scale = 222, gender = Female, measurement = 8.9, expected = Just 1.14 }
    , { func = "wfa", scale = 432, gender = Male, measurement = 8.3, expected = Just -1.81 }
    , { func = "wfa", scale = 518, gender = Male, measurement = 8.5, expected = Just -2.1 }
    , { func = "wfa", scale = 546, gender = Female, measurement = 9.7, expected = Just -0.43 }
    , { func = "wfa", scale = 431, gender = Female, measurement = 7, expected = Just -2.5 }
    , { func = "wfa", scale = 467, gender = Male, measurement = 7.5, expected = Just -2.93 }
    , { func = "wfa", scale = 728, gender = Female, measurement = 10.5, expected = Just -0.72 }
    , { func = "wfa", scale = 569, gender = Female, measurement = 8.9, expected = Just -1.27 }
    , { func = "wfa", scale = 418, gender = Male, measurement = 9, expected = Just -0.99 }
    , { func = "wfa", scale = 80, gender = Male, measurement = 7.7, expected = Just 1.99 }
    , { func = "wfa", scale = 166, gender = Male, measurement = 12, expected = Just 4.25 }
    , { func = "wfa", scale = 749, gender = Female, measurement = 9, expected = Just -2.13 }
    , { func = "wfa", scale = 171, gender = Male, measurement = 8, expected = Just 0.25 }
    , { func = "wfa", scale = 32, gender = Female, measurement = 3.9, expected = Just -0.61 }
    , { func = "wfa", scale = 76, gender = Male, measurement = 5.7, expected = Just -0.42 }
    , { func = "wfa", scale = 92, gender = Female, measurement = 5.5, expected = Just -0.5 }
    , { func = "wfa", scale = 397, gender = Male, measurement = 9.4, expected = Just -0.46 }
    , { func = "wfa", scale = 366, gender = Male, measurement = 7.1, expected = Just -2.78 }
    , { func = "wfa", scale = 466, gender = Male, measurement = 9.4, expected = Just -0.9 }
    , { func = "wfa", scale = 615, gender = Male, measurement = 11.3, expected = Just -0.07 }
    , { func = "wfa", scale = 594, gender = Male, measurement = 10.5, expected = Just -0.61 }
    , { func = "wfa", scale = 586, gender = Male, measurement = 9, expected = Just -1.95 }
    , { func = "wfa", scale = 648, gender = Male, measurement = 10.1, expected = Just -1.23 }
    , { func = "wfa", scale = 47, gender = Male, measurement = 5.4, expected = Just 0.43 }
    , { func = "wfa", scale = 106, gender = Female, measurement = 6, expected = Just -0.18 }
    , { func = "wfa", scale = 186, gender = Female, measurement = 7.4, expected = Just 0.07 }
    , { func = "wfa", scale = 167, gender = Female, measurement = 4.7, expected = Just -3.38 }
    , { func = "wfa", scale = 158, gender = Female, measurement = 6.7, expected = Just -0.33 }
    , { func = "wfa", scale = 338, gender = Male, measurement = 10.9, expected = Just 1.33 }
    , { func = "wfa", scale = 399, gender = Male, measurement = 10.3, expected = Just 0.36 }
    , { func = "wfa", scale = 401, gender = Female, measurement = 9.4, expected = Just 0.17 }
    ]


wfaTestData2 : List ZScoreTestCase
wfaTestData2 =
    [ { func = "wfa", scale = 429, gender = Female, measurement = 8.2, expected = Just -1.13 }
    , { func = "wfa", scale = 454, gender = Female, measurement = 8.5, expected = Just -0.99 }
    , { func = "wfa", scale = 515, gender = Female, measurement = 9.6, expected = Just -0.34 }
    , { func = "wfa", scale = 518, gender = Female, measurement = 10.4, expected = Just 0.3 }
    , { func = "wfa", scale = 494, gender = Female, measurement = 10.6, expected = Just 0.58 }
    , { func = "wfa", scale = 197, gender = Male, measurement = 8.8, expected = Just 0.75 }
    , { func = "wfa", scale = 574, gender = Male, measurement = 8, expected = Just -2.94 }
    , { func = "wfa", scale = 645, gender = Male, measurement = 10, expected = Just -1.31 }
    , { func = "wfa", scale = 684, gender = Female, measurement = 10.1, expected = Just -0.82 }
    , { func = "wfa", scale = 734, gender = Male, measurement = 10.1, expected = Just -1.64 }
    , { func = "wfa", scale = 772, gender = Female, measurement = 11, expected = Just -0.54 }
    , { func = "wfa", scale = 779, gender = Female, measurement = 11.1, expected = Just -0.5 }
    , { func = "wfa", scale = 591, gender = Female, measurement = 10.4, expected = Just -0.1 }
    , { func = "wfa", scale = 583, gender = Male, measurement = 10, expected = Just -0.99 }
    , { func = "wfa", scale = 533, gender = Male, measurement = 97.7, expected = Just 55.4 }
    , { func = "wfa", scale = 409, gender = Female, measurement = 7.8, expected = Just -1.43 }
    , { func = "wfa", scale = 688, gender = Male, measurement = 11.7, expected = Just -0.13 }
    , { func = "wfa", scale = 908, gender = Male, measurement = 7.6, expected = Just -4.52 }
    , { func = "wfa", scale = 271, gender = Female, measurement = 9.5, expected = Just 1.19 }
    , { func = "wfa", scale = 481, gender = Male, measurement = 9.2, expected = Just -1.18 }
    , { func = "wfa", scale = 567, gender = Male, measurement = 8.8, expected = Just -2.05 }
    , { func = "wfa", scale = 567, gender = Male, measurement = 10, expected = Just -0.91 }
    , { func = "wfa", scale = 153, gender = Female, measurement = 12.9, expected = Just 5.46 }
    , { func = "wfa", scale = 542, gender = Male, measurement = 12.9, expected = Just 1.52 }
    , { func = "wfa", scale = 480, gender = Female, measurement = 7.1, expected = Just -2.69 }
    , { func = "wfa", scale = 545, gender = Female, measurement = 9, expected = Just -1.04 }
    , { func = "wfa", scale = 575, gender = Male, measurement = 8.9, expected = Just -1.99 }
    , { func = "wfa", scale = 516, gender = Male, measurement = 7.9, expected = Just -2.75 }
    , { func = "wfa", scale = 484, gender = Male, measurement = 9.2, expected = Just -1.2 }
    , { func = "wfa", scale = 648, gender = Female, measurement = 10.1, expected = Just -0.63 }
    , { func = "wfa", scale = 555, gender = Female, measurement = 8.7, expected = Just -1.39 }
    , { func = "wfa", scale = 467, gender = Male, measurement = 9.9, expected = Just -0.43 }
    , { func = "wfa", scale = 129, gender = Male, measurement = 9, expected = Just 2.1 }
    , { func = "wfa", scale = 144, gender = Male, measurement = 8, expected = Just 0.72 }
    , { func = "wfa", scale = 153, gender = Male, measurement = 6.4, expected = Just -1.44 }
    , { func = "wfa", scale = 125, gender = Female, measurement = 7, expected = Just 0.62 }
    , { func = "wfa", scale = 89, gender = Male, measurement = 6, expected = Just -0.44 }
    , { func = "wfa", scale = 131, gender = Female, measurement = 5.4, expected = Just -1.6 }
    , { func = "wfa", scale = 196, gender = Female, measurement = 6.4, expected = Just -1.26 }
    , { func = "wfa", scale = 278, gender = Female, measurement = 7.4, expected = Just -0.91 }
    , { func = "wfa", scale = 289, gender = Male, measurement = 7.8, expected = Just -1.34 }
    , { func = "wfa", scale = 420, gender = Female, measurement = 8.4, expected = Just -0.88 }
    , { func = "wfa", scale = 459, gender = Female, measurement = 7.6, expected = Just -1.97 }
    , { func = "wfa", scale = 468, gender = Female, measurement = 7.2, expected = Just -2.49 }
    , { func = "wfa", scale = 487, gender = Female, measurement = 9.2, expected = Just -0.53 }
    , { func = "wfa", scale = 491, gender = Male, measurement = 9.6, expected = Just -0.85 }
    , { func = "wfa", scale = 580, gender = Female, measurement = 11.8, expected = Just 0.97 }
    , { func = "wfa", scale = 627, gender = Male, measurement = 10.4, expected = Just -0.87 }
    , { func = "wfa", scale = 662, gender = Female, measurement = 13.4, expected = Just 1.55 }
    , { func = "wfa", scale = 669, gender = Female, measurement = 10.2, expected = Just -0.66 }
    , { func = "wfa", scale = 674, gender = Female, measurement = 11, expected = Just -0.07 }
    , { func = "wfa", scale = 672, gender = Male, measurement = 11.8, expected = Just 0.03 }
    , { func = "wfa", scale = 742, gender = Female, measurement = 11.4, expected = Just -0.11 }
    , { func = "wfa", scale = 720, gender = Male, measurement = 9.9, expected = Just -1.75 }
    , { func = "wfa", scale = 722, gender = Female, measurement = 10.1, expected = Just -1.01 }
    , { func = "wfa", scale = 670, gender = Female, measurement = 9.6, expected = Just -1.17 }
    , { func = "wfa", scale = 739, gender = Male, measurement = 11.4, expected = Just -0.6 }
    , { func = "wfa", scale = 643, gender = Female, measurement = 10.6, expected = Just -0.21 }
    , { func = "wfa", scale = 580, gender = Male, measurement = 10.6, expected = Just -0.46 }
    , { func = "wfa", scale = 518, gender = Female, measurement = 7.5, expected = Just -2.45 }
    , { func = "wfa", scale = 500, gender = Male, measurement = 9.5, expected = Just -1 }
    , { func = "wfa", scale = 372, gender = Male, measurement = 9.2, expected = Just -0.48 }
    , { func = "wfa", scale = 380, gender = Male, measurement = 9.8, expected = Just 0.04 }
    , { func = "wfa", scale = 380, gender = Male, measurement = 10, expected = Just 0.22 }
    , { func = "wfa", scale = 328, gender = Female, measurement = 10.1, expected = Just 1.23 }
    , { func = "wfa", scale = 293, gender = Female, measurement = 6.3, expected = Just -2.4 }
    , { func = "wfa", scale = 283, gender = Female, measurement = 7.4, expected = Just -0.95 }
    , { func = "wfa", scale = 198, gender = Female, measurement = 7.4, expected = Just -0.08 }
    , { func = "wfa", scale = 158, gender = Female, measurement = 5, expected = Just -2.74 }
    , { func = "wfa", scale = 124, gender = Male, measurement = 5.5, expected = Just -2.15 }
    , { func = "wfa", scale = 67, gender = Female, measurement = 4.4, expected = Just -1.41 }
    , { func = "wfa", scale = 111, gender = Male, measurement = 6.5, expected = Just -0.39 }
    , { func = "wfa", scale = 127, gender = Female, measurement = 6, expected = Just -0.66 }
    , { func = "wfa", scale = 432, gender = Male, measurement = 9.4, expected = Just -0.69 }
    , { func = "wfa", scale = 401, gender = Male, measurement = 7, expected = Just -3.14 }
    , { func = "wfa", scale = 501, gender = Male, measurement = 9.4, expected = Just -1.1 }
    , { func = "wfa", scale = 605, gender = Female, measurement = 10.8, expected = Just 0.14 }
    , { func = "wfa", scale = 650, gender = Male, measurement = 11.6, expected = Just -0.02 }
    , { func = "wfa", scale = 629, gender = Male, measurement = 10.8, expected = Just -0.54 }
    , { func = "wfa", scale = 621, gender = Male, measurement = 9.1, expected = Just -2.03 }
    , { func = "wfa", scale = 683, gender = Male, measurement = 10.4, expected = Just -1.14 }
    , { func = "wfa", scale = 1953, gender = Male, measurement = 18.4, expected = Just -0.27 }
    , { func = "wfa", scale = 2023, gender = Male, measurement = 17.5, expected = Just -0.83 }
    , { func = "wfa", scale = 1155, gender = Male, measurement = 15.7, expected = Just 0.55 }
    , { func = "wfa", scale = 1964, gender = Female, measurement = 14.6, expected = Just -1.89 }
    , { func = "wfa", scale = 2389, gender = Male, measurement = 17.2, expected = Just -1.82 }
    , { func = "wfa", scale = 1399, gender = Male, measurement = 14.5, expected = Just -0.79 }
    , { func = "wfa", scale = 1732, gender = Male, measurement = 17.1, expected = Just -0.32 }
    , { func = "wfa", scale = 1766, gender = Female, measurement = 16.1, expected = Just -0.73 }
    , { func = "wfa", scale = 2165, gender = Female, measurement = 19, expected = Just -0.36 }
    , { func = "wfa", scale = 1946, gender = Female, measurement = 18.1, expected = Just -0.26 }
    , { func = "wfa", scale = 2280, gender = Female, measurement = 19.7, expected = Just -0.33 }
    , { func = "wfa", scale = 1757, gender = Female, measurement = 15.4, expected = Just -1.02 }
    , { func = "wfa", scale = 1847, gender = Male, measurement = 14.3, expected = Just -1.92 }
    , { func = "wfa", scale = 1951, gender = Female, measurement = 20.1, expected = Just 0.45 }
    , { func = "wfa", scale = 1997, gender = Female, measurement = 17.1, expected = Just -0.77 }
    , { func = "wfa", scale = 2020, gender = Male, measurement = 17.3, expected = Just -0.91 }
    , { func = "wfa", scale = 1846, gender = Female, measurement = 16.4, expected = Just -0.77 }
    , { func = "wfa", scale = 1978, gender = Male, measurement = 20.3, expected = Just 0.41 }
    , { func = "wfa", scale = 1599, gender = Male, measurement = 16.2, expected = Just -0.42 }
    , { func = "wfa", scale = 1933, gender = Male, measurement = 15.8, expected = Just -1.42 }
    , { func = "wfa", scale = 1871, gender = Female, measurement = 17.6, expected = Just -0.29 }
    , { func = "wfa", scale = 1676, gender = Male, measurement = 19.7, expected = Just 0.88 }
    , { func = "wfa", scale = 1913, gender = Male, measurement = 17.7, expected = Just -0.48 }
    , { func = "wfa", scale = 1282, gender = Male, measurement = 15.5, expected = Just 0.07 }
    , { func = "wfa", scale = 1952, gender = Female, measurement = 16, expected = Just -1.16 }
    , { func = "wfa", scale = 2013, gender = Female, measurement = 18.1, expected = Just -0.39 }
    , { func = "wfa", scale = 1802, gender = Female, measurement = 19, expected = Just 0.33 }
    , { func = "wfa", scale = 1752, gender = Female, measurement = 16.5, expected = Just -0.52 }
    , { func = "wfa", scale = 1866, gender = Male, measurement = 20.1, expected = Just 0.61 }
    , { func = "wfa", scale = 2289, gender = Male, measurement = 19.8, expected = Just -0.49 }
    , { func = "wfa", scale = 1859, gender = Male, measurement = 20.2, expected = Just 0.66 }
    , { func = "wfa", scale = 2126, gender = Female, measurement = 15.2, expected = Just -1.91 }
    , { func = "wfa", scale = 1975, gender = Male, measurement = 17.1, expected = Just -0.89 }
    , { func = "wfa", scale = 1956, gender = Male, measurement = 16.5, expected = Just -1.13 }
    , { func = "wfa", scale = 1872, gender = Male, measurement = 14, expected = Just -2.25 }
    , { func = "wfa", scale = 1970, gender = Male, measurement = 15.1, expected = Just -1.87 }
    , { func = "wfa", scale = 2067, gender = Male, measurement = 19, expected = Just -0.29 }
    , { func = "wfa", scale = 1833, gender = Male, measurement = 17.5, expected = Just -0.36 }
    , { func = "wfa", scale = 1756, gender = Male, measurement = 15.8, expected = Just -0.97 }
    , { func = "wfa", scale = 2040, gender = Female, measurement = 15.7, expected = Just -1.49 }
    , { func = "wfa", scale = 2301, gender = Male, measurement = 20, expected = Just -0.44 }
    , { func = "wfa", scale = 1696, gender = Female, measurement = 17.3, expected = Just -0.07 }
    , { func = "wfa", scale = 2050, gender = Female, measurement = 17.4, expected = Just -0.75 }
    , { func = "wfa", scale = 2285, gender = Female, measurement = 20.3, expected = Just -0.13 }
    , { func = "wfa", scale = 1979, gender = Male, measurement = 19.4, expected = Just 0.07 }
    , { func = "wfa", scale = 1617, gender = Female, measurement = 16.5, expected = Just -0.21 }
    , { func = "wfa", scale = 1697, gender = Female, measurement = 14, expected = Just -1.59 }
    , { func = "wfa", scale = 1388, gender = Female, measurement = 14.8, expected = Just -0.4 }
    , { func = "wfa", scale = 1328, gender = Male, measurement = 16.1, expected = Just 0.24 }
    , { func = "wfa", scale = 1923, gender = Female, measurement = 18.9, expected = Just 0.1 }
    , { func = "wfa", scale = 1673, gender = Female, measurement = 18, expected = Just 0.26 }
    , { func = "wfa", scale = 1736, gender = Female, measurement = 15, expected = Just -1.17 }
    , { func = "wfa", scale = 1428, gender = Female, measurement = 13.4, expected = Just -1.26 }
    , { func = "wfa", scale = 1936, gender = Male, measurement = 19.2, expected = Just 0.09 }
    , { func = "wfa", scale = 1778, gender = Female, measurement = 15.6, expected = Just -0.97 }
    , { func = "wfa", scale = 1525, gender = Female, measurement = 18.8, expected = Just 0.93 }
    , { func = "wfa", scale = 1630, gender = Female, measurement = 18.4, expected = Just 0.51 }
    , { func = "wfa", scale = 1829, gender = Female, measurement = 17.4, expected = Just -0.32 }
    , { func = "wfa", scale = 1974, gender = Female, measurement = 16.9, expected = Just -0.8 }
    , { func = "wfa", scale = 1858, gender = Female, measurement = 16, expected = Just -0.96 }
    , { func = "wfa", scale = 1499, gender = Male, measurement = 14, expected = Just -1.32 }
    , { func = "wfa", scale = 1532, gender = Female, measurement = 12, expected = Just -2.39 }
    , { func = "wfa", scale = 1872, gender = Male, measurement = 13.5, expected = Just -2.54 }
    , { func = "wfa", scale = 1624, gender = Male, measurement = 14.3, expected = Just -1.45 }
    , { func = "wfa", scale = 1339, gender = Female, measurement = 15.2, expected = Just -0.07 }
    , { func = "wfa", scale = 1237, gender = Male, measurement = 15.6, expected = Just 0.25 }
    , { func = "wfa", scale = 1839, gender = Female, measurement = 17.6, expected = Just -0.26 }
    , { func = "wfa", scale = 1265, gender = Male, measurement = 16.8, expected = Just 0.76 }
    , { func = "wfa", scale = 1021, gender = Male, measurement = 14.5, expected = Just 0.34 }
    , { func = "wfa", scale = 1561, gender = Male, measurement = 17.7, expected = Just 0.36 }
    , { func = "wfa", scale = 1228, gender = Male, measurement = 18.1, expected = Just 1.47 }
    , { func = "wfa", scale = 1970, gender = Female, measurement = 22.1, expected = Just 1.04 }
    , { func = "wfa", scale = 1843, gender = Male, measurement = 17.2, expected = Just -0.51 }
    , { func = "wfa", scale = 1803, gender = Male, measurement = 14.6, expected = Just -1.67 }
    , { func = "wfa", scale = 1580, gender = Female, measurement = 14.9, expected = Just -0.85 }
    , { func = "wfa", scale = 1311, gender = Male, measurement = 18.8, expected = Just 1.52 }
    , { func = "wfa", scale = 1805, gender = Male, measurement = 19.7, expected = Just 0.58 }
    , { func = "wfa", scale = 1640, gender = Male, measurement = 17.4, expected = Just 0.03 }
    , { func = "wfa", scale = 2024, gender = Male, measurement = 22.3, expected = Just 1.01 }
    , { func = "wfa", scale = 1733, gender = Male, measurement = 14.5, expected = Just -1.58 }
    , { func = "wfa", scale = 1821, gender = Male, measurement = 16.4, expected = Just -0.82 }
    , { func = "wfa", scale = 1953, gender = Female, measurement = 16.1, expected = Just -1.12 }
    , { func = "wfa", scale = 1991, gender = Female, measurement = 19.5, expected = Just 0.17 }
    , { func = "wfa", scale = 1922, gender = Male, measurement = 20.9, expected = Just 0.77 }
    , { func = "wfa", scale = 1666, gender = Female, measurement = 19.3, expected = Just 0.75 }
    , { func = "wfa", scale = 1662, gender = Female, measurement = 18.3, expected = Just 0.4 }
    , { func = "wfa", scale = 1976, gender = Male, measurement = 15.9, expected = Just -1.47 }
    , { func = "wfa", scale = 1981, gender = Female, measurement = 17.6, expected = Just -0.53 }
    , { func = "wfa", scale = 1976, gender = Female, measurement = 14.8, expected = Just -1.8 }
    , { func = "wfa", scale = 1925, gender = Male, measurement = 18.7, expected = Just -0.08 }
    , { func = "wfa", scale = 1937, gender = Female, measurement = 19.1, expected = Just 0.14 }
    , { func = "wfa", scale = 1843, gender = Female, measurement = 19.1, expected = Just 0.28 }
    , { func = "wfa", scale = 1475, gender = Female, measurement = 13.5, expected = Just -1.33 }
    , { func = "wfa", scale = 1272, gender = Male, measurement = 14.7, expected = Just -0.33 }
    , { func = "wfa", scale = 1785, gender = Female, measurement = 14, expected = Just -1.78 }
    , { func = "wfa", scale = 1997, gender = Male, measurement = 18.4, expected = Just -0.37 }
    , { func = "wfa", scale = 1868, gender = Female, measurement = 16, expected = Just -0.98 }
    , { func = "wfa", scale = 1703, gender = Male, measurement = 16.2, expected = Just -0.66 }
    , { func = "wfa", scale = 2020, gender = Female, measurement = 17.7, expected = Just -0.57 }
    , { func = "wfa", scale = 1588, gender = Female, measurement = 17.1, expected = Just 0.11 }
    , { func = "wfa", scale = 1116, gender = Male, measurement = 14.7, expected = Just 0.14 }
    , { func = "wfa", scale = 1313, gender = Female, measurement = 19.4, expected = Just 1.75 }
    , { func = "wfa", scale = 1436, gender = Male, measurement = 14, expected = Just -1.16 }
    , { func = "wfa", scale = 1565, gender = Male, measurement = 15.5, expected = Just -0.68 }
    , { func = "wfa", scale = 986, gender = Female, measurement = 13.9, expected = Just 0.42 }
    , { func = "wfa", scale = 1880, gender = Female, measurement = 14.8, expected = Just -1.6 }
    , { func = "wfa", scale = 1562, gender = Male, measurement = 16.8, expected = Just -0.05 }
    , { func = "wfa", scale = 1300, gender = Male, measurement = 15.5, expected = Just 0.02 }
    , { func = "wfa", scale = 1127, gender = Male, measurement = 14.2, expected = Just -0.18 }
    , { func = "wfa", scale = 1572, gender = Male, measurement = 15, expected = Just -0.95 }
    , { func = "wfa", scale = 1459, gender = Female, measurement = 15.3, expected = Just -0.35 }
    , { func = "wfa", scale = 1546, gender = Female, measurement = 15.2, expected = Just -0.62 }
    , { func = "wfa", scale = 1239, gender = Female, measurement = 12.3, expected = Just -1.4 }
    , { func = "wfa", scale = 1967, gender = Female, measurement = 16.2, expected = Just -1.1 }
    , { func = "wfa", scale = 1386, gender = Female, measurement = 18.6, expected = Just 1.24 }
    , { func = "wfa", scale = 1686, gender = Female, measurement = 17.9, expected = Just 0.19 }
    , { func = "wfa", scale = 2012, gender = Male, measurement = 14.5, expected = Just -2.3 }
    , { func = "wfa", scale = 1611, gender = Female, measurement = 12.6, expected = Just -2.19 }
    , { func = "wfa", scale = 1962, gender = Male, measurement = 13.4, expected = Just -2.83 }
    , { func = "wfa", scale = 1634, gender = Female, measurement = 14.1, expected = Just -1.39 }
    , { func = "wfa", scale = 1467, gender = Male, measurement = 16.5, expected = Just 0.06 }
    , { func = "wfa", scale = 1690, gender = Female, measurement = 14.1, expected = Just -1.52 }
    , { func = "wfa", scale = 1310, gender = Male, measurement = 13.6, expected = Just -1.07 }
    , { func = "wfa", scale = 1408, gender = Female, measurement = 14.2, expected = Just -0.77 }
    , { func = "wfa", scale = 956, gender = Female, measurement = 15.4, expected = Just 1.32 }
    , { func = "wfa", scale = 1309, gender = Female, measurement = 10.9, expected = Just -2.59 }
    , { func = "wfa", scale = 1085, gender = Male, measurement = 13.6, expected = Just -0.41 }
    , { func = "wfa", scale = 1150, gender = Male, measurement = 13.5, expected = Just -0.67 }
    , { func = "wfa", scale = 1236, gender = Male, measurement = 15.7, expected = Just 0.31 }
    , { func = "wfa", scale = 961, gender = Male, measurement = 13.8, expected = Just 0.13 }
    , { func = "wfa", scale = 244, gender = Male, measurement = 7.8, expected = Just -0.91 }
    , { func = "wfa", scale = 363, gender = Male, measurement = 7.8, expected = Just -1.92 }
    , { func = "wfa", scale = 360, gender = Female, measurement = 12.1, expected = Just 2.42 }
    , { func = "wfa", scale = 424, gender = Male, measurement = 8.6, expected = Just -1.44 }
    , { func = "wfa", scale = 402, gender = Male, measurement = 8.4, expected = Just -1.52 }
    , { func = "wfa", scale = 579, gender = Female, measurement = 9.8, expected = Just -0.53 }
    , { func = "wfa", scale = 492, gender = Male, measurement = 9.4, expected = Just -1.05 }
    , { func = "wfa", scale = 730, gender = Male, measurement = 10.3, expected = Just -1.45 }
    , { func = "wfa", scale = 430, gender = Female, measurement = 9.2, expected = Just -0.19 }
    , { func = "wfa", scale = 689, gender = Male, measurement = 11, expected = Just -0.68 }
    , { func = "wfa", scale = 501, gender = Female, measurement = 10.6, expected = Just 0.54 }
    , { func = "wfa", scale = 432, gender = Male, measurement = 8.8, expected = Just -1.29 }
    , { func = "wfa", scale = 858, gender = Male, measurement = 12.2, expected = Just -0.53 }
    , { func = "wfa", scale = 1508, gender = Female, measurement = 14.1, expected = Just -1.09 }
    , { func = "wfa", scale = 1508, gender = Male, measurement = 13.8, expected = Just -1.46 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 17.9, expected = Just -0.18 }
    , { func = "wfa", scale = 1567, gender = Female, measurement = 17.8, expected = Just 0.44 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 17, expected = Just -0.55 }
    , { func = "wfa", scale = 1508, gender = Male, measurement = 14.1, expected = Just -1.29 }
    , { func = "wfa", scale = 986, gender = Female, measurement = 16.2, expected = Just 1.58 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 13.8, expected = Just -2.13 }
    , { func = "wfa", scale = 1508, gender = Female, measurement = 18.5, expected = Just 0.86 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 19.3, expected = Just 0.35 }
    , { func = "wfa", scale = 1724, gender = Male, measurement = 19.3, expected = Just 0.61 }
    , { func = "wfa", scale = 1659, gender = Female, measurement = 15.2, expected = Just -0.9 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 15.1, expected = Just -1.43 }
    , { func = "wfa", scale = 1873, gender = Male, measurement = 16.8, expected = Just -0.79 }
    , { func = "wfa", scale = 1508, gender = Female, measurement = 15.3, expected = Just -0.48 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 16.6, expected = Just -0.72 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 17.2, expected = Just -0.46 }
    , { func = "wfa", scale = 1873, gender = Female, measurement = 19.1, expected = Just 0.27 }
    , { func = "wfa", scale = 1764, gender = Female, measurement = 17.6, expected = Just -0.1 }
    , { func = "wfa", scale = 1812, gender = Male, measurement = 14.6, expected = Just -1.69 }
    , { func = "wfa", scale = 1839, gender = Male, measurement = 20.6, expected = Just 0.82 }
    , { func = "wfa", scale = 1669, gender = Female, measurement = 17.8, expected = Just 0.19 }
    , { func = "wfa", scale = 1786, gender = Male, measurement = 16, expected = Just -0.93 }
    , { func = "wfa", scale = 1772, gender = Male, measurement = 15.9, expected = Just -0.95 }
    , { func = "wfa", scale = 1891, gender = Female, measurement = 19.4, expected = Just 0.34 }
    , { func = "wfa", scale = 1935, gender = Female, measurement = 17, expected = Just -0.68 }
    , { func = "wfa", scale = 1518, gender = Female, measurement = 16.3, expected = Just -0.05 }
    , { func = "wfa", scale = 1775, gender = Female, measurement = 18.3, expected = Just 0.14 }
    , { func = "wfa", scale = 1757, gender = Male, measurement = 15.4, expected = Just -1.16 }
    , { func = "wfa", scale = 1914, gender = Male, measurement = 15.3, expected = Just -1.63 }
    , { func = "wfa", scale = 1914, gender = Male, measurement = 15.5, expected = Just -1.52 }
    , { func = "wfa", scale = 2025, gender = Male, measurement = 18, expected = Just -0.61 }
    , { func = "wfa", scale = 1914, gender = Male, measurement = 16.2, expected = Just -1.17 }
    , { func = "wfa", scale = 1899, gender = Male, measurement = 13, expected = Just -2.92 }
    , { func = "wfa", scale = 1764, gender = Female, measurement = 18.5, expected = Just 0.24 }
    , { func = "wfa", scale = 1625, gender = Male, measurement = 15.2, expected = Just -0.97 }
    , { func = "wfa", scale = 1670, gender = Male, measurement = 16.6, expected = Just -0.4 }
    , { func = "wfa", scale = 1972, gender = Male, measurement = 19.4, expected = Just 0.09 }
    , { func = "wfa", scale = 1739, gender = Male, measurement = 19.8, expected = Just 0.77 }
    , { func = "wfa", scale = 1582, gender = Male, measurement = 16.5, expected = Just -0.23 }
    , { func = "wfa", scale = 1933, gender = Female, measurement = 12.9, expected = Just -2.81 }
    , { func = "wfa", scale = 1441, gender = Female, measurement = 14.1, expected = Just -0.91 }
    , { func = "wfa", scale = 1901, gender = Female, measurement = 17.6, expected = Just -0.36 }
    , { func = "wfa", scale = 1337, gender = Female, measurement = 15.8, expected = Just 0.22 }
    , { func = "wfa", scale = 1582, gender = Female, measurement = 15.7, expected = Just -0.48 }
    , { func = "wfa", scale = 1706, gender = Female, measurement = 15.8, expected = Just -0.73 }
    , { func = "wfa", scale = 1750, gender = Female, measurement = 18.2, expected = Just 0.16 }
    , { func = "wfa", scale = 1731, gender = Male, measurement = 18.7, expected = Just 0.36 }
    , { func = "wfa", scale = 1654, gender = Male, measurement = 15.6, expected = Just -0.84 }
    , { func = "wfa", scale = 1874, gender = Female, measurement = 16.7, expected = Just -0.68 }
    , { func = "wfa", scale = 1509, gender = Female, measurement = 16.7, expected = Just 0.15 }
    , { func = "wfa", scale = 1886, gender = Male, measurement = 16, expected = Just -1.21 }
    , { func = "wfa", scale = 1710, gender = Male, measurement = 16.6, expected = Just -0.49 }
    , { func = "wfa", scale = 1985, gender = Male, measurement = 24.7, expected = Just 1.84 }
    , { func = "wfa", scale = 716, gender = Male, measurement = 10.9, expected = Just -0.88 }
    , { func = "wfa", scale = 936, gender = Male, measurement = 7.9, expected = Just -4.33 }
    , { func = "wfa", scale = 299, gender = Female, measurement = 9.4, expected = Just 0.88 }
    , { func = "wfa", scale = 509, gender = Male, measurement = 8.7, expected = Just -1.84 }
    , { func = "wfa", scale = 595, gender = Male, measurement = 8.9, expected = Just -2.09 }
    , { func = "wfa", scale = 623, gender = Female, measurement = 9.9, expected = Just -0.67 }
    , { func = "wfa", scale = 570, gender = Male, measurement = 11.8, expected = Just 0.56 }
    , { func = "wfa", scale = 508, gender = Female, measurement = 7.5, expected = Just -2.39 }
    , { func = "wfa", scale = 336, gender = Male, measurement = 8.3, expected = Just -1.16 }
    , { func = "wfa", scale = 573, gender = Female, measurement = 9, expected = Just -1.2 }
    , { func = "wfa", scale = 603, gender = Male, measurement = 8.5, expected = Just -2.54 }
    , { func = "wfa", scale = 544, gender = Male, measurement = 7.9, expected = Just -2.9 }
    , { func = "wfa", scale = 512, gender = Male, measurement = 9.4, expected = Just -1.16 }
    , { func = "wfa", scale = 676, gender = Female, measurement = 9.8, expected = Just -1.03 }
    , { func = "wfa", scale = 646, gender = Female, measurement = 9.6, expected = Just -1.05 }
    , { func = "wfa", scale = 583, gender = Female, measurement = 8.5, expected = Just -1.74 }
    , { func = "wfa", scale = 495, gender = Male, measurement = 9.9, expected = Just -0.6 }
    , { func = "wfa", scale = 157, gender = Male, measurement = 8.9, expected = Just 1.47 }
    , { func = "wfa", scale = 181, gender = Male, measurement = 6.6, expected = Just -1.64 }
    , { func = "wfa", scale = 153, gender = Female, measurement = 7.2, expected = Just 0.33 }
    , { func = "wfa", scale = 56, gender = Male, measurement = 5.5, expected = Just 0.12 }
    , { func = "wfa", scale = 22, gender = Female, measurement = 3.3, expected = Just -1.12 }
    , { func = "wfa", scale = 105, gender = Male, measurement = 6.2, expected = Just -0.64 }
    , { func = "wfa", scale = 110, gender = Male, measurement = 7.2, expected = Just 0.53 }
    , { func = "wfa", scale = 249, gender = Female, measurement = 8.6, expected = Just 0.59 }
    , { func = "wfa", scale = 221, gender = Female, measurement = 7.4, expected = Just -0.35 }
    , { func = "wfa", scale = 401, gender = Male, measurement = 10.8, expected = Just 0.78 }
    , { func = "wfa", scale = 462, gender = Male, measurement = 11, expected = Just 0.55 }
    , { func = "wfa", scale = 464, gender = Female, measurement = 9.7, expected = Just 0.04 }
    , { func = "wfa", scale = 492, gender = Female, measurement = 8.2, expected = Just -1.52 }
    , { func = "wfa", scale = 517, gender = Female, measurement = 9, expected = Just -0.88 }
    , { func = "wfa", scale = 578, gender = Female, measurement = 10.2, expected = Just -0.19 }
    , { func = "wfa", scale = 581, gender = Female, measurement = 10.1, expected = Just -0.28 }
    , { func = "wfa", scale = 557, gender = Female, measurement = 11.1, expected = Just 0.61 }
    , { func = "wfa", scale = 260, gender = Male, measurement = 60.3, expected = Just 42.6 }
    , { func = "wfa", scale = 637, gender = Male, measurement = 8.4, expected = Just -2.81 }
    , { func = "wfa", scale = 708, gender = Male, measurement = 10.4, expected = Just -1.26 }
    , { func = "wfa", scale = 1735, gender = Male, measurement = 8, expected = Just -5.49 }
    , { func = "wfa", scale = 1394, gender = Male, measurement = 7, expected = Just -5.81 }
    , { func = "wfa", scale = 1913, gender = Female, measurement = 9, expected = Just -5.16 }
    , { func = "wfa", scale = 158, gender = Female, measurement = 5.9, expected = Just -1.38 }
    , { func = "wfa", scale = 218, gender = Female, measurement = 7.6, expected = Just -0.1 }
    , { func = "wfa", scale = 523, gender = Male, measurement = 10.1, expected = Just -0.58 }
    , { func = "wfa", scale = 492, gender = Male, measurement = 8, expected = Just -2.5 }
    , { func = "wfa", scale = 592, gender = Male, measurement = 9.8, expected = Just -1.22 }
    , { func = "wfa", scale = 696, gender = Female, measurement = 11.6, expected = Just 0.25 }
    , { func = "wfa", scale = 712, gender = Male, measurement = 9.8, expected = Just -1.8 }
    , { func = "wfa", scale = 717, gender = Female, measurement = 11, expected = Just -0.28 }
    , { func = "wfa", scale = 709, gender = Male, measurement = 10.5, expected = Just -1.18 }
    , { func = "wfa", scale = 659, gender = Male, measurement = 9.9, expected = Just -1.46 }
    , { func = "wfa", scale = 659, gender = Male, measurement = 10.5, expected = Just -0.94 }
    , { func = "wfa", scale = 535, gender = Female, measurement = 8.3, expected = Just -1.67 }
    ]


lfaTestData : List ZScoreTestCase
lfaTestData =
    [ { func = "lfa", scale = 471, gender = Female, measurement = 75, expected = Just -1.1 }
    , { func = "lfa", scale = 25, gender = Male, measurement = 55, expected = Just 0.54 }
    , { func = "lfa", scale = 606, gender = Female, measurement = 88, expected = Just 1.79 }
    , { func = "lfa", scale = 28, gender = Male, measurement = 59, expected = Just 2.38 }
    , { func = "lfa", scale = 606, gender = Female, measurement = 87, expected = Just 1.46 }
    , { func = "lfa", scale = 474, gender = Female, measurement = 77, expected = Just -0.41 }
    , { func = "lfa", scale = 28, gender = Male, measurement = 58, expected = Just 1.86 }
    , { func = "lfa", scale = 475, gender = Female, measurement = 77, expected = Just -0.43 }
    , { func = "lfa", scale = 675, gender = Female, measurement = 79, expected = Just -1.84 }
    , { func = "lfa", scale = 555, gender = Male, measurement = 79, expected = Just -1.29 }
    , { func = "lfa", scale = 775, gender = Male, measurement = 64.5, expected = Just -7.59 }
    , { func = "lfa", scale = 138, gender = Female, measurement = 63, expected = Just -0.07 }
    , { func = "lfa", scale = 348, gender = Male, measurement = 68.5, expected = Just -2.79 }
    , { func = "lfa", scale = 462, gender = Female, measurement = 73, expected = Just -1.71 }
    , { func = "lfa", scale = 409, gender = Male, measurement = 78.5, expected = Just 0.44 }
    , { func = "lfa", scale = 412, gender = Female, measurement = 69.5, expected = Just -2.39 }
    , { func = "lfa", scale = 442, gender = Male, measurement = 71, expected = Just -3.04 }
    , { func = "lfa", scale = 383, gender = Male, measurement = 67, expected = Just -3.92 }
    , { func = "lfa", scale = 638, gender = Male, measurement = 77, expected = Just -2.82 }
    , { func = "lfa", scale = 351, gender = Male, measurement = 72, expected = Just -1.35 }
    , { func = "lfa", scale = 654, gender = Female, measurement = 75, expected = Just -2.95 }
    , { func = "lfa", scale = 515, gender = Female, measurement = 76, expected = Just -1.26 }
    , { func = "lfa", scale = 644, gender = Female, measurement = 79.5, expected = Just -1.4 }
    , { func = "lfa", scale = 485, gender = Female, measurement = 75, expected = Just -1.27 }
    , { func = "lfa", scale = 422, gender = Female, measurement = 71, expected = Just -1.95 }
    , { func = "lfa", scale = 334, gender = Male, measurement = 74, expected = Just -0.22 }
    , { func = "lfa", scale = 657, gender = Female, measurement = 92, expected = Just 2.51 }
    , { func = "lfa", scale = 525, gender = Female, measurement = 77, expected = Just -1.02 }
    , { func = "lfa", scale = 79, gender = Male, measurement = 56, expected = Just -2.12 }
    , { func = "lfa", scale = 80, gender = Male, measurement = 60, expected = Just -0.19 }
    , { func = "lfa", scale = 619, gender = Male, measurement = 76, expected = Just -3.01 }
    , { func = "lfa", scale = 656, gender = Male, measurement = 82.5, expected = Just -1.08 }
    , { func = "lfa", scale = 790, gender = Female, measurement = 63, expected = Just -7.33 }
    , { func = "lfa", scale = 790, gender = Male, measurement = 63.7, expected = Just -7.9 }
    , { func = "lfa", scale = 153, gender = Female, measurement = 64.5, expected = Just 0.19 }
    , { func = "lfa", scale = 363, gender = Male, measurement = 69.3, expected = Just -2.68 }
    , { func = "lfa", scale = 398, gender = Male, measurement = 67.5, expected = Just -3.91 }
    , { func = "lfa", scale = 653, gender = Male, measurement = 78, expected = Just -2.6 }
    , { func = "lfa", scale = 366, gender = Male, measurement = 72, expected = Just -1.59 }
    , { func = "lfa", scale = 659, gender = Female, measurement = 80.5, expected = Just -1.22 }
    , { func = "lfa", scale = 500, gender = Female, measurement = 74.5, expected = Just -1.62 }
    , { func = "lfa", scale = 424, gender = Female, measurement = 59, expected = Just -6.45 }
    , { func = "lfa", scale = 349, gender = Male, measurement = 63, expected = Just -5.15 }
    , { func = "lfa", scale = 339, gender = Male, measurement = 14, expected = Just -25.99 }
    , { func = "lfa", scale = 382, gender = Male, measurement = 13, expected = Just -26.38 }
    , { func = "lfa", scale = 667, gender = Female, measurement = 12.5, expected = Just -23.12 }
    , { func = "lfa", scale = 1680, gender = Male, measurement = 94, expected = Just -2.99 }
    , { func = "lfa", scale = 1666, gender = Male, measurement = 94.5, expected = Just -2.83 }
    , { func = "lfa", scale = 1829, gender = Female, measurement = 102, expected = Just -1.57 }
    , { func = "lfa", scale = 1669, gender = Female, measurement = 107, expected = Just 0.08 }
    , { func = "lfa", scale = 1853, gender = Male, measurement = 102.5, expected = Just -1.7 }
    , { func = "lfa", scale = 1651, gender = Male, measurement = 98, expected = Just -1.99 }
    , { func = "lfa", scale = 1919, gender = Female, measurement = 105.5, expected = Just -1.07 }
    , { func = "lfa", scale = 1597, gender = Male, measurement = 110, expected = Just 0.96 }
    , { func = "lfa", scale = 1795, gender = Female, measurement = 103, expected = Just -1.25 }
    , { func = "lfa", scale = 1818, gender = Female, measurement = 105.5, expected = Just -0.8 }
    , { func = "lfa", scale = 1631, gender = Female, measurement = 92.7, expected = Just -2.93 }
    , { func = "lfa", scale = 1323, gender = Female, measurement = 96.3, expected = Just -0.89 }
    , { func = "lfa", scale = 1625, gender = Female, measurement = 104.5, expected = Just -0.3 }
    , { func = "lfa", scale = 1673, gender = Female, measurement = 94, expected = Just -2.78 }
    , { func = "lfa", scale = 1554, gender = Male, measurement = 102, expected = Just -0.71 }
    , { func = "lfa", scale = 1827, gender = Female, measurement = 106, expected = Just -0.72 }
    , { func = "lfa", scale = 1561, gender = Female, measurement = 110, expected = Just 1.21 }
    , { func = "lfa", scale = 1658, gender = Female, measurement = 101.1, expected = Just -1.17 }
    , { func = "lfa", scale = 1806, gender = Female, measurement = 119.8, expected = Just 2.27 }
    , { func = "lfa", scale = 1420, gender = Female, measurement = 100, expected = Just -0.45 }
    , { func = "lfa", scale = 1525, gender = Female, measurement = 104.4, expected = Just 0.1 }
    , { func = "lfa", scale = 1919, gender = Female, measurement = 105, expected = Just -1.17 }
    , { func = "lfa", scale = 1848, gender = Male, measurement = 106.5, expected = Just -0.83 }
    , { func = "lfa", scale = 1724, gender = Female, measurement = 99, expected = Just -1.86 }
    , { func = "lfa", scale = 1919, gender = Male, measurement = 103, expected = Just -1.8 }
    , { func = "lfa", scale = 1394, gender = Male, measurement = 94.5, expected = Just -1.84 }
    , { func = "lfa", scale = 1427, gender = Female, measurement = 92, expected = Just -2.36 }
    , { func = "lfa", scale = 1895, gender = Male, measurement = 108.5, expected = Just -0.53 }
    , { func = "lfa", scale = 1734, gender = Female, measurement = 108.3, expected = Just 0.11 }
    , { func = "lfa", scale = 1569, gender = Male, measurement = 111.5, expected = Just 1.43 }
    , { func = "lfa", scale = 1816, gender = Female, measurement = 107.7, expected = Just -0.33 }
    , { func = "lfa", scale = 1919, gender = Female, measurement = 105.3, expected = Just -1.11 }
    , { func = "lfa", scale = 916, gender = Male, measurement = 85.5, expected = Just -1.91 }
    , { func = "lfa", scale = 1456, gender = Male, measurement = 100.5, expected = Just -0.65 }
    , { func = "lfa", scale = 1814, gender = Male, measurement = 99.5, expected = Just -2.22 }
    , { func = "lfa", scale = 1554, gender = Female, measurement = 99.5, expected = Just -1.13 }
    , { func = "lfa", scale = 1123, gender = Male, measurement = 99.3, expected = Just 0.7 }
    , { func = "lfa", scale = 1230, gender = Female, measurement = 91.7, expected = Just -1.58 }
    , { func = "lfa", scale = 1738, gender = Male, measurement = 100, expected = Just -1.85 }
    , { func = "lfa", scale = 1607, gender = Male, measurement = 100, expected = Just -1.37 }
    , { func = "lfa", scale = 1919, gender = Female, measurement = 103.5, expected = Just -1.48 }
    , { func = "lfa", scale = 1919, gender = Female, measurement = 108.1, expected = Just -0.53 }
    , { func = "lfa", scale = 1620, gender = Male, measurement = 100.5, expected = Just -1.31 }
    , { func = "lfa", scale = 1711, gender = Female, measurement = 103.5, expected = Just -0.84 }
    , { func = "lfa", scale = 1535, gender = Male, measurement = 98, expected = Just -1.56 }
    , { func = "lfa", scale = 1801, gender = Male, measurement = 108.1, expected = Just -0.31 }
    , { func = "lfa", scale = 1818, gender = Male, measurement = 98, expected = Just -2.56 }
    , { func = "lfa", scale = 1905, gender = Female, measurement = 102.7, expected = Just -1.6 }
    , { func = "lfa", scale = 1785, gender = Male, measurement = 101.7, expected = Just -1.64 }
    , { func = "lfa", scale = 1919, gender = Male, measurement = 97.7, expected = Just -2.93 }
    , { func = "lfa", scale = 1919, gender = Female, measurement = 102, expected = Just -1.79 }
    , { func = "lfa", scale = 1633, gender = Male, measurement = 97.7, expected = Just -1.99 }
    , { func = "lfa", scale = 579, gender = Male, measurement = 78, expected = Just -1.91 }
    , { func = "lfa", scale = 297, gender = Male, measurement = 68.5, expected = Just -1.97 }
    , { func = "lfa", scale = 474, gender = Female, measurement = 74, expected = Just -1.49 }
    , { func = "lfa", scale = 387, gender = Male, measurement = 71, expected = Just -2.32 }
    , { func = "lfa", scale = 625, gender = Male, measurement = 78.3, expected = Just -2.25 }
    , { func = "lfa", scale = 325, gender = Female, measurement = 72, expected = Just -0.15 }
    , { func = "lfa", scale = 584, gender = Male, measurement = 78, expected = Just -1.96 }
    , { func = "lfa", scale = 396, gender = Female, measurement = 72, expected = Just -1.23 }
    , { func = "lfa", scale = 327, gender = Male, measurement = 69, expected = Just -2.25 }
    , { func = "lfa", scale = 753, gender = Male, measurement = 85.6, expected = Just -0.69 }
    , { func = "lfa", scale = 1403, gender = Female, measurement = 90, expected = Just -2.74 }
    , { func = "lfa", scale = 1403, gender = Male, measurement = 94, expected = Just -2 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 104, expected = Just -0.94 }
    , { func = "lfa", scale = 1462, gender = Female, measurement = 100, expected = Just -0.64 }
    , { func = "lfa", scale = 1403, gender = Female, measurement = 97, expected = Just -1.08 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 99, expected = Just -2.01 }
    , { func = "lfa", scale = 1403, gender = Male, measurement = 96.5, expected = Just -1.39 }
    , { func = "lfa", scale = 881, gender = Female, measurement = 101.5, expected = Just 3.35 }
    , { func = "lfa", scale = 461, gender = Female, measurement = 71, expected = Just -2.43 }
    , { func = "lfa", scale = 1768, gender = Male, measurement = 102, expected = Just -1.52 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 104.5, expected = Just -0.83 }
    , { func = "lfa", scale = 210, gender = Male, measurement = 65.9, expected = Just -1.44 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 93.5, expected = Just -3.18 }
    , { func = "lfa", scale = 173, gender = Female, measurement = 63, expected = Just -0.98 }
    , { func = "lfa", scale = 1403, gender = Female, measurement = 101, expected = Just -0.14 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 111.2, expected = Just 0.6 }
    , { func = "lfa", scale = 1619, gender = Male, measurement = 107, expected = Just 0.18 }
    , { func = "lfa", scale = 1554, gender = Female, measurement = 94.2, expected = Just -2.33 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 102, expected = Just -1.37 }
    , { func = "lfa", scale = 1768, gender = Male, measurement = 100.5, expected = Just -1.84 }
    , { func = "lfa", scale = 1403, gender = Female, measurement = 95.5, expected = Just -1.44 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 106, expected = Just -0.51 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 104, expected = Just -0.94 }
    , { func = "lfa", scale = 1768, gender = Female, measurement = 109, expected = Just 0.13 }
    , { func = "lfa", scale = 1849, gender = Male, measurement = 108, expected = Just -0.51 }
    , { func = "lfa", scale = 1919, gender = Male, measurement = 100, expected = Just -2.44 }
    , { func = "lfa", scale = 1051, gender = Male, measurement = 98, expected = Just 0.79 }
    , { func = "lfa", scale = 1860, gender = Female, measurement = 94, expected = Just -3.28 }
    , { func = "lfa", scale = 2285, gender = Male, measurement = 101.2, expected = Just -3.24 }
    , { func = "lfa", scale = 1295, gender = Male, measurement = 95.5, expected = Just -1.17 }
    , { func = "lfa", scale = 1628, gender = Male, measurement = 103, expected = Just -0.77 }
    , { func = "lfa", scale = 1662, gender = Female, measurement = 106.5, expected = Just 0 }
    , { func = "lfa", scale = 2061, gender = Female, measurement = 106, expected = Just -1.41 }
    , { func = "lfa", scale = 1842, gender = Female, measurement = 107.5, expected = Just -0.46 }
    , { func = "lfa", scale = 2176, gender = Female, measurement = 110, expected = Just -0.96 }
    , { func = "lfa", scale = 1653, gender = Female, measurement = 98, expected = Just -1.84 }
    , { func = "lfa", scale = 1743, gender = Male, measurement = 95, expected = Just -2.97 }
    , { func = "lfa", scale = 1847, gender = Female, measurement = 107, expected = Just -0.58 }
    , { func = "lfa", scale = 1893, gender = Female, measurement = 102, expected = Just -1.71 }
    , { func = "lfa", scale = 1916, gender = Male, measurement = 104, expected = Just -1.57 }
    , { func = "lfa", scale = 1742, gender = Female, measurement = 105.5, expected = Just -0.53 }
    , { func = "lfa", scale = 1874, gender = Male, measurement = 109, expected = Just -0.34 }
    , { func = "lfa", scale = 1495, gender = Male, measurement = 99.5, expected = Just -1.05 }
    , { func = "lfa", scale = 1829, gender = Male, measurement = 103.5, expected = Just -1.4 }
    , { func = "lfa", scale = 1767, gender = Female, measurement = 108.2, expected = Just -0.04 }
    , { func = "lfa", scale = 1572, gender = Male, measurement = 101, expected = Just -1.01 }
    , { func = "lfa", scale = 1809, gender = Male, measurement = 107, expected = Just -0.57 }
    , { func = "lfa", scale = 1178, gender = Male, measurement = 89.5, expected = Just -2.17 }
    , { func = "lfa", scale = 1848, gender = Female, measurement = 99.2, expected = Just -2.22 }
    , { func = "lfa", scale = 1909, gender = Female, measurement = 104, expected = Just -1.35 }
    , { func = "lfa", scale = 1698, gender = Female, measurement = 106, expected = Just -0.25 }
    , { func = "lfa", scale = 1648, gender = Female, measurement = 98, expected = Just -1.82 }
    , { func = "lfa", scale = 1762, gender = Male, measurement = 111.5, expected = Just 0.59 }
    , { func = "lfa", scale = 2185, gender = Male, measurement = 105.5, expected = Just -2.1 }
    , { func = "lfa", scale = 1755, gender = Male, measurement = 105.5, expected = Just -0.7 }
    , { func = "lfa", scale = 2022, gender = Female, measurement = 102, expected = Just -2.1 }
    , { func = "lfa", scale = 1871, gender = Male, measurement = 96.7, expected = Just -3 }
    , { func = "lfa", scale = 1852, gender = Male, measurement = 99, expected = Just -2.44 }
    , { func = "lfa", scale = 1768, gender = Male, measurement = 101.2, expected = Just -1.69 }
    , { func = "lfa", scale = 1866, gender = Male, measurement = 101, expected = Just -2.05 }
    , { func = "lfa", scale = 1919, gender = Male, measurement = 100.5, expected = Just -2.33 }
    , { func = "lfa", scale = 1963, gender = Male, measurement = 108, expected = Just -0.88 }
    , { func = "lfa", scale = 1729, gender = Male, measurement = 103, expected = Just -1.15 }
    , { func = "lfa", scale = 1652, gender = Male, measurement = 98, expected = Just -1.99 }
    , { func = "lfa", scale = 1936, gender = Female, measurement = 103, expected = Just -1.64 }
    , { func = "lfa", scale = 2197, gender = Male, measurement = 112.5, expected = Just -0.72 }
    , { func = "lfa", scale = 2261, gender = Female, measurement = 103, expected = Just -2.55 }
    , { func = "lfa", scale = 1592, gender = Female, measurement = 103.5, expected = Just -0.38 }
    , { func = "lfa", scale = 1946, gender = Female, measurement = 109, expected = Just -0.44 }
    , { func = "lfa", scale = 2181, gender = Female, measurement = 114, expected = Just -0.19 }
    , { func = "lfa", scale = 1875, gender = Male, measurement = 102, expected = Just -1.86 }
    , { func = "lfa", scale = 1513, gender = Female, measurement = 100, expected = Just -0.85 }
    , { func = "lfa", scale = 1681, gender = Female, measurement = 94.3, expected = Just -2.74 }
    , { func = "lfa", scale = 1893, gender = Male, measurement = 105.3, expected = Just -1.21 }
    , { func = "lfa", scale = 1764, gender = Female, measurement = 97.3, expected = Just -2.36 }
    , { func = "lfa", scale = 1599, gender = Male, measurement = 96, expected = Just -2.26 }
    , { func = "lfa", scale = 1916, gender = Female, measurement = 106, expected = Just -0.95 }
    , { func = "lfa", scale = 1484, gender = Female, measurement = 102.5, expected = Just -0.16 }
    , { func = "lfa", scale = 1468, gender = Male, measurement = 95.5, expected = Just -1.89 }
    , { func = "lfa", scale = 1863, gender = Female, measurement = 107, expected = Just -0.57 }
    , { func = "lfa", scale = 1282, gender = Female, measurement = 103.5, expected = Just 1.08 }
    , { func = "lfa", scale = 1582, gender = Female, measurement = 93, expected = Just -2.7 }
    , { func = "lfa", scale = 1507, gender = Female, measurement = 95, expected = Just -1.97 }
    , { func = "lfa", scale = 1304, gender = Female, measurement = 94.5, expected = Just -1.24 }
    , { func = "lfa", scale = 1717, gender = Male, measurement = 104.5, expected = Just -0.78 }
    , { func = "lfa", scale = 1849, gender = Female, measurement = 101.5, expected = Just -1.74 }
    , { func = "lfa", scale = 1707, gender = Female, measurement = 100.5, expected = Just -1.48 }
    , { func = "lfa", scale = 1887, gender = Female, measurement = 105, expected = Just -1.07 }
    , { func = "lfa", scale = 1818, gender = Male, measurement = 116, expected = Just 1.34 }
    , { func = "lfa", scale = 1562, gender = Female, measurement = 107, expected = Just 0.53 }
    , { func = "lfa", scale = 1819, gender = Male, measurement = 104, expected = Just -1.26 }
    , { func = "lfa", scale = 1558, gender = Female, measurement = 104.5, expected = Just -0.02 }
    , { func = "lfa", scale = 1920, gender = Male, measurement = 107, expected = Just -0.94 }
    , { func = "lfa", scale = 1594, gender = Male, measurement = 110.5, expected = Just 1.09 }
    , { func = "lfa", scale = 1728, gender = Female, measurement = 100.5, expected = Just -1.55 }
    , { func = "lfa", scale = 1872, gender = Male, measurement = 100.5, expected = Just -2.18 }
    , { func = "lfa", scale = 1877, gender = Female, measurement = 104, expected = Just -1.24 }
    , { func = "lfa", scale = 1911, gender = Female, measurement = 109, expected = Just -0.32 }
    , { func = "lfa", scale = 1818, gender = Female, measurement = 108.5, expected = Just -0.16 }
    , { func = "lfa", scale = 1833, gender = Female, measurement = 85, expected = Just -5.15 }
    , { func = "lfa", scale = 1920, gender = Female, measurement = 105.2, expected = Just -1.13 }
    , { func = "lfa", scale = 1168, gender = Male, measurement = 92, expected = Just -1.47 }
    , { func = "lfa", scale = 1278, gender = Female, measurement = 83, expected = Just -3.94 }
    , { func = "lfa", scale = 1394, gender = Male, measurement = 104, expected = Just 0.47 }
    , { func = "lfa", scale = 1350, gender = Female, measurement = 94.4, expected = Just -1.47 }
    , { func = "lfa", scale = 1274, gender = Female, measurement = 98.5, expected = Just -0.11 }
    , { func = "lfa", scale = 1366, gender = Female, measurement = 96.1, expected = Just -1.14 }
    , { func = "lfa", scale = 1325, gender = Male, measurement = 83.5, expected = Just -4.29 }
    , { func = "lfa", scale = 702, gender = Female, measurement = 94, expected = Just 2.65 }
    , { func = "lfa", scale = 124, gender = Male, measurement = 62, expected = Just -0.98 }
    , { func = "lfa", scale = 373, gender = Female, measurement = 100, expected = Just 9.92 }
    , { func = "lfa", scale = 725, gender = Male, measurement = 84, expected = Just -1.2 }
    , { func = "lfa", scale = 222, gender = Female, measurement = 70.2, expected = Just 1.06 }
    , { func = "lfa", scale = 432, gender = Male, measurement = 70.5, expected = Just -3.12 }
    , { func = "lfa", scale = 518, gender = Male, measurement = 73.5, expected = Just -2.94 }
    , { func = "lfa", scale = 546, gender = Female, measurement = 75.2, expected = Just -1.88 }
    , { func = "lfa", scale = 431, gender = Female, measurement = 70, expected = Just -2.44 }
    , { func = "lfa", scale = 467, gender = Male, measurement = 69.5, expected = Just -3.93 }
    , { func = "lfa", scale = 728, gender = Female, measurement = 81, expected = Just -1.66 }
    , { func = "lfa", scale = 569, gender = Female, measurement = 78, expected = Just -1.16 }
    , { func = "lfa", scale = 418, gender = Male, measurement = 77, expected = Just -0.3 }
    , { func = "lfa", scale = 749, gender = Female, measurement = 71, expected = Just -4.68 }
    , { func = "lfa", scale = 32, gender = Female, measurement = 54, expected = Just 0.06 }
    , { func = "lfa", scale = 76, gender = Male, measurement = 55, expected = Just -2.47 }
    , { func = "lfa", scale = 92, gender = Female, measurement = 58, expected = Just -0.88 }
    , { func = "lfa", scale = 397, gender = Male, measurement = 70, expected = Just -2.87 }
    , { func = "lfa", scale = 366, gender = Male, measurement = 68, expected = Just -3.27 }
    , { func = "lfa", scale = 466, gender = Male, measurement = 77, expected = Just -0.97 }
    , { func = "lfa", scale = 615, gender = Male, measurement = 78, expected = Just -2.26 }
    , { func = "lfa", scale = 594, gender = Male, measurement = 80, expected = Just -1.34 }
    , { func = "lfa", scale = 586, gender = Male, measurement = 78, expected = Just -1.98 }
    , { func = "lfa", scale = 648, gender = Male, measurement = 79, expected = Just -2.21 }
    , { func = "lfa", scale = 47, gender = Male, measurement = 55.8, expected = Just -0.52 }
    , { func = "lfa", scale = 106, gender = Female, measurement = 56.7, expected = Just -1.99 }
    , { func = "lfa", scale = 186, gender = Female, measurement = 66.5, expected = Just 0.26 }
    , { func = "lfa", scale = 167, gender = Female, measurement = 58.1, expected = Just -3.03 }
    , { func = "lfa", scale = 158, gender = Female, measurement = 63.5, expected = Just -0.39 }
    , { func = "lfa", scale = 338, gender = Male, measurement = 73.2, expected = Just -0.63 }
    , { func = "lfa", scale = 399, gender = Male, measurement = 81.7, expected = Just 1.91 }
    , { func = "lfa", scale = 401, gender = Female, measurement = 72.5, expected = Just -1.11 }
    , { func = "lfa", scale = 429, gender = Female, measurement = 71.9, expected = Just -1.7 }
    , { func = "lfa", scale = 454, gender = Female, measurement = 76, expected = Just -0.52 }
    , { func = "lfa", scale = 515, gender = Female, measurement = 78.5, expected = Just -0.38 }
    , { func = "lfa", scale = 518, gender = Female, measurement = 76.4, expected = Just -1.15 }
    , { func = "lfa", scale = 494, gender = Female, measurement = 80, expected = Just 0.41 }
    , { func = "lfa", scale = 197, gender = Male, measurement = 76.5, expected = Just 3.78 }
    , { func = "lfa", scale = 574, gender = Male, measurement = 75.7, expected = Just -2.7 }
    , { func = "lfa", scale = 645, gender = Male, measurement = 77.5, expected = Just -2.71 }
    , { func = "lfa", scale = 684, gender = Female, measurement = 80.4, expected = Just -1.47 }
    , { func = "lfa", scale = 734, gender = Male, measurement = 83.6, expected = Just -1.18 }
    , { func = "lfa", scale = 772, gender = Female, measurement = 73, expected = Just -4.22 }
    , { func = "lfa", scale = 779, gender = Female, measurement = 82.5, expected = Just -1.39 }
    , { func = "lfa", scale = 591, gender = Female, measurement = 82, expected = Just -0.05 }
    , { func = "lfa", scale = 583, gender = Male, measurement = 77, expected = Just -2.31 }
    , { func = "lfa", scale = 533, gender = Male, measurement = 79, expected = Just -1.04 }
    , { func = "lfa", scale = 409, gender = Female, measurement = 70.5, expected = Just -1.97 }
    , { func = "lfa", scale = 688, gender = Male, measurement = 81.5, expected = Just -1.71 }
    , { func = "lfa", scale = 908, gender = Male, measurement = 69, expected = Just -6.72 }
    , { func = "lfa", scale = 271, gender = Female, measurement = 70.5, expected = Just 0.2 }
    , { func = "lfa", scale = 481, gender = Male, measurement = 73, expected = Just -2.72 }
    , { func = "lfa", scale = 567, gender = Male, measurement = 75, expected = Just -2.88 }
    , { func = "lfa", scale = 567, gender = Male, measurement = 77, expected = Just -2.15 }
    , { func = "lfa", scale = 153, gender = Female, measurement = 70, expected = Just 2.67 }
    , { func = "lfa", scale = 542, gender = Male, measurement = 84, expected = Just 0.72 }
    , { func = "lfa", scale = 480, gender = Female, measurement = 71, expected = Just -2.64 }
    , { func = "lfa", scale = 545, gender = Female, measurement = 73, expected = Just -2.63 }
    , { func = "lfa", scale = 575, gender = Male, measurement = 75, expected = Just -2.96 }
    , { func = "lfa", scale = 516, gender = Male, measurement = 70, expected = Just -4.25 }
    , { func = "lfa", scale = 484, gender = Male, measurement = 76, expected = Just -1.59 }
    , { func = "lfa", scale = 648, gender = Female, measurement = 63, expected = Just -6.79 }
    , { func = "lfa", scale = 555, gender = Female, measurement = 74.5, expected = Just -2.21 }
    , { func = "lfa", scale = 467, gender = Male, measurement = 78, expected = Just -0.59 }
    , { func = "lfa", scale = 129, gender = Male, measurement = 64.5, expected = Just 0.05 }
    , { func = "lfa", scale = 144, gender = Male, measurement = 81, expected = Just 7.42 }
    , { func = "lfa", scale = 153, gender = Male, measurement = 62.5, expected = Just -1.64 }
    , { func = "lfa", scale = 125, gender = Female, measurement = 61, expected = Just -0.61 }
    , { func = "lfa", scale = 89, gender = Male, measurement = 57, expected = Just -2.06 }
    , { func = "lfa", scale = 131, gender = Female, measurement = 59, expected = Just -1.7 }
    , { func = "lfa", scale = 196, gender = Female, measurement = 61, expected = Just -2.37 }
    , { func = "lfa", scale = 278, gender = Female, measurement = 67, expected = Just -1.37 }
    , { func = "lfa", scale = 289, gender = Male, measurement = 69, expected = Just -1.6 }
    , { func = "lfa", scale = 420, gender = Female, measurement = 71, expected = Just -1.93 }
    , { func = "lfa", scale = 459, gender = Female, measurement = 71.5, expected = Just -2.22 }
    , { func = "lfa", scale = 468, gender = Female, measurement = 73, expected = Just -1.79 }
    , { func = "lfa", scale = 487, gender = Female, measurement = 77, expected = Just -0.57 }
    , { func = "lfa", scale = 491, gender = Male, measurement = 76, expected = Just -1.68 }
    , { func = "lfa", scale = 580, gender = Female, measurement = 86, expected = Just 1.43 }
    , { func = "lfa", scale = 627, gender = Male, measurement = 77, expected = Just -2.72 }
    , { func = "lfa", scale = 662, gender = Female, measurement = 85, expected = Just 0.2 }
    ]


lfaTestData2 : List ZScoreTestCase
lfaTestData2 =
    [ { func = "lfa", scale = 669, gender = Female, measurement = 83, expected = Just -0.51 }
    , { func = "lfa", scale = 674, gender = Female, measurement = 82, expected = Just -0.87 }
    , { func = "lfa", scale = 672, gender = Male, measurement = 82, expected = Just -1.4 }
    , { func = "lfa", scale = 742, gender = Female, measurement = 84, expected = Just -0.63 }
    , { func = "lfa", scale = 720, gender = Male, measurement = 83.5, expected = Just -1.32 }
    , { func = "lfa", scale = 722, gender = Female, measurement = 81.7, expected = Just -1.39 }
    , { func = "lfa", scale = 670, gender = Female, measurement = 78.1, expected = Just -2.09 }
    , { func = "lfa", scale = 739, gender = Male, measurement = 83.5, expected = Just -1.26 }
    , { func = "lfa", scale = 643, gender = Female, measurement = 81.3, expected = Just -0.81 }
    , { func = "lfa", scale = 580, gender = Male, measurement = 80, expected = Just -1.2 }
    , { func = "lfa", scale = 518, gender = Female, measurement = 75.1, expected = Just -1.61 }
    , { func = "lfa", scale = 500, gender = Male, measurement = 77.5, expected = Just -1.21 }
    , { func = "lfa", scale = 372, gender = Male, measurement = 72.5, expected = Just -1.47 }
    , { func = "lfa", scale = 380, gender = Male, measurement = 74, expected = Just -0.96 }
    , { func = "lfa", scale = 380, gender = Male, measurement = 74, expected = Just -0.96 }
    , { func = "lfa", scale = 328, gender = Female, measurement = 69, expected = Just -1.39 }
    , { func = "lfa", scale = 293, gender = Female, measurement = 63, expected = Just -3.26 }
    , { func = "lfa", scale = 283, gender = Female, measurement = 67, expected = Just -1.46 }
    , { func = "lfa", scale = 198, gender = Female, measurement = 63.9, expected = Just -1.15 }
    , { func = "lfa", scale = 158, gender = Female, measurement = 60.7, expected = Just -1.65 }
    , { func = "lfa", scale = 124, gender = Male, measurement = 61, expected = Just -1.46 }
    , { func = "lfa", scale = 67, gender = Female, measurement = 54.5, expected = Just -1.54 }
    , { func = "lfa", scale = 111, gender = Male, measurement = 58, expected = Just -2.46 }
    , { func = "lfa", scale = 127, gender = Female, measurement = 59.5, expected = Just -1.35 }
    , { func = "lfa", scale = 432, gender = Male, measurement = 73, expected = Just -2.12 }
    , { func = "lfa", scale = 401, gender = Male, measurement = 69.5, expected = Just -3.13 }
    , { func = "lfa", scale = 501, gender = Male, measurement = 78, expected = Just -1.03 }
    , { func = "lfa", scale = 605, gender = Female, measurement = 80, expected = Just -0.86 }
    , { func = "lfa", scale = 650, gender = Male, measurement = 80.5, expected = Just -1.71 }
    , { func = "lfa", scale = 629, gender = Male, measurement = 80, expected = Just -1.69 }
    , { func = "lfa", scale = 621, gender = Male, measurement = 78, expected = Just -2.32 }
    , { func = "lfa", scale = 683, gender = Male, measurement = 80, expected = Just -2.18 }
    , { func = "lfa", scale = 1953, gender = Male, measurement = 108, expected = Just -0.84 }
    , { func = "lfa", scale = 2023, gender = Male, measurement = 103.5, expected = Just -2.03 }
    , { func = "lfa", scale = 1155, gender = Male, measurement = 99, expected = Just 0.44 }
    , { func = "lfa", scale = 1964, gender = Female, measurement = 96, expected = Just -3.16 }
    , { func = "lfa", scale = 2389, gender = Male, measurement = 103.1, expected = Just -3.13 }
    , { func = "lfa", scale = 1399, gender = Male, measurement = 98, expected = Just -1.01 }
    , { func = "lfa", scale = 1732, gender = Male, measurement = 104, expected = Just -0.94 }
    , { func = "lfa", scale = 1766, gender = Female, measurement = 107.5, expected = Just -0.19 }
    , { func = "lfa", scale = 2165, gender = Female, measurement = 106.5, expected = Just -1.61 }
    , { func = "lfa", scale = 1946, gender = Female, measurement = 109, expected = Just -0.44 }
    , { func = "lfa", scale = 2280, gender = Female, measurement = 110.5, expected = Just -1.16 }
    , { func = "lfa", scale = 1757, gender = Female, measurement = 99.9, expected = Just -1.78 }
    , { func = "lfa", scale = 1847, gender = Male, measurement = 96.5, expected = Just -2.97 }
    , { func = "lfa", scale = 1951, gender = Female, measurement = 108.5, expected = Just -0.56 }
    , { func = "lfa", scale = 1997, gender = Female, measurement = 108.6, expected = Just -0.69 }
    , { func = "lfa", scale = 2020, gender = Male, measurement = 107, expected = Just -1.28 }
    , { func = "lfa", scale = 1846, gender = Female, measurement = 106.5, expected = Just -0.68 }
    , { func = "lfa", scale = 1978, gender = Male, measurement = 111, expected = Just -0.29 }
    , { func = "lfa", scale = 1599, gender = Male, measurement = 101.3, expected = Just -1.04 }
    , { func = "lfa", scale = 1933, gender = Male, measurement = 104.7, expected = Just -1.48 }
    , { func = "lfa", scale = 1871, gender = Female, measurement = 110, expected = Just 0.03 }
    , { func = "lfa", scale = 1676, gender = Male, measurement = 104, expected = Just -0.73 }
    , { func = "lfa", scale = 1913, gender = Male, measurement = 108, expected = Just -0.7 }
    , { func = "lfa", scale = 1282, gender = Male, measurement = 92, expected = Just -2 }
    , { func = "lfa", scale = 1952, gender = Female, measurement = 100.5, expected = Just -2.2 }
    , { func = "lfa", scale = 2013, gender = Female, measurement = 106.3, expected = Just -1.2 }
    , { func = "lfa", scale = 1802, gender = Female, measurement = 107.2, expected = Just -0.38 }
    , { func = "lfa", scale = 1752, gender = Female, measurement = 101.4, expected = Just -1.44 }
    , { func = "lfa", scale = 1866, gender = Male, measurement = 113.2, expected = Just 0.6 }
    , { func = "lfa", scale = 2289, gender = Male, measurement = 106.1, expected = Just -2.27 }
    , { func = "lfa", scale = 1859, gender = Male, measurement = 106.5, expected = Just -0.83 }
    , { func = "lfa", scale = 2126, gender = Female, measurement = 104, expected = Just -2 }
    , { func = "lfa", scale = 1975, gender = Male, measurement = 99, expected = Just -2.83 }
    , { func = "lfa", scale = 1956, gender = Male, measurement = 102, expected = Just -2.13 }
    , { func = "lfa", scale = 1872, gender = Male, measurement = 102, expected = Just -1.85 }
    , { func = "lfa", scale = 1970, gender = Male, measurement = 102.2, expected = Just -2.13 }
    , { func = "lfa", scale = 2067, gender = Male, measurement = 111, expected = Just -0.6 }
    , { func = "lfa", scale = 1833, gender = Male, measurement = 105, expected = Just -1.09 }
    , { func = "lfa", scale = 1756, gender = Male, measurement = 105, expected = Just -0.81 }
    , { func = "lfa", scale = 2040, gender = Female, measurement = 104.5, expected = Just -1.65 }
    , { func = "lfa", scale = 2301, gender = Male, measurement = 114.3, expected = Just -0.68 }
    , { func = "lfa", scale = 1696, gender = Female, measurement = 105, expected = Just -0.46 }
    , { func = "lfa", scale = 2050, gender = Female, measurement = 110.5, expected = Just -0.47 }
    , { func = "lfa", scale = 2285, gender = Female, measurement = 116, expected = Just -0.11 }
    , { func = "lfa", scale = 1979, gender = Male, measurement = 106, expected = Just -1.36 }
    , { func = "lfa", scale = 1617, gender = Female, measurement = 102.5, expected = Just -0.71 }
    , { func = "lfa", scale = 1697, gender = Female, measurement = 101.4, expected = Just -1.25 }
    , { func = "lfa", scale = 1388, gender = Female, measurement = 97, expected = Just -1.02 }
    , { func = "lfa", scale = 1328, gender = Male, measurement = 101.8, expected = Just 0.24 }
    , { func = "lfa", scale = 1923, gender = Female, measurement = 107, expected = Just -0.77 }
    , { func = "lfa", scale = 1673, gender = Female, measurement = 105.7, expected = Just -0.22 }
    , { func = "lfa", scale = 1736, gender = Female, measurement = 95.3, expected = Just -2.7 }
    , { func = "lfa", scale = 1428, gender = Female, measurement = 99, expected = Just -0.72 }
    , { func = "lfa", scale = 1936, gender = Male, measurement = 110.2, expected = Just -0.31 }
    , { func = "lfa", scale = 1778, gender = Female, measurement = 96.4, expected = Just -2.59 }
    , { func = "lfa", scale = 1525, gender = Female, measurement = 103.3, expected = Just -0.15 }
    , { func = "lfa", scale = 1630, gender = Female, measurement = 106.3, expected = Just 0.08 }
    , { func = "lfa", scale = 1829, gender = Female, measurement = 100.7, expected = Just -1.84 }
    , { func = "lfa", scale = 1974, gender = Female, measurement = 107.4, expected = Just -0.86 }
    , { func = "lfa", scale = 1858, gender = Female, measurement = 95.9, expected = Just -2.87 }
    , { func = "lfa", scale = 1499, gender = Male, measurement = 97.2, expected = Just -1.61 }
    , { func = "lfa", scale = 1532, gender = Female, measurement = 94.5, expected = Just -2.18 }
    , { func = "lfa", scale = 1872, gender = Male, measurement = 98.9, expected = Just -2.52 }
    , { func = "lfa", scale = 1624, gender = Male, measurement = 98.4, expected = Just -1.8 }
    , { func = "lfa", scale = 1339, gender = Female, measurement = 92.6, expected = Just -1.86 }
    , { func = "lfa", scale = 1237, gender = Male, measurement = 94.3, expected = Just -1.21 }
    , { func = "lfa", scale = 1839, gender = Female, measurement = 117, expected = Just 1.54 }
    , { func = "lfa", scale = 1265, gender = Male, measurement = 97.9, expected = Just -0.43 }
    , { func = "lfa", scale = 1021, gender = Male, measurement = 87.8, expected = Just -1.85 }
    , { func = "lfa", scale = 1561, gender = Male, measurement = 108, expected = Just 0.66 }
    , { func = "lfa", scale = 1228, gender = Male, measurement = 101.4, expected = Just 0.66 }
    , { func = "lfa", scale = 1970, gender = Female, measurement = 112, expected = Just 0.1 }
    , { func = "lfa", scale = 1843, gender = Male, measurement = 101, expected = Just -1.99 }
    , { func = "lfa", scale = 1803, gender = Male, measurement = 96, expected = Just -2.94 }
    , { func = "lfa", scale = 1580, gender = Female, measurement = 99.4, expected = Just -1.26 }
    , { func = "lfa", scale = 1311, gender = Male, measurement = 111.3, expected = Just 2.7 }
    , { func = "lfa", scale = 1805, gender = Male, measurement = 109.2, expected = Just -0.08 }
    , { func = "lfa", scale = 1640, gender = Male, measurement = 100.4, expected = Just -1.41 }
    , { func = "lfa", scale = 2024, gender = Male, measurement = 104.8, expected = Just -1.76 }
    , { func = "lfa", scale = 1733, gender = Male, measurement = 90.4, expected = Just -3.96 }
    , { func = "lfa", scale = 1821, gender = Male, measurement = 103.1, expected = Just -1.46 }
    , { func = "lfa", scale = 1953, gender = Female, measurement = 104, expected = Just -1.49 }
    , { func = "lfa", scale = 1991, gender = Female, measurement = 108.3, expected = Just -0.73 }
    , { func = "lfa", scale = 1922, gender = Male, measurement = 117.4, expected = Just 1.29 }
    , { func = "lfa", scale = 1666, gender = Female, measurement = 109.1, expected = Just 0.55 }
    , { func = "lfa", scale = 1662, gender = Female, measurement = 106.8, expected = Just 0.06 }
    , { func = "lfa", scale = 1976, gender = Male, measurement = 102.3, expected = Just -2.13 }
    , { func = "lfa", scale = 1981, gender = Female, measurement = 107, expected = Just -0.96 }
    , { func = "lfa", scale = 1976, gender = Female, measurement = 102, expected = Just -1.97 }
    , { func = "lfa", scale = 1925, gender = Male, measurement = 108, expected = Just -0.74 }
    , { func = "lfa", scale = 1937, gender = Female, measurement = 106.8, expected = Just -0.86 }
    , { func = "lfa", scale = 1843, gender = Female, measurement = 116.1, expected = Just 1.34 }
    , { func = "lfa", scale = 1475, gender = Female, measurement = 92.7, expected = Just -2.38 }
    , { func = "lfa", scale = 1272, gender = Male, measurement = 95.1, expected = Just -1.17 }
    , { func = "lfa", scale = 1785, gender = Female, measurement = 97.3, expected = Just -2.42 }
    , { func = "lfa", scale = 1997, gender = Male, measurement = 108, expected = Just -0.99 }
    , { func = "lfa", scale = 1868, gender = Female, measurement = 100, expected = Just -2.05 }
    , { func = "lfa", scale = 1703, gender = Male, measurement = 99.5, expected = Just -1.84 }
    , { func = "lfa", scale = 2020, gender = Female, measurement = 109.8, expected = Just -0.52 }
    , { func = "lfa", scale = 1588, gender = Female, measurement = 106, expected = Just 0.19 }
    , { func = "lfa", scale = 1116, gender = Male, measurement = 65.6, expected = Just -8.27 }
    , { func = "lfa", scale = 1313, gender = Female, measurement = 100.3, expected = Just 0.13 }
    , { func = "lfa", scale = 1436, gender = Male, measurement = 98.3, expected = Just -1.1 }
    , { func = "lfa", scale = 1565, gender = Male, measurement = 99.1, expected = Just -1.42 }
    , { func = "lfa", scale = 986, gender = Female, measurement = 93, expected = Just 0.14 }
    , { func = "lfa", scale = 1880, gender = Female, measurement = 103.6, expected = Just -1.33 }
    , { func = "lfa", scale = 1562, gender = Male, measurement = 103, expected = Just -0.51 }
    , { func = "lfa", scale = 1300, gender = Male, measurement = 97, expected = Just -0.82 }
    , { func = "lfa", scale = 1127, gender = Male, measurement = 95.3, expected = Just -0.39 }
    , { func = "lfa", scale = 1572, gender = Male, measurement = 99, expected = Just -1.47 }
    , { func = "lfa", scale = 1459, gender = Female, measurement = 99, expected = Just -0.86 }
    , { func = "lfa", scale = 1546, gender = Female, measurement = 98.7, expected = Just -1.28 }
    , { func = "lfa", scale = 1239, gender = Female, measurement = 91.5, expected = Just -1.67 }
    , { func = "lfa", scale = 1967, gender = Female, measurement = 104.5, expected = Just -1.43 }
    , { func = "lfa", scale = 1386, gender = Female, measurement = 106.7, expected = Just 1.29 }
    , { func = "lfa", scale = 1686, gender = Female, measurement = 108.2, expected = Just 0.27 }
    , { func = "lfa", scale = 2012, gender = Male, measurement = 101.2, expected = Just -2.48 }
    , { func = "lfa", scale = 1611, gender = Female, measurement = 93.6, expected = Just -2.66 }
    , { func = "lfa", scale = 1962, gender = Male, measurement = 96.5, expected = Just -3.32 }
    , { func = "lfa", scale = 1634, gender = Female, measurement = 102.1, expected = Just -0.86 }
    , { func = "lfa", scale = 1467, gender = Male, measurement = 100.7, expected = Just -0.65 }
    , { func = "lfa", scale = 1690, gender = Female, measurement = 96, expected = Just -2.4 }
    , { func = "lfa", scale = 1310, gender = Male, measurement = 92, expected = Just -2.11 }
    , { func = "lfa", scale = 1408, gender = Female, measurement = 97, expected = Just -1.11 }
    , { func = "lfa", scale = 956, gender = Female, measurement = 96.6, expected = Just 1.35 }
    , { func = "lfa", scale = 1309, gender = Female, measurement = 88.7, expected = Just -2.67 }
    , { func = "lfa", scale = 1085, gender = Male, measurement = 89, expected = Just -1.86 }
    , { func = "lfa", scale = 1150, gender = Male, measurement = 90, expected = Just -1.91 }
    , { func = "lfa", scale = 1236, gender = Male, measurement = 91.7, expected = Just -1.87 }
    , { func = "lfa", scale = 961, gender = Male, measurement = 91.3, expected = Just -0.51 }
    , { func = "lfa", scale = 244, gender = Male, measurement = 67.1, expected = Just -1.6 }
    , { func = "lfa", scale = 363, gender = Male, measurement = 67.8, expected = Just -3.31 }
    , { func = "lfa", scale = 360, gender = Female, measurement = 80, expected = Just 2.41 }
    , { func = "lfa", scale = 424, gender = Male, measurement = 71.5, expected = Just -2.62 }
    , { func = "lfa", scale = 402, gender = Male, measurement = 72.4, expected = Just -1.95 }
    , { func = "lfa", scale = 579, gender = Female, measurement = 79.2, expected = Just -0.86 }
    , { func = "lfa", scale = 492, gender = Male, measurement = 73, expected = Just -2.85 }
    , { func = "lfa", scale = 730, gender = Male, measurement = 83, expected = Just -1.57 }
    , { func = "lfa", scale = 430, gender = Female, measurement = 75.6, expected = Just -0.35 }
    , { func = "lfa", scale = 689, gender = Male, measurement = 82.3, expected = Just -1.45 }
    , { func = "lfa", scale = 501, gender = Female, measurement = 75.7, expected = Just -1.21 }
    , { func = "lfa", scale = 432, gender = Male, measurement = 72.5, expected = Just -2.32 }
    , { func = "lfa", scale = 858, gender = Male, measurement = 90, expected = Just -0.17 }
    , { func = "lfa", scale = 1508, gender = Female, measurement = 91.2, expected = Just -2.85 }
    , { func = "lfa", scale = 1508, gender = Male, measurement = 95.1, expected = Just -2.14 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 106.2, expected = Just -0.77 }
    , { func = "lfa", scale = 1567, gender = Female, measurement = 102.7, expected = Just -0.46 }
    , { func = "lfa", scale = 1508, gender = Female, measurement = 98.2, expected = Just -1.24 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 100.2, expected = Just -2.02 }
    , { func = "lfa", scale = 1508, gender = Male, measurement = 98.5, expected = Just -1.34 }
    , { func = "lfa", scale = 986, gender = Female, measurement = 104.3, expected = Just 3.24 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 97.2, expected = Just -2.65 }
    , { func = "lfa", scale = 1508, gender = Female, measurement = 102, expected = Just -0.37 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 112.3, expected = Just 0.5 }
    , { func = "lfa", scale = 1724, gender = Male, measurement = 109.3, expected = Just 0.26 }
    , { func = "lfa", scale = 1659, gender = Female, measurement = 96.7, expected = Just -2.14 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 104.3, expected = Just -1.17 }
    , { func = "lfa", scale = 1873, gender = Male, measurement = 102.3, expected = Just -1.79 }
    , { func = "lfa", scale = 1508, gender = Female, measurement = 96.3, expected = Just -1.68 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 107.1, expected = Just -0.58 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 106, expected = Just -0.81 }
    , { func = "lfa", scale = 1873, gender = Female, measurement = 111.2, expected = Just 0.27 }
    , { func = "lfa", scale = 1764, gender = Female, measurement = 103.5, expected = Just -1.03 }
    , { func = "lfa", scale = 1812, gender = Male, measurement = 95.7, expected = Just -3.03 }
    , { func = "lfa", scale = 1839, gender = Male, measurement = 113, expected = Just 0.6 }
    , { func = "lfa", scale = 1669, gender = Female, measurement = 99, expected = Just -1.67 }
    , { func = "lfa", scale = 1786, gender = Male, measurement = 95.5, expected = Just -3 }
    , { func = "lfa", scale = 1772, gender = Male, measurement = 99, expected = Just -2.19 }
    , { func = "lfa", scale = 1886, gender = Male, measurement = 98.3, expected = Just -2.7 }
    , { func = "lfa", scale = 1891, gender = Female, measurement = 104.9, expected = Just -1.1 }
    , { func = "lfa", scale = 1935, gender = Female, measurement = 105, expected = Just -1.22 }
    , { func = "lfa", scale = 1518, gender = Female, measurement = 97.8, expected = Just -1.38 }
    , { func = "lfa", scale = 1775, gender = Female, measurement = 108.5, expected = Just -0.01 }
    , { func = "lfa", scale = 1757, gender = Male, measurement = 99.3, expected = Just -2.07 }
    , { func = "lfa", scale = 1914, gender = Male, measurement = 101.3, expected = Just -2.14 }
    , { func = "lfa", scale = 1914, gender = Male, measurement = 101.5, expected = Just -2.1 }
    , { func = "lfa", scale = 2025, gender = Male, measurement = 105, expected = Just -1.72 }
    , { func = "lfa", scale = 1914, gender = Male, measurement = 101.3, expected = Just -2.14 }
    , { func = "lfa", scale = 1899, gender = Male, measurement = 99, expected = Just -2.59 }
    , { func = "lfa", scale = 1764, gender = Female, measurement = 108.7, expected = Just 0.08 }
    , { func = "lfa", scale = 1625, gender = Male, measurement = 99, expected = Just -1.67 }
    , { func = "lfa", scale = 1670, gender = Male, measurement = 100, expected = Just -1.61 }
    , { func = "lfa", scale = 1972, gender = Male, measurement = 110.8, expected = Just -0.31 }
    , { func = "lfa", scale = 1739, gender = Male, measurement = 113.4, expected = Just 1.11 }
    , { func = "lfa", scale = 1582, gender = Male, measurement = 97.9, expected = Just -1.76 }
    , { func = "lfa", scale = 1933, gender = Female, measurement = 96.8, expected = Just -2.91 }
    , { func = "lfa", scale = 1441, gender = Female, measurement = 94.5, expected = Just -1.83 }
    , { func = "lfa", scale = 1901, gender = Female, measurement = 101.4, expected = Just -1.86 }
    , { func = "lfa", scale = 1337, gender = Female, measurement = 90.1, expected = Just -2.45 }
    , { func = "lfa", scale = 1582, gender = Female, measurement = 99.1, expected = Just -1.33 }
    , { func = "lfa", scale = 1706, gender = Female, measurement = 103.3, expected = Just -0.87 }
    , { func = "lfa", scale = 1750, gender = Female, measurement = 108.7, expected = Just 0.13 }
    , { func = "lfa", scale = 1731, gender = Male, measurement = 106.7, expected = Just -0.34 }
    , { func = "lfa", scale = 1654, gender = Male, measurement = 103.5, expected = Just -0.76 }
    , { func = "lfa", scale = 1874, gender = Female, measurement = 100, expected = Just -2.07 }
    , { func = "lfa", scale = 1509, gender = Female, measurement = 102.3, expected = Just -0.31 }
    , { func = "lfa", scale = 1886, gender = Male, measurement = 104.9, expected = Just -1.27 }
    , { func = "lfa", scale = 1710, gender = Male, measurement = 103.5, expected = Just -0.97 }
    , { func = "lfa", scale = 1985, gender = Male, measurement = 119.7, expected = Just 1.52 }
    , { func = "lfa", scale = 716, gender = Male, measurement = 82.5, expected = Just -1.62 }
    , { func = "lfa", scale = 936, gender = Male, measurement = 70, expected = Just -6.52 }
    , { func = "lfa", scale = 299, gender = Female, measurement = 723, expected = Just 265.07 }
    , { func = "lfa", scale = 509, gender = Male, measurement = 73, expected = Just -3.03 }
    , { func = "lfa", scale = 595, gender = Male, measurement = 74, expected = Just -3.51 }
    , { func = "lfa", scale = 623, gender = Female, measurement = 77, expected = Just -2.03 }
    , { func = "lfa", scale = 570, gender = Male, measurement = 84, expected = Just 0.37 }
    , { func = "lfa", scale = 508, gender = Female, measurement = 72, expected = Just -2.59 }
    , { func = "lfa", scale = 336, gender = Male, measurement = 70.5, expected = Just -1.75 }
    , { func = "lfa", scale = 573, gender = Female, measurement = 73, expected = Just -2.9 }
    , { func = "lfa", scale = 603, gender = Male, measurement = 75, expected = Just -3.22 }
    , { func = "lfa", scale = 544, gender = Male, measurement = 70.3, expected = Just -4.4 }
    , { func = "lfa", scale = 512, gender = Male, measurement = 76.5, expected = Just -1.74 }
    , { func = "lfa", scale = 676, gender = Female, measurement = 82, expected = Just -0.89 }
    , { func = "lfa", scale = 646, gender = Female, measurement = 79, expected = Just -1.58 }
    , { func = "lfa", scale = 583, gender = Female, measurement = 75.3, expected = Just -2.21 }
    , { func = "lfa", scale = 495, gender = Male, measurement = 78.5, expected = Just -0.76 }
    , { func = "lfa", scale = 157, gender = Male, measurement = 65, expected = Just -0.56 }
    , { func = "lfa", scale = 181, gender = Male, measurement = 62.5, expected = Just -2.36 }
    , { func = "lfa", scale = 153, gender = Female, measurement = 62.1, expected = Just -0.89 }
    , { func = "lfa", scale = 56, gender = Male, measurement = 57.5, expected = Just -0.2 }
    , { func = "lfa", scale = 22, gender = Female, measurement = 49, expected = Just -1.86 }
    , { func = "lfa", scale = 105, gender = Male, measurement = 58, expected = Just -2.23 }
    , { func = "lfa", scale = 110, gender = Male, measurement = 60.5, expected = Just -1.2 }
    , { func = "lfa", scale = 249, gender = Female, measurement = 71, expected = Just 0.84 }
    , { func = "lfa", scale = 221, gender = Female, measurement = 67.4, expected = Just -0.12 }
    , { func = "lfa", scale = 401, gender = Male, measurement = 74.6, expected = Just -1.03 }
    , { func = "lfa", scale = 462, gender = Male, measurement = 83.2, expected = Just 1.52 }
    , { func = "lfa", scale = 464, gender = Female, measurement = 75.5, expected = Just -0.83 }
    , { func = "lfa", scale = 492, gender = Female, measurement = 73.8, expected = Just -1.78 }
    , { func = "lfa", scale = 517, gender = Female, measurement = 79.4, expected = Just -0.09 }
    , { func = "lfa", scale = 578, gender = Female, measurement = 81, expected = Just -0.24 }
    , { func = "lfa", scale = 581, gender = Female, measurement = 78.2, expected = Just -1.22 }
    , { func = "lfa", scale = 557, gender = Female, measurement = 81.5, expected = Just 0.17 }
    , { func = "lfa", scale = 260, gender = Male, measurement = 78.8, expected = Just 3.35 }
    , { func = "lfa", scale = 637, gender = Male, measurement = 78.6, expected = Just -2.25 }
    , { func = "lfa", scale = 708, gender = Male, measurement = 79.1, expected = Just -2.68 }
    , { func = "lfa", scale = 1735, gender = Male, measurement = 67, expected = Just -9.13 }
    , { func = "lfa", scale = 1394, gender = Male, measurement = 58, expected = Just -10.72 }
    , { func = "lfa", scale = 1913, gender = Female, measurement = 75, expected = Just -7.36 }
    , { func = "lfa", scale = 158, gender = Female, measurement = 61, expected = Just -1.51 }
    , { func = "lfa", scale = 218, gender = Female, measurement = 65, expected = Just -1.09 }
    , { func = "lfa", scale = 523, gender = Male, measurement = 77, expected = Just -1.67 }
    , { func = "lfa", scale = 492, gender = Male, measurement = 72, expected = Just -3.23 }
    , { func = "lfa", scale = 592, gender = Male, measurement = 81, expected = Just -0.96 }
    , { func = "lfa", scale = 696, gender = Female, measurement = 83, expected = Just -0.76 }
    , { func = "lfa", scale = 712, gender = Male, measurement = 80, expected = Just -2.41 }
    , { func = "lfa", scale = 717, gender = Female, measurement = 84, expected = Just -0.63 }
    , { func = "lfa", scale = 709, gender = Male, measurement = 79, expected = Just -2.72 }
    , { func = "lfa", scale = 659, gender = Male, measurement = 81.5, expected = Just -1.45 }
    , { func = "lfa", scale = 659, gender = Male, measurement = 81.5, expected = Just -1.45 }
    , { func = "lfa", scale = 535, gender = Female, measurement = 72.5, expected = Just -2.7 }
    ]


wfhTestData : List ZScoreTestCase
wfhTestData =
    [ { func = "wfh", scale = 100, gender = Female, measurement = 15.8, expected = Just 0.41 }
    , { func = "wfh", scale = 100, gender = Female, measurement = 16, expected = Just 0.54 }
    , { func = "wfh", scale = 100, gender = Female, measurement = 16.7, expected = Just 1.0 }
    , { func = "wfh", scale = 100, gender = Female, measurement = 17, expected = Just 1.19 }
    , { func = "wfh", scale = 100, gender = Female, measurement = 17.4, expected = Just 1.43 }
    , { func = "wfh", scale = 100, gender = Male, measurement = 16.4, expected = Just 0.79 }
    , { func = "wfh", scale = 100, gender = Male, measurement = 16.6, expected = Just 0.93 }
    , { func = "wfh", scale = 100, gender = Male, measurement = 17.5, expected = Just 1.55 }
    , { func = "wfh", scale = 100, gender = Male, measurement = 18.6, expected = Just 2.25 }
    , { func = "wfh", scale = 100.2, gender = Female, measurement = 17, expected = Just 1.15 }
    , { func = "wfh", scale = 100.3, gender = Female, measurement = 19.4, expected = Just 2.49 }
    , { func = "wfh", scale = 100.4, gender = Male, measurement = 17.4, expected = Just 1.4 }
    , { func = "wfh", scale = 100.5, gender = Female, measurement = 15, expected = Just -0.27 }
    , { func = "wfh", scale = 100.5, gender = Female, measurement = 15.4, expected = Just 0.02 }
    , { func = "wfh", scale = 100.5, gender = Female, measurement = 16, expected = Just 0.44 }
    , { func = "wfh", scale = 100.5, gender = Male, measurement = 16.1, expected = Just 0.46 }
    , { func = "wfh", scale = 100.5, gender = Male, measurement = 16.4, expected = Just 0.68 }
    , { func = "wfh", scale = 100.5, gender = Male, measurement = 16.7, expected = Just 0.89 }
    , { func = "wfh", scale = 100.5, gender = Male, measurement = 17.6, expected = Just 1.51 }
    , { func = "wfh", scale = 100.5, gender = Male, measurement = 18.4, expected = Just 2.02 }
    , { func = "wfh", scale = 100.7, gender = Female, measurement = 17.4, expected = Just 1.29 }
    , { func = "wfh", scale = 100.7, gender = Male, measurement = 16.5, expected = Just 0.71 }
    , { func = "wfh", scale = 101, gender = Female, measurement = 16.4, expected = Just 0.6 }
    , { func = "wfh", scale = 101, gender = Male, measurement = 14.5, expected = Just -0.93 }
    , { func = "wfh", scale = 101, gender = Male, measurement = 17.2, expected = Just 1.13 }
    , { func = "wfh", scale = 101, gender = Male, measurement = 18.7, expected = Just 2.09 }
    , { func = "wfh", scale = 101.1, gender = Female, measurement = 15.6, expected = Just 0.04 }
    , { func = "wfh", scale = 101.2, gender = Male, measurement = 14.5, expected = Just -0.97 }
    , { func = "wfh", scale = 101.2, gender = Male, measurement = 15.3, expected = Just -0.31 }
    , { func = "wfh", scale = 101.2, gender = Male, measurement = 17.3, expected = Just 1.15 }
    , { func = "wfh", scale = 101.3, gender = Male, measurement = 15.3, expected = Just -0.33 }
    , { func = "wfh", scale = 101.3, gender = Male, measurement = 16.2, expected = Just 0.36 }
    , { func = "wfh", scale = 101.3, gender = Male, measurement = 16.2, expected = Just 0.36 }
    , { func = "wfh", scale = 101.4, gender = Female, measurement = 14, expected = Just -1.24 }
    , { func = "wfh", scale = 101.4, gender = Female, measurement = 16.5, expected = Just 0.58 }
    , { func = "wfh", scale = 101.4, gender = Female, measurement = 17.6, expected = Just 1.27 }
    , { func = "wfh", scale = 101.4, gender = Male, measurement = 18.1, expected = Just 1.63 }
    , { func = "wfh", scale = 101.5, gender = Female, measurement = 15.1, expected = Just -0.4 }
    , { func = "wfh", scale = 101.5, gender = Female, measurement = 15.6, expected = Just -0.05 }
    , { func = "wfh", scale = 101.5, gender = Male, measurement = 15.5, expected = Just -0.22 }
    , { func = "wfh", scale = 101.7, gender = Male, measurement = 15.2, expected = Just -0.5 }
    , { func = "wfh", scale = 101.8, gender = Male, measurement = 16.1, expected = Just 0.17 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 13.9, expected = Just -1.45 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 14.6, expected = Just -0.89 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 14.8, expected = Just -0.74 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 15.3, expected = Just -0.37 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 16.5, expected = Just 0.46 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 17, expected = Just 0.78 }
    , { func = "wfh", scale = 102, gender = Female, measurement = 18.5, expected = Just 1.66 }
    , { func = "wfh", scale = 102, gender = Male, measurement = 14, expected = Just -1.59 }
    , { func = "wfh", scale = 102, gender = Male, measurement = 14.7, expected = Just -0.98 }
    , { func = "wfh", scale = 102, gender = Male, measurement = 16.1, expected = Just 0.13 }
    , { func = "wfh", scale = 102, gender = Male, measurement = 16.5, expected = Just 0.42 }
    , { func = "wfh", scale = 102, gender = Male, measurement = 18.3, expected = Just 1.62 }
    , { func = "wfh", scale = 102.1, gender = Female, measurement = 14.1, expected = Just -1.31 }
    , { func = "wfh", scale = 102.2, gender = Male, measurement = 15.1, expected = Just -0.69 }
    , { func = "wfh", scale = 102.3, gender = Female, measurement = 16.7, expected = Just 0.53 }
    , { func = "wfh", scale = 102.3, gender = Male, measurement = 15.9, expected = Just -0.09 }
    , { func = "wfh", scale = 102.3, gender = Male, measurement = 16.8, expected = Just 0.56 }
    , { func = "wfh", scale = 102.5, gender = Female, measurement = 16.1, expected = Just 0.09 }
    , { func = "wfh", scale = 102.5, gender = Female, measurement = 16.5, expected = Just 0.35 }
    , { func = "wfh", scale = 102.5, gender = Male, measurement = 16.4, expected = Just 0.23 }
    , { func = "wfh", scale = 102.7, gender = Female, measurement = 17.3, expected = Just 0.82 }
    , { func = "wfh", scale = 102.7, gender = Female, measurement = 17.8, expected = Just 1.12 }
    , { func = "wfh", scale = 103, gender = Female, measurement = 15.1, expected = Just -0.73 }
    , { func = "wfh", scale = 103, gender = Female, measurement = 17.6, expected = Just 0.94 }
    , { func = "wfh", scale = 103, gender = Female, measurement = 18.4, expected = Just 1.4 }
    , { func = "wfh", scale = 103, gender = Male, measurement = 16.2, expected = Just -0.02 }
    , { func = "wfh", scale = 103, gender = Male, measurement = 16.8, expected = Just 0.41 }
    , { func = "wfh", scale = 103, gender = Male, measurement = 17.3, expected = Just 0.75 }
    , { func = "wfh", scale = 103, gender = Male, measurement = 18.8, expected = Just 1.71 }
    , { func = "wfh", scale = 103.1, gender = Male, measurement = 16.4, expected = Just 0.1 }
    , { func = "wfh", scale = 103.1, gender = Male, measurement = 17.2, expected = Just 0.66 }
    , { func = "wfh", scale = 103.3, gender = Female, measurement = 15.8, expected = Just -0.29 }
    , { func = "wfh", scale = 103.3, gender = Female, measurement = 18.8, expected = Just 1.56 }
    , { func = "wfh", scale = 103.5, gender = Female, measurement = 16.8, expected = Just 0.34 }
    , { func = "wfh", scale = 103.5, gender = Female, measurement = 17.3, expected = Just 0.65 }
    , { func = "wfh", scale = 103.5, gender = Female, measurement = 17.3, expected = Just 0.65 }
    , { func = "wfh", scale = 103.5, gender = Female, measurement = 17.6, expected = Just 0.83 }
    , { func = "wfh", scale = 103.5, gender = Female, measurement = 18.1, expected = Just 1.13 }
    , { func = "wfh", scale = 103.5, gender = Female, measurement = 22, expected = Just 3.1 }
    , { func = "wfh", scale = 103.5, gender = Male, measurement = 15.4, expected = Just -0.74 }
    , { func = "wfh", scale = 103.5, gender = Male, measurement = 15.6, expected = Just -0.59 }
    , { func = "wfh", scale = 103.5, gender = Male, measurement = 16.6, expected = Just 0.16 }
    , { func = "wfh", scale = 103.5, gender = Male, measurement = 17.5, expected = Just 0.78 }
    , { func = "wfh", scale = 103.6, gender = Female, measurement = 14.8, expected = Just -1.08 }
    , { func = "wfh", scale = 104, gender = Female, measurement = 15.2, expected = Just -0.87 }
    , { func = "wfh", scale = 104, gender = Female, measurement = 15.6, expected = Just -0.58 }
    , { func = "wfh", scale = 104, gender = Female, measurement = 15.8, expected = Just -0.44 }
    , { func = "wfh", scale = 104, gender = Female, measurement = 16.1, expected = Just -0.23 }
    , { func = "wfh", scale = 104, gender = Female, measurement = 16.8, expected = Just 0.23 }
    , { func = "wfh", scale = 104, gender = Female, measurement = 17, expected = Just 0.36 }
    , { func = "wfh", scale = 104, gender = Male, measurement = 16.7, expected = Just 0.12 }
    , { func = "wfh", scale = 104, gender = Male, measurement = 17.1, expected = Just 0.4 }
    , { func = "wfh", scale = 104, gender = Male, measurement = 17.9, expected = Just 0.93 }
    , { func = "wfh", scale = 104, gender = Male, measurement = 19.7, expected = Just 2.01 }
    , { func = "wfh", scale = 104, gender = Male, measurement = 19.9, expected = Just 2.13 }
    , { func = "wfh", scale = 104.3, gender = Female, measurement = 15.1, expected = Just -1.01 }
    , { func = "wfh", scale = 104.3, gender = Female, measurement = 16.2, expected = Just -0.23 }
    , { func = "wfh", scale = 104.4, gender = Female, measurement = 17.8, expected = Just 0.76 }
    , { func = "wfh", scale = 104.5, gender = Female, measurement = 15.3, expected = Just -0.91 }
    , { func = "wfh", scale = 104.5, gender = Female, measurement = 15.7, expected = Just -0.62 }
    , { func = "wfh", scale = 104.5, gender = Female, measurement = 16.2, expected = Just -0.27 }
    , { func = "wfh", scale = 104.5, gender = Female, measurement = 17.5, expected = Just 0.56 }
    , { func = "wfh", scale = 104.5, gender = Female, measurement = 19.7, expected = Just 1.79 }
    , { func = "wfh", scale = 104.5, gender = Male, measurement = 17.1, expected = Just 0.29 }
    , { func = "wfh", scale = 104.7, gender = Male, measurement = 15.8, expected = Just -0.7 }
    , { func = "wfh", scale = 104.8, gender = Male, measurement = 22.3, expected = Just 3.2 }
    , { func = "wfh", scale = 104.9, gender = Female, measurement = 19.4, expected = Just 1.55 }
    , { func = "wfh", scale = 104.9, gender = Male, measurement = 16, expected = Just -0.59 }
    , { func = "wfh", scale = 105, gender = Female, measurement = 17, expected = Just 0.14 }
    , { func = "wfh", scale = 105, gender = Female, measurement = 17.3, expected = Just 0.33 }
    , { func = "wfh", scale = 105, gender = Female, measurement = 17.9, expected = Just 0.69 }
    , { func = "wfh", scale = 105, gender = Female, measurement = 17.9, expected = Just 0.69 }
    , { func = "wfh", scale = 105, gender = Female, measurement = 18, expected = Just 0.75 }
    , { func = "wfh", scale = 105, gender = Male, measurement = 15.8, expected = Just -0.76 }
    , { func = "wfh", scale = 105, gender = Male, measurement = 17.5, expected = Just 0.45 }
    , { func = "wfh", scale = 105, gender = Male, measurement = 18, expected = Just 0.77 }
    , { func = "wfh", scale = 105.2, gender = Female, measurement = 18.3, expected = Just 0.88 }
    , { func = "wfh", scale = 105.3, gender = Female, measurement = 16.3, expected = Just -0.38 }
    , { func = "wfh", scale = 105.3, gender = Male, measurement = 18, expected = Just 0.71 }
    , { func = "wfh", scale = 105.5, gender = Female, measurement = 16.5, expected = Just -0.29 }
    , { func = "wfh", scale = 105.5, gender = Female, measurement = 18.2, expected = Just 0.76 }
    , { func = "wfh", scale = 105.5, gender = Female, measurement = 19.3, expected = Just 1.37 }
    , { func = "wfh", scale = 105.5, gender = Male, measurement = 17.5, expected = Just 0.34 }
    , { func = "wfh", scale = 105.5, gender = Male, measurement = 18.2, expected = Just 0.79 }
    , { func = "wfh", scale = 105.7, gender = Female, measurement = 18, expected = Just 0.6 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 14.5, expected = Just -1.85 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 15.4, expected = Just -1.17 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 17.1, expected = Just -0.01 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 17.2, expected = Just 0.05 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 17.8, expected = Just 0.42 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 17.8, expected = Just 0.42 }
    , { func = "wfh", scale = 106, gender = Female, measurement = 18.5, expected = Just 0.82 }
    , { func = "wfh", scale = 106, gender = Male, measurement = 19.4, expected = Just 1.4 }
    , { func = "wfh", scale = 106.1, gender = Male, measurement = 19.8, expected = Just 1.61 }
    , { func = "wfh", scale = 106.2, gender = Female, measurement = 17.9, expected = Just 0.43 }
    , { func = "wfh", scale = 106.3, gender = Female, measurement = 18.1, expected = Just 0.53 }
    , { func = "wfh", scale = 106.3, gender = Female, measurement = 18.4, expected = Just 0.7 }
    , { func = "wfh", scale = 106.5, gender = Female, measurement = 15.4, expected = Just -1.28 }
    , { func = "wfh", scale = 106.5, gender = Female, measurement = 16.4, expected = Just -0.58 }
    , { func = "wfh", scale = 106.5, gender = Female, measurement = 19, expected = Just 0.99 }
    , { func = "wfh", scale = 106.5, gender = Male, measurement = 18.8, expected = Just 0.94 }
    , { func = "wfh", scale = 106.5, gender = Male, measurement = 20.2, expected = Just 1.74 }
    , { func = "wfh", scale = 106.7, gender = Female, measurement = 18.6, expected = Just 0.73 }
    , { func = "wfh", scale = 106.7, gender = Male, measurement = 18.7, expected = Just 0.83 }
    , { func = "wfh", scale = 106.8, gender = Female, measurement = 18.3, expected = Just 0.53 }
    , { func = "wfh", scale = 106.8, gender = Female, measurement = 19.1, expected = Just 0.98 }
    , { func = "wfh", scale = 107, gender = Female, measurement = 16.5, expected = Just -0.62 }
    , { func = "wfh", scale = 107, gender = Female, measurement = 17.6, expected = Just 0.08 }
    , { func = "wfh", scale = 107, gender = Female, measurement = 18.8, expected = Just 0.77 }
    , { func = "wfh", scale = 107, gender = Female, measurement = 18.9, expected = Just 0.83 }
    , { func = "wfh", scale = 107, gender = Female, measurement = 19, expected = Just 0.88 }
    , { func = "wfh", scale = 107, gender = Female, measurement = 20, expected = Just 1.41 }
    , { func = "wfh", scale = 107, gender = Male, measurement = 17.3, expected = Just -0.13 }
    , { func = "wfh", scale = 107, gender = Male, measurement = 17.3, expected = Just -0.13 }
    , { func = "wfh", scale = 107, gender = Male, measurement = 17.4, expected = Just -0.06 }
    , { func = "wfh", scale = 107, gender = Male, measurement = 18.6, expected = Just 0.71 }
    , { func = "wfh", scale = 107.1, gender = Female, measurement = 16.6, expected = Just -0.58 }
    , { func = "wfh", scale = 107.2, gender = Female, measurement = 19, expected = Just 0.84 }
    , { func = "wfh", scale = 107.4, gender = Female, measurement = 16.9, expected = Just -0.45 }
    , { func = "wfh", scale = 107.5, gender = Female, measurement = 16.1, expected = Just -1.01 }
    , { func = "wfh", scale = 107.5, gender = Female, measurement = 18.2, expected = Just 0.32 }
    , { func = "wfh", scale = 107.7, gender = Female, measurement = 17.6, expected = Just -0.08 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 17.7, expected = Just -0.08 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 17.7, expected = Just -0.08 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 17.9, expected = Just 0.05 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 18.4, expected = Just 0.37 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 18.4, expected = Just 0.37 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 18.4, expected = Just 0.37 }
    , { func = "wfh", scale = 108, gender = Male, measurement = 18.7, expected = Just 0.55 }
    , { func = "wfh", scale = 108.1, gender = Female, measurement = 19.1, expected = Just 0.7 }
    , { func = "wfh", scale = 108.1, gender = Male, measurement = 18.4, expected = Just 0.34 }
    , { func = "wfh", scale = 108.2, gender = Female, measurement = 16.8, expected = Just -0.7 }
    , { func = "wfh", scale = 108.2, gender = Female, measurement = 17.9, expected = Just -0.01 }
    , { func = "wfh", scale = 108.3, gender = Female, measurement = 16.6, expected = Just -0.85 }
    , { func = "wfh", scale = 108.3, gender = Female, measurement = 19.5, expected = Just 0.87 }
    , { func = "wfh", scale = 108.5, gender = Female, measurement = 18.3, expected = Just 0.16 }
    , { func = "wfh", scale = 108.5, gender = Female, measurement = 18.4, expected = Just 0.22 }
    , { func = "wfh", scale = 108.5, gender = Female, measurement = 20.1, expected = Just 1.14 }
    , { func = "wfh", scale = 108.5, gender = Male, measurement = 19.5, expected = Just 0.91 }
    , { func = "wfh", scale = 108.6, gender = Female, measurement = 17.1, expected = Just -0.59 }
    , { func = "wfh", scale = 108.7, gender = Female, measurement = 18.2, expected = Just 0.06 }
    , { func = "wfh", scale = 108.7, gender = Female, measurement = 18.5, expected = Just 0.23 }
    , { func = "wfh", scale = 109, gender = Female, measurement = 12.9, expected = Just -3.83 }
    , { func = "wfh", scale = 109, gender = Female, measurement = 17, expected = Just -0.75 }
    , { func = "wfh", scale = 109, gender = Female, measurement = 18.1, expected = Just -0.07 }
    , { func = "wfh", scale = 109, gender = Female, measurement = 18.8, expected = Just 0.33 }
    , { func = "wfh", scale = 109, gender = Male, measurement = 20.2, expected = Just 1.19 }
    , { func = "wfh", scale = 109.1, gender = Female, measurement = 19.3, expected = Just 0.59 }
    , { func = "wfh", scale = 109.2, gender = Male, measurement = 19.7, expected = Just 0.87 }
    , { func = "wfh", scale = 109.3, gender = Male, measurement = 19.3, expected = Just 0.62 }
    , { func = "wfh", scale = 109.8, gender = Female, measurement = 17.7, expected = Just -0.49 }
    , { func = "wfh", scale = 110, gender = Female, measurement = 17.6, expected = Just -0.59 }
    , { func = "wfh", scale = 110, gender = Female, measurement = 17.6, expected = Just -0.59 }
    , { func = "wfh", scale = 110, gender = Female, measurement = 18.5, expected = Just -0.06 }
    , { func = "wfh", scale = 110, gender = Male, measurement = 16.5, expected = Just -1.34 }
    , { func = "wfh", scale = 110.2, gender = Male, measurement = 19.2, expected = Just 0.37 }
    , { func = "wfh", scale = 110.5, gender = Female, measurement = 17.4, expected = Just -0.83 }
    , { func = "wfh", scale = 110.5, gender = Female, measurement = 19.7, expected = Just 0.49 }
    , { func = "wfh", scale = 110.5, gender = Male, measurement = 18.6, expected = Just -0.06 }
    , { func = "wfh", scale = 110.8, gender = Male, measurement = 19.4, expected = Just 0.35 }
    , { func = "wfh", scale = 111, gender = Male, measurement = 19, expected = Just 0.07 }
    , { func = "wfh", scale = 111, gender = Male, measurement = 20.3, expected = Just 0.81 }
    , { func = "wfh", scale = 111.2, gender = Female, measurement = 19.1, expected = Just 0.01 }
    , { func = "wfh", scale = 111.2, gender = Female, measurement = 19.5, expected = Just 0.23 }
    , { func = "wfh", scale = 111.3, gender = Male, measurement = 18.8, expected = Just -0.11 }
    , { func = "wfh", scale = 111.5, gender = Male, measurement = 18, expected = Just -0.65 }
    , { func = "wfh", scale = 111.5, gender = Male, measurement = 19, expected = Just -0.03 }
    , { func = "wfh", scale = 112, gender = Female, measurement = 22.1, expected = Just 1.33 }
    , { func = "wfh", scale = 112.3, gender = Female, measurement = 19.3, expected = Just -0.12 }
    , { func = "wfh", scale = 112.5, gender = Male, measurement = 19.9, expected = Just 0.27 }
    , { func = "wfh", scale = 113, gender = Male, measurement = 20.6, expected = Just 0.54 }
    , { func = "wfh", scale = 113.2, gender = Male, measurement = 20.1, expected = Just 0.23 }
    , { func = "wfh", scale = 113.4, gender = Male, measurement = 19.8, expected = Just 0.02 }
    , { func = "wfh", scale = 114, gender = Female, measurement = 20.4, expected = Just 0.08 }
    , { func = "wfh", scale = 114.3, gender = Male, measurement = 20, expected = Just -0.06 }
    , { func = "wfh", scale = 116, gender = Female, measurement = 20.3, expected = Just -0.4 }
    , { func = "wfh", scale = 116, gender = Male, measurement = 20.5, expected = Just -0.15 }
    , { func = "wfh", scale = 116.1, gender = Female, measurement = 19.1, expected = Just -1.07 }
    , { func = "wfh", scale = 117, gender = Female, measurement = 17.6, expected = Just -2.15 }
    , { func = "wfh", scale = 117.4, gender = Male, measurement = 20.9, expected = Just -0.22 }
    , { func = "wfh", scale = 119.7, gender = Male, measurement = 24.7, expected = Just 1.1 }
    , { func = "wfh", scale = 119.8, gender = Female, measurement = 22.1, expected = Just -0.29 }

    -- Heights below 65cm still return a value: the WHO wfhanthro source table
    -- is the combined length-or-height reference (45-120cm), so these heights
    -- are in range. (These rows previously expected Nothing on the mistaken
    -- assumption that weight-for-height starts at 65cm.)
    , { func = "wfh", scale = 58, gender = Male, measurement = 7, expected = Just 2.91 }
    , { func = "wfh", scale = 63, gender = Female, measurement = 9.5, expected = Just 3.79 }
    , { func = "wfh", scale = 63.7, gender = Male, measurement = 6.8, expected = Just -0.27 }
    , { func = "wfh", scale = 64.5, gender = Male, measurement = 6.9, expected = Just -0.43 }
    , { func = "wfh", scale = 65.6, gender = Male, measurement = 14.7, expected = Just 8.9 }
    , { func = "wfh", scale = 67, gender = Male, measurement = 8, expected = Just 0.15 }
    , { func = "wfh", scale = 69, gender = Male, measurement = 7.6, expected = Just -1.17 }
    , { func = "wfh", scale = 70, gender = Male, measurement = 7.9, expected = Just -1.02 }
    , { func = "wfh", scale = 71, gender = Female, measurement = 9, expected = Just 0.62 }
    , { func = "wfh", scale = 73, gender = Female, measurement = 11, expected = Just 2.25 }
    , { func = "wfh", scale = 75, gender = Female, measurement = 9, expected = Just -0.34 }
    , { func = "wfh", scale = 82.5, gender = Female, measurement = 11.1, expected = Just 0.32 }
    , { func = "wfh", scale = 83, gender = Female, measurement = 13.5, expected = Just 2.3 }
    , { func = "wfh", scale = 83.5, gender = Male, measurement = 11.1, expected = Just -0.23 }
    , { func = "wfh", scale = 83.5, gender = Male, measurement = 11.4, expected = Just 0.09 }
    , { func = "wfh", scale = 83.6, gender = Male, measurement = 10.1, expected = Just -1.43 }
    , { func = "wfh", scale = 84, gender = Female, measurement = 11.4, expected = Just 0.25 }
    , { func = "wfh", scale = 85, gender = Female, measurement = 13.7, expected = Just 2 }
    , { func = "wfh", scale = 85.5, gender = Male, measurement = 13.6, expected = Just 1.71 }
    , { func = "wfh", scale = 85.6, gender = Male, measurement = 11.3, expected = Just -0.56 }
    , { func = "wfh", scale = 87.8, gender = Male, measurement = 14.5, expected = Just 1.92 }
    , { func = "wfh", scale = 88.7, gender = Female, measurement = 10.9, expected = Just -1.41 }
    , { func = "wfh", scale = 89, gender = Male, measurement = 13.6, expected = Just 0.89 }
    , { func = "wfh", scale = 89.5, gender = Male, measurement = 14.8, expected = Just 1.79 }
    , { func = "wfh", scale = 90, gender = Female, measurement = 13.4, expected = Just 0.64 }
    , { func = "wfh", scale = 90, gender = Male, measurement = 12.2, expected = Just -0.69 }
    , { func = "wfh", scale = 90, gender = Male, measurement = 13.5, expected = Just 0.57 }
    , { func = "wfh", scale = 90.1, gender = Female, measurement = 15.8, expected = Just 2.37 }
    , { func = "wfh", scale = 90.4, gender = Male, measurement = 14.5, expected = Just 1.35 }
    , { func = "wfh", scale = 91.2, gender = Female, measurement = 14.1, expected = Just 0.94 }
    , { func = "wfh", scale = 91.3, gender = Male, measurement = 13.8, expected = Just 0.56 }
    , { func = "wfh", scale = 91.5, gender = Female, measurement = 12.3, expected = Just -0.64 }
    , { func = "wfh", scale = 91.7, gender = Female, measurement = 13.2, expected = Just 0.11 }
    , { func = "wfh", scale = 91.7, gender = Male, measurement = 15.7, expected = Just 2.02 }
    , { func = "wfh", scale = 92, gender = Female, measurement = 11.7, expected = Just -1.33 }
    , { func = "wfh", scale = 92, gender = Male, measurement = 13.6, expected = Just 0.23 }
    , { func = "wfh", scale = 92, gender = Male, measurement = 14.2, expected = Just 0.76 }
    , { func = "wfh", scale = 92, gender = Male, measurement = 15.5, expected = Just 1.81 }
    , { func = "wfh", scale = 92.6, gender = Female, measurement = 15.2, expected = Just 1.46 }
    , { func = "wfh", scale = 92.7, gender = Female, measurement = 13.5, expected = Just 0.15 }
    , { func = "wfh", scale = 92.7, gender = Female, measurement = 14.9, expected = Just 1.23 }
    , { func = "wfh", scale = 93, gender = Female, measurement = 13.2, expected = Just -0.16 }
    , { func = "wfh", scale = 93, gender = Female, measurement = 13.9, expected = Just 0.42 }
    , { func = "wfh", scale = 93.5, gender = Female, measurement = 13.2, expected = Just -0.26 }
    , { func = "wfh", scale = 93.6, gender = Female, measurement = 12.6, expected = Just -0.81 }
    , { func = "wfh", scale = 94, gender = Female, measurement = 12.9, expected = Just -0.63 }
    , { func = "wfh", scale = 94, gender = Female, measurement = 14.4, expected = Just 0.6 }
    , { func = "wfh", scale = 94, gender = Male, measurement = 13.1, expected = Just -0.67 }
    , { func = "wfh", scale = 94, gender = Male, measurement = 14, expected = Just 0.16 }
    , { func = "wfh", scale = 94.2, gender = Female, measurement = 14.3, expected = Just 0.48 }
    , { func = "wfh", scale = 94.3, gender = Female, measurement = 13.4, expected = Just -0.26 }
    , { func = "wfh", scale = 94.3, gender = Male, measurement = 15.6, expected = Just 1.41 }
    , { func = "wfh", scale = 94.4, gender = Female, measurement = 13.4, expected = Just -0.28 }
    , { func = "wfh", scale = 94.5, gender = Female, measurement = 12, expected = Just -1.57 }
    , { func = "wfh", scale = 94.5, gender = Female, measurement = 13.6, expected = Just -0.13 }
    , { func = "wfh", scale = 94.5, gender = Female, measurement = 14.1, expected = Just 0.27 }
    , { func = "wfh", scale = 94.5, gender = Male, measurement = 13.1, expected = Just -0.78 }
    , { func = "wfh", scale = 94.5, gender = Male, measurement = 15.8, expected = Just 1.52 }
    , { func = "wfh", scale = 95, gender = Female, measurement = 11.8, expected = Just -1.88 }
    , { func = "wfh", scale = 95, gender = Male, measurement = 13.1, expected = Just -0.89 }
    , { func = "wfh", scale = 95.1, gender = Male, measurement = 13.8, expected = Just -0.25 }
    , { func = "wfh", scale = 95.1, gender = Male, measurement = 14.7, expected = Just 0.53 }
    , { func = "wfh", scale = 95.3, gender = Female, measurement = 15, expected = Just 0.78 }
    , { func = "wfh", scale = 95.3, gender = Male, measurement = 14.2, expected = Just 0.06 }
    , { func = "wfh", scale = 95.5, gender = Female, measurement = 14.5, expected = Just 0.37 }
    , { func = "wfh", scale = 95.5, gender = Male, measurement = 14.2, expected = Just 0.02 }
    , { func = "wfh", scale = 95.5, gender = Male, measurement = 15.2, expected = Just 0.85 }
    , { func = "wfh", scale = 95.5, gender = Male, measurement = 16, expected = Just 1.46 }
    , { func = "wfh", scale = 95.7, gender = Male, measurement = 14.6, expected = Just 0.32 }
    , { func = "wfh", scale = 95.9, gender = Female, measurement = 16, expected = Just 1.36 }
    , { func = "wfh", scale = 96, gender = Female, measurement = 14.1, expected = Just -0.04 }
    , { func = "wfh", scale = 96, gender = Female, measurement = 14.6, expected = Just 0.35 }
    , { func = "wfh", scale = 96, gender = Male, measurement = 14.6, expected = Just 0.25 }
    , { func = "wfh", scale = 96, gender = Male, measurement = 15.2, expected = Just 0.74 }
    , { func = "wfh", scale = 96.1, gender = Female, measurement = 16.4, expected = Just 1.58 }
    , { func = "wfh", scale = 96.3, gender = Female, measurement = 13.1, expected = Just -0.93 }
    , { func = "wfh", scale = 96.3, gender = Female, measurement = 15.3, expected = Just 0.8 }
    , { func = "wfh", scale = 96.4, gender = Female, measurement = 15.6, expected = Just 0.99 }
    , { func = "wfh", scale = 96.5, gender = Male, measurement = 13.4, expected = Just -0.93 }
    , { func = "wfh", scale = 96.5, gender = Male, measurement = 14.3, expected = Just -0.11 }
    , { func = "wfh", scale = 96.5, gender = Male, measurement = 15.6, expected = Just 0.95 }
    , { func = "wfh", scale = 96.6, gender = Female, measurement = 15.4, expected = Just 0.81 }
    , { func = "wfh", scale = 96.7, gender = Female, measurement = 15.2, expected = Just 0.65 }
    , { func = "wfh", scale = 96.7, gender = Male, measurement = 16.9, expected = Just 1.86 }
    , { func = "wfh", scale = 96.8, gender = Female, measurement = 12.9, expected = Just -1.21 }
    , { func = "wfh", scale = 97, gender = Female, measurement = 14.2, expected = Just -0.16 }
    , { func = "wfh", scale = 97, gender = Female, measurement = 14.2, expected = Just -0.16 }
    , { func = "wfh", scale = 97, gender = Female, measurement = 14.8, expected = Just 0.3 }
    , { func = "wfh", scale = 97, gender = Male, measurement = 15.5, expected = Just 0.77 }
    , { func = "wfh", scale = 97.2, gender = Female, measurement = 13.8, expected = Just -0.52 }
    , { func = "wfh", scale = 97.2, gender = Male, measurement = 14, expected = Just -0.53 }
    , { func = "wfh", scale = 97.3, gender = Female, measurement = 14, expected = Just -0.38 }
    , { func = "wfh", scale = 97.3, gender = Female, measurement = 15.7, expected = Just 0.88 }
    , { func = "wfh", scale = 97.7, gender = Male, measurement = 15.1, expected = Just 0.3 }
    , { func = "wfh", scale = 97.7, gender = Male, measurement = 15.4, expected = Just 0.54 }
    , { func = "wfh", scale = 97.8, gender = Female, measurement = 16.3, expected = Just 1.18 }
    , { func = "wfh", scale = 97.9, gender = Male, measurement = 16.5, expected = Just 1.32 }
    , { func = "wfh", scale = 97.9, gender = Male, measurement = 16.8, expected = Just 1.53 }
    , { func = "wfh", scale = 98, gender = Female, measurement = 15.1, expected = Just 0.32 }
    , { func = "wfh", scale = 98, gender = Female, measurement = 15.3, expected = Just 0.46 }
    , { func = "wfh", scale = 98, gender = Male, measurement = 14.5, expected = Just -0.26 }
    , { func = "wfh", scale = 98, gender = Male, measurement = 15, expected = Just 0.15 }
    , { func = "wfh", scale = 98, gender = Male, measurement = 15.3, expected = Just 0.39 }
    , { func = "wfh", scale = 98, gender = Male, measurement = 16, expected = Just 0.93 }
    , { func = "wfh", scale = 98, gender = Male, measurement = 16, expected = Just 0.93 }
    , { func = "wfh", scale = 98, gender = Male, measurement = 16.6, expected = Just 1.37 }
    , { func = "wfh", scale = 98.2, gender = Female, measurement = 15.3, expected = Just 0.42 }
    , { func = "wfh", scale = 98.3, gender = Male, measurement = 14, expected = Just -0.77 }
    , { func = "wfh", scale = 98.3, gender = Male, measurement = 16, expected = Just 0.87 }
    , { func = "wfh", scale = 98.4, gender = Male, measurement = 14.3, expected = Just -0.52 }
    , { func = "wfh", scale = 98.5, gender = Female, measurement = 12.5, expected = Just -1.93 }
    , { func = "wfh", scale = 98.5, gender = Male, measurement = 14.1, expected = Just -0.72 }
    , { func = "wfh", scale = 98.7, gender = Female, measurement = 15.2, expected = Just 0.25 }
    , { func = "wfh", scale = 98.9, gender = Male, measurement = 13.5, expected = Just -1.36 }
    , { func = "wfh", scale = 99, gender = Female, measurement = 13.4, expected = Just -1.23 }
    , { func = "wfh", scale = 99, gender = Female, measurement = 15.3, expected = Just 0.26 }
    , { func = "wfh", scale = 99, gender = Female, measurement = 15.9, expected = Just 0.68 }
    , { func = "wfh", scale = 99, gender = Female, measurement = 16.9, expected = Just 1.33 }
    , { func = "wfh", scale = 99, gender = Female, measurement = 17.8, expected = Just 1.87 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 13, expected = Just -1.86 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 15, expected = Just -0.07 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 15.2, expected = Just 0.1 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 15.7, expected = Just 0.49 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 15.9, expected = Just 0.64 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 16.1, expected = Just 0.79 }
    , { func = "wfh", scale = 99, gender = Male, measurement = 17.1, expected = Just 1.5 }
    , { func = "wfh", scale = 99.1, gender = Female, measurement = 15.7, expected = Just 0.52 }
    , { func = "wfh", scale = 99.1, gender = Male, measurement = 15.5, expected = Just 0.31 }
    , { func = "wfh", scale = 99.2, gender = Female, measurement = 15.9, expected = Just 0.64 }
    , { func = "wfh", scale = 99.3, gender = Male, measurement = 15.4, expected = Just 0.19 }
    , { func = "wfh", scale = 99.3, gender = Male, measurement = 17.1, expected = Just 1.44 }
    , { func = "wfh", scale = 99.4, gender = Female, measurement = 14.9, expected = Just -0.11 }
    , { func = "wfh", scale = 99.5, gender = Female, measurement = 15.8, expected = Just 0.51 }
    , { func = "wfh", scale = 99.5, gender = Male, measurement = 15.8, expected = Just 0.45 }
    , { func = "wfh", scale = 99.5, gender = Male, measurement = 16.2, expected = Just 0.75 }
    , { func = "wfh", scale = 99.5, gender = Male, measurement = 18.4, expected = Just 2.24 }
    , { func = "wfh", scale = 99.9, gender = Female, measurement = 15.4, expected = Just 0.15 }
    ]


wflTestData : List ZScoreTestCase
wflTestData =
    [ { func = "wfl", scale = 100, gender = Female, measurement = 12, expected = Just -2.59 }
    , { func = "wfl", scale = 12.5, gender = Female, measurement = 12, expected = Nothing }
    , { func = "wfl", scale = 13, gender = Male, measurement = 9, expected = Nothing }
    , { func = "wfl", scale = 14, gender = Male, measurement = 11, expected = Nothing }
    , { func = "wfl", scale = 49, gender = Female, measurement = 3.3, expected = Just 0.49 }
    , { func = "wfl", scale = 54, gender = Female, measurement = 3.9, expected = Just -1.06 }
    , { func = "wfl", scale = 54.5, gender = Female, measurement = 4.4, expected = Just -0.04 }
    , { func = "wfl", scale = 55, gender = Male, measurement = 5.7, expected = Just 2.53 }
    , { func = "wfl", scale = 55, gender = Male, measurement = 8, expected = Just 6.86 }
    , { func = "wfl", scale = 55.8, gender = Male, measurement = 5.4, expected = Just 1.41 }
    , { func = "wfl", scale = 56, gender = Male, measurement = 8, expected = Just 6.01 }
    , { func = "wfl", scale = 56.7, gender = Female, measurement = 6, expected = Just 1.92 }
    , { func = "wfl", scale = 57, gender = Male, measurement = 6, expected = Just 1.81 }
    , { func = "wfl", scale = 57.5, gender = Male, measurement = 5.5, expected = Just 0.5 }
    , { func = "wfl", scale = 58, gender = Female, measurement = 5.5, expected = Just 0.3 }
    , { func = "wfl", scale = 58, gender = Male, measurement = 6.2, expected = Just 1.56 }
    , { func = "wfl", scale = 58, gender = Male, measurement = 6.5, expected = Just 2.09 }
    , { func = "wfl", scale = 58, gender = Male, measurement = 8, expected = Just 4.53 }
    , { func = "wfl", scale = 58.1, gender = Female, measurement = 4.7, expected = Just -1.51 }
    , { func = "wfl", scale = 59, gender = Female, measurement = 5.4, expected = Just -0.43 }
    , { func = "wfl", scale = 59, gender = Female, measurement = 8, expected = Just 3.7 }
    , { func = "wfl", scale = 59, gender = Male, measurement = 9, expected = Just 5.45 }
    , { func = "wfl", scale = 59.5, gender = Female, measurement = 6, expected = Just 0.47 }
    , { func = "wfl", scale = 60, gender = Male, measurement = 9, expected = Just 4.81 }
    , { func = "wfl", scale = 60.5, gender = Male, measurement = 7.2, expected = Just 1.88 }
    , { func = "wfl", scale = 60.7, gender = Female, measurement = 5, expected = Just -2.17 }
    , { func = "wfl", scale = 61, gender = Female, measurement = 5.9, expected = Just -0.42 }
    , { func = "wfl", scale = 61, gender = Female, measurement = 6.4, expected = Just 0.47 }
    , { func = "wfl", scale = 61, gender = Female, measurement = 7, expected = Just 1.42 }
    , { func = "wfl", scale = 61, gender = Male, measurement = 5.5, expected = Just -1.6 }
    , { func = "wfl", scale = 62, gender = Male, measurement = 10, expected = Just 5.13 }
    , { func = "wfl", scale = 62.1, gender = Female, measurement = 7.2, expected = Just 1.26 }
    , { func = "wfl", scale = 62.5, gender = Male, measurement = 6.4, expected = Just -0.47 }
    , { func = "wfl", scale = 62.5, gender = Male, measurement = 6.6, expected = Just -0.1 }
    , { func = "wfl", scale = 63, gender = Female, measurement = 10.1, expected = Just 4.5 }
    , { func = "wfl", scale = 63, gender = Female, measurement = 6.3, expected = Just -0.54 }
    , { func = "wfl", scale = 63, gender = Female, measurement = 7.5, expected = Just 1.34 }
    , { func = "wfl", scale = 63, gender = Female, measurement = 8.3, expected = Just 2.38 }
    , { func = "wfl", scale = 63, gender = Male, measurement = 6.3, expected = Just -0.9 }
    , { func = "wfl", scale = 63.5, gender = Female, measurement = 6.7, expected = Just -0.05 }
    , { func = "wfl", scale = 63.9, gender = Female, measurement = 7.4, expected = Just 0.87 }
    , { func = "wfl", scale = 64.5, gender = Female, measurement = 7.3, expected = Just 0.51 }
    , { func = "wfl", scale = 64.5, gender = Male, measurement = 9, expected = Just 2.69 }
    , { func = "wfl", scale = 65, gender = Female, measurement = 7.6, expected = Just 0.76 }
    , { func = "wfl", scale = 65, gender = Male, measurement = 8.9, expected = Just 2.38 }
    , { func = "wfl", scale = 65.9, gender = Male, measurement = 6.2, expected = Just -2.36 }
    , { func = "wfl", scale = 66.5, gender = Female, measurement = 7.4, expected = Just -0.03 }
    , { func = "wfl", scale = 67, gender = Female, measurement = 7.4, expected = Just -0.19 }
    , { func = "wfl", scale = 67, gender = Female, measurement = 7.4, expected = Just -0.19 }
    , { func = "wfl", scale = 67, gender = Male, measurement = 7, expected = Just -1.24 }
    , { func = "wfl", scale = 67.1, gender = Male, measurement = 7.8, expected = Just 0.06 }
    , { func = "wfl", scale = 67.4, gender = Female, measurement = 7.4, expected = Just -0.32 }
    , { func = "wfl", scale = 67.5, gender = Male, measurement = 7.1, expected = Just -1.25 }
    , { func = "wfl", scale = 67.8, gender = Male, measurement = 7.8, expected = Just -0.19 }
    , { func = "wfl", scale = 68, gender = Male, measurement = 7.1, expected = Just -1.43 }
    , { func = "wfl", scale = 68.5, gender = Male, measurement = 7.4, expected = Just -1.09 }
    , { func = "wfl", scale = 68.5, gender = Male, measurement = 7.8, expected = Just -0.43 }
    , { func = "wfl", scale = 69, gender = Female, measurement = 10.1, expected = Just 2.51 }
    , { func = "wfl", scale = 69, gender = Male, measurement = 7.8, expected = Just -0.61 }
    , { func = "wfl", scale = 69, gender = Male, measurement = 7.8, expected = Just -0.61 }
    , { func = "wfl", scale = 69.3, gender = Male, measurement = 7.5, expected = Just -1.2 }
    , { func = "wfl", scale = 69.5, gender = Female, measurement = 8.2, expected = Just 0.19 }
    , { func = "wfl", scale = 69.5, gender = Male, measurement = 7, expected = Just -2.15 }
    , { func = "wfl", scale = 69.5, gender = Male, measurement = 7.5, expected = Just -1.27 }
    , { func = "wfl", scale = 70, gender = Female, measurement = 12.9, expected = Just 4.96 }
    , { func = "wfl", scale = 70, gender = Female, measurement = 7, expected = Just -1.75 }
    , { func = "wfl", scale = 70, gender = Male, measurement = 7.9, expected = Just -0.79 }
    , { func = "wfl", scale = 70, gender = Male, measurement = 9.4, expected = Just 1.31 }
    , { func = "wfl", scale = 70.2, gender = Female, measurement = 8.9, expected = Just 0.88 }
    , { func = "wfl", scale = 70.3, gender = Male, measurement = 7.9, expected = Just -0.89 }
    , { func = "wfl", scale = 70.5, gender = Female, measurement = 7.8, expected = Just -0.65 }
    , { func = "wfl", scale = 70.5, gender = Female, measurement = 9.5, expected = Just 1.5 }
    , { func = "wfl", scale = 70.5, gender = Male, measurement = 8.3, expected = Just -0.34 }
    , { func = "wfl", scale = 70.5, gender = Male, measurement = 8.3, expected = Just -0.34 }
    , { func = "wfl", scale = 71, gender = Female, measurement = 7.1, expected = Just -1.87 }
    , { func = "wfl", scale = 71, gender = Female, measurement = 8.1, expected = Just -0.36 }
    , { func = "wfl", scale = 71, gender = Female, measurement = 8.2, expected = Just -0.22 }
    , { func = "wfl", scale = 71, gender = Female, measurement = 8.4, expected = Just 0.04 }
    , { func = "wfl", scale = 71, gender = Female, measurement = 8.6, expected = Just 0.3 }
    , { func = "wfl", scale = 71, gender = Male, measurement = 7.9, expected = Just -1.12 }
    , { func = "wfl", scale = 71, gender = Male, measurement = 8.3, expected = Just -0.5 }
    , { func = "wfl", scale = 71.5, gender = Female, measurement = 7.6, expected = Just -1.22 }
    , { func = "wfl", scale = 71.5, gender = Male, measurement = 8.6, expected = Just -0.22 }
    , { func = "wfl", scale = 71.9, gender = Female, measurement = 8.2, expected = Just -0.46 }
    , { func = "wfl", scale = 72, gender = Female, measurement = 7.5, expected = Just -1.51 }
    , { func = "wfl", scale = 72, gender = Female, measurement = 9.5, expected = Just 1.12 }
    , { func = "wfl", scale = 72, gender = Female, measurement = 9.6, expected = Just 1.23 }
    , { func = "wfl", scale = 72, gender = Male, measurement = 8, expected = Just -1.27 }
    , { func = "wfl", scale = 72, gender = Male, measurement = 8, expected = Just -1.27 }
    , { func = "wfl", scale = 72, gender = Male, measurement = 8.1, expected = Just -1.12 }
    , { func = "wfl", scale = 72.4, gender = Male, measurement = 8.4, expected = Just -0.79 }
    , { func = "wfl", scale = 72.5, gender = Female, measurement = 8.3, expected = Just -0.48 }
    , { func = "wfl", scale = 72.5, gender = Female, measurement = 9.4, expected = Just 0.88 }
    , { func = "wfl", scale = 72.5, gender = Male, measurement = 8.8, expected = Just -0.24 }
    , { func = "wfl", scale = 72.5, gender = Male, measurement = 9.2, expected = Just 0.29 }
    , { func = "wfl", scale = 723, gender = Female, measurement = 9.4, expected = Nothing }
    , { func = "wfl", scale = 73, gender = Female, measurement = 7.2, expected = Just -2.26 }
    , { func = "wfl", scale = 73, gender = Female, measurement = 9, expected = Just 0.29 }
    , { func = "wfl", scale = 73, gender = Female, measurement = 9, expected = Just 0.29 }
    , { func = "wfl", scale = 73, gender = Female, measurement = 9, expected = Just 0.29 }
    , { func = "wfl", scale = 73, gender = Male, measurement = 8.7, expected = Just -0.53 }
    , { func = "wfl", scale = 73, gender = Male, measurement = 9.2, expected = Just 0.15 }
    , { func = "wfl", scale = 73, gender = Male, measurement = 9.4, expected = Just 0.41 }
    , { func = "wfl", scale = 73, gender = Male, measurement = 9.4, expected = Just 0.41 }
    , { func = "wfl", scale = 73.2, gender = Male, measurement = 10.9, expected = Just 2.08 }
    , { func = "wfl", scale = 73.5, gender = Male, measurement = 8.5, expected = Just -0.96 }
    , { func = "wfl", scale = 73.8, gender = Female, measurement = 8.2, expected = Just -0.95 }
    , { func = "wfl", scale = 74, gender = Female, measurement = 8.6, expected = Just -0.46 }
    , { func = "wfl", scale = 74, gender = Male, measurement = 10, expected = Just 0.87 }
    , { func = "wfl", scale = 74, gender = Male, measurement = 8.7, expected = Just -0.81 }
    , { func = "wfl", scale = 74, gender = Male, measurement = 8.9, expected = Just -0.53 }
    , { func = "wfl", scale = 74, gender = Male, measurement = 9.8, expected = Just 0.63 }
    , { func = "wfl", scale = 74.5, gender = Female, measurement = 8.5, expected = Just -0.71 }
    , { func = "wfl", scale = 74.5, gender = Female, measurement = 8.7, expected = Just -0.45 }
    , { func = "wfl", scale = 74.6, gender = Male, measurement = 10.8, expected = Just 1.61 }
    , { func = "wfl", scale = 75, gender = Female, measurement = 10, expected = Just 0.97 }
    , { func = "wfl", scale = 75, gender = Female, measurement = 8.4, expected = Just -0.96 }
    , { func = "wfl", scale = 75, gender = Female, measurement = 8.8, expected = Just -0.44 }
    , { func = "wfl", scale = 75, gender = Male, measurement = 8.5, expected = Just -1.37 }
    , { func = "wfl", scale = 75, gender = Male, measurement = 8.8, expected = Just -0.94 }
    , { func = "wfl", scale = 75, gender = Male, measurement = 8.9, expected = Just -0.8 }
    , { func = "wfl", scale = 75.1, gender = Female, measurement = 7.5, expected = Just -2.32 }
    , { func = "wfl", scale = 75.2, gender = Female, measurement = 9.7, expected = Just 0.6 }
    , { func = "wfl", scale = 75.3, gender = Female, measurement = 8.5, expected = Just -0.9 }
    , { func = "wfl", scale = 75.5, gender = Female, measurement = 9.7, expected = Just 0.53 }
    , { func = "wfl", scale = 75.6, gender = Female, measurement = 9.2, expected = Just -0.07 }
    , { func = "wfl", scale = 75.7, gender = Female, measurement = 10.6, expected = Just 1.44 }
    , { func = "wfl", scale = 75.7, gender = Male, measurement = 8, expected = Just -2.33 }
    , { func = "wfl", scale = 76, gender = Female, measurement = 8.5, expected = Just -1.06 }
    , { func = "wfl", scale = 76, gender = Female, measurement = 9.1, expected = Just -0.28 }
    , { func = "wfl", scale = 76, gender = Male, measurement = 10.1, expected = Just 0.48 }
    , { func = "wfl", scale = 76, gender = Male, measurement = 9.2, expected = Just -0.65 }
    , { func = "wfl", scale = 76, gender = Male, measurement = 9.6, expected = Just -0.13 }
    , { func = "wfl", scale = 76.4, gender = Female, measurement = 10.4, expected = Just 1.1 }
    , { func = "wfl", scale = 76.5, gender = Male, measurement = 8.8, expected = Just -1.32 }
    , { func = "wfl", scale = 76.5, gender = Male, measurement = 9.4, expected = Just -0.51 }
    , { func = "wfl", scale = 77, gender = Female, measurement = 11, expected = Just 1.57 }
    , { func = "wfl", scale = 77, gender = Female, measurement = 11, expected = Just 1.57 }
    , { func = "wfl", scale = 77, gender = Female, measurement = 12, expected = Just 2.47 }
    , { func = "wfl", scale = 77, gender = Female, measurement = 12.5, expected = Just 2.88 }
    , { func = "wfl", scale = 77, gender = Female, measurement = 9.2, expected = Just -0.38 }
    , { func = "wfl", scale = 77, gender = Female, measurement = 9.9, expected = Just 0.44 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 10, expected = Just 0.13 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 10, expected = Just 0.13 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 10.1, expected = Just 0.24 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 10.4, expected = Just 0.59 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 10.7, expected = Just 0.93 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 9, expected = Just -1.16 }
    , { func = "wfl", scale = 77, gender = Male, measurement = 9.4, expected = Just -0.62 }
    , { func = "wfl", scale = 77.5, gender = Male, measurement = 10, expected = Just 0.01 }
    , { func = "wfl", scale = 77.5, gender = Male, measurement = 9.5, expected = Just -0.61 }
    , { func = "wfl", scale = 78, gender = Female, measurement = 8.9, expected = Just -0.98 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 10.1, expected = Just 0.02 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 10.2, expected = Just 0.14 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 10.8, expected = Just 0.82 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 11.3, expected = Just 1.34 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 9, expected = Just -1.39 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 9.1, expected = Just -1.26 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 9.4, expected = Just -0.85 }
    , { func = "wfl", scale = 78, gender = Male, measurement = 9.9, expected = Just -0.22 }
    , { func = "wfl", scale = 78.1, gender = Female, measurement = 9.6, expected = Just -0.14 }
    , { func = "wfl", scale = 78.2, gender = Female, measurement = 10.1, expected = Just 0.4 }
    , { func = "wfl", scale = 78.3, gender = Male, measurement = 9.4, expected = Just -0.92 }
    , { func = "wfl", scale = 78.5, gender = Female, measurement = 9.6, expected = Just -0.23 }
    , { func = "wfl", scale = 78.5, gender = Male, measurement = 11.5, expected = Just 1.44 }
    , { func = "wfl", scale = 78.5, gender = Male, measurement = 9.9, expected = Just -0.33 }
    , { func = "wfl", scale = 78.6, gender = Male, measurement = 8.4, expected = Just -2.41 }
    , { func = "wfl", scale = 78.8, gender = Male, measurement = 60.3, expected = Just 44.24 }
    , { func = "wfl", scale = 79, gender = Female, measurement = 9.6, expected = Just -0.34 }
    , { func = "wfl", scale = 79, gender = Female, measurement = 9.6, expected = Just -0.34 }
    , { func = "wfl", scale = 79, gender = Male, measurement = 10, expected = Just -0.32 }
    , { func = "wfl", scale = 79, gender = Male, measurement = 10.1, expected = Just -0.2 }
    , { func = "wfl", scale = 79, gender = Male, measurement = 10.5, expected = Just 0.27 }
    , { func = "wfl", scale = 79, gender = Male, measurement = 97.7, expected = Just 76.76 }
    , { func = "wfl", scale = 79.1, gender = Male, measurement = 10.4, expected = Just 0.14 }
    , { func = "wfl", scale = 79.2, gender = Female, measurement = 9.8, expected = Just -0.15 }
    , { func = "wfl", scale = 79.4, gender = Female, measurement = 9, expected = Just -1.17 }
    , { func = "wfl", scale = 79.5, gender = Female, measurement = 10.5, expected = Just 0.55 }
    , { func = "wfl", scale = 80, gender = Female, measurement = 10.6, expected = Just 0.55 }
    , { func = "wfl", scale = 80, gender = Female, measurement = 10.8, expected = Just 0.75 }
    , { func = "wfl", scale = 80, gender = Female, measurement = 12.1, expected = Just 1.96 }
    , { func = "wfl", scale = 80, gender = Male, measurement = 10.4, expected = Just -0.05 }
    , { func = "wfl", scale = 80, gender = Male, measurement = 10.5, expected = Just 0.06 }
    , { func = "wfl", scale = 80, gender = Male, measurement = 10.6, expected = Just 0.17 }
    , { func = "wfl", scale = 80, gender = Male, measurement = 10.8, expected = Just 0.4 }
    , { func = "wfl", scale = 80, gender = Male, measurement = 9.8, expected = Just -0.78 }
    , { func = "wfl", scale = 80.4, gender = Female, measurement = 10.1, expected = Just -0.08 }
    , { func = "wfl", scale = 80.5, gender = Female, measurement = 11, expected = Just 0.84 }
    , { func = "wfl", scale = 80.5, gender = Male, measurement = 11.6, expected = Just 1.13 }
    , { func = "wfl", scale = 81, gender = Female, measurement = 10.2, expected = Just -0.11 }
    , { func = "wfl", scale = 81, gender = Female, measurement = 10.5, expected = Just 0.22 }
    , { func = "wfl", scale = 81, gender = Male, measurement = 8, expected = Just -3.56 }
    , { func = "wfl", scale = 81, gender = Male, measurement = 9.8, expected = Just -1 }
    , { func = "wfl", scale = 81.3, gender = Female, measurement = 10.6, expected = Just 0.25 }
    , { func = "wfl", scale = 81.5, gender = Female, measurement = 11.1, expected = Just 0.72 }
    , { func = "wfl", scale = 81.5, gender = Male, measurement = 10.5, expected = Just -0.27 }
    , { func = "wfl", scale = 81.5, gender = Male, measurement = 11.7, expected = Just 1.03 }
    , { func = "wfl", scale = 81.5, gender = Male, measurement = 9.9, expected = Just -0.99 }
    , { func = "wfl", scale = 81.7, gender = Female, measurement = 10.1, expected = Just -0.38 }
    , { func = "wfl", scale = 81.7, gender = Male, measurement = 10.3, expected = Just -0.55 }
    , { func = "wfl", scale = 82, gender = Female, measurement = 10.4, expected = Just -0.12 }
    , { func = "wfl", scale = 82, gender = Female, measurement = 11, expected = Just 0.5 }
    , { func = "wfl", scale = 82, gender = Female, measurement = 9.8, expected = Just -0.8 }
    , { func = "wfl", scale = 82, gender = Male, measurement = 11.8, expected = Just 1.02 }
    , { func = "wfl", scale = 82.3, gender = Male, measurement = 11, expected = Just 0.12 }
    , { func = "wfl", scale = 82.5, gender = Male, measurement = 10.9, expected = Just -0.04 }
    , { func = "wfl", scale = 82.5, gender = Male, measurement = 11.4, expected = Just 0.5 }
    , { func = "wfl", scale = 83, gender = Female, measurement = 10.2, expected = Just -0.59 }
    , { func = "wfl", scale = 83, gender = Female, measurement = 11.6, expected = Just 0.85 }
    , { func = "wfl", scale = 83, gender = Male, measurement = 10.3, expected = Just -0.85 }
    , { func = "wfl", scale = 83.2, gender = Male, measurement = 11, expected = Just -0.09 }
    , { func = "wfl", scale = 83.5, gender = Male, measurement = 9.9, expected = Just -1.48 }
    , { func = "wfl", scale = 84, gender = Female, measurement = 11, expected = Just 0.02 }
    , { func = "wfl", scale = 84, gender = Male, measurement = 11.8, expected = Just 0.56 }
    , { func = "wfl", scale = 84, gender = Male, measurement = 12.5, expected = Just 1.24 }
    , { func = "wfl", scale = 84, gender = Male, measurement = 12.9, expected = Just 1.61 }
    , { func = "wfl", scale = 85, gender = Female, measurement = 13.4, expected = Just 1.93 }
    , { func = "wfl", scale = 86, gender = Female, measurement = 11.8, expected = Just 0.32 }
    , { func = "wfl", scale = 87, gender = Female, measurement = 10, expected = Just -1.84 }
    , { func = "wfl", scale = 88, gender = Female, measurement = 12, expected = Just 0.03 }
    , { func = "wfl", scale = 92, gender = Female, measurement = 11, expected = Just -1.9 }
    , { func = "wfl", scale = 94, gender = Female, measurement = 10, expected = Just -3.48 }
    ]


bmiTestData : List ZScoreTestCase
bmiTestData =
    [ { func = "bmi", scale = 471, gender = Female, measurement = 17.78, expected = Just 1.21 }
    , { func = "bmi", scale = 25, gender = Male, measurement = 26.45, expected = Just 7.87 }
    , { func = "bmi", scale = 606, gender = Female, measurement = 15.5, expected = Just -0.07 }
    , { func = "bmi", scale = 474, gender = Female, measurement = 18.55, expected = Just 1.68 }
    , { func = "bmi", scale = 28, gender = Male, measurement = 25.85, expected = Just 7.25 }
    , { func = "bmi", scale = 606, gender = Female, measurement = 13.21, expected = Just -2.01 }
    , { func = "bmi", scale = 474, gender = Female, measurement = 18.55, expected = Just 1.68 }
    , { func = "bmi", scale = 28, gender = Male, measurement = 23.78, expected = Just 5.93 }
    , { func = "bmi", scale = 475, gender = Female, measurement = 20.24, expected = Just 2.6 }
    , { func = "bmi", scale = 675, gender = Female, measurement = 15.38, expected = Just -0.07 }
    , { func = "bmi", scale = 555, gender = Male, measurement = 16.02, expected = Just -0.08 }
    , { func = "bmi", scale = 775, gender = Male, measurement = 16.59, expected = Just 0.49 }
    , { func = "bmi", scale = 138, gender = Female, measurement = 18.9, expected = Just 1.3 }
    , { func = "bmi", scale = 348, gender = Male, measurement = 16.62, expected = Just -0.18 }
    , { func = "bmi", scale = 462, gender = Female, measurement = 16.89, expected = Just 0.62 }
    , { func = "bmi", scale = 409, gender = Male, measurement = 18.66, expected = Just 1.42 }
    , { func = "bmi", scale = 412, gender = Female, measurement = 16.98, expected = Just 0.55 }
    , { func = "bmi", scale = 442, gender = Male, measurement = 15.67, expected = Just -0.65 }
    , { func = "bmi", scale = 383, gender = Male, measurement = 15.59, expected = Just -0.89 }
    , { func = "bmi", scale = 638, gender = Male, measurement = 18.05, expected = Just 1.55 }
    , { func = "bmi", scale = 351, gender = Male, measurement = 15.63, expected = Just -0.96 }
    , { func = "bmi", scale = 654, gender = Female, measurement = 15.64, expected = Just 0.11 }
    , { func = "bmi", scale = 515, gender = Female, measurement = 15.75, expected = Just -0.05 }
    , { func = "bmi", scale = 644, gender = Female, measurement = 16.61, expected = Just 0.78 }
    , { func = "bmi", scale = 485, gender = Female, measurement = 14.93, expected = Just -0.74 }
    , { func = "bmi", scale = 422, gender = Female, measurement = 16.07, expected = Just -0.04 }
    , { func = "bmi", scale = 334, gender = Male, measurement = 15.89, expected = Just -0.8 }
    , { func = "bmi", scale = 657, gender = Female, measurement = 13.0, expected = Just -2.16 }
    , { func = "bmi", scale = 525, gender = Female, measurement = 21.08, expected = Just 3.12 }
    , { func = "bmi", scale = 79, gender = Male, measurement = 25.51, expected = Just 5.24 }
    , { func = "bmi", scale = 80, gender = Male, measurement = 25.0, expected = Just 4.93 }
    , { func = "bmi", scale = 619, gender = Male, measurement = 17.49, expected = Just 1.14 }
    , { func = "bmi", scale = 656, gender = Male, measurement = 16.75, expected = Just 0.68 }
    , { func = "bmi", scale = 790, gender = Female, measurement = 23.94, expected = Just 4.8 }
    , { func = "bmi", scale = 790, gender = Male, measurement = 16.76, expected = Just 0.63 }
    , { func = "bmi", scale = 153, gender = Female, measurement = 17.55, expected = Just 0.45 }
    , { func = "bmi", scale = 363, gender = Male, measurement = 15.62, expected = Just -0.93 }
    , { func = "bmi", scale = 398, gender = Male, measurement = 15.58, expected = Just -0.85 }
    , { func = "bmi", scale = 653, gender = Male, measurement = 17.75, expected = Just 1.38 }
    , { func = "bmi", scale = 366, gender = Male, measurement = 15.43, expected = Just -1.08 }
    , { func = "bmi", scale = 659, gender = Female, measurement = 16.97, expected = Just 1.04 }
    , { func = "bmi", scale = 500, gender = Female, measurement = 15.31, expected = Just -0.41 }
    , { func = "bmi", scale = 424, gender = Female, measurement = 22.98, expected = Just 3.87 }
    , { func = "bmi", scale = 349, gender = Male, measurement = 15.87, expected = Just -0.76 }
    , { func = "bmi", scale = 339, gender = Male, measurement = 561.22, expected = Just 300 }
    , { func = "bmi", scale = 382, gender = Male, measurement = 532.54, expected = Just 286.41 }
    , { func = "bmi", scale = 667, gender = Female, measurement = 768.0, expected = Just 395.72 }
    , { func = "bmi", scale = 1680, gender = Male, measurement = 15.84, expected = Just 0.45 }
    , { func = "bmi", scale = 1666, gender = Male, measurement = 17.69, expected = Just 1.69 }
    , { func = "bmi", scale = 1829, gender = Female, measurement = 14.71, expected = Just -0.39 }
    , { func = "bmi", scale = 1669, gender = Female, measurement = 14.41, expected = Just -0.6 }
    , { func = "bmi", scale = 1853, gender = Male, measurement = 15.61, expected = Just 0.31 }
    , { func = "bmi", scale = 1651, gender = Male, measurement = 15.62, expected = Just 0.28 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 16.35, expected = Just 0.69 }
    , { func = "bmi", scale = 1597, gender = Male, measurement = 13.64, expected = Just -1.38 }
    , { func = "bmi", scale = 1795, gender = Female, measurement = 17.34, expected = Just 1.26 }
    , { func = "bmi", scale = 1818, gender = Female, measurement = 17.34, expected = Just 1.25 }
    , { func = "bmi", scale = 1631, gender = Female, measurement = 17.34, expected = Just 1.3 }
    , { func = "bmi", scale = 1323, gender = Female, measurement = 14.13, expected = Just -0.91 }
    , { func = "bmi", scale = 1625, gender = Female, measurement = 14.01, expected = Just -0.92 }
    , { func = "bmi", scale = 1673, gender = Female, measurement = 16.3, expected = Just 0.68 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 16.24, expected = Just 0.63 }
    , { func = "bmi", scale = 1554, gender = Male, measurement = 15.47, expected = Just 0.14 }
    , { func = "bmi", scale = 1827, gender = Female, measurement = 13.71, expected = Just -1.14 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 20.54, expected = Just 2.66 }
    , { func = "bmi", scale = 1561, gender = Female, measurement = 14.55, expected = Just -0.51 }
    , { func = "bmi", scale = 1658, gender = Female, measurement = 15.26, expected = Just 0.01 }
    , { func = "bmi", scale = 1806, gender = Female, measurement = 15.4, expected = Just 0.08 }
    , { func = "bmi", scale = 1420, gender = Female, measurement = 17.4, expected = Just 1.39 }
    , { func = "bmi", scale = 1525, gender = Female, measurement = 16.33, expected = Just 0.72 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 16.24, expected = Just 0.63 }
    , { func = "bmi", scale = 1848, gender = Male, measurement = 16.58, expected = Just 0.97 }
    , { func = "bmi", scale = 1724, gender = Female, measurement = 17.24, expected = Just 1.22 }
    , { func = "bmi", scale = 1919, gender = Male, measurement = 15.27, expected = Just 0.01 }
    , { func = "bmi", scale = 1394, gender = Male, measurement = 14.67, expected = Just -0.57 }
    , { func = "bmi", scale = 1427, gender = Female, measurement = 13.82, expected = Just -1.12 }
    , { func = "bmi", scale = 1895, gender = Male, measurement = 16.56, expected = Just 0.94 }
    , { func = "bmi", scale = 1734, gender = Female, measurement = 14.15, expected = Just -0.8 }
    , { func = "bmi", scale = 1569, gender = Male, measurement = 14.48, expected = Just -0.65 }
    , { func = "bmi", scale = 1816, gender = Female, measurement = 15.17, expected = Just -0.07 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 14.7, expected = Just -0.38 }
    , { func = "bmi", scale = 916, gender = Male, measurement = 18.6, expected = Just 2.02 }
    , { func = "bmi", scale = 1456, gender = Male, measurement = 16.53, expected = Just 0.9 }
    , { func = "bmi", scale = 1814, gender = Male, measurement = 18.59, expected = Just 2.17 }
    , { func = "bmi", scale = 1554, gender = Female, measurement = 15.96, expected = Just 0.48 }
    , { func = "bmi", scale = 1123, gender = Male, measurement = 17.34, expected = Just 1.33 }
    , { func = "bmi", scale = 1230, gender = Female, measurement = 15.7, expected = Just 0.27 }
    , { func = "bmi", scale = 1738, gender = Male, measurement = 16.4, expected = Just 0.85 }
    , { func = "bmi", scale = 1607, gender = Male, measurement = 18.6, expected = Just 2.24 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 16.15, expected = Just 0.57 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 16.34, expected = Just 0.69 }
    , { func = "bmi", scale = 1620, gender = Male, measurement = 17.43, expected = Just 1.52 }
    , { func = "bmi", scale = 1711, gender = Female, measurement = 15.68, expected = Just 0.28 }
    , { func = "bmi", scale = 1535, gender = Male, measurement = 17.28, expected = Just 1.43 }
    , { func = "bmi", scale = 1801, gender = Male, measurement = 15.75, expected = Just 0.4 }
    , { func = "bmi", scale = 1818, gender = Male, measurement = 16.66, expected = Just 1.03 }
    , { func = "bmi", scale = 1905, gender = Female, measurement = 16.4, expected = Just 0.73 }
    , { func = "bmi", scale = 1785, gender = Male, measurement = 14.7, expected = Just -0.4 }
    , { func = "bmi", scale = 1919, gender = Male, measurement = 15.82, expected = Just 0.42 }
    , { func = "bmi", scale = 1919, gender = Female, measurement = 16.34, expected = Just 0.69 }
    , { func = "bmi", scale = 1633, gender = Male, measurement = 16.13, expected = Just 0.65 }
    , { func = "bmi", scale = 579, gender = Male, measurement = 16.77, expected = Just 0.55 }
    , { func = "bmi", scale = 297, gender = Male, measurement = 15.77, expected = Just -1 }
    , { func = "bmi", scale = 474, gender = Female, measurement = 15.7, expected = Just -0.17 }
    , { func = "bmi", scale = 387, gender = Male, measurement = 16.46, expected = Just -0.18 }
    , { func = "bmi", scale = 625, gender = Male, measurement = 15.33, expected = Just -0.5 }
    , { func = "bmi", scale = 325, gender = Female, measurement = 18.33, expected = Just 1.15 }
    , { func = "bmi", scale = 584, gender = Male, measurement = 16.6, expected = Just 0.44 }
    , { func = "bmi", scale = 396, gender = Female, measurement = 18.52, expected = Just 1.47 }
    , { func = "bmi", scale = 327, gender = Male, measurement = 16.38, expected = Just -0.43 }
    , { func = "bmi", scale = 753, gender = Male, measurement = 15.42, expected = Just -0.47 }
    , { func = "bmi", scale = 1403, gender = Female, measurement = 16.54, expected = Just 0.86 }
    , { func = "bmi", scale = 1403, gender = Male, measurement = 14.83, expected = Just -0.44 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 15.53, expected = Just 0.18 }
    , { func = "bmi", scale = 1462, gender = Female, measurement = 17.0, expected = Just 1.14 }
    , { func = "bmi", scale = 1403, gender = Female, measurement = 15.09, expected = Just -0.13 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 16.22, expected = Just 0.62 }
    , { func = "bmi", scale = 1403, gender = Male, measurement = 16.75, expected = Just 1.04 }
    , { func = "bmi", scale = 881, gender = Female, measurement = 14.66, expected = Just -0.71 }
    , { func = "bmi", scale = 461, gender = Female, measurement = 16.27, expected = Just 0.2 }
    , { func = "bmi", scale = 1768, gender = Male, measurement = 14.13, expected = Just -0.87 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 18.04, expected = Just 1.64 }
    , { func = "bmi", scale = 210, gender = Male, measurement = 14.28, expected = Just -2.42 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 15.1, expected = Just -0.11 }
    , { func = "bmi", scale = 173, gender = Female, measurement = 20.91, expected = Just 2.32 }
    , { func = "bmi", scale = 1403, gender = Female, measurement = 16.08, expected = Just 0.56 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 15.77, expected = Just 0.33 }
    , { func = "bmi", scale = 1619, gender = Male, measurement = 16.25, expected = Just 0.73 }
    , { func = "bmi", scale = 1554, gender = Female, measurement = 16.12, expected = Just 0.58 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 13.36, expected = Just -1.43 }
    , { func = "bmi", scale = 1768, gender = Male, measurement = 16.24, expected = Just 0.74 }
    , { func = "bmi", scale = 1403, gender = Female, measurement = 15.9, expected = Just 0.44 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 12.9, expected = Just -1.81 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 14.42, expected = Just -0.59 }
    , { func = "bmi", scale = 1768, gender = Female, measurement = 15.82, expected = Just 0.37 }
    , { func = "bmi", scale = 1849, gender = Male, measurement = 15.78, expected = Just 0.43 }
    , { func = "bmi", scale = 1919, gender = Male, measurement = 17.5, expected = Just 1.54 }
    , { func = "bmi", scale = 1051, gender = Male, measurement = 16.66, expected = Just 0.79 }
    , { func = "bmi", scale = 1860, gender = Female, measurement = 14.6, expected = Just -0.45 }
    , { func = "bmi", scale = 2285, gender = Male, measurement = 16.89, expected = Just 1.04 }
    , { func = "bmi", scale = 1295, gender = Male, measurement = 15.57, expected = Just 0.11 }
    , { func = "bmi", scale = 1628, gender = Male, measurement = 17.72, expected = Just 1.71 }
    , { func = "bmi", scale = 1662, gender = Female, measurement = 13.58, expected = Just -1.26 }
    , { func = "bmi", scale = 2061, gender = Female, measurement = 16.46, expected = Just 0.74 }
    , { func = "bmi", scale = 1842, gender = Female, measurement = 15.75, expected = Just 0.31 }
    , { func = "bmi", scale = 2176, gender = Female, measurement = 15.29, expected = Just 0.01 }
    , { func = "bmi", scale = 1653, gender = Female, measurement = 15.72, expected = Just 0.32 }
    , { func = "bmi", scale = 1743, gender = Male, measurement = 14.52, expected = Just -0.56 }
    , { func = "bmi", scale = 1847, gender = Female, measurement = 17.47, expected = Just 1.31 }
    , { func = "bmi", scale = 1893, gender = Female, measurement = 15.86, expected = Just 0.4 }
    , { func = "bmi", scale = 1916, gender = Male, measurement = 15.44, expected = Just 0.14 }
    , { func = "bmi", scale = 1742, gender = Female, measurement = 14.82, expected = Just -0.3 }
    , { func = "bmi", scale = 1874, gender = Male, measurement = 17.0, expected = Just 1.23 }
    , { func = "bmi", scale = 1495, gender = Male, measurement = 15.96, expected = Just 0.49 }
    , { func = "bmi", scale = 1829, gender = Male, measurement = 14.38, expected = Just -0.65 }
    , { func = "bmi", scale = 1767, gender = Female, measurement = 14.35, expected = Just -0.65 }
    , { func = "bmi", scale = 1572, gender = Male, measurement = 18.33, expected = Just 2.09 }
    , { func = "bmi", scale = 1809, gender = Male, measurement = 15.2, expected = Just 0 }
    , { func = "bmi", scale = 1178, gender = Male, measurement = 18.48, expected = Just 2.13 }
    , { func = "bmi", scale = 1848, gender = Female, measurement = 16.16, expected = Just 0.56 }
    , { func = "bmi", scale = 1909, gender = Female, measurement = 14.61, expected = Just -0.44 }
    , { func = "bmi", scale = 1698, gender = Female, measurement = 15.84, expected = Just 0.39 }
    , { func = "bmi", scale = 1648, gender = Female, measurement = 15.93, expected = Just 0.45 }
    , { func = "bmi", scale = 1762, gender = Male, measurement = 15.28, expected = Just 0.06 }
    , { func = "bmi", scale = 2185, gender = Male, measurement = 16.35, expected = Just 0.74 }
    , { func = "bmi", scale = 1755, gender = Male, measurement = 15.72, expected = Just 0.38 }
    , { func = "bmi", scale = 2022, gender = Female, measurement = 14.03, expected = Just -0.87 }
    , { func = "bmi", scale = 1871, gender = Male, measurement = 18.07, expected = Just 1.89 }
    , { func = "bmi", scale = 1852, gender = Male, measurement = 16.43, expected = Just 0.88 }
    , { func = "bmi", scale = 1768, gender = Male, measurement = 14.94, expected = Just -0.21 }
    , { func = "bmi", scale = 1866, gender = Male, measurement = 14.21, expected = Just -0.87 }
    , { func = "bmi", scale = 1919, gender = Male, measurement = 15.94, expected = Just 0.51 }
    , { func = "bmi", scale = 1963, gender = Male, measurement = 15.35, expected = Just 0.07 }
    , { func = "bmi", scale = 1729, gender = Male, measurement = 16.31, expected = Just 0.79 }
    , { func = "bmi", scale = 1652, gender = Male, measurement = 15.93, expected = Just 0.51 }
    , { func = "bmi", scale = 1936, gender = Female, measurement = 14.23, expected = Just -0.72 }
    , { func = "bmi", scale = 2197, gender = Male, measurement = 15.72, expected = Just 0.3 }
    , { func = "bmi", scale = 2261, gender = Female, measurement = 16.59, expected = Just 0.76 }
    , { func = "bmi", scale = 1592, gender = Female, measurement = 16.15, expected = Just 0.6 }
    , { func = "bmi", scale = 1946, gender = Female, measurement = 14.31, expected = Just -0.66 }
    , { func = "bmi", scale = 2181, gender = Female, measurement = 15.7, expected = Just 0.27 }
    , { func = "bmi", scale = 1875, gender = Male, measurement = 17.59, expected = Just 1.6 }
    , { func = "bmi", scale = 1513, gender = Female, measurement = 15.8, expected = Just 0.38 }
    , { func = "bmi", scale = 1681, gender = Female, measurement = 15.07, expected = Just -0.13 }
    , { func = "bmi", scale = 1893, gender = Male, measurement = 16.23, expected = Just 0.72 }
    , { func = "bmi", scale = 1764, gender = Female, measurement = 16.58, expected = Just 0.83 }
    , { func = "bmi", scale = 1599, gender = Male, measurement = 16.49, expected = Just 0.9 }
    , { func = "bmi", scale = 1916, gender = Female, measurement = 15.84, expected = Just 0.39 }
    , { func = "bmi", scale = 1484, gender = Female, measurement = 15.32, expected = Just 0.05 }
    , { func = "bmi", scale = 1468, gender = Male, measurement = 16.67, expected = Just 1 }
    , { func = "bmi", scale = 1863, gender = Female, measurement = 16.6, expected = Just 0.84 }
    , { func = "bmi", scale = 1282, gender = Female, measurement = 16.9, expected = Just 1.09 }
    , { func = "bmi", scale = 1582, gender = Female, measurement = 15.26, expected = Just 0.01 }
    , { func = "bmi", scale = 1507, gender = Female, measurement = 13.07, expected = Just -1.74 }
    , { func = "bmi", scale = 1304, gender = Female, measurement = 15.23, expected = Just -0.05 }
    , { func = "bmi", scale = 1717, gender = Male, measurement = 15.66, expected = Just 0.33 }
    , { func = "bmi", scale = 1849, gender = Female, measurement = 15.14, expected = Just -0.09 }
    , { func = "bmi", scale = 1707, gender = Female, measurement = 15.25, expected = Just -0.01 }
    , { func = "bmi", scale = 1887, gender = Female, measurement = 16.33, expected = Just 0.68 }
    , { func = "bmi", scale = 1818, gender = Male, measurement = 15.23, expected = Just 0.03 }
    , { func = "bmi", scale = 1562, gender = Female, measurement = 16.42, expected = Just 0.77 }
    , { func = "bmi", scale = 1819, gender = Male, measurement = 16.55, expected = Just 0.96 }
    , { func = "bmi", scale = 1558, gender = Female, measurement = 16.03, expected = Just 0.52 }
    , { func = "bmi", scale = 1920, gender = Male, measurement = 15.11, expected = Just -0.12 }
    , { func = "bmi", scale = 1594, gender = Male, measurement = 15.23, expected = Just -0.03 }
    , { func = "bmi", scale = 1728, gender = Female, measurement = 14.85, expected = Just -0.28 }
    , { func = "bmi", scale = 1872, gender = Male, measurement = 18.22, expected = Just 1.97 }
    , { func = "bmi", scale = 1877, gender = Female, measurement = 15.72, expected = Just 0.31 }
    , { func = "bmi", scale = 1911, gender = Female, measurement = 10.86, expected = Just -3.92 }
    , { func = "bmi", scale = 1818, gender = Female, measurement = 15.63, expected = Just 0.23 }
    , { func = "bmi", scale = 1833, gender = Female, measurement = 18.96, expected = Just 2.08 }
    , { func = "bmi", scale = 1920, gender = Female, measurement = 16.54, expected = Just 0.8 }
    , { func = "bmi", scale = 1168, gender = Male, measurement = 16.78, expected = Just 0.96 }
    , { func = "bmi", scale = 1278, gender = Female, measurement = 19.6, expected = Just 2.61 }
    , { func = "bmi", scale = 1394, gender = Male, measurement = 18.4, expected = Just 2.14 }
    , { func = "bmi", scale = 1350, gender = Female, measurement = 15.04, expected = Just -0.19 }
    , { func = "bmi", scale = 1274, gender = Female, measurement = 12.88, expected = Just -2.06 }
    , { func = "bmi", scale = 1366, gender = Female, measurement = 17.76, expected = Just 1.6 }
    , { func = "bmi", scale = 1325, gender = Male, measurement = 15.92, expected = Just 0.4 }
    , { func = "bmi", scale = 702, gender = Female, measurement = 11.32, expected = Just -3.87 }
    , { func = "bmi", scale = 124, gender = Male, measurement = 26.01, expected = Just 5.15 }
    , { func = "bmi", scale = 373, gender = Female, measurement = 12.0, expected = Just -3.65 }
    , { func = "bmi", scale = 725, gender = Male, measurement = 17.72, expected = Just 1.46 }
    , { func = "bmi", scale = 222, gender = Female, measurement = 18.06, expected = Just 0.74 }
    , { func = "bmi", scale = 432, gender = Male, measurement = 16.7, expected = Just 0.13 }
    , { func = "bmi", scale = 518, gender = Male, measurement = 15.73, expected = Just -0.4 }
    , { func = "bmi", scale = 546, gender = Female, measurement = 17.15, expected = Just 0.98 }
    , { func = "bmi", scale = 431, gender = Female, measurement = 14.29, expected = Just -1.4 }
    , { func = "bmi", scale = 467, gender = Male, measurement = 15.53, expected = Just -0.7 }
    , { func = "bmi", scale = 728, gender = Female, measurement = 16.0, expected = Just 0.44 }
    , { func = "bmi", scale = 569, gender = Female, measurement = 14.63, expected = Just -0.81 }
    , { func = "bmi", scale = 418, gender = Male, measurement = 15.18, expected = Just -1.14 }
    , { func = "bmi", scale = 749, gender = Female, measurement = 17.85, expected = Just 1.49 }
    , { func = "bmi", scale = 32, gender = Female, measurement = 13.37, expected = Just -0.94 }
    , { func = "bmi", scale = 76, gender = Male, measurement = 18.84, expected = Just 1.43 }
    , { func = "bmi", scale = 92, gender = Female, measurement = 16.35, expected = Just -0.01 }
    , { func = "bmi", scale = 397, gender = Male, measurement = 19.18, expected = Just 1.71 }
    , { func = "bmi", scale = 366, gender = Male, measurement = 15.35, expected = Just -1.14 }
    , { func = "bmi", scale = 466, gender = Male, measurement = 15.85, expected = Just -0.44 }
    , { func = "bmi", scale = 615, gender = Male, measurement = 18.57, expected = Just 1.85 }
    , { func = "bmi", scale = 594, gender = Male, measurement = 16.41, expected = Just 0.31 }
    , { func = "bmi", scale = 586, gender = Male, measurement = 14.79, expected = Just -1.05 }
    , { func = "bmi", scale = 648, gender = Male, measurement = 16.18, expected = Just 0.24 }
    , { func = "bmi", scale = 47, gender = Male, measurement = 17.34, expected = Just 1.04 }
    , { func = "bmi", scale = 106, gender = Female, measurement = 18.66, expected = Just 1.32 }
    , { func = "bmi", scale = 186, gender = Female, measurement = 16.73, expected = Just -0.12 }
    , { func = "bmi", scale = 167, gender = Female, measurement = 13.92, expected = Just -2.15 }
    , { func = "bmi", scale = 158, gender = Female, measurement = 16.62, expected = Just -0.16 }
    , { func = "bmi", scale = 338, gender = Male, measurement = 20.34, expected = Just 2.22 }
    , { func = "bmi", scale = 399, gender = Male, measurement = 15.43, expected = Just -0.98 }
    , { func = "bmi", scale = 401, gender = Female, measurement = 17.88, expected = Just 1.1 }
    , { func = "bmi", scale = 429, gender = Female, measurement = 15.86, expected = Just -0.17 }
    , { func = "bmi", scale = 454, gender = Female, measurement = 14.72, expected = Just -0.99 }
    , { func = "bmi", scale = 515, gender = Female, measurement = 15.58, expected = Just -0.18 }
    , { func = "bmi", scale = 518, gender = Female, measurement = 17.82, expected = Just 1.34 }
    , { func = "bmi", scale = 494, gender = Female, measurement = 16.56, expected = Just 0.48 }
    , { func = "bmi", scale = 197, gender = Male, measurement = 15.04, expected = Just -1.77 }
    , { func = "bmi", scale = 574, gender = Male, measurement = 13.96, expected = Just -1.86 }
    , { func = "bmi", scale = 645, gender = Male, measurement = 16.65, expected = Just 0.59 }
    , { func = "bmi", scale = 684, gender = Female, measurement = 15.62, expected = Just 0.12 }
    , { func = "bmi", scale = 734, gender = Male, measurement = 14.45, expected = Just -1.36 }
    , { func = "bmi", scale = 772, gender = Female, measurement = 20.64, expected = Just 3.03 }
    , { func = "bmi", scale = 779, gender = Female, measurement = 16.31, expected = Just 0.49 }
    , { func = "bmi", scale = 591, gender = Female, measurement = 15.47, expected = Just -0.12 }
    , { func = "bmi", scale = 583, gender = Male, measurement = 16.87, expected = Just 0.63 }
    , { func = "bmi", scale = 533, gender = Male, measurement = 156.55, expected = Just 80.12 }
    , { func = "bmi", scale = 409, gender = Female, measurement = 15.69, expected = Just -0.35 }
    , { func = "bmi", scale = 688, gender = Male, measurement = 17.61, expected = Just 1.34 }
    , { func = "bmi", scale = 908, gender = Male, measurement = 15.96, expected = Just 0.13 }
    , { func = "bmi", scale = 271, gender = Female, measurement = 19.11, expected = Just 1.46 }
    , { func = "bmi", scale = 481, gender = Male, measurement = 17.26, expected = Just 0.67 }
    , { func = "bmi", scale = 567, gender = Male, measurement = 15.64, expected = Just -0.36 }
    , { func = "bmi", scale = 567, gender = Male, measurement = 16.87, expected = Just 0.6 }
    , { func = "bmi", scale = 153, gender = Female, measurement = 26.33, expected = Just 5.1 }
    , { func = "bmi", scale = 542, gender = Male, measurement = 18.28, expected = Just 1.52 }
    , { func = "bmi", scale = 480, gender = Female, measurement = 14.08, expected = Just -1.45 }
    , { func = "bmi", scale = 545, gender = Female, measurement = 16.89, expected = Just 0.8 }
    , { func = "bmi", scale = 575, gender = Male, measurement = 15.82, expected = Just -0.19 }
    , { func = "bmi", scale = 516, gender = Male, measurement = 16.12, expected = Just -0.09 }
    , { func = "bmi", scale = 484, gender = Male, measurement = 15.93, expected = Just -0.33 }
    , { func = "bmi", scale = 648, gender = Female, measurement = 25.45, expected = Just 5.6 }
    , { func = "bmi", scale = 555, gender = Female, measurement = 15.67, expected = Just -0.02 }
    , { func = "bmi", scale = 467, gender = Male, measurement = 16.27, expected = Just -0.1 }
    , { func = "bmi", scale = 129, gender = Male, measurement = 21.63, expected = Just 2.72 }
    , { func = "bmi", scale = 144, gender = Male, measurement = 12.19, expected = Just -4.15 }
    , { func = "bmi", scale = 153, gender = Male, measurement = 16.38, expected = Just -0.65 }
    , { func = "bmi", scale = 125, gender = Female, measurement = 18.81, expected = Just 1.3 }
    , { func = "bmi", scale = 89, gender = Male, measurement = 18.47, expected = Just 1.06 }
    , { func = "bmi", scale = 131, gender = Female, measurement = 15.51, expected = Just -0.83 }
    , { func = "bmi", scale = 196, gender = Female, measurement = 17.2, expected = Just 0.19 }
    , { func = "bmi", scale = 278, gender = Female, measurement = 16.48, expected = Just -0.16 }
    , { func = "bmi", scale = 289, gender = Male, measurement = 16.38, expected = Just -0.54 }
    , { func = "bmi", scale = 420, gender = Female, measurement = 16.66, expected = Just 0.37 }
    , { func = "bmi", scale = 459, gender = Female, measurement = 14.87, expected = Just -0.85 }
    , { func = "bmi", scale = 468, gender = Female, measurement = 13.51, expected = Just -1.99 }
    , { func = "bmi", scale = 487, gender = Female, measurement = 15.52, expected = Just -0.28 }
    , { func = "bmi", scale = 491, gender = Male, measurement = 16.62, expected = Just 0.23 }
    , { func = "bmi", scale = 580, gender = Female, measurement = 15.95, expected = Just 0.22 }
    , { func = "bmi", scale = 627, gender = Male, measurement = 17.54, expected = Just 1.2 }
    , { func = "bmi", scale = 662, gender = Female, measurement = 18.55, expected = Just 2 }
    ]


bmiTestData2 : List ZScoreTestCase
bmiTestData2 =
    [ { func = "bmi", scale = 669, gender = Female, measurement = 14.81, expected = Just -0.53 }
    , { func = "bmi", scale = 674, gender = Female, measurement = 16.36, expected = Just 0.64 }
    , { func = "bmi", scale = 672, gender = Male, measurement = 17.55, expected = Just 1.28 }
    , { func = "bmi", scale = 742, gender = Female, measurement = 16.16, expected = Just 0.35 }
    , { func = "bmi", scale = 720, gender = Male, measurement = 14.2, expected = Just -1.38 }
    , { func = "bmi", scale = 722, gender = Female, measurement = 15.13, expected = Just -0.22 }
    , { func = "bmi", scale = 670, gender = Female, measurement = 15.74, expected = Just 0.19 }
    , { func = "bmi", scale = 739, gender = Male, measurement = 16.35, expected = Just 0.27 }
    , { func = "bmi", scale = 643, gender = Female, measurement = 16.04, expected = Just 0.38 }
    , { func = "bmi", scale = 580, gender = Male, measurement = 16.56, expected = Just 0.4 }
    , { func = "bmi", scale = 518, gender = Female, measurement = 13.3, expected = Just -2.08 }
    , { func = "bmi", scale = 500, gender = Male, measurement = 15.82, expected = Just -0.38 }
    , { func = "bmi", scale = 372, gender = Male, measurement = 17.5, expected = Just 0.53 }
    , { func = "bmi", scale = 380, gender = Male, measurement = 17.9, expected = Just 0.83 }
    , { func = "bmi", scale = 380, gender = Male, measurement = 18.26, expected = Just 1.07 }
    , { func = "bmi", scale = 328, gender = Female, measurement = 21.21, expected = Just 2.72 }
    , { func = "bmi", scale = 293, gender = Female, measurement = 15.87, expected = Just -0.55 }
    , { func = "bmi", scale = 283, gender = Female, measurement = 16.48, expected = Just -0.15 }
    , { func = "bmi", scale = 198, gender = Female, measurement = 18.12, expected = Just 0.76 }
    , { func = "bmi", scale = 158, gender = Female, measurement = 13.57, expected = Just -2.41 }
    , { func = "bmi", scale = 124, gender = Male, measurement = 14.78, expected = Just -1.8 }
    , { func = "bmi", scale = 67, gender = Female, measurement = 14.81, expected = Just -0.77 }
    , { func = "bmi", scale = 111, gender = Male, measurement = 19.32, expected = Just 1.46 }
    , { func = "bmi", scale = 127, gender = Female, measurement = 16.95, expected = Just 0.16 }
    , { func = "bmi", scale = 432, gender = Male, measurement = 17.64, expected = Just 0.8 }
    , { func = "bmi", scale = 401, gender = Male, measurement = 14.49, expected = Just -1.8 }
    , { func = "bmi", scale = 501, gender = Male, measurement = 15.45, expected = Just -0.68 }
    , { func = "bmi", scale = 605, gender = Female, measurement = 16.88, expected = Just 0.9 }
    , { func = "bmi", scale = 650, gender = Male, measurement = 17.9, expected = Just 1.48 }
    , { func = "bmi", scale = 629, gender = Male, measurement = 16.88, expected = Just 0.73 }
    , { func = "bmi", scale = 621, gender = Male, measurement = 14.96, expected = Just -0.83 }
    , { func = "bmi", scale = 683, gender = Male, measurement = 16.25, expected = Just 0.34 }
    , { func = "bmi", scale = 1953, gender = Male, measurement = 15.78, expected = Just 0.39 }
    , { func = "bmi", scale = 2023, gender = Male, measurement = 16.34, expected = Just 0.77 }
    , { func = "bmi", scale = 1155, gender = Male, measurement = 16.02, expected = Just 0.38 }
    , { func = "bmi", scale = 1964, gender = Female, measurement = 15.84, expected = Just 0.38 }
    , { func = "bmi", scale = 2389, gender = Male, measurement = 16.18, expected = Just 0.55 }
    , { func = "bmi", scale = 1399, gender = Male, measurement = 15.1, expected = Just -0.22 }
    , { func = "bmi", scale = 1732, gender = Male, measurement = 15.81, expected = Just 0.44 }
    , { func = "bmi", scale = 1766, gender = Female, measurement = 13.93, expected = Just -0.97 }
    , { func = "bmi", scale = 2165, gender = Female, measurement = 16.75, expected = Just 0.87 }
    , { func = "bmi", scale = 1946, gender = Female, measurement = 15.23, expected = Just -0.01 }
    , { func = "bmi", scale = 2280, gender = Female, measurement = 16.13, expected = Just 0.5 }
    , { func = "bmi", scale = 1757, gender = Female, measurement = 15.43, expected = Just 0.11 }
    , { func = "bmi", scale = 1847, gender = Male, measurement = 15.36, expected = Just 0.13 }
    , { func = "bmi", scale = 1951, gender = Female, measurement = 17.07, expected = Just 1.09 }
    , { func = "bmi", scale = 1997, gender = Female, measurement = 14.5, expected = Just -0.52 }
    , { func = "bmi", scale = 2020, gender = Male, measurement = 15.11, expected = Just -0.12 }
    , { func = "bmi", scale = 1846, gender = Female, measurement = 14.46, expected = Just -0.57 }
    , { func = "bmi", scale = 1978, gender = Male, measurement = 16.48, expected = Just 0.87 }
    , { func = "bmi", scale = 1599, gender = Male, measurement = 15.79, expected = Just 0.39 }
    , { func = "bmi", scale = 1933, gender = Male, measurement = 14.41, expected = Just -0.69 }
    , { func = "bmi", scale = 1871, gender = Female, measurement = 14.55, expected = Just -0.49 }
    , { func = "bmi", scale = 1676, gender = Male, measurement = 18.21, expected = Just 2 }
    , { func = "bmi", scale = 1913, gender = Male, measurement = 15.17, expected = Just -0.07 }
    , { func = "bmi", scale = 1282, gender = Male, measurement = 18.31, expected = Just 2.06 }
    , { func = "bmi", scale = 1952, gender = Female, measurement = 15.84, expected = Just 0.38 }
    , { func = "bmi", scale = 2013, gender = Female, measurement = 16.02, expected = Just 0.49 }
    , { func = "bmi", scale = 1802, gender = Female, measurement = 16.53, expected = Just 0.8 }
    , { func = "bmi", scale = 1752, gender = Female, measurement = 16.05, expected = Just 0.51 }
    , { func = "bmi", scale = 1866, gender = Male, measurement = 15.69, expected = Just 0.32 }
    , { func = "bmi", scale = 2289, gender = Male, measurement = 17.59, expected = Just 1.45 }
    , { func = "bmi", scale = 1859, gender = Male, measurement = 17.81, expected = Just 1.74 }
    , { func = "bmi", scale = 2126, gender = Female, measurement = 14.05, expected = Just -0.85 }
    , { func = "bmi", scale = 1975, gender = Male, measurement = 17.45, expected = Just 1.49 }
    , { func = "bmi", scale = 1956, gender = Male, measurement = 15.86, expected = Just 0.45 }
    , { func = "bmi", scale = 1872, gender = Male, measurement = 13.46, expected = Just -1.57 }
    , { func = "bmi", scale = 1970, gender = Male, measurement = 14.46, expected = Just -0.65 }
    , { func = "bmi", scale = 2067, gender = Male, measurement = 15.42, expected = Just 0.11 }
    , { func = "bmi", scale = 1833, gender = Male, measurement = 15.87, expected = Just 0.5 }
    , { func = "bmi", scale = 1756, gender = Male, measurement = 14.33, expected = Just -0.71 }
    , { func = "bmi", scale = 2040, gender = Female, measurement = 14.38, expected = Just -0.61 }
    , { func = "bmi", scale = 2301, gender = Male, measurement = 15.31, expected = Just -0.03 }
    , { func = "bmi", scale = 1696, gender = Female, measurement = 15.69, expected = Just 0.29 }
    , { func = "bmi", scale = 2050, gender = Female, measurement = 14.25, expected = Just -0.7 }
    , { func = "bmi", scale = 2285, gender = Female, measurement = 15.09, expected = Just -0.13 }
    , { func = "bmi", scale = 1979, gender = Male, measurement = 17.27, expected = Just 1.38 }
    , { func = "bmi", scale = 1617, gender = Female, measurement = 15.7, expected = Just 0.31 }
    , { func = "bmi", scale = 1697, gender = Female, measurement = 13.62, expected = Just -1.22 }
    , { func = "bmi", scale = 1388, gender = Female, measurement = 15.73, expected = Just 0.32 }
    , { func = "bmi", scale = 1328, gender = Male, measurement = 15.54, expected = Just 0.1 }
    , { func = "bmi", scale = 1923, gender = Female, measurement = 16.51, expected = Just 0.78 }
    , { func = "bmi", scale = 1673, gender = Female, measurement = 16.11, expected = Just 0.56 }
    , { func = "bmi", scale = 1736, gender = Female, measurement = 16.52, expected = Just 0.8 }
    , { func = "bmi", scale = 1428, gender = Female, measurement = 13.67, expected = Just -1.25 }
    , { func = "bmi", scale = 1936, gender = Male, measurement = 15.81, expected = Just 0.41 }
    , { func = "bmi", scale = 1778, gender = Female, measurement = 16.79, expected = Just 0.95 }
    , { func = "bmi", scale = 1525, gender = Female, measurement = 17.62, expected = Just 1.49 }
    , { func = "bmi", scale = 1630, gender = Female, measurement = 16.28, expected = Just 0.68 }
    , { func = "bmi", scale = 1829, gender = Female, measurement = 17.16, expected = Just 1.15 }
    , { func = "bmi", scale = 1974, gender = Female, measurement = 14.65, expected = Just -0.41 }
    , { func = "bmi", scale = 1858, gender = Female, measurement = 17.4, expected = Just 1.29 }
    , { func = "bmi", scale = 1499, gender = Male, measurement = 14.82, expected = Just -0.4 }
    , { func = "bmi", scale = 1532, gender = Female, measurement = 13.44, expected = Just -1.41 }
    , { func = "bmi", scale = 1872, gender = Male, measurement = 13.8, expected = Just -1.24 }
    , { func = "bmi", scale = 1624, gender = Male, measurement = 14.77, expected = Just -0.39 }
    , { func = "bmi", scale = 1339, gender = Female, measurement = 17.73, expected = Just 1.59 }
    , { func = "bmi", scale = 1237, gender = Male, measurement = 17.54, expected = Just 1.54 }
    , { func = "bmi", scale = 1839, gender = Female, measurement = 12.86, expected = Just -1.85 }
    , { func = "bmi", scale = 1265, gender = Male, measurement = 17.53, expected = Just 1.54 }
    , { func = "bmi", scale = 1021, gender = Male, measurement = 18.81, expected = Just 2.24 }
    , { func = "bmi", scale = 1561, gender = Male, measurement = 15.17, expected = Just -0.09 }
    , { func = "bmi", scale = 1228, gender = Male, measurement = 17.6, expected = Just 1.57 }
    , { func = "bmi", scale = 1970, gender = Female, measurement = 17.62, expected = Just 1.37 }
    , { func = "bmi", scale = 1843, gender = Male, measurement = 16.86, expected = Just 1.16 }
    , { func = "bmi", scale = 1803, gender = Male, measurement = 15.84, expected = Just 0.47 }
    , { func = "bmi", scale = 1580, gender = Female, measurement = 15.08, expected = Just -0.12 }
    , { func = "bmi", scale = 1311, gender = Male, measurement = 15.18, expected = Just -0.2 }
    , { func = "bmi", scale = 1805, gender = Male, measurement = 16.52, expected = Just 0.94 }
    , { func = "bmi", scale = 1640, gender = Male, measurement = 17.26, expected = Just 1.42 }
    , { func = "bmi", scale = 2024, gender = Male, measurement = 20.3, expected = Just 2.96 }
    , { func = "bmi", scale = 1733, gender = Male, measurement = 17.74, expected = Just 1.71 }
    , { func = "bmi", scale = 1821, gender = Male, measurement = 15.43, expected = Just 0.18 }
    , { func = "bmi", scale = 1953, gender = Female, measurement = 14.89, expected = Just -0.24 }
    , { func = "bmi", scale = 1991, gender = Female, measurement = 16.63, expected = Just 0.84 }
    , { func = "bmi", scale = 1922, gender = Male, measurement = 15.16, expected = Just -0.08 }
    , { func = "bmi", scale = 1666, gender = Female, measurement = 16.21, expected = Just 0.63 }
    , { func = "bmi", scale = 1662, gender = Female, measurement = 16.04, expected = Just 0.52 }
    , { func = "bmi", scale = 1976, gender = Male, measurement = 15.19, expected = Just -0.05 }
    , { func = "bmi", scale = 1981, gender = Female, measurement = 15.37, expected = Just 0.08 }
    , { func = "bmi", scale = 1976, gender = Female, measurement = 14.23, expected = Just -0.72 }
    , { func = "bmi", scale = 1925, gender = Male, measurement = 16.03, expected = Just 0.57 }
    , { func = "bmi", scale = 1937, gender = Female, measurement = 16.75, expected = Just 0.92 }
    , { func = "bmi", scale = 1843, gender = Female, measurement = 14.17, expected = Just -0.78 }
    , { func = "bmi", scale = 1475, gender = Female, measurement = 15.71, expected = Just 0.31 }
    , { func = "bmi", scale = 1272, gender = Male, measurement = 16.25, expected = Just 0.63 }
    , { func = "bmi", scale = 1785, gender = Female, measurement = 14.79, expected = Just -0.33 }
    , { func = "bmi", scale = 1997, gender = Male, measurement = 15.78, expected = Just 0.38 }
    , { func = "bmi", scale = 1868, gender = Female, measurement = 16.0, expected = Just 0.49 }
    , { func = "bmi", scale = 1703, gender = Male, measurement = 16.36, expected = Just 0.82 }
    , { func = "bmi", scale = 2020, gender = Female, measurement = 14.68, expected = Just -0.39 }
    , { func = "bmi", scale = 1588, gender = Female, measurement = 15.22, expected = Just -0.02 }
    , { func = "bmi", scale = 1116, gender = Male, measurement = 34.16, expected = Just 11.79 }
    , { func = "bmi", scale = 1313, gender = Female, measurement = 19.28, expected = Just 2.44 }
    , { func = "bmi", scale = 1436, gender = Male, measurement = 14.49, expected = Just -0.71 }
    , { func = "bmi", scale = 1565, gender = Male, measurement = 15.78, expected = Just 0.38 }
    , { func = "bmi", scale = 986, gender = Female, measurement = 16.07, expected = Just 0.45 }
    , { func = "bmi", scale = 1880, gender = Female, measurement = 13.79, expected = Just -1.08 }
    , { func = "bmi", scale = 1562, gender = Male, measurement = 15.84, expected = Just 0.42 }
    , { func = "bmi", scale = 1300, gender = Male, measurement = 16.47, expected = Just 0.8 }
    , { func = "bmi", scale = 1127, gender = Male, measurement = 15.64, expected = Just 0.05 }
    , { func = "bmi", scale = 1572, gender = Male, measurement = 15.3, expected = Just 0.02 }
    , { func = "bmi", scale = 1459, gender = Female, measurement = 15.61, expected = Just 0.25 }
    , { func = "bmi", scale = 1546, gender = Female, measurement = 15.6, expected = Just 0.24 }
    , { func = "bmi", scale = 1239, gender = Female, measurement = 14.69, expected = Just -0.49 }
    , { func = "bmi", scale = 1967, gender = Female, measurement = 14.83, expected = Just -0.28 }
    , { func = "bmi", scale = 1386, gender = Female, measurement = 16.34, expected = Just 0.73 }
    , { func = "bmi", scale = 1686, gender = Female, measurement = 15.29, expected = Just 0.02 }
    , { func = "bmi", scale = 2012, gender = Male, measurement = 14.16, expected = Just -0.91 }
    , { func = "bmi", scale = 1611, gender = Female, measurement = 14.38, expected = Just -0.63 }
    , { func = "bmi", scale = 1962, gender = Male, measurement = 14.39, expected = Just -0.71 }
    , { func = "bmi", scale = 1634, gender = Female, measurement = 13.53, expected = Just -1.31 }
    , { func = "bmi", scale = 1467, gender = Male, measurement = 16.27, expected = Just 0.72 }
    , { func = "bmi", scale = 1690, gender = Female, measurement = 15.3, expected = Just 0.03 }
    , { func = "bmi", scale = 1310, gender = Male, measurement = 16.07, expected = Just 0.51 }
    , { func = "bmi", scale = 1408, gender = Female, measurement = 15.09, expected = Just -0.13 }
    , { func = "bmi", scale = 956, gender = Female, measurement = 16.5, expected = Just 0.73 }
    , { func = "bmi", scale = 1309, gender = Female, measurement = 13.85, expected = Just -1.15 }
    , { func = "bmi", scale = 1085, gender = Male, measurement = 17.17, expected = Just 1.18 }
    , { func = "bmi", scale = 1150, gender = Male, measurement = 16.67, expected = Just 0.86 }
    , { func = "bmi", scale = 1236, gender = Male, measurement = 18.67, expected = Just 2.28 }
    , { func = "bmi", scale = 961, gender = Male, measurement = 16.56, expected = Just 0.64 }
    , { func = "bmi", scale = 244, gender = Male, measurement = 17.32, expected = Just 0.04 }
    , { func = "bmi", scale = 363, gender = Male, measurement = 16.97, expected = Just 0.12 }
    , { func = "bmi", scale = 360, gender = Female, measurement = 18.91, expected = Just 1.59 }
    , { func = "bmi", scale = 424, gender = Male, measurement = 16.82, expected = Just 0.19 }
    , { func = "bmi", scale = 402, gender = Male, measurement = 16.03, expected = Just -0.48 }
    , { func = "bmi", scale = 579, gender = Female, measurement = 15.62, expected = Just -0.02 }
    , { func = "bmi", scale = 492, gender = Male, measurement = 17.64, expected = Just 0.97 }
    , { func = "bmi", scale = 430, gender = Female, measurement = 16.1, expected = Just 0 }
    , { func = "bmi", scale = 689, gender = Male, measurement = 16.24, expected = Just 0.35 }
    , { func = "bmi", scale = 501, gender = Female, measurement = 18.5, expected = Just 1.71 }
    , { func = "bmi", scale = 432, gender = Male, measurement = 16.74, expected = Just 0.16 }
    , { func = "bmi", scale = 858, gender = Male, measurement = 15.06, expected = Just -0.67 }
    , { func = "bmi", scale = 1508, gender = Female, measurement = 16.95, expected = Just 1.11 }
    , { func = "bmi", scale = 1508, gender = Male, measurement = 15.26, expected = Just -0.04 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 15.87, expected = Just 0.41 }
    , { func = "bmi", scale = 1567, gender = Female, measurement = 16.88, expected = Just 1.05 }
    , { func = "bmi", scale = 1508, gender = Female, measurement = 15.87, expected = Just 0.42 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 16.93, expected = Just 1.03 }
    , { func = "bmi", scale = 1508, gender = Male, measurement = 14.53, expected = Just -0.63 }
    , { func = "bmi", scale = 986, gender = Female, measurement = 14.89, expected = Just -0.46 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 14.61, expected = Just -0.45 }
    , { func = "bmi", scale = 1508, gender = Female, measurement = 17.78, expected = Just 1.59 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 15.3, expected = Just 0.04 }
    , { func = "bmi", scale = 1724, gender = Male, measurement = 16.16, expected = Just 0.68 }
    , { func = "bmi", scale = 1659, gender = Female, measurement = 16.26, expected = Just 0.65 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 13.88, expected = Just -1.01 }
    , { func = "bmi", scale = 1873, gender = Male, measurement = 16.05, expected = Just 0.59 }
    , { func = "bmi", scale = 1508, gender = Female, measurement = 16.5, expected = Just 0.83 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 14.47, expected = Just -0.55 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 15.31, expected = Just 0.04 }
    , { func = "bmi", scale = 1873, gender = Female, measurement = 15.45, expected = Just 0.14 }
    , { func = "bmi", scale = 1764, gender = Female, measurement = 16.43, expected = Just 0.74 }
    , { func = "bmi", scale = 1812, gender = Male, measurement = 15.94, expected = Just 0.54 }
    , { func = "bmi", scale = 1839, gender = Male, measurement = 16.13, expected = Just 0.68 }
    , { func = "bmi", scale = 1669, gender = Female, measurement = 18.16, expected = Just 1.74 }
    , { func = "bmi", scale = 1786, gender = Male, measurement = 17.54, expected = Just 1.58 }
    , { func = "bmi", scale = 1772, gender = Male, measurement = 16.22, expected = Just 0.73 }
    , { func = "bmi", scale = 1886, gender = Male, measurement = 16.56, expected = Just 0.94 }
    , { func = "bmi", scale = 1891, gender = Female, measurement = 17.63, expected = Just 1.4 }
    , { func = "bmi", scale = 1935, gender = Female, measurement = 15.42, expected = Just 0.12 }
    , { func = "bmi", scale = 1518, gender = Female, measurement = 17.04, expected = Just 1.16 }
    , { func = "bmi", scale = 1775, gender = Female, measurement = 15.55, expected = Just 0.18 }
    , { func = "bmi", scale = 1757, gender = Male, measurement = 15.62, expected = Just 0.3 }
    , { func = "bmi", scale = 1914, gender = Male, measurement = 14.91, expected = Just -0.28 }
    , { func = "bmi", scale = 1914, gender = Male, measurement = 15.05, expected = Just -0.17 }
    , { func = "bmi", scale = 2025, gender = Male, measurement = 16.33, expected = Just 0.76 }
    , { func = "bmi", scale = 1914, gender = Male, measurement = 15.79, expected = Just 0.4 }
    , { func = "bmi", scale = 1899, gender = Male, measurement = 13.26, expected = Just -1.76 }
    , { func = "bmi", scale = 1764, gender = Female, measurement = 15.66, expected = Just 0.26 }
    , { func = "bmi", scale = 1625, gender = Male, measurement = 15.51, expected = Just 0.19 }
    , { func = "bmi", scale = 1670, gender = Male, measurement = 16.6, expected = Just 0.98 }
    , { func = "bmi", scale = 1972, gender = Male, measurement = 15.8, expected = Just 0.4 }
    , { func = "bmi", scale = 1739, gender = Male, measurement = 15.4, expected = Just 0.14 }
    , { func = "bmi", scale = 1582, gender = Male, measurement = 17.22, expected = Just 1.39 }
    , { func = "bmi", scale = 1933, gender = Female, measurement = 13.77, expected = Just -1.09 }
    , { func = "bmi", scale = 1441, gender = Female, measurement = 15.79, expected = Just 0.37 }
    , { func = "bmi", scale = 1901, gender = Female, measurement = 17.12, expected = Just 1.13 }
    , { func = "bmi", scale = 1337, gender = Female, measurement = 19.46, expected = Just 2.53 }
    , { func = "bmi", scale = 1582, gender = Female, measurement = 15.99, expected = Just 0.5 }
    , { func = "bmi", scale = 1706, gender = Female, measurement = 14.81, expected = Just -0.31 }
    , { func = "bmi", scale = 1750, gender = Female, measurement = 15.4, expected = Just 0.09 }
    , { func = "bmi", scale = 1731, gender = Male, measurement = 16.43, expected = Just 0.87 }
    , { func = "bmi", scale = 1654, gender = Male, measurement = 14.56, expected = Just -0.55 }
    , { func = "bmi", scale = 1874, gender = Female, measurement = 16.7, expected = Just 0.9 }
    , { func = "bmi", scale = 1509, gender = Female, measurement = 15.96, expected = Just 0.48 }
    , { func = "bmi", scale = 1886, gender = Male, measurement = 14.54, expected = Just -0.59 }
    , { func = "bmi", scale = 1710, gender = Male, measurement = 15.5, expected = Just 0.2 }
    , { func = "bmi", scale = 1985, gender = Male, measurement = 17.24, expected = Just 1.36 }
    , { func = "bmi", scale = 716, gender = Male, measurement = 16.01, expected = Just 0.21 }
    , { func = "bmi", scale = 936, gender = Male, measurement = 16.12, expected = Just 0.28 }
    , { func = "bmi", scale = 299, gender = Female, measurement = 0.18, expected = Just -14.38 }
    , { func = "bmi", scale = 509, gender = Male, measurement = 16.33, expected = Just 0.05 }
    , { func = "bmi", scale = 595, gender = Male, measurement = 16.25, expected = Just 0.19 }
    , { func = "bmi", scale = 623, gender = Female, measurement = 16.7, expected = Just 0.81 }
    , { func = "bmi", scale = 570, gender = Male, measurement = 16.72, expected = Just 0.5 }
    , { func = "bmi", scale = 508, gender = Female, measurement = 14.47, expected = Just -1.07 }
    , { func = "bmi", scale = 336, gender = Male, measurement = 16.7, expected = Just -0.16 }
    , { func = "bmi", scale = 573, gender = Female, measurement = 16.89, expected = Just 0.86 }
    , { func = "bmi", scale = 603, gender = Male, measurement = 15.11, expected = Just -0.73 }
    , { func = "bmi", scale = 544, gender = Male, measurement = 15.99, expected = Just -0.13 }
    , { func = "bmi", scale = 512, gender = Male, measurement = 16.06, expected = Just -0.15 }
    , { func = "bmi", scale = 676, gender = Female, measurement = 14.57, expected = Just -0.71 }
    , { func = "bmi", scale = 646, gender = Female, measurement = 15.38, expected = Just -0.1 }
    , { func = "bmi", scale = 583, gender = Female, measurement = 14.99, expected = Just -0.5 }
    , { func = "bmi", scale = 495, gender = Male, measurement = 16.07, expected = Just -0.19 }
    , { func = "bmi", scale = 157, gender = Male, measurement = 21.07, expected = Just 2.34 }
    , { func = "bmi", scale = 181, gender = Male, measurement = 16.9, expected = Just -0.32 }
    , { func = "bmi", scale = 153, gender = Female, measurement = 18.67, expected = Just 1.13 }
    , { func = "bmi", scale = 56, gender = Male, measurement = 16.64, expected = Just 0.33 }
    , { func = "bmi", scale = 22, gender = Female, measurement = 13.74, expected = Just -0.21 }
    , { func = "bmi", scale = 105, gender = Male, measurement = 18.43, expected = Just 0.93 }
    , { func = "bmi", scale = 110, gender = Male, measurement = 19.67, expected = Just 1.67 }
    , { func = "bmi", scale = 249, gender = Female, measurement = 17.06, expected = Just 0.16 }
    , { func = "bmi", scale = 221, gender = Female, measurement = 16.29, expected = Just -0.41 }
    , { func = "bmi", scale = 401, gender = Male, measurement = 19.41, expected = Just 1.85 }
    , { func = "bmi", scale = 462, gender = Male, measurement = 15.89, expected = Just -0.42 }
    , { func = "bmi", scale = 464, gender = Female, measurement = 17.02, expected = Just 0.71 }
    , { func = "bmi", scale = 492, gender = Female, measurement = 15.06, expected = Just -0.63 }
    , { func = "bmi", scale = 517, gender = Female, measurement = 14.28, expected = Just -1.21 }
    , { func = "bmi", scale = 578, gender = Female, measurement = 15.55, expected = Just -0.08 }
    , { func = "bmi", scale = 581, gender = Female, measurement = 16.52, expected = Just 0.62 }
    , { func = "bmi", scale = 557, gender = Female, measurement = 16.71, expected = Just 0.71 }
    , { func = "bmi", scale = 260, gender = Male, measurement = 97.11, expected = Just 43.81 }
    , { func = "bmi", scale = 637, gender = Male, measurement = 13.6, expected = Just -2.11 }
    , { func = "bmi", scale = 708, gender = Male, measurement = 16.62, expected = Just 0.66 }
    , { func = "bmi", scale = 1735, gender = Male, measurement = 17.82, expected = Just 1.76 }
    , { func = "bmi", scale = 1394, gender = Male, measurement = 20.81, expected = Just 3.58 }
    , { func = "bmi", scale = 1913, gender = Female, measurement = 16.0, expected = Just 0.48 }
    , { func = "bmi", scale = 158, gender = Female, measurement = 15.86, expected = Just -0.68 }
    , { func = "bmi", scale = 218, gender = Female, measurement = 17.99, expected = Just 0.69 }
    , { func = "bmi", scale = 523, gender = Male, measurement = 17.03, expected = Just 0.62 }
    , { func = "bmi", scale = 492, gender = Male, measurement = 15.43, expected = Just -0.71 }
    , { func = "bmi", scale = 592, gender = Male, measurement = 14.94, expected = Just -0.91 }
    , { func = "bmi", scale = 696, gender = Female, measurement = 16.84, expected = Just 0.99 }
    , { func = "bmi", scale = 712, gender = Male, measurement = 15.31, expected = Just -0.38 }
    , { func = "bmi", scale = 717, gender = Female, measurement = 15.59, expected = Just 0.13 }
    , { func = "bmi", scale = 709, gender = Male, measurement = 16.82, expected = Just 0.81 }
    , { func = "bmi", scale = 659, gender = Male, measurement = 14.9, expected = Just -0.81 }
    , { func = "bmi", scale = 659, gender = Male, measurement = 15.81, expected = Just -0.04 }
    , { func = "bmi", scale = 535, gender = Female, measurement = 15.79, expected = Just 0.02 }
    ]


expectNear : Maybe ZScore -> Maybe ZScore -> Expectation
expectNear expected actual =
    case ( expected, actual ) of
        ( Just e, Just a ) ->
            Expect.within (Absolute 0.01) e a

        ( Nothing, Nothing ) ->
            Expect.pass

        ( Nothing, a ) ->
            Expect.fail <| "Expected Nothing, got " ++ Debug.toString a

        ( e, Nothing ) ->
            Expect.fail <| "Expected " ++ Debug.toString e ++ ", got Nothing"


{-| This makes a test for each of the data points above. Again, this isn't
how you'd construct an Elm-only test, but it's convenient for sharing the
same basic test cases with the backend tests.
-}
calculateZScoreTest : Test
calculateZScoreTest =
    [ originalTestData
    , wfaTestData
    , wfaTestData2
    , lfaTestData
    , lfaTestData2
    , wfhTestData
    , wflTestData
    , bmiTestData
    , bmiTestData2
    ]
        |> List.concat
        |> List.indexedMap
            (\index { func, scale, gender, measurement, expected } ->
                let
                    testName =
                        String.join " " [ Debug.toString index, func, Debug.toString scale, Debug.toString gender, Debug.toString measurement, Debug.toString expected ]
                in
                case func of
                    "lfa" ->
                        test testName <|
                            \_ ->
                                zScoreLengthHeightForAge testModel (Days (round scale)) gender (Centimetres measurement)
                                    |> expectNear expected

                    "wfa" ->
                        test testName <|
                            \_ ->
                                zScoreWeightForAge testModel (Days (round scale)) gender (Kilograms measurement)
                                    |> expectNear expected

                    "bmi" ->
                        test testName <|
                            \_ ->
                                zScoreBmiForAge testModel (Days (round scale)) gender (BMI measurement)
                                    |> expectNear expected

                    "wfl" ->
                        test testName <|
                            \_ ->
                                zScoreWeightForLength testModel (Length scale) gender (Kilograms measurement)
                                    |> expectNear expected

                    "wfh" ->
                        test testName <|
                            \_ ->
                                zScoreWeightForHeight testModel (Height scale) gender (Kilograms measurement)
                                    |> expectNear expected

                    _ ->
                        test testName <|
                            \_ ->
                                Expect.fail <| "Unknown test: " ++ func
            )
        |> describe "Calculations"


all : Test
all =
    describe "ZScore"
        [ calculateZScoreTest
        , childPointsTest
        , fetchAllTablesTest
        , handleForAgeTablesTest
        , unchangedChartsGridTest
        , weightForAge0To2GridTest
        , xAxisLinesOverFiveTest
        , yAxisLinesTest
        , zeroToTwoChartsTest
        ]


fetchAllTablesTest : Test
fetchAllTablesTest =
    let
        ( fetching, _ ) =
            update FetchAllTables emptyModel
    in
    describe "FetchAllTables"
        [ test "requests every table" <|
            \_ ->
                fetching
                    |> Expect.equal
                        { bmiForAge = Loading
                        , headCircumferenceForAge = Loading
                        , lengthHeightForAge = Loading
                        , muacForAge = Loading
                        , weightForAge = Loading
                        , weightForHeight = Loading
                        , weightForLength = Loading
                        }
        ]


handleForAgeTablesTest : Test
handleForAgeTablesTest =
    let
        table =
            [ ( Days 274, { l = 1, m = Centimetres 14, s = 0.1 } ) ]
                |> Utils.AllDict.fromList (\(Days days) -> days)

        loaded =
            Success { male = table, female = table }

        afterHandling msg =
            update msg emptyModel
                |> Tuple.first
    in
    describe "A loaded table is stored as its own measurement's table only"
        [ test "MUAC for age" <|
            \_ ->
                afterHandling (HandleMuacForAgeTables loaded)
                    |> Expect.equal { emptyModel | muacForAge = loaded }
        , test "head circumference for age" <|
            \_ ->
                afterHandling (HandleHeadCircumferenceForAgeTables loaded)
                    |> Expect.equal { emptyModel | headCircumferenceForAge = loaded }
        ]


zeroToTwoChartsTest : Test
zeroToTwoChartsTest =
    let
        -- For each birth date in four years, the oldest age in days at which the child is still
        -- under the graduating age, so still shown the 0-2 charts.
        oldestAgeInDays =
            List.range 0 (4 * 365)
                |> List.filterMap
                    (\offset ->
                        let
                            birthDate =
                                Date.add Date.Days offset (Date.fromCalendarDate 2020 Jan 1)
                        in
                        List.range 760 820
                            |> List.filter (\days -> diffMonths birthDate (Date.add Date.Days days birthDate) < graduatingAgeInMonth)
                            |> List.maximum
                    )
                |> List.maximum
                |> Maybe.withDefault 0
                |> toFloat
    in
    describe "0-2 charts"
        [ test "length-for-age 0-2 ends at the oldest age of a child not yet graduated" <|
            \_ -> Expect.within (Absolute 0) oldestAgeInDays heightForAgeConfig.input.maxX
        , test "weight-for-age 0-2 ends at the oldest age of a child not yet graduated" <|
            \_ -> Expect.within (Absolute 0) oldestAgeInDays weightForAgeConfig.input.maxX
        , test "head circumference 0-2 ends at the oldest age of a child not yet graduated" <|
            \_ -> Expect.within (Absolute 0) oldestAgeInDays headCircumferenceForAge0To2Config.input.maxX
        , test "length-for-age 0-2: the year lines are 365 days of the frame apart" <|
            \_ ->
                (heightForAgeConfig.xAxis.width / toFloat (heightForAgeConfig.xAxis.maxAgeUnit - heightForAgeConfig.xAxis.minAgeUnit + 1))
                    |> Expect.within (Absolute 0.000001)
                        ((heightForAgeConfig.output.maxX - heightForAgeConfig.output.minX) * 365 / heightForAgeConfig.input.maxX)
        ]


{-| Where the chart plots a value, through the same path as the child's points.
-}
plottedYPosition : PlotConfig x y -> Float -> Float
plottedYPosition config value =
    plotPoints config [ { x = config.input.minX, y = value } ]
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault -1


yAxisLinesTest : Test
yAxisLinesTest =
    let
        -- The largest distance between where a label is drawn and where its value is plotted.
        expectLabelsAtTheirValues config =
            yAxisLines config
                |> List.map (\{ value, position } -> abs (position - plottedYPosition config value))
                |> List.maximum
                |> Maybe.withDefault 1
                |> Expect.within (Absolute 0.000001) 0

        expectPositionsWithin expected actual =
            List.map2 (-) expected actual
                |> List.map abs
                |> List.sum
                |> Expect.all
                    [ Expect.within (Absolute 0.0001) 0
                    , always (Expect.equal (List.length expected) (List.length actual))
                    ]
    in
    describe "yAxisLines"
        [ test "length-for-age 0-2: every label sits where its value is plotted" <|
            \_ -> expectLabelsAtTheirValues heightForAgeConfig
        , test "weight-for-length 0-2: every label sits where its value is plotted" <|
            \_ -> expectLabelsAtTheirValues weightForHeightConfig
        , test "weight-for-height 0-5: every label sits where its value is plotted" <|
            \_ -> expectLabelsAtTheirValues weightForHeight0To5Config
        , test "length-for-age 0-2: the label 45 is drawn 3/57 of the frame up from the bottom" <|
            \_ ->
                yAxisLines heightForAgeConfig
                    |> List.filter (\line -> abs (line.value - 45) < 0.000001)
                    |> List.map .position
                    |> expectPositionsWithin [ 486.3421 ]
        , test "length-for-age 0-2: the lines between 42 and 45 are at 43 and 44 cm" <|
            \_ ->
                yAxisLines heightForAgeConfig
                    |> List.head
                    |> Maybe.map .innerPositions
                    |> Maybe.withDefault []
                    |> expectPositionsWithin [ plottedYPosition heightForAgeConfig 43, plottedYPosition heightForAgeConfig 44 ]
        ]


{-| What the y-axis labels of a SpaceAround chart read, bottom to top: every
gridline is labelled with its value at the chart's decimals, except the lines
whose value is exactly the chart's bottom or top edge.
-}
spaceAroundLabels : PlotConfig x y -> List String
spaceAroundLabels config =
    yAxisLines config
        |> List.map .value
        |> List.filter (\value -> value /= config.input.minY && value /= config.input.maxY)
        |> List.map (Round.round config.yAxis.decimalPointsForText)


{-| Compares a chart's y-axis gridlines with the expected ones, given as each
labelled value with the values of the minor lines between it and the next
labelled value. Every expected line is drawn where its value is plotted.
-}
expectGrid : PlotConfig x y -> List ( Float, List Float ) -> Expectation
expectGrid config expected =
    let
        actual =
            yAxisLines config

        distance expectedLine actualLine =
            let
                ( value, innerValues ) =
                    expectedLine

                expectedInner =
                    List.map (plottedYPosition config) innerValues
            in
            abs (value - actualLine.value)
                + abs (plottedYPosition config value - actualLine.position)
                + (List.map2 (-) expectedInner actualLine.innerPositions |> List.map abs |> List.sum)
                + (if List.length expectedInner == List.length actualLine.innerPositions then
                    0

                   else
                    1000
                  )
    in
    Expect.all
        [ \_ -> Expect.equal (List.map Tuple.first expected |> List.map (Round.round 4)) (List.map (.value >> Round.round 4) actual)
        , \_ -> Expect.equal (List.map (Tuple.second >> List.length) expected) (List.map (.innerPositions >> List.length) actual)
        , \_ -> List.map2 distance expected actual |> List.sum |> Expect.within (Absolute 0.0001) 0
        ]
        ()


{-| The weight-for-age chart for children under 2 runs from 1.4 kg to 17.8 kg.
Its labelled gridlines must sit on whole kilograms, the edges bound the grid
without a label, and the minor lines fall every 0.2 kg, even in the short gaps
next to the edges (1.4 to 2 kg, and 17 to 17.8 kg).
-}
weightForAge0To2GridTest : Test
weightForAge0To2GridTest =
    let
        config =
            weightForAgeConfig

        lines =
            yAxisLines config

        values =
            List.map .value lines

        -- The labelled values between the two edges.
        innerValues =
            values
                |> List.drop 1
                |> List.reverse
                |> List.drop 1
                |> List.reverse

        wholeKilograms =
            List.range 2 17 |> List.map toFloat

        -- The values of the minor lines strictly between two values, every 0.2 kg.
        minorBetween low high =
            List.range 1 100
                |> List.map (\k -> toFloat (round (low * 5) + k) / 5)
                |> List.filter (\value -> value < high - 0.000001)

        expected =
            ( 1.4, minorBetween 1.4 2 )
                :: List.map (\kg -> ( kg, minorBetween kg (kg + 1) )) (List.take 15 wholeKilograms)
                ++ [ ( 17, minorBetween 17 17.8 ), ( 17.8, [] ) ]

        innerOf value =
            lines
                |> List.filter (\line -> abs (line.value - value) < 0.000001)
                |> List.concatMap .innerPositions

        expectPositions expectedValues actual =
            Expect.all
                [ \_ -> Expect.equal (List.length expectedValues) (List.length actual)
                , \_ ->
                    List.map2 (-) (List.map (plottedYPosition config) expectedValues) actual
                        |> List.map abs
                        |> List.sum
                        |> Expect.within (Absolute 0.0001) 0
                ]
                ()
    in
    describe "weight-for-age 0-2 y-axis"
        [ test "labelled gridlines sit on whole kilograms (2, 3, 4 … 17)" <|
            \_ ->
                innerValues
                    |> List.map (Round.round 6)
                    |> Expect.equal (List.map (Round.round 6) wholeKilograms)
        , test "labelled gridlines are labelled without decimals" <|
            \_ ->
                spaceAroundLabels config
                    |> Expect.equal (List.map String.fromInt (List.range 2 17))
        , test "the bottom and top edges (1.4 kg and 17.8 kg) still bound the grid and carry no label" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal (Just 1.4) (List.head values)
                    , \_ -> Expect.equal (Just 17.8) (List.reverse values |> List.head)
                    , \_ -> Expect.equal [] (List.filter (\value -> value < 1.4 || value > 17.8) values)

                    -- Edge lines go unlabelled only on a SpaceAround chart, as length-for-age 0-2 is.
                    , \_ -> Expect.equal heightForAgeConfig.yAxis.spaceType config.yAxis.spaceType
                    ]
                    ()
        , test "the edges carry no label: neither 1.4, 17.8, nor their rounded forms appear" <|
            \_ ->
                spaceAroundLabels config
                    |> List.filter (\label -> List.member label [ "1", "1.4", "1.40", "17.8", "17.80", "18" ])
                    |> Expect.equal []
        , test "minor lines fall every 0.2 kg, including next to the edges" <|
            \_ ->
                lines
                    |> List.concatMap .innerPositions
                    |> expectPositions (List.concatMap Tuple.second expected)
        , test "between the 1.4 kg edge and the 2 kg line the minor lines are at 1.6 and 1.8 kg" <|
            \_ -> innerOf 1.4 |> expectPositions [ 1.6, 1.8 ]
        , test "between the 2 and 3 kg lines the minor lines are at 2.2, 2.4, 2.6 and 2.8 kg" <|
            \_ -> innerOf 2 |> expectPositions [ 2.2, 2.4, 2.6, 2.8 ]
        , test "between the 17 kg line and the 17.8 kg edge the minor lines are at 17.2, 17.4 and 17.6 kg" <|
            \_ -> innerOf 17 |> expectPositions [ 17.2, 17.4, 17.6 ]
        , test "the 17.8 kg top edge has no minor lines above it" <|
            \_ -> innerOf 17.8 |> expectPositions []
        , test "the whole grid, line by line: whole-kilogram lines with minor lines every 0.2 kg between them, each at its value's height" <|
            \_ -> expectGrid config expected
        , test "each line sits at the height of its value" <|
            \_ ->
                lines
                    |> List.map (\{ value, position } -> abs (position - plottedYPosition config value))
                    |> List.sum
                    |> Expect.within (Absolute 0.000001) 0
        , test "the edge lines sit on the frame's bottom and top" <|
            \_ ->
                Expect.equal
                    [ Just (Round.round 4 config.output.maxY), Just (Round.round 4 config.output.minY) ]
                    [ List.head lines |> Maybe.map (.position >> Round.round 4)
                    , List.reverse lines |> List.head |> Maybe.map (.position >> Round.round 4)
                    ]
        ]


{-| The other exposed growth charts keep the gridlines and labels they draw
today. Each expectation lists the labelled values bottom to top, with the minor
line values between each one and the next.
-}
unchangedChartsGridTest : Test
unchangedChartsGridTest =
    let
        -- Minor line values strictly between low and high, `parts` equal steps apart.
        split parts low high =
            List.range 1 (parts - 1)
                |> List.map (\part -> low + (high - low) * toFloat part / toFloat parts)

        -- Labelled values, with the minor lines between neighbours split into the given steps.
        gridOf stepSize labelled =
            List.map2
                (\value next ->
                    ( value
                    , next
                        |> Maybe.map (\nextValue -> split (round ((nextValue - value) / stepSize)) value nextValue)
                        |> Maybe.withDefault []
                    )
                )
                labelled
                (List.map Just (List.drop 1 labelled) ++ [ Nothing ])

        heightForAgeLabelled =
            42 :: List.map (\n -> toFloat (n * 5)) (List.range 9 19) ++ [ 99 ]

        headCircumferenceLabelled =
            List.range 25 55 |> List.map toFloat

        weightForHeightLabelled =
            1 :: List.map (\n -> toFloat (n * 2)) (List.range 1 12) ++ [ 25 ]

        weightForHeight0To5Labelled =
            1 :: List.map (\n -> toFloat (n * 2)) (List.range 1 16)

        labelsOf =
            List.map String.fromInt
    in
    describe "Every other growth chart draws the same lines and labels as before"
        [ test "length-for-age 0-2 draws the same lines as before" <|
            \_ -> expectGrid heightForAgeConfig (gridOf 1 heightForAgeLabelled)
        , test "length-for-age 0-2 draws the same labels as before" <|
            \_ -> spaceAroundLabels heightForAgeConfig |> Expect.equal (labelsOf (List.range 9 19 |> List.map ((*) 5)))
        , test "head circumference 0-2 draws the same lines as before" <|
            \_ -> expectGrid headCircumferenceForAge0To2Config (gridOf (1 / 30) headCircumferenceLabelled)
        , test "head circumference 0-2 draws the same labels as before" <|
            \_ -> spaceAroundLabels headCircumferenceForAge0To2Config |> Expect.equal (labelsOf (List.range 26 54))
        , test "weight-for-length 0-2 draws the same lines as before" <|
            \_ -> expectGrid weightForHeightConfig (gridOf 1 weightForHeightLabelled)
        , test "weight-for-length 0-2 draws the same labels as before" <|
            \_ -> spaceAroundLabels weightForHeightConfig |> Expect.equal (labelsOf (List.range 1 12 |> List.map ((*) 2)))
        , test "weight-for-height 0-5 draws the same lines as before" <|
            \_ -> expectGrid weightForHeight0To5Config (gridOf (2 / 3) weightForHeight0To5Labelled)
        , test "weight-for-height 0-5 draws the same labels as before" <|
            \_ -> spaceAroundLabels weightForHeight0To5Config |> Expect.equal (labelsOf (List.range 1 15 |> List.map ((*) 2)))
        ]


xAxisLinesOverFiveTest : Test
xAxisLinesOverFiveTest =
    let
        -- Where an age in months is plotted on the chart.
        plottedX config months =
            plotPoints config [ { x = months, y = config.input.minY } ]
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault -1

        -- Each year line, then each line inside the frame for 3, 6 and 9
        -- months past that year, paired with where that age is plotted.
        linesAndAges config =
            xAxisLines config
                |> List.concatMap
                    (\{ unit, position, innerPositions } ->
                        ( position, plottedX config (toFloat (12 * unit)) )
                            :: (List.map2
                                    (\months innerPosition -> ( innerPosition, plottedX config (toFloat (12 * unit + months)) ))
                                    config.xAxis.ageUnitBreakdown
                                    innerPositions
                                    |> List.filter (\( innerPosition, _ ) -> innerPosition <= config.output.maxX)
                               )
                    )

        expectLinesOnAges config =
            linesAndAges config
                |> List.filter (\( line, age ) -> abs (line - age) > 0.01)
                |> Expect.equal []

        expectFifthBirthdayOnFirstLine config =
            xAxisLines config
                |> List.head
                |> Maybe.map .position
                |> Expect.equal (Just (plottedX config 60))
    in
    describe "On the charts for children over 5, each age line sits where that age is plotted"
        [ test "weight-for-age 5-10: every year and quarter line" <|
            \_ -> expectLinesOnAges weightForAge5To10Config
        , test "height-for-age 5-19: every year and quarter line" <|
            \_ -> expectLinesOnAges heightForAgeConfig5To19
        , test "weight-for-age 5-10: a measurement on the 5th birthday is drawn on the 5 line" <|
            \_ -> expectFifthBirthdayOnFirstLine weightForAge5To10Config
        , test "height-for-age 5-19: a measurement on the 5th birthday is drawn on the 5 line" <|
            \_ -> expectFifthBirthdayOnFirstLine heightForAgeConfig5To19
        , test "the reference curves of both charts start at the left edge, at 5 years, for boys and girls" <|
            \_ ->
                let
                    -- The age of the first reference row, and the 0-5 row for 60 months.
                    firstRow config tables =
                        fromFiveYears tables
                            |> List.head
                            |> Maybe.map (Tuple.mapFirst config.toFloatX)
                            |> Expect.equal (Maybe.map (Tuple.pair config.input.minX) (Utils.AllDict.get (Days 1826) tables.byDay))

                    bothSexes config tables =
                        [ firstRow config tables.male, firstRow config tables.female ]
                in
                Maybe.map2 (\weight height -> bothSexes weightForAge5To10Config weight ++ bothSexes heightForAgeConfig5To19 height)
                    (RemoteData.toMaybe testModel.weightForAge)
                    (RemoteData.toMaybe testModel.lengthHeightForAge)
                    |> Maybe.map (\expectations -> Expect.all (List.map always expectations) ())
                    |> Maybe.withDefault (Expect.fail "the z-score fixtures did not decode")
        ]


{-| Where a measurement is drawn on a chart's frame, scaled straight from the
chart's input bounds to its output bounds, with no clamping. Only meaningful for
a measurement whose age (or length) and value both lie inside the chart.
-}
framePosition : PlotConfig x y -> ( Float, Float ) -> ( Float, Float )
framePosition config ( x, y ) =
    ( config.output.minX + (x - config.input.minX) * (config.output.maxX - config.output.minX) / (config.input.maxX - config.input.minX)
    , config.output.maxY - (y - config.input.minY) * (config.output.maxY - config.output.minY) / (config.input.maxY - config.input.minY)
    )


{-| Compares the drawn points with the expected ones, in order, to three
decimals, so a failure shows both lists side by side.
-}
expectDrawnPoints : List ( Float, Float ) -> List ( Float, Float ) -> Expectation
expectDrawnPoints expected actual =
    let
        rounded =
            List.map (Tuple.mapBoth (Round.round 3) (Round.round 3))
    in
    Expect.equal (rounded expected) (rounded actual)


{-| Where the chart draws its labelled age line for a given year, for example
the "5" line of the 5-10 weight chart.
-}
yearLinePosition : PlotConfig x y -> Int -> Float
yearLinePosition config year =
    xAxisLines config
        |> List.filter (\line -> line.unit == year)
        |> List.head
        |> Maybe.map .position
        |> Maybe.withDefault -1


{-| The points the progress report draws for the child on each growth chart:
the dots, and the line joining them, both come from `plotChildDataPoints`.

The two charts for children aged five or more (height-for-age 5-19 and
weight-for-age 5-10) are given the child's whole history in months, so they
must leave out the measurements taken at ages outside the chart. The charts for
children under five keep drawing everything they draw today.

-}
childPointsTest : Test
childPointsTest =
    let
        height5To19 =
            heightForAgeConfig5To19

        weight5To10 =
            weightForAge5To10Config

        -- Height measurements of a child aged six, in months and centimetres.
        heights months =
            List.map (\( age, cm ) -> ( Months age, Centimetres cm )) months

        -- Weight measurements in months and kilograms.
        weights months =
            List.map (\( age, kg ) -> ( Months age, Kilograms kg )) months

        -- Where an in-range measurement is drawn, from plain numbers.
        at config points =
            List.map (Tuple.mapFirst toFloat >> framePosition config) points
    in
    describe "The child's points on the growth charts"
        [ describe "height-for-age 5-19"
            [ -- The issue's scenario: a child of six measured at 36, 48, 54
              -- and 59 months, then again at 66 months. Only the 66-month
              -- measurement is inside the chart; the earlier ones must not be
              -- drawn at all, not even stacked on the "5" line.
              test "For a child aged five or more, the height-for-age chart (5 to 19 years) draws only measurements taken at ages 5 to 19; earlier ones are not drawn" <|
                \_ ->
                    heights [ ( 36, 95 ), ( 48, 102 ), ( 54, 106 ), ( 59, 109 ), ( 66, 115 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints (at height5To19 [ ( 66, 115 ) ])
            , test "height-for-age 5-19: a measurement taken at 59 months, one month before five, is not drawn" <|
                \_ ->
                    heights [ ( 59, 109 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints []
            , -- A child who had only been measured before five: the chart
              -- shows no child points at all.
              test "height-for-age 5-19: a child measured only before age five has no points drawn" <|
                \_ ->
                    heights [ ( 12, 75 ), ( 24, 87 ), ( 36, 95 ), ( 48, 102 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints []
            , test "height-for-age 5-19: measurements at 5 years, inside the chart, and at exactly 19 years are all drawn" <|
                \_ ->
                    heights [ ( 60, 110 ), ( 120, 138 ), ( 228, 170 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints (at height5To19 [ ( 60, 110 ), ( 120, 138 ), ( 228, 170 ) ])
            , test "height-for-age 5-19: a measurement at exactly 19 years is drawn on the \"19\" line, the chart's right edge" <|
                \_ ->
                    heights [ ( 228, 170 ) ]
                        |> plotChildDataPoints height5To19
                        |> List.map Tuple.first
                        |> List.map (Round.round 3)
                        |> Expect.equal [ Round.round 3 height5To19.output.maxX ]
            ]
        , describe "weight-for-age 5-10"
            [ -- Weighed at 24 and 48 months (before the chart), at 66 and 100
              -- months (inside), and at 126 and 150 months (after the chart).
              test "The weight-for-age chart (5 to 10 years) draws only measurements taken at ages 5 to 10; earlier and later ones are not drawn" <|
                \_ ->
                    weights [ ( 24, 12 ), ( 48, 16 ), ( 66, 20 ), ( 100, 28 ), ( 126, 32 ), ( 150, 40 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints (at weight5To10 [ ( 66, 20 ), ( 100, 28 ) ])
            , test "weight-for-age 5-10: a measurement taken at 59 months, one month before five, is not drawn" <|
                \_ ->
                    weights [ ( 59, 18 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints []
            , test "weight-for-age 5-10: a measurement taken at 121 months, one month after ten, is not drawn" <|
                \_ ->
                    weights [ ( 121, 31 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints []
            ]
        , describe "the 5 and 10 year lines"
            [ -- The neighbours one month either side make sure the point on
              -- the line is the measurement taken on the birthday, not a
              -- neighbour pushed onto the edge.
              test "A measurement taken at exactly 5 years is drawn on the \"5\" line (height-for-age 5-19)" <|
                \_ ->
                    heights [ ( 59, 109 ), ( 60, 110 ), ( 61, 110.5 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints
                            [ ( yearLinePosition height5To19 5, Tuple.second (framePosition height5To19 ( 60, 110 )) )
                            , framePosition height5To19 ( 61, 110.5 )
                            ]
            , test "A measurement taken at exactly 5 years is drawn on the \"5\" line (weight-for-age 5-10)" <|
                \_ ->
                    weights [ ( 59, 18 ), ( 60, 18.3 ), ( 61, 18.5 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints
                            [ ( yearLinePosition weight5To10 5, Tuple.second (framePosition weight5To10 ( 60, 18.3 )) )
                            , framePosition weight5To10 ( 61, 18.5 )
                            ]
            , test "A measurement taken at exactly 10 years is drawn on the \"10\" line of the weight chart" <|
                \_ ->
                    weights [ ( 119, 30 ), ( 120, 30.5 ), ( 121, 31 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints
                            [ framePosition weight5To10 ( 119, 30 )
                            , ( yearLinePosition weight5To10 10, Tuple.second (framePosition weight5To10 ( 120, 30.5 )) )
                            ]
            , test "a measurement at exactly 5 years, alone, is drawn on the \"5\" line of both charts" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            heights [ ( 60, 110 ) ]
                                |> plotChildDataPoints height5To19
                                |> expectDrawnPoints [ ( yearLinePosition height5To19 5, Tuple.second (framePosition height5To19 ( 60, 110 )) ) ]
                        , \_ ->
                            weights [ ( 60, 18.3 ) ]
                                |> plotChildDataPoints weight5To10
                                |> expectDrawnPoints [ ( yearLinePosition weight5To10 5, Tuple.second (framePosition weight5To10 ( 60, 18.3 )) ) ]
                        ]
                        ()
            ]
        , describe "the child's line"
            [ -- The measurements arrive out of order, with ages outside the
              -- chart mixed in. The line (and the dots) are drawn from this
              -- list in its order, so it must hold exactly the in-chart points,
              -- youngest first.
              test "The child's line joins only the points drawn on the chart, in order of age (weight-for-age 5-10)" <|
                \_ ->
                    weights [ ( 130, 35 ), ( 70, 21 ), ( 30, 13 ), ( 110, 30 ), ( 55, 18 ), ( 90, 25 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints (at weight5To10 [ ( 70, 21 ), ( 90, 25 ), ( 110, 30 ) ])
            , test "The child's line joins only the points drawn on the chart, in order of age (height-for-age 5-19)" <|
                \_ ->
                    heights [ ( 150, 150 ), ( 40, 98 ), ( 72, 118 ), ( 12, 75 ), ( 96, 128 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints (at height5To19 [ ( 72, 118 ), ( 96, 128 ), ( 150, 150 ) ])
            ]
        , describe "values beyond the chart's scale"
            [ test "A measurement taken at an age inside the chart, but whose value is beyond the chart's scale, is still drawn, at the top or bottom edge (height-for-age 5-19)" <|
                \_ ->
                    -- 85 cm is below the chart's 90 cm, 205 cm above its 200 cm.
                    heights [ ( 72, 85 ), ( 80, 205 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints
                            [ ( Tuple.first (framePosition height5To19 ( 72, 100 )), height5To19.output.maxY )
                            , ( Tuple.first (framePosition height5To19 ( 80, 100 )), height5To19.output.minY )
                            ]
            , test "A measurement taken at an age inside the chart, but whose value is beyond the chart's scale, is still drawn, at the top or bottom edge (weight-for-age 5-10)" <|
                \_ ->
                    -- 8 kg is below the chart's 10 kg, 65 kg above its 60 kg.
                    weights [ ( 66, 8 ), ( 100, 65 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints
                            [ ( Tuple.first (framePosition weight5To10 ( 66, 20 )), weight5To10.output.maxY )
                            , ( Tuple.first (framePosition weight5To10 ( 100, 20 )), weight5To10.output.minY )
                            ]
            , -- Both outside: an age before five and a value below the
              -- scale. The age decides: it is not drawn.
              test "a measurement taken before five whose value is also below the scale is not drawn" <|
                \_ ->
                    heights [ ( 48, 85 ) ]
                        |> plotChildDataPoints height5To19
                        |> expectDrawnPoints []
            ]
        , describe "a child over ten with no weight between 5 and 10"
            [ -- Weighed before five and again after ten, never in between.
              test "A child over ten with no weight measured between 5 and 10 sees the weight chart's reference curves with no child points" <|
                \_ ->
                    weights [ ( 24, 12 ), ( 48, 16 ), ( 126, 32 ), ( 138, 36 ) ]
                        |> plotChildDataPoints weight5To10
                        |> expectDrawnPoints []
            , test "a child with no measurements at all has no points on either chart over five" <|
                \_ ->
                    Expect.all
                        [ \_ -> plotChildDataPoints height5To19 [] |> expectDrawnPoints []
                        , \_ -> plotChildDataPoints weight5To10 [] |> expectDrawnPoints []
                        ]
                        ()
            ]
        , childPointsUnderFiveTest
        ]


{-| The charts for children under five draw each measurement taken at an age
the chart covers, as they do today, including a value beyond the chart's scale,
which is drawn at its top or bottom edge.

The weight-for-length and weight-for-height charts are drawn by length or
height, not age: a length or height outside the chart is drawn at its nearest
edge, as it is today. For example, a premature newborn measured at 44 cm is
drawn on the left edge of the weight-for-length chart, which starts at 45 cm.

-}
childPointsUnderFiveTest : Test
childPointsUnderFiveTest =
    let
        days =
            List.map (\( age, value ) -> ( Days age, value ))

        -- Expected positions of in-range measurements, youngest (or shortest) first.
        at config =
            List.map (framePosition config)

        leftEdge config value =
            ( config.output.minX, Tuple.second (framePosition config ( config.input.minX, value )) )

        rightEdge config value =
            ( config.output.maxX, Tuple.second (framePosition config ( config.input.minX, value )) )
    in
    describe "The charts for children under five draw every measurement taken at ages the chart covers, and every height beyond the weight-for-height scale at its edge, as they do now"
        [ -- Ages from birth to the chart's last day, 792 days, arriving out of order.
          test "The charts for children under five draw every measurement taken at ages the chart covers, as they do now: length-for-age 0-2" <|
            \_ ->
                days [ ( 400, Centimetres 76 ), ( 0, Centimetres 50 ), ( 792, Centimetres 88 ), ( 180, Centimetres 66 ) ]
                    |> plotChildDataPoints heightForAgeConfig
                    |> expectDrawnPoints (at heightForAgeConfig [ ( 0, 50 ), ( 180, 66 ), ( 400, 76 ), ( 792, 88 ) ])
        , test "The charts for children under five draw every measurement taken at ages the chart covers, as they do now: weight-for-age 0-2" <|
            \_ ->
                days [ ( 400, Kilograms 9.5 ), ( 0, Kilograms 3.2 ), ( 792, Kilograms 12.4 ), ( 180, Kilograms 7.6 ) ]
                    |> plotChildDataPoints weightForAgeConfig
                    |> expectDrawnPoints (at weightForAgeConfig [ ( 0, 3.2 ), ( 180, 7.6 ), ( 400, 9.5 ), ( 792, 12.4 ) ])
        , test "The charts for children under five draw every measurement taken at ages the chart covers, as they do now: head circumference 0-2" <|
            \_ ->
                days [ ( 400, Centimetres 46 ), ( 0, Centimetres 34 ), ( 792, Centimetres 48.5 ), ( 180, Centimetres 43 ) ]
                    |> plotChildDataPoints headCircumferenceForAge0To2Config
                    |> expectDrawnPoints (at headCircumferenceForAge0To2Config [ ( 0, 34 ), ( 180, 43 ), ( 400, 46 ), ( 792, 48.5 ) ])
        , test "The charts for children under five draw every measurement taken at ages the chart covers, as they do now: weight-for-length 0-2, lengths inside the chart" <|
            \_ ->
                [ ( Length 75, Kilograms 9.5 ), ( Length 50, Kilograms 3.3 ), ( Length 62, Kilograms 6.4 ) ]
                    |> plotChildDataPoints weightForHeightConfig
                    |> expectDrawnPoints (at weightForHeightConfig [ ( 50, 3.3 ), ( 62, 6.4 ), ( 75, 9.5 ) ])
        , test "The charts for children under five draw every measurement taken at ages the chart covers, as they do now: weight-for-height 0-5, heights inside the chart" <|
            \_ ->
                [ ( Height 105, Kilograms 17 ), ( Height 80, Kilograms 10.5 ), ( Height 92, Kilograms 13.6 ) ]
                    |> plotChildDataPoints weightForHeight0To5Config
                    |> expectDrawnPoints (at weightForHeight0To5Config [ ( 80, 10.5 ), ( 92, 13.6 ), ( 105, 17 ) ])
        , -- A premature newborn measured shorter than the chart's 45 cm
          -- start is still drawn, on the left edge, ahead of the later points.
          test "Every height beyond the weight-for-height scale is drawn at its edge, as now: weight-for-length 0-2, a newborn at 44 cm on the left edge" <|
            \_ ->
                [ ( Length 60, Kilograms 5.8 ), ( Length 44, Kilograms 2.1 ) ]
                    |> plotChildDataPoints weightForHeightConfig
                    |> expectDrawnPoints [ leftEdge weightForHeightConfig 2.1, framePosition weightForHeightConfig ( 60, 5.8 ) ]
        , -- The weight-for-length chart ends at 110 cm.
          test "Every height beyond the weight-for-height scale is drawn at its edge, as now: weight-for-length 0-2, a child at 112 cm on the right edge" <|
            \_ ->
                [ ( Length 112, Kilograms 19 ), ( Length 100, Kilograms 15.5 ) ]
                    |> plotChildDataPoints weightForHeightConfig
                    |> expectDrawnPoints [ framePosition weightForHeightConfig ( 100, 15.5 ), rightEdge weightForHeightConfig 19 ]
        , test "Every height beyond the weight-for-height scale is drawn at its edge, as now: weight-for-height 0-5, a child at 44 cm on the left edge" <|
            \_ ->
                [ ( Height 70, Kilograms 8 ), ( Height 44, Kilograms 2.1 ) ]
                    |> plotChildDataPoints weightForHeight0To5Config
                    |> expectDrawnPoints [ leftEdge weightForHeight0To5Config 2.1, framePosition weightForHeight0To5Config ( 70, 8 ) ]
        , -- The weight-for-height 0-5 chart ends at 120 cm.
          test "Every height beyond the weight-for-height scale is drawn at its edge, as now: weight-for-height 0-5, a child at 122 cm on the right edge" <|
            \_ ->
                [ ( Height 122, Kilograms 23 ), ( Height 110, Kilograms 18.5 ) ]
                    |> plotChildDataPoints weightForHeight0To5Config
                    |> expectDrawnPoints [ framePosition weightForHeight0To5Config ( 110, 18.5 ), rightEdge weightForHeight0To5Config 23 ]
        , test "weight-for-age 0-2: a value beyond the chart's scale, at an age the chart covers, is still drawn, at the top or bottom edge" <|
            \_ ->
                -- 1.2 kg is below the chart's 1.4 kg, 18.5 kg above its 17.8 kg.
                days [ ( 0, Kilograms 1.2 ), ( 700, Kilograms 18.5 ) ]
                    |> plotChildDataPoints weightForAgeConfig
                    |> expectDrawnPoints
                        [ ( weightForAgeConfig.output.minX, weightForAgeConfig.output.maxY )
                        , ( Tuple.first (framePosition weightForAgeConfig ( 700, 5 )), weightForAgeConfig.output.minY )
                        ]
        , test "the charts for children under five draw nothing for a child with no measurements" <|
            \_ ->
                Expect.all
                    [ \_ -> plotChildDataPoints heightForAgeConfig [] |> expectDrawnPoints []
                    , \_ -> plotChildDataPoints weightForHeightConfig [] |> expectDrawnPoints []
                    ]
                    ()
        ]
