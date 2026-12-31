module ChildGrowth.Utils exposing (classifyAttainedGrowth, incrementTableForDays, resolveAttainedGrowth, resolveAttainedZScores, resolveExpectedGain, resolveGain, resolveGainSincePrevious, zScoreLabel)

import Backend.Measurement.Model exposing (Gender)
import ChildGrowth.Model exposing (AttainedGrowth, AttainedMeasurements, AttainedZScores, Child, ExpectedGain, Gain, GrowthMeasure, IncrementTable, ZScoreLabel)
import Gizra.NominalDate exposing (NominalDate)
import ZScore.Model exposing (ZScore)


{-| The WHO increment table for the number of days between two measurements.
-}
incrementTableForDays : Int -> Maybe IncrementTable
incrementTableForDays _ =
    Nothing


{-| Expected and minimum gain over the given days, by the child's age in full
months at the earlier measurement. Nothing when no WHO table row applies.
-}
resolveExpectedGain : GrowthMeasure -> Gender -> { ageInMonths : Int, days : Int } -> Maybe ExpectedGain
resolveExpectedGain _ _ _ =
    Nothing


{-| Gain from the first dated value to the second. Values are in kg for weight
and cm for length, as E-Heza stores them.
-}
resolveGain : GrowthMeasure -> Child -> ( NominalDate, Float ) -> ( NominalDate, Float ) -> Maybe Gain
resolveGain _ _ _ _ =
    Nothing


{-| Gain since the latest measurement dated before the current one. The history
may be in any order, and may include the current measurement and later ones.
-}
resolveGainSincePrevious : GrowthMeasure -> Child -> List ( NominalDate, Float ) -> ( NominalDate, Float ) -> Maybe Gain
resolveGainSincePrevious _ _ _ _ =
    Nothing


{-| Flags for a MUAC in cm and z-scores. No age limits are applied here.
-}
classifyAttainedGrowth : Maybe Float -> AttainedZScores -> AttainedGrowth
classifyAttainedGrowth _ _ =
    { flags = []
    , headCircumference = Nothing
    , isMuacForAgeLow = False
    }


{-| Z-scores of measurements taken on the given date.
-}
resolveAttainedZScores : ZScore.Model.Model -> Child -> NominalDate -> AttainedMeasurements -> AttainedZScores
resolveAttainedZScores _ _ _ _ =
    { headCircumferenceForAge = Nothing
    , lengthForAge = Nothing
    , muacForAge = Nothing
    , weightForAge = Nothing
    , weightForLength = Nothing
    }


{-| Flags for measurements taken on the given date, for a child under 24 months.
MUAC counts from 6 months.
-}
resolveAttainedGrowth : ZScore.Model.Model -> Child -> NominalDate -> AttainedMeasurements -> AttainedGrowth
resolveAttainedGrowth zscores child date measurements =
    resolveAttainedZScores zscores child date measurements
        |> classifyAttainedGrowth measurements.muac


zScoreLabel : ZScore -> Maybe ZScoreLabel
zScoreLabel _ =
    Nothing
