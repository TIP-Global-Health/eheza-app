module ChildGrowth.Model exposing (AttainedFlag(..), AttainedGrowth, AttainedMeasurements, AttainedZScores, Child, ExpectedGain, FlagLevel(..), Gain, GrowthMeasure(..), HeadCircumferenceResult(..), IncrementTable(..), ZScoreLabel(..))

import Backend.Measurement.Model exposing (Gender)
import Gizra.NominalDate exposing (NominalDate)
import ZScore.Model exposing (ZScore)


{-| What the growth check needs to know about the child.
-}
type alias Child =
    { birthDate : NominalDate
    , gender : Gender
    }


type GrowthMeasure
    = GrowthLength
    | GrowthWeight


{-| The WHO growth increment tables, by the time between two measurements.
-}
type IncrementTable
    = FourMonths
    | OneMonth
    | SixMonths
    | ThreeMonths
    | TwoMonths


{-| The WHO median gain and -2 SD gain, scaled to the days between two
measurements. Weight is in grams, length in cm.
-}
type alias ExpectedGain =
    { expected : Float
    , minimum : Float
    }


{-| Gain between two measurements. Weight is in grams, length in cm.
`expectedGain` is Nothing when no WHO table row applies, and from 24 completed
months.
-}
type alias Gain =
    { days : Int
    , actual : Float
    , expectedGain : Maybe ExpectedGain
    , isPoorGrowth : Bool
    }


{-| Measurements of one day. Weight is in kg, the others in cm. A measurement
that was not taken is Nothing.
-}
type alias AttainedMeasurements =
    { headCircumference : Maybe Float
    , length : Maybe Float
    , muac : Maybe Float
    , weight : Maybe Float
    }


type alias AttainedZScores =
    { headCircumferenceForAge : Maybe ZScore
    , lengthForAge : Maybe ZScore
    , muacForAge : Maybe ZScore
    , weightForAge : Maybe ZScore
    , weightForLength : Maybe ZScore
    }


type AttainedFlag
    = FlagStunting FlagLevel
    | FlagUnderweight FlagLevel
    | FlagWasting FlagLevel


type FlagLevel
    = FlagModerate
    | FlagSevere


type HeadCircumferenceResult
    = HeadCircumferenceHigh
    | HeadCircumferenceLow


{-| Attained size against the cut-offs. Each flag appears once at most.
-}
type alias AttainedGrowth =
    { flags : List AttainedFlag
    , headCircumference : Maybe HeadCircumferenceResult
    , isMuacForAgeLow : Bool
    }


type ZScoreLabel
    = ZScoreHigh
    | ZScoreLow
    | ZScoreVeryHigh
    | ZScoreVeryLow
