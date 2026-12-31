module ChildGrowth.Utils exposing (classifyAttainedGrowth, incrementTableForDays, resolveAttainedGrowth, resolveAttainedZScores, resolveExpectedGain, resolveGain, resolveGainSincePrevious, zScoreLabel)

import Backend.Measurement.Model exposing (Gender)
import Backend.Person.Utils exposing (ageInMonthsReached)
import ChildGrowth.Model exposing (AttainedFlag(..), AttainedGrowth, AttainedMeasurements, AttainedZScores, Child, ExpectedGain, FlagLevel(..), Gain, GrowthMeasure(..), HeadCircumferenceResult(..), IncrementTable(..), ZScoreLabel(..))
import ChildGrowth.Standards exposing (lengthIncrements, weightIncrements)
import Gizra.NominalDate exposing (NominalDate, diffDays)
import List.Extra
import Maybe.Extra
import Round
import Utils.NominalDate exposing (latestBefore)
import ZScore.Model exposing (Centimetres(..), Kilograms(..), ZScore)
import ZScore.Utils exposing (zScoreForHeightOrLength, zScoreHeadCircumferenceForAge, zScoreLengthHeightForAge, zScoreMuacForAge, zScoreWeightForAge)


{-| The WHO increment table for the number of days between two measurements.
-}
incrementTableForDays : Int -> Maybe IncrementTable
incrementTableForDays days =
    if days < 1 then
        Nothing

    else if days < 31 then
        Just OneMonth

    else if days < 62 then
        Just TwoMonths

    else if days < 93 then
        Just ThreeMonths

    else if days < 124 then
        Just FourMonths

    else
        Just SixMonths


{-| The days a table's gains are spread over.
-}
incrementTableDays : IncrementTable -> Int
incrementTableDays table =
    case table of
        FourMonths ->
            123

        OneMonth ->
            30

        SixMonths ->
            183

        ThreeMonths ->
            92

        TwoMonths ->
            61


{-| Expected and minimum gain over the given days, by the child's age in full
months at the earlier measurement. Nothing when no WHO table row applies.
-}
resolveExpectedGain : GrowthMeasure -> Gender -> { ageInMonths : Int, days : Int } -> Maybe ExpectedGain
resolveExpectedGain measure gender { ageInMonths, days } =
    incrementTableForDays days
        |> Maybe.andThen
            (\table ->
                let
                    increments =
                        case measure of
                            GrowthLength ->
                                lengthIncrements

                            GrowthWeight ->
                                weightIncrements

                    overActualDays gain =
                        gain * toFloat days / toFloat (incrementTableDays table)
                in
                increments gender table
                    |> List.Extra.getAt ageInMonths
                    |> Maybe.map
                        (\( median, minimum ) ->
                            { expected = overActualDays median
                            , minimum = overActualDays minimum
                            }
                        )
            )


{-| Gain between two dated values, in kg for weight and cm for length. From 24
completed months at the second date, only the days and actual gain are given.
-}
resolveGain : GrowthMeasure -> Child -> ( NominalDate, Float ) -> ( NominalDate, Float ) -> Maybe Gain
resolveGain measure child ( previousDate, previousValue ) ( date, value ) =
    let
        days =
            diffDays previousDate date
    in
    if days < 1 then
        Nothing

    else
        let
            previousAgeInMonths =
                ageInMonthsReached child.birthDate previousDate

            isAssessed =
                isUnderTwoYears (ageInMonthsReached child.birthDate date)

            expectedGain =
                if isAssessed then
                    resolveExpectedGain measure child.gender { ageInMonths = previousAgeInMonths, days = days }

                else
                    Nothing

            -- Subtracting decimals leaves a tiny error, which would make a gain
            -- that equals the minimum look smaller.
            toThousandths =
                Round.roundNum 3

            actual =
                case measure of
                    GrowthLength ->
                        toThousandths (value - previousValue)

                    GrowthWeight ->
                        toThousandths ((value - previousValue) * 1000)

            isBelowMinimum =
                Maybe.Extra.unwrap False (\{ minimum } -> actual < toThousandths minimum) expectedGain

            isPoorGrowth =
                case measure of
                    GrowthLength ->
                        previousAgeInMonths >= 12 && isBelowMinimum

                    GrowthWeight ->
                        isAssessed
                            -- Newborns normally lose weight at first.
                            && (diffDays child.birthDate date >= 14)
                            && (actual <= 0 || (previousAgeInMonths < 12 && isBelowMinimum))
        in
        Just
            { days = days
            , actual = actual
            , expectedGain = expectedGain
            , isPoorGrowth = isPoorGrowth
            }


{-| Gain since the latest measurement dated before the current one. The history
may be in any order, and may include the current measurement and later ones.
-}
resolveGainSincePrevious : GrowthMeasure -> Child -> List ( NominalDate, Float ) -> ( NominalDate, Float ) -> Maybe Gain
resolveGainSincePrevious measure child history current =
    history
        |> latestBefore (Tuple.first current)
        |> Maybe.andThen (\previous -> resolveGain measure child previous current)


{-| Flags for a MUAC in cm and z-scores. No age limits are applied here.
-}
classifyAttainedGrowth : Maybe Float -> AttainedZScores -> AttainedGrowth
classifyAttainedGrowth muac zscores =
    let
        lowLevel =
            Maybe.andThen zScoreLabel
                >> Maybe.andThen
                    (\label ->
                        case label of
                            ZScoreHigh ->
                                Nothing

                            ZScoreLow ->
                                Just FlagModerate

                            ZScoreVeryHigh ->
                                Nothing

                            ZScoreVeryLow ->
                                Just FlagSevere
                    )

        muacLevel =
            Maybe.andThen
                (\cm ->
                    if cm < 11.5 then
                        Just FlagSevere

                    else if cm < 12.5 then
                        Just FlagModerate

                    else
                        Nothing
                )
                muac

        weightForLengthLevel =
            lowLevel zscores.weightForLength

        wastingLevel =
            if List.member (Just FlagSevere) [ muacLevel, weightForLengthLevel ] then
                Just FlagSevere

            else
                Maybe.Extra.or muacLevel weightForLengthLevel
    in
    { flags =
        [ Maybe.map FlagStunting (lowLevel zscores.lengthForAge)
        , Maybe.map FlagUnderweight (lowLevel zscores.weightForAge)
        , Maybe.map FlagWasting wastingLevel
        ]
            |> Maybe.Extra.values
    , headCircumference =
        Maybe.andThen zScoreLabel zscores.headCircumferenceForAge
            |> Maybe.map
                (\label ->
                    case label of
                        ZScoreHigh ->
                            HeadCircumferenceHigh

                        ZScoreLow ->
                            HeadCircumferenceLow

                        ZScoreVeryHigh ->
                            HeadCircumferenceHigh

                        ZScoreVeryLow ->
                            HeadCircumferenceLow
                )
    , isMuacForAgeLow = Maybe.Extra.isJust (lowLevel zscores.muacForAge)
    }


{-| Z-scores of measurements taken on the given date.
-}
resolveAttainedZScores : ZScore.Model.Model -> Child -> NominalDate -> AttainedMeasurements -> AttainedZScores
resolveAttainedZScores zscores child date measurements =
    let
        age =
            ZScore.Utils.diffDays child.birthDate date

        zScoreForCentimetres zScoreFunc =
            Maybe.andThen (Centimetres >> zScoreFunc zscores age child.gender)
    in
    { headCircumferenceForAge = zScoreForCentimetres zScoreHeadCircumferenceForAge measurements.headCircumference
    , lengthForAge = zScoreForCentimetres zScoreLengthHeightForAge measurements.length
    , muacForAge = zScoreForCentimetres zScoreMuacForAge measurements.muac
    , weightForAge = Maybe.andThen (Kilograms >> zScoreWeightForAge zscores age child.gender) measurements.weight
    , weightForLength =
        Maybe.Extra.andThen2
            (\length weight -> zScoreForHeightOrLength zscores age (Centimetres length) child.gender weight)
            measurements.length
            measurements.weight
    }


{-| Flags for measurements taken on the given date, for a child under 24 months.
MUAC counts from 6 months.
-}
resolveAttainedGrowth : ZScore.Model.Model -> Child -> NominalDate -> AttainedMeasurements -> AttainedGrowth
resolveAttainedGrowth zscores child date measurements =
    let
        ageInMonths =
            ageInMonthsReached child.birthDate date

        assessed =
            if isUnderTwoYears ageInMonths then
                { measurements
                    | muac =
                        if ageInMonths < 6 then
                            Nothing

                        else
                            measurements.muac
                }

            else
                { headCircumference = Nothing
                , length = Nothing
                , muac = Nothing
                , weight = Nothing
                }
    in
    resolveAttainedZScores zscores child date assessed
        |> classifyAttainedGrowth assessed.muac


isUnderTwoYears : Int -> Bool
isUnderTwoYears ageInMonths =
    ageInMonths < 24


{-| The label of a z-score, rounded to two decimals as it is on screen.
-}
zScoreLabel : ZScore -> Maybe ZScoreLabel
zScoreLabel zScore =
    let
        rounded =
            Round.roundNum 2 zScore
    in
    if rounded < -3 then
        Just ZScoreVeryLow

    else if rounded < -2 then
        Just ZScoreLow

    else if rounded > 3 then
        Just ZScoreVeryHigh

    else if rounded > 2 then
        Just ZScoreHigh

    else
        Nothing
