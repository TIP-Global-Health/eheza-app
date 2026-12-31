module Backend.Measurement.Test exposing (all)

import Backend.Measurement.Decoder exposing (decodeHIVTestValue, decodeNutritionAssessment, decodePartnerHIVTestValue, decodeWellChildEarlierVisits)
import Backend.Measurement.Encoder exposing (encodeHIVTestValue, encodeMedicalHistoryValue, encodeNCDSocialHistoryValue, encodePartnerHIVTestValue, encodeWellChildEarlierVisits)
import Backend.Measurement.Model exposing (ChildNutritionSign(..), ColorAlertIndication(..), FoodGroup(..), GlucoseValue(..), HeadCircumferenceInCm(..), LaboratoryTest(..), MuacInCm(..), NCDSocialHistorySign(..), NutritionAssessment(..), OccursInFamilySign(..), PrenatalHIVSign(..), RandomBloodSugarTestValue, TestExecutionNote(..), TestPrerequisite(..), TestResult(..))
import Backend.Measurement.Utils exposing (diabetesBySugarCount, diabetesByUrineGlucose, earlierVisitFromString, earlierVisitToString, headCircumferenceIndication, labsResultsTestAddedMsgs, mergeEarlierVisits, muacIndicationForAdult, muacIndicationForChild, muacValueFuncForSite)
import Date
import EverySet
import Expect
import Json.Decode
import Json.Encode
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures exposing (earlierVisit, earlierVisitsRecord, emptyWellChildMeasurements, urineGlucoseValue)
import Time


muacIndicationTest : Test
muacIndicationTest =
    describe "MuacIndication tests"
        [ describe "muacIndicationForChild"
            [ test "red" <|
                \_ ->
                    muacIndicationForChild (MuacInCm 11.5)
                        |> Expect.equal ColorAlertRed
            , test "yellow1" <|
                \_ ->
                    muacIndicationForChild (MuacInCm 11.6)
                        |> Expect.equal ColorAlertYellow
            , test "yellow2" <|
                \_ ->
                    muacIndicationForChild (MuacInCm 12.5)
                        |> Expect.equal ColorAlertYellow
            , test "green" <|
                \_ ->
                    muacIndicationForChild (MuacInCm 12.6)
                        |> Expect.equal ColorAlertGreen
            ]
        , describe "muacIndicationForAdult"
            [ test "red" <|
                \_ ->
                    muacIndicationForAdult (MuacInCm 18.4)
                        |> Expect.equal ColorAlertRed
            , test "yellow boundary" <|
                \_ ->
                    muacIndicationForAdult (MuacInCm 18.5)
                        |> Expect.equal ColorAlertYellow
            , test "yellow" <|
                \_ ->
                    muacIndicationForAdult (MuacInCm 21.9)
                        |> Expect.equal ColorAlertYellow
            , test "green" <|
                \_ ->
                    muacIndicationForAdult (MuacInCm 22)
                        |> Expect.equal ColorAlertGreen
            ]
        ]


headCircumferenceIndicationTest : Test
headCircumferenceIndicationTest =
    -- WHO: a head-circumference z-score outside +/-3 SD is a red flag.
    -- Note: despite the `HeadCircumferenceInCm` constructor name, the value
    -- compared by `headCircumferenceIndication` is a z-score (SD) -- which is
    -- why these inputs are small and can be negative, not centimeters.
    describe "headCircumferenceIndication"
        [ test "-3.5 -> red" <|
            \_ ->
                headCircumferenceIndication (HeadCircumferenceInCm -3.5)
                    |> Expect.equal ColorAlertRed
        , test "-3.0 boundary -> red" <|
            \_ ->
                headCircumferenceIndication (HeadCircumferenceInCm -3.0)
                    |> Expect.equal ColorAlertRed
        , test "0.0 -> green" <|
            \_ ->
                headCircumferenceIndication (HeadCircumferenceInCm 0.0)
                    |> Expect.equal ColorAlertGreen
        , test "2.9 -> green" <|
            \_ ->
                headCircumferenceIndication (HeadCircumferenceInCm 2.9)
                    |> Expect.equal ColorAlertGreen
        , test "3.0 boundary -> red" <|
            \_ ->
                headCircumferenceIndication (HeadCircumferenceInCm 3.0)
                    |> Expect.equal ColorAlertRed
        , test "3.5 -> red" <|
            \_ ->
                headCircumferenceIndication (HeadCircumferenceInCm 3.5)
                    |> Expect.equal ColorAlertRed
        ]


{-| A Random Blood Sugar test value with the given fasting flag and sugar count;
all other fields are defaulted (the classifier reads only these two).
-}
rbsValue : Bool -> Float -> RandomBloodSugarTestValue ()
rbsValue fasting sugar =
    { executionNote = TestNoteRunToday
    , executionDate = Nothing
    , testPrerequisites =
        Just
            (if fasting then
                EverySet.singleton PrerequisiteFastFor12h

             else
                -- Match the app's convention of an explicit NoTestPrerequisites
                -- rather than an empty set for the non-fasting case.
                EverySet.singleton NoTestPrerequisites
            )
    , sugarCount = Just sugar
    , originatingEncounter = Nothing
    }


diabetesBySugarCountTest : Test
diabetesBySugarCountTest =
    -- Clinical (ADA) oracle: fasting plasma glucose >= 126 mg/dL is diabetes;
    -- random/non-fasting >= 200. The code uses fasting STRICTLY > 126, so the
    -- "fasting 126 -> not diabetes" case below is NOT the oracle value -- it
    -- pins the current code discrepancy against the ADA >= 126 cutoff.
    -- FINDING: the Labs tab has the fasting/non-fasting thresholds SWAPPED
    -- (it lists non-fasting normal up to 126 and fasting up to 200). The code
    -- matches the clinical convention; the last two cases pin that.
    describe "diabetesBySugarCount"
        [ test "fasting 130 -> diabetes" <|
            \_ -> diabetesBySugarCount (rbsValue True 130) |> Expect.equal True
        , test "fasting 100 -> not diabetes" <|
            \_ -> diabetesBySugarCount (rbsValue True 100) |> Expect.equal False
        , test "fasting 127 -> diabetes (just over 126)" <|
            \_ -> diabetesBySugarCount (rbsValue True 127) |> Expect.equal True
        , test "fasting 126 -> not diabetes [code uses >126; ADA is >=126]" <|
            \_ -> diabetesBySugarCount (rbsValue True 126) |> Expect.equal False
        , test "non-fasting 200 -> diabetes (boundary)" <|
            \_ -> diabetesBySugarCount (rbsValue False 200) |> Expect.equal True
        , test "non-fasting 199 -> not diabetes" <|
            \_ -> diabetesBySugarCount (rbsValue False 199) |> Expect.equal False
        , test "fasting 150 -> diabetes [Labs tab's >200 fasting would wrongly miss this]" <|
            \_ -> diabetesBySugarCount (rbsValue True 150) |> Expect.equal True
        , test "non-fasting 150 -> not diabetes [Labs tab's >126 non-fasting would wrongly flag this]" <|
            \_ -> diabetesBySugarCount (rbsValue False 150) |> Expect.equal False
        , test "a reading left on a test that was not performed -> not diabetes" <|
            \_ ->
                let
                    reading =
                        rbsValue False 210
                in
                diabetesBySugarCount { reading | executionNote = TestNoteNotIndicated }
                    |> Expect.equal False
        ]


diabetesByUrineGlucoseTest : Test
diabetesByUrineGlucoseTest =
    -- Oracle: glucosuria of +2 or more indicates diabetes.
    describe "diabetesByUrineGlucose"
        [ test "Glucose0 -> not diabetes" <|
            \_ -> diabetesByUrineGlucose (urineGlucoseValue Glucose0) |> Expect.equal False
        , test "GlucosePlus1 -> not diabetes" <|
            \_ -> diabetesByUrineGlucose (urineGlucoseValue GlucosePlus1) |> Expect.equal False
        , test "GlucosePlus2 -> diabetes (threshold)" <|
            \_ -> diabetesByUrineGlucose (urineGlucoseValue GlucosePlus2) |> Expect.equal True
        , test "GlucosePlus3 -> diabetes" <|
            \_ -> diabetesByUrineGlucose (urineGlucoseValue GlucosePlus3) |> Expect.equal True
        , test "GlucosePlus4 -> diabetes" <|
            \_ -> diabetesByUrineGlucose (urineGlucoseValue GlucosePlus4) |> Expect.equal True
        ]


preeclampsiaInFamilyEncodeTest : Test
preeclampsiaInFamilyEncodeTest =
    -- Regression: preeclampsia_in_family must be encoded (with the string the
    -- decoder expects), else the nurse's "family history of preeclampsia"
    -- answer is silently dropped on every save.
    let
        encodedSign sign =
            encodeMedicalHistoryValue
                { signs = EverySet.empty
                , physicalConditions = EverySet.empty
                , infectiousDiseases = EverySet.empty
                , mentalHealthIssues = EverySet.empty
                , preeclampsiaInFamily = sign
                }
                |> Json.Encode.object
                |> Json.Decode.decodeValue (Json.Decode.field "preeclampsia_in_family" Json.Decode.string)
    in
    describe "encodeMedicalHistoryValue emits preeclampsia_in_family"
        [ test "DoesOccur -> \"yes\"" <|
            \_ -> encodedSign DoesOccur |> Expect.equal (Ok "yes")
        , test "DoesNotOccur -> \"no\"" <|
            \_ -> encodedSign DoesNotOccur |> Expect.equal (Ok "no")
        , test "NotKnownIfOccurs -> \"do-not-know\"" <|
            \_ -> encodedSign NotKnownIfOccurs |> Expect.equal (Ok "do-not-know")
        ]


ncdSocialHistoryEncodeTest : Test
ncdSocialHistoryEncodeTest =
    -- Regression: the two per-week counts must reach their own keys. The
    -- fixture gives them different values on purpose -- equal counts would
    -- pass even if both keys were fed from the same field.
    let
        encoded =
            encodeNCDSocialHistoryValue
                { signs = EverySet.singleton SignDrinkAlcohol
                , foodGroup = FoodGroupVegetables
                , beveragesPerWeek = Just 3
                , cigarettesPerWeek = Just 7
                }
                |> Json.Encode.object

        encodedCount key =
            Json.Decode.decodeValue (Json.Decode.field key Json.Decode.int) encoded
    in
    describe "encodeNCDSocialHistoryValue keeps the two per-week counts apart"
        [ test "beverages_per_week carries the drinks count" <|
            \_ -> encodedCount "beverages_per_week" |> Expect.equal (Ok 3)
        , test "cigarettes_per_week carries the cigarettes count" <|
            \_ -> encodedCount "cigarettes_per_week" |> Expect.equal (Ok 7)
        ]


muacValueFuncForSiteTest : Test
muacValueFuncForSiteTest =
    -- MUAC is stored in cm; Burundi displays it in mm (x10), other sites in cm.
    describe "muacValueFuncForSite"
        [ test "Burundi: 12.5 cm shown as 125 mm" <|
            \_ ->
                muacValueFuncForSite SiteBurundi (MuacInCm 12.5)
                    |> Expect.within (Expect.Absolute 0.001) 125
        , test "Rwanda: 12.5 cm shown unchanged" <|
            \_ ->
                muacValueFuncForSite SiteRwanda (MuacInCm 12.5)
                    |> Expect.within (Expect.Absolute 0.001) 12.5
        , test "Somalia: 12.5 cm shown unchanged" <|
            \_ ->
                muacValueFuncForSite SiteSomalia (MuacInCm 12.5)
                    |> Expect.within (Expect.Absolute 0.001) 12.5
        ]


decodeNutritionAssessmentTest : Test
decodeNutritionAssessmentTest =
    let
        decodeWithSigns signs =
            Json.Encode.object
                [ ( "nutrition_assesment", Json.Encode.list Json.Encode.string [ "malnutrition-signs" ] )
                , ( "nutrition_signs", Json.Encode.list Json.Encode.string signs )
                ]
                |> Json.Decode.decodeValue decodeNutritionAssessment
                |> Result.map EverySet.toList

        expected =
            Ok [ AssesmentMalnutritionSigns [ Apathy, Edema ] ]
    in
    describe "decodeNutritionAssessment"
        [ test "signs stored in sorted order give the sorted list" <|
            \_ ->
                decodeWithSigns [ "apathy", "edema" ]
                    |> Expect.equal expected
        , test "signs stored in reverse order give the sorted list" <|
            \_ ->
                decodeWithSigns [ "edema", "apathy" ]
                    |> Expect.equal expected
        , test "a stored \"none\" sign is kept" <|
            \_ ->
                decodeWithSigns [ "none" ]
                    |> Expect.equal (Ok [ AssesmentMalnutritionSigns [ NormalChildNutrition ] ])
        ]


{-| An HIV test saved and read back keeps its follow-up signs as they were:
no signs stay no signs, rather than coming back as "None".
-}
hivTestSignsRoundTripTest : Test
hivTestSignsRoundTripTest =
    let
        testValue signs =
            { executionNote = TestNoteRunToday
            , executionDate = Nothing
            , testPrerequisites = Nothing
            , testResult = Just TestNegative
            , hivSigns = signs
            }

        readBack signs =
            testValue signs
                |> encodeHIVTestValue "ncd_hiv_test"
                |> Json.Encode.object
                |> Json.Decode.decodeValue decodeHIVTestValue
                |> Result.map .hivSigns

        readBackPartner signs =
            testValue signs
                |> encodePartnerHIVTestValue
                |> Json.Encode.object
                |> Json.Decode.decodeValue decodePartnerHIVTestValue
                |> Result.map .hivSigns
    in
    describe "An HIV test saved and read back keeps its follow-up signs"
        [ test "no signs are read back as no signs" <|
            \_ -> readBack Nothing |> Expect.equal (Ok Nothing)
        , test "None is read back as None" <|
            \_ ->
                readBack (Just (EverySet.singleton NoPrenatalHIVSign))
                    |> Expect.equal (Ok (Just (EverySet.singleton NoPrenatalHIVSign)))
        , test "an answered sign is read back as given" <|
            \_ ->
                readBack (Just (EverySet.singleton PartnerHIVPositive))
                    |> Expect.equal (Ok (Just (EverySet.singleton PartnerHIVPositive)))
        , test "partner's test: no signs are read back as no signs" <|
            \_ -> readBackPartner Nothing |> Expect.equal (Ok Nothing)
        , test "partner's test: None is read back as None" <|
            \_ ->
                readBackPartner (Just (EverySet.singleton NoPrenatalHIVSign))
                    |> Expect.equal (Ok (Just (EverySet.singleton NoPrenatalHIVSign)))
        ]


all : Test
all =
    describe "Measurement data tests"
        [ muacIndicationTest
        , decodeNutritionAssessmentTest
        , headCircumferenceIndicationTest
        , diabetesBySugarCountTest
        , diabetesByUrineGlucoseTest
        , preeclampsiaInFamilyEncodeTest
        , ncdSocialHistoryEncodeTest
        , muacValueFuncForSiteTest
        , labsResultsTestAddedMsgsTest
        , hivTestSignsRoundTripTest
        , earlierVisitTextTest
        , earlierVisitsRecordJsonTest
        , mergeEarlierVisitsTest
        ]


{-| NCD and Prenatal labs Case Management entries share this update, so the
cases cover a test from each.
-}
labsResultsTestAddedMsgsTest : Test
labsResultsTestAddedMsgsTest =
    let
        today =
            Date.fromCalendarDate 2020 Time.Jun 1

        entryWith tests =
            Just
                ( "entry"
                , { value =
                        { performedTests = EverySet.fromList tests
                        , completedTests = EverySet.fromList tests
                        , resolutionDate = Date.add Date.Days 10 today
                        , patientNotified = False
                        , reviewState = Nothing
                        , testsWithFollowUp = Nothing
                        }
                  }
                )

        savesAfter test_ testExecuted entry =
            labsResultsTestAddedMsgs today test_ testExecuted entry Tuple.pair
                |> List.map
                    (\( resultsId, value ) ->
                        { resultsId = resultsId
                        , performedTests = EverySet.toList value.performedTests
                        , completedTests = EverySet.toList value.completedTests
                        , resolutionDate = value.resolutionDate
                        }
                    )

        open35Days =
            Date.add Date.Days 35 today
    in
    describe "labs Case Management entry, when a test is marked performed or not performed"
        [ test "marking the only NCD test not performed closes the entry today" <|
            \_ ->
                savesAfter TestRandomBloodSugar False (entryWith [ TestRandomBloodSugar ])
                    |> Expect.equal [ { resultsId = Just "entry", performedTests = [], completedTests = [], resolutionDate = today } ]
        , test "marking the only Prenatal test not performed closes the entry today" <|
            \_ ->
                savesAfter TestHIV False (entryWith [ TestHIV ])
                    |> Expect.equal [ { resultsId = Just "entry", performedTests = [], completedTests = [], resolutionDate = today } ]
        , test "a vitals recheck no longer needed closes an entry holding only it" <|
            \_ ->
                savesAfter TestVitalsRecheck False (entryWith [ TestVitalsRecheck ])
                    |> Expect.equal [ { resultsId = Just "entry", performedTests = [], completedTests = [], resolutionDate = today } ]
        , test "a vitals recheck not needed leaves an entry without one unsaved" <|
            \_ ->
                savesAfter TestVitalsRecheck False (entryWith [ TestHIV ])
                    |> Expect.equal []
        , test "marking one of two tests not performed keeps the entry open for the other" <|
            \_ ->
                savesAfter TestRandomBloodSugar False (entryWith [ TestRandomBloodSugar, TestCreatinine ])
                    |> Expect.equal [ { resultsId = Just "entry", performedTests = [ TestCreatinine ], completedTests = [ TestCreatinine ], resolutionDate = open35Days } ]
        , test "a performed test keeps the entry open, and is no longer completed" <|
            \_ ->
                savesAfter TestHIV True (entryWith [ TestHIV ])
                    |> Expect.equal [ { resultsId = Just "entry", performedTests = [ TestHIV ], completedTests = [], resolutionDate = open35Days } ]
        , test "a first performed test creates an entry holding it, open for 35 days" <|
            \_ ->
                savesAfter TestHIV True Nothing
                    |> Expect.equal [ { resultsId = Nothing, performedTests = [ TestHIV ], completedTests = [], resolutionDate = open35Days } ]
        , test "a test marked not performed creates no entry" <|
            \_ ->
                savesAfter TestHIV False Nothing
                    |> Expect.equal []
        ]


{-| A visit made outside E-Heza is stored as one text of four parts: date,
weight, length and head circumference. A value not taken is an empty part.
-}
earlierVisitTextTest : Test
earlierVisitTextTest =
    let
        visitOn =
            earlierVisit (Date.fromCalendarDate 2026 Time.Oct 18)

        -- What is stored for each combination of values taken.
        stored =
            [ ( "all three values", visitOn (Just 3.2) (Just 49.5) (Just 34), "2026-10-18[&]3.2[&]49.5[&]34" )
            , ( "only a weight", visitOn (Just 3.2) Nothing Nothing, "2026-10-18[&]3.2[&][&]" )
            , ( "only a length", visitOn Nothing (Just 49.5) Nothing, "2026-10-18[&][&]49.5[&]" )
            , ( "only a head circumference", visitOn Nothing Nothing (Just 34.5), "2026-10-18[&][&][&]34.5" )
            , ( "no length", visitOn (Just 3.2) Nothing (Just 34.5), "2026-10-18[&]3.2[&][&]34.5" )
            , ( "a one digit day and month", earlierVisit (Date.fromCalendarDate 2026 Time.Mar 5) (Just 4) Nothing Nothing, "2026-03-05[&]4[&][&]" )
            ]

        unreadable =
            [ ( "empty text", "" )
            , ( "a date alone", "2026-10-18" )
            , ( "three parts", "2026-10-18[&]3.2[&]49.5" )
            , ( "five parts", "2026-10-18[&]3.2[&]49.5[&]34[&]14" )
            , ( "no date", "[&]3.2[&]49.5[&]34" )
            , ( "a date that does not exist", "2026-02-30[&]3.2[&]49.5[&]34" )
            , ( "a weight that is not a number", "2026-10-18[&]abc[&]49.5[&]34" )
            , ( "a length that is not a number", "2026-10-18[&]3.2[&]abc[&]34" )
            , ( "a head circumference that is not a number", "2026-10-18[&]3.2[&]49.5[&]abc" )
            ]
    in
    describe "The stored text of an earlier visit"
        [ describe "is written as four parts" <|
            List.map
                (\( name, visit, text ) ->
                    test name <|
                        \_ -> earlierVisitToString visit |> Expect.equal text
                )
                stored
        , describe "is read back as it was entered" <|
            List.map
                (\( name, visit, text ) ->
                    test name <|
                        \_ -> earlierVisitFromString text |> Expect.equal (Just visit)
                )
                stored
        , describe "gives nothing when it cannot be read" <|
            List.map
                (\( name, text ) ->
                    test name <|
                        \_ -> earlierVisitFromString text |> Expect.equal Nothing
                )
                unreadable
        ]


{-| The record as it is sent to the server and to a second device.
-}
earlierVisitsRecordJsonTest : Test
earlierVisitsRecordJsonTest =
    let
        visits =
            [ earlierVisit (Date.fromCalendarDate 2026 Time.Oct 17) (Just 3.1) (Just 49) (Just 34.5)
            , earlierVisit (Date.fromCalendarDate 2026 Time.Oct 22) (Just 3.2) Nothing Nothing
            ]

        ( _, record ) =
            earlierVisitsRecord "record" (Date.fromCalendarDate 2026 Time.Dec 24) visits

        encoded =
            encodeWellChildEarlierVisits record

        -- The record, with its list replaced by what the server sent.
        decodeWith received =
            List.filter (\( key, _ ) -> key /= "earlier_visits") encoded
                |> (::) ( "earlier_visits", received )
                |> Json.Encode.object
                |> Json.Decode.decodeValue decodeWellChildEarlierVisits
                |> Result.map .value
    in
    describe "A record of earlier visits syncs to a second device"
        [ test "it is read back as it was saved" <|
            \_ ->
                Json.Encode.object encoded
                    |> Json.Decode.decodeValue decodeWellChildEarlierVisits
                    |> Expect.equal (Ok record)
        , test "each visit is sent as its text" <|
            \_ ->
                Json.Encode.object encoded
                    |> Json.Decode.decodeValue (Json.Decode.field "earlier_visits" (Json.Decode.list Json.Decode.string))
                    |> Expect.equal (Ok [ "2026-10-17[&]3.1[&]49[&]34.5", "2026-10-22[&]3.2[&][&]" ])
        , test "a visit that cannot be read is skipped, and the others still load" <|
            \_ ->
                [ "2026-10-17[&]3.1[&]49[&]34.5", "not a visit", "2026-10-22[&]3.2[&][&]" ]
                    |> Json.Encode.list Json.Encode.string
                    |> decodeWith
                    |> Expect.equal (Ok visits)
        , test "null is a record with no visits" <|
            \_ ->
                decodeWith Json.Encode.null
                    |> Expect.equal (Ok [])
        ]


{-| The earlier visits of a child, from the measurements of each of the child's
Well Child encounters.
-}
mergeEarlierVisitsTest : Test
mergeEarlierVisitsTest =
    let
        visitOn day =
            earlierVisit (Date.fromCalendarDate 2026 Time.Nov day) (Just (3 + toFloat day / 10)) Nothing Nothing

        encounterWith id visits =
            { emptyWellChildMeasurements
                | earlierVisits = Just (earlierVisitsRecord id (Date.fromCalendarDate 2026 Time.Dec 24) visits)
            }
    in
    describe "The earlier visits of all of a child's records"
        [ test "a child with no encounters has none" <|
            \_ -> mergeEarlierVisits [] |> Expect.equal []
        , test "encounters without a record, or with an empty one, give none" <|
            \_ ->
                mergeEarlierVisits [ emptyWellChildMeasurements, encounterWith "a" [] ]
                    |> Expect.equal []
        , test "one record's visits are given oldest first, whatever their order in storage" <|
            \_ ->
                mergeEarlierVisits [ encounterWith "a" [ visitOn 9, visitOn 2, visitOn 20, visitOn 5 ] ]
                    |> Expect.equal [ visitOn 2, visitOn 5, visitOn 9, visitOn 20 ]
        , test "the record is found on any of the encounters" <|
            \_ ->
                mergeEarlierVisits [ emptyWellChildMeasurements, encounterWith "a" [ visitOn 2 ], emptyWellChildMeasurements ]
                    |> Expect.equal [ visitOn 2 ]
        , test "the visits of two records are given together, oldest first" <|
            \_ ->
                [ [ encounterWith "a" [ visitOn 2, visitOn 20 ], encounterWith "b" [ visitOn 9, visitOn 1 ] ]
                , [ encounterWith "b" [ visitOn 9, visitOn 1 ], encounterWith "a" [ visitOn 2, visitOn 20 ] ]
                ]
                    |> List.map mergeEarlierVisits
                    |> Expect.equal
                        [ [ visitOn 1, visitOn 2, visitOn 9, visitOn 20 ]
                        , [ visitOn 1, visitOn 2, visitOn 9, visitOn 20 ]
                        ]
        ]
