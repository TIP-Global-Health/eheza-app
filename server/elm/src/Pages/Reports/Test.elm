module Pages.Reports.Test exposing (all)

import App.Types exposing (Language(..), Site(..), SiteFeature(..))
import AssocList as Dict exposing (Dict)
import Backend.Components.Model exposing (PersonId, SelectedEntity(..))
import Backend.Model exposing (emptyModelBackend)
import Backend.Reports.Model
    exposing
        ( AcuteIllnessDiagnosis(..)
        , AcuteIllnessEncounterData
        , AcuteIllnessEncounterType(..)
        , ChildScorecardEncounterData
        , Gender(..)
        , NutritionData
        , NutritionEncounterData
        , NutritionMetricsResults
        , NutritionRate
        , PatientData
        , PregnancyOutcome(..)
        , PrenatalDiagnosis(..)
        , PrenatalEncounterData
        , PrenatalEncounterType(..)
        , PrenatalIndicator(..)
        , PrenatalParticipantData
        , WellChildEncounterData
        )
import Backend.Scoreboard.Model exposing (VaccineType(..))
import Date exposing (Unit(..))
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import List.Extra
import Pages.Reports.Model exposing (Msg(..), NutritionMetrics, NutritionReportData, PregnancyTrimester(..), PrenatalContactType(..), ReportType(..), emptyModel, emptyNutritionMetrics)
import Pages.Reports.Update exposing (update)
import Pages.Reports.Utils
    exposing
        ( calculateNutritionReportData
        , csvRow
        , eddToLmpDate
        , filterRecordsByDateRange
        , generateIncidenceNutritionMetricsResults
        , generatePrevalenceNutritionMetricsResults
        , resolveDataSetForMonth
        , resolveDataSetForQuarter
        , resolveDataSetForYear
        , resolvePregnancyTrimester
        , resolvePreviousDataSetForMonth
        , resolveQuarterForIndex
        )
import Pages.Reports.View
    exposing
        ( generateAcuteIllnessReportData
        , generateDemographicsReportEncountersData
        , generateDemographicsReportPatientsData
        , generatePeripartumReportData
        , generatePostnatalCareReportData
        , generatePrenatalContactsReportData
        , generatePrenatalReportData
        , view
        )
import Pages.Utils exposing (launchDate)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time exposing (Month(..))
import Translate exposing (translate)


{-| The report is calculated on 2026-10-20, so it shows visits from
1 January 2023 on.
-}
reportDate : NominalDate
reportDate =
    Date.fromCalendarDate 2026 Oct 20


{-| A person with no visits of any kind.
-}
emptyPatient : PersonId -> NominalDate -> PatientData
emptyPatient id birthDate =
    { id = id
    , created = birthDate
    , birthDate = birthDate
    , gender = Male
    , acuteIllnessData = Nothing
    , prenatalData = Nothing
    , familyNutritionData = Nothing
    , familyNutritionMuacData = Nothing
    , homeVisitData = Nothing
    , wellChildData = Nothing
    , childScorecardData = Nothing
    , ncdData = Nothing
    , hivData = Nothing
    , tuberculosisData = Nothing
    , individualNutritionData = Nothing
    , groupNutritionPmtctData = Nothing
    , groupNutritionFbfData = Nothing
    , groupNutritionSorwatheData = Nothing
    , groupNutritionChwData = Nothing
    , groupNutritionAchiData = Nothing
    , groupNutritionFbfMotherData = Nothing
    }


{-| A CHW group visit whose stunting z-score is moderate, so the visit
shows up in the stuntingModerate bucket of its month.
-}
stuntedVisit : NominalDate -> NutritionEncounterData
stuntedVisit date =
    { startDate = date
    , nutritionData = Just { stunting = Just -2.5, underweight = Nothing, wasting = Nothing }
    , muacCm = Nothing
    , hasEdema = False
    , fbfAmount = Nothing
    }


childWithGroupVisits : PersonId -> NominalDate -> List NominalDate -> PatientData
childWithGroupVisits id birthDate dates =
    let
        patient =
            emptyPatient id birthDate
    in
    { patient | groupNutritionChwData = Just (List.map stuntedVisit dates) }


{-| Every (year, month, person) the report counted, from the stunting
and acute malnutrition buckets.
-}
countedVisits : NutritionReportData -> List ( ( Int, Int ), PersonId )
countedVisits report =
    Dict.toList report.encountersByMonth
        |> List.concatMap
            (\( yearMonth, metrics ) ->
                List.map (Tuple.pair yearMonth) (metrics.stuntingModerate ++ metrics.acuteMalnutritionMam)
            )
        |> List.sortBy (\( ( year, month ), id ) -> ( year, month, id ))


calculate : List PatientData -> NutritionReportData
calculate =
    calculateNutritionReportData reportDate


calculateNutritionReportDataTest : Test
calculateNutritionReportDataTest =
    describe "calculateNutritionReportData counts a visit only if the child was under six on that day"
        [ test "a child who is six today keeps the visits made before turning six" <|
            \_ ->
                [ childWithGroupVisits 1 (Date.fromCalendarDate 2019 Mar 1) [ Date.fromCalendarDate 2024 May 2, Date.fromCalendarDate 2025 Apr 2 ] ]
                    |> calculate
                    |> countedVisits
                    |> Expect.equal [ ( ( 2024, 5 ), 1 ) ]
        , test "a visit the day before the sixth birthday counts, one on the birthday does not" <|
            \_ ->
                [ childWithGroupVisits 1 (Date.fromCalendarDate 2019 Jun 15) [ Date.fromCalendarDate 2025 Jun 14, Date.fromCalendarDate 2025 Jun 15 ] ]
                    |> calculate
                    |> countedVisits
                    |> Expect.equal [ ( ( 2025, 6 ), 1 ) ]
        , test "a child born on 29 February is six on 1 March" <|
            \_ ->
                [ childWithGroupVisits 1 (Date.fromCalendarDate 2020 Feb 29) [ Date.fromCalendarDate 2026 Feb 28, Date.fromCalendarDate 2026 Mar 1 ] ]
                    |> calculate
                    |> countedVisits
                    |> Expect.equal [ ( ( 2026, 2 ), 1 ) ]
        , test "a child under six today keeps every visit and counts as impacted" <|
            \_ ->
                let
                    report =
                        calculate [ childWithGroupVisits 1 (Date.fromCalendarDate 2022 Jan 10) [ Date.fromCalendarDate 2025 Nov 6, Date.fromCalendarDate 2026 Mar 3 ] ]
                in
                Expect.equal ( [ ( ( 2025, 11 ), 1 ), ( ( 2026, 3 ), 1 ) ], [ 1 ] )
                    ( countedVisits report, report.impacted )
        , test "impacted counts only the visits made before six" <|
            \_ ->
                [ childWithGroupVisits 1 (Date.fromCalendarDate 2019 Mar 1) [ Date.fromCalendarDate 2025 Feb 15, Date.fromCalendarDate 2025 Mar 15 ] ]
                    |> calculate
                    |> .impacted
                    |> Expect.equal []
        , test "a family-nutrition MUAC visit counts only before six" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 2019 Mar 1)

                    muacVisit date =
                        { startDate = date, muacCm = Just 12, ahezaAmount = Nothing }
                in
                [ { patient | familyNutritionMuacData = Just [ [ muacVisit (Date.fromCalendarDate 2024 Jul 1), muacVisit (Date.fromCalendarDate 2025 Jul 1) ] ] } ]
                    |> calculate
                    |> countedVisits
                    |> Expect.equal [ ( ( 2024, 7 ), 1 ) ]
        , test "someone six by 1 January of the starting year adds nothing" <|
            \_ ->
                -- Child 1 made two visits before six, both before 2023: only
                -- the starting-year skip keeps the child out of impacted.
                [ childWithGroupVisits 1 (Date.fromCalendarDate 2016 Jun 1) [ Date.fromCalendarDate 2021 Mar 5, Date.fromCalendarDate 2022 Mar 5 ]
                , childWithGroupVisits 2 (Date.fromCalendarDate 1990 Jan 1) [ Date.fromCalendarDate 2025 Nov 3 ]
                ]
                    |> calculate
                    |> Expect.equal { impacted = [], encountersByMonth = Dict.empty }
        ]


{-| The metrics of the one month in the report, or Nothing when the
report has no month, or more than one.
-}
singleMonthMetrics : NutritionReportData -> Maybe NutritionMetrics
singleMonthMetrics report =
    case Dict.values report.encountersByMonth of
        [ metrics ] ->
            Just metrics

        _ ->
            Nothing


{-| The bands of a two-year-old's CHW group visit on 2025-05-10.
-}
bandOf : Maybe NutritionData -> Maybe Float -> Bool -> Maybe NutritionMetrics
bandOf nutritionData muacCm hasEdema =
    let
        patient =
            emptyPatient 1 (Date.fromCalendarDate 2023 Mar 1)

        visit =
            { startDate = Date.fromCalendarDate 2025 May 10
            , nutritionData = nutritionData
            , muacCm = muacCm
            , hasEdema = hasEdema
            , fbfAmount = Nothing
            }
    in
    calculate [ { patient | groupNutritionChwData = Just [ visit ] } ]
        |> singleMonthMetrics


stuntingBand : Float -> Maybe NutritionMetrics
stuntingBand score =
    bandOf (Just { stunting = Just score, underweight = Nothing, wasting = Nothing }) Nothing False


muacBand : Float -> Bool -> Maybe NutritionMetrics
muacBand muacCm hasEdema =
    bandOf Nothing (Just muacCm) hasEdema


bandsTest : Test
bandsTest =
    describe "a visit lands in the band of its z-score, or of its MUAC and edema"
        [ test "z-score -3.0 is severe" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | stuntingSevere = [ 1 ] }) (stuntingBand -3.0)
        , test "z-score -2.99 is moderate" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | stuntingModerate = [ 1 ] }) (stuntingBand -2.99)
        , test "z-score -2.0 is moderate" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | stuntingModerate = [ 1 ] }) (stuntingBand -2.0)
        , test "z-score -1.99 is normal" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | stuntingNormal = [ 1 ] }) (stuntingBand -1.99)
        , test "each z-score goes to its own indicator" <|
            \_ ->
                bandOf (Just { stunting = Nothing, underweight = Just -3.5, wasting = Just -2.5 }) Nothing False
                    |> Expect.equal (Just { emptyNutritionMetrics | underweightSevere = [ 1 ], wastingModerate = [ 1 ] })
        , test "a visit with no z-score and no MUAC is in no band" <|
            \_ -> Expect.equal (Just emptyNutritionMetrics) (bandOf Nothing Nothing False)
        , test "MUAC 11.4 is SAM" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | acuteMalnutritionSam = [ 1 ] }) (muacBand 11.4 False)
        , test "MUAC 11.5 is MAM" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | acuteMalnutritionMam = [ 1 ] }) (muacBand 11.5 False)
        , test "MUAC 12.49 is MAM" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | acuteMalnutritionMam = [ 1 ] }) (muacBand 12.49 False)
        , test "MUAC 12.5 is normal" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | acuteMalnutritionNormal = [ 1 ] }) (muacBand 12.5 False)
        , test "edema with MUAC 13 is SAM" <|
            \_ -> Expect.equal (Just { emptyNutritionMetrics | acuteMalnutritionSam = [ 1 ] }) (muacBand 13 True)
        , test "edema without MUAC is in no band" <|
            \_ -> Expect.equal (Just emptyNutritionMetrics) (bandOf Nothing Nothing True)
        , test "edema at a well-child visit is SAM" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 2023 Mar 1)

                    visit =
                        { startDate = Date.fromCalendarDate 2025 May 10
                        , nutritionData = Nothing
                        , muacCm = Just 13
                        , hasEdema = True
                        , immunisationData = Nothing
                        }
                in
                calculate [ { patient | wellChildData = Just [ [ visit ] ] } ]
                    |> singleMonthMetrics
                    |> Expect.equal (Just { emptyNutritionMetrics | acuteMalnutritionSam = [ 1 ] })
        ]


{-| Expects a rate of `count` children out of `total`.
-}
expectRate : Int -> Int -> NutritionRate -> Expect.Expectation
expectRate count total =
    Expect.equal { count = count, total = total }


prevalenceTest : Test
prevalenceTest =
    describe "generatePrevalenceNutritionMetricsResults counts each child once"
        [ test "child 1 moderate twice and child 2 normal is 1 of 2" <|
            \_ ->
                { emptyNutritionMetrics | stuntingModerate = [ 1, 1 ], stuntingNormal = [ 2 ] }
                    |> generatePrevalenceNutritionMetricsResults
                    |> .stuntingModerate
                    |> expectRate 1 2
        , test "a child moderate at one visit and normal at another is 1 of 1 moderate" <|
            \_ ->
                { emptyNutritionMetrics | stuntingModerate = [ 1 ], stuntingNormal = [ 1 ] }
                    |> generatePrevalenceNutritionMetricsResults
                    |> .stuntingModerate
                    |> expectRate 1 1
        , test "MAM and SAM share the MUAC denominator" <|
            \_ ->
                let
                    results =
                        { emptyNutritionMetrics | acuteMalnutritionMam = [ 1 ], acuteMalnutritionSam = [ 2 ], acuteMalnutritionNormal = [ 3, 4 ] }
                            |> generatePrevalenceNutritionMetricsResults
                in
                Expect.all
                    [ \_ -> expectRate 1 4 results.acuteMalnutritionMam
                    , \_ -> expectRate 1 4 results.acuteMalnutritionSam
                    ]
                    ()
        , test "no measured children is 0 of 0" <|
            \_ ->
                generatePrevalenceNutritionMetricsResults emptyNutritionMetrics
                    |> .stuntingModerate
                    |> expectRate 0 0
        ]


{-| Incidence of moderate and severe stunting, for one child's
previous and current bands.
-}
incidence : NutritionMetrics -> NutritionMetrics -> NutritionMetricsResults
incidence current previous =
    generateIncidenceNutritionMetricsResults current previous


incidenceTest : Test
incidenceTest =
    describe "generateIncidenceNutritionMetricsResults counts children newly moderate or severe"
        [ test "normal before, moderate now, counts" <|
            \_ ->
                incidence { emptyNutritionMetrics | stuntingModerate = [ 1 ] } { emptyNutritionMetrics | stuntingNormal = [ 1 ] }
                    |> .stuntingModerate
                    |> expectRate 1 1
        , test "moderate before, moderate now, does not count" <|
            \_ ->
                incidence { emptyNutritionMetrics | stuntingModerate = [ 1 ] } { emptyNutritionMetrics | stuntingModerate = [ 1 ] }
                    |> .stuntingModerate
                    |> expectRate 0 1
        , test "severe before, moderate now, does not count" <|
            \_ ->
                incidence { emptyNutritionMetrics | stuntingModerate = [ 1 ] } { emptyNutritionMetrics | stuntingSevere = [ 1 ] }
                    |> .stuntingModerate
                    |> expectRate 0 1
        , test "moderate before, severe now, counts" <|
            \_ ->
                incidence { emptyNutritionMetrics | stuntingSevere = [ 1 ] } { emptyNutritionMetrics | stuntingModerate = [ 1 ] }
                    |> .stuntingSevere
                    |> expectRate 1 1
        , test "a child not tested before does not count" <|
            \_ ->
                incidence { emptyNutritionMetrics | stuntingModerate = [ 1 ] } { emptyNutritionMetrics | stuntingNormal = [ 2 ] }
                    |> .stuntingModerate
                    |> expectRate 0 1
        , test "the denominator is the children tested before, each once" <|
            \_ ->
                incidence { emptyNutritionMetrics | stuntingModerate = [ 1 ] } { emptyNutritionMetrics | stuntingNormal = [ 1, 2, 2, 3, 4 ] }
                    |> .stuntingModerate
                    |> expectRate 1 4
        , test "MUAC: normal before, MAM now, counts" <|
            \_ ->
                incidence { emptyNutritionMetrics | acuteMalnutritionMam = [ 1 ] } { emptyNutritionMetrics | acuteMalnutritionNormal = [ 1, 2 ] }
                    |> .acuteMalnutritionMam
                    |> expectRate 1 2
        ]


{-| Every month from January 2025 to December 2027, each holding one
"child" whose id is the month as YYYYMM, so the ids show which months a
period took.
-}
monthsByKey : Dict ( Int, Int ) NutritionMetrics
monthsByKey =
    List.range 2025 2027
        |> List.concatMap
            (\year ->
                List.range 1 12
                    |> List.map (\month -> ( ( year, month ), { emptyNutritionMetrics | stuntingNormal = [ year * 100 + month ] } ))
            )
        |> Dict.fromList


monthsOf : NutritionMetrics -> List Int
monthsOf =
    .stuntingNormal >> List.sort


periodWindowsTest : Test
periodWindowsTest =
    describe "the months each period column takes"
        [ test "on 31 March, month 1 is February" <|
            \_ ->
                resolveDataSetForMonth (Date.fromCalendarDate 2026 Mar 31) 1 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202602 ]
        , test "in January, month 1 is the December before" <|
            \_ ->
                resolveDataSetForMonth (Date.fromCalendarDate 2027 Jan 15) 1 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202612 ]
        , test "month 12 is a year before month 0" <|
            \_ ->
                resolveDataSetForMonth (Date.fromCalendarDate 2027 Jan 15) 12 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202601 ]
        , test "the previous set of a month is the three months before it" <|
            \_ ->
                resolvePreviousDataSetForMonth (Date.fromCalendarDate 2027 Jan 15) 1 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202609, 202610, 202611 ]
        , test "the previous set of a month counts back from the 31st without skipping a month" <|
            \_ ->
                resolvePreviousDataSetForMonth (Date.fromCalendarDate 2026 May 31) 1 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202601, 202602, 202603 ]
        , test "in January, quarter 1 is the last quarter of the year before" <|
            \_ ->
                resolveDataSetForQuarter (Date.fromCalendarDate 2027 Jan 15) 1 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202610, 202611, 202612 ]
        , test "on 31 March, quarter 2 is the third quarter of the year before" <|
            \_ ->
                resolveDataSetForQuarter (Date.fromCalendarDate 2026 Mar 31) 2 monthsByKey
                    |> monthsOf
                    |> Expect.equal [ 202507, 202508, 202509 ]
        , test "year 1 is every month of the year before" <|
            \_ ->
                resolveDataSetForYear (Date.fromCalendarDate 2027 Jan 15) 1 monthsByKey
                    |> monthsOf
                    |> Expect.equal (List.range 202601 202612)
        , test "the quarter columns, on the last day of each month of 2026" <|
            \_ ->
                List.range 1 12
                    |> List.map
                        (\month ->
                            let
                                lastDay =
                                    Date.fromCalendarDate 2026 (Date.numberToMonth month) 1
                                        |> Date.add Date.Months 1
                                        |> Date.add Date.Days -1
                            in
                            List.map (resolveQuarterForIndex lastDay) [ 1, 2, 3, 4 ]
                        )
                    |> Expect.equal
                        [ [ ( 2025, 4 ), ( 2025, 3 ), ( 2025, 2 ), ( 2025, 1 ) ]
                        , [ ( 2025, 4 ), ( 2025, 3 ), ( 2025, 2 ), ( 2025, 1 ) ]
                        , [ ( 2025, 4 ), ( 2025, 3 ), ( 2025, 2 ), ( 2025, 1 ) ]
                        , [ ( 2026, 1 ), ( 2025, 4 ), ( 2025, 3 ), ( 2025, 2 ) ]
                        , [ ( 2026, 1 ), ( 2025, 4 ), ( 2025, 3 ), ( 2025, 2 ) ]
                        , [ ( 2026, 1 ), ( 2025, 4 ), ( 2025, 3 ), ( 2025, 2 ) ]
                        , [ ( 2026, 2 ), ( 2026, 1 ), ( 2025, 4 ), ( 2025, 3 ) ]
                        , [ ( 2026, 2 ), ( 2026, 1 ), ( 2025, 4 ), ( 2025, 3 ) ]
                        , [ ( 2026, 2 ), ( 2026, 1 ), ( 2025, 4 ), ( 2025, 3 ) ]
                        , [ ( 2026, 3 ), ( 2026, 2 ), ( 2026, 1 ), ( 2025, 4 ) ]
                        , [ ( 2026, 3 ), ( 2026, 2 ), ( 2026, 1 ), ( 2025, 4 ) ]
                        , [ ( 2026, 3 ), ( 2026, 2 ), ( 2026, 1 ), ( 2025, 4 ) ]
                        ]
        ]


underSixGateTest : Test
underSixGateTest =
    describe "calculateNutritionReportData: which visits enter the report"
        [ test "a visit on 31 December before the starting year is dropped, one on 1 January is kept" <|
            \_ ->
                [ childWithGroupVisits 1 (Date.fromCalendarDate 2021 Jun 1) [ Date.fromCalendarDate 2022 Dec 31, Date.fromCalendarDate 2023 Jan 1 ] ]
                    |> calculate
                    |> countedVisits
                    |> Expect.equal [ ( ( 2023, 1 ), 1 ) ]
        , test "well-child and individual nutrition visits count only before six" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 2019 Mar 1)

                    wellChildVisit date =
                        { startDate = date
                        , nutritionData = Just { stunting = Just -2.5, underweight = Nothing, wasting = Nothing }
                        , muacCm = Nothing
                        , hasEdema = False
                        , immunisationData = Nothing
                        }
                in
                [ { patient
                    | wellChildData = Just [ [ wellChildVisit (Date.fromCalendarDate 2024 May 2), wellChildVisit (Date.fromCalendarDate 2025 Apr 2) ] ]
                    , individualNutritionData = Just [ [ stuntedVisit (Date.fromCalendarDate 2024 Jun 2), stuntedVisit (Date.fromCalendarDate 2025 May 2) ] ]
                  }
                ]
                    |> calculate
                    |> countedVisits
                    |> Expect.equal [ ( ( 2024, 5 ), 1 ), ( ( 2024, 6 ), 1 ) ]
        , test "one group visit and one family-nutrition MUAC visit make a child impacted" <|
            \_ ->
                let
                    patient =
                        childWithGroupVisits 1 (Date.fromCalendarDate 2023 Mar 1) [ Date.fromCalendarDate 2025 May 2 ]
                in
                [ { patient | familyNutritionMuacData = Just [ [ { startDate = Date.fromCalendarDate 2025 Jun 2, muacCm = Just 13, ahezaAmount = Nothing } ] ] } ]
                    |> calculate
                    |> .impacted
                    |> Expect.equal [ 1 ]
        , test "a mother with only family-nutrition visits adds nothing" <|
            \_ ->
                let
                    patient =
                        mother 1 []

                    visit date =
                        { startDate = date, ahezaAmount = Just 500 }
                in
                [ { patient | familyNutritionData = Just [ [ visit (Date.fromCalendarDate 2025 May 2), visit (Date.fromCalendarDate 2025 Jun 2) ] ] } ]
                    |> calculate
                    |> Expect.equal { impacted = [], encountersByMonth = Dict.empty }
        ]


{-| The FROM and TO dates of the date-range reports.
-}
fromDate : NominalDate
fromDate =
    Date.fromCalendarDate 2026 Mar 1


toDate : NominalDate
toDate =
    Date.fromCalendarDate 2026 Mar 31


{-| The numbers of each row of a table, without its label.
-}
rowValues : { a | rows : List (List String) } -> List (List String)
rowValues =
    .rows >> List.map (List.drop 1)


pregnancy : List PrenatalEncounterData -> PrenatalParticipantData
pregnancy encounters =
    { created = Date.fromCalendarDate 2025 Jul 1
    , eddDate = Nothing
    , dateConcluded = Nothing
    , outcome = Nothing
    , deliveryLocation = Nothing
    , encounters = encounters
    }


prenatalVisit : PrenatalEncounterType -> List PrenatalIndicator -> PrenatalEncounterData
prenatalVisit encounterType indicators =
    { startDate = Date.fromCalendarDate 2026 Mar 10, encounterType = encounterType, diagnoses = [], indicators = indicators }


mother : PersonId -> List PrenatalParticipantData -> PatientData
mother id pregnancies =
    let
        patient =
            emptyPatient id (Date.fromCalendarDate 1995 Jan 1)
    in
    { patient | gender = Female, prenatalData = Just pregnancies }


delivered : PersonId -> NominalDate -> PregnancyOutcome -> PatientData
delivered id date outcome =
    let
        concluded =
            pregnancy []
    in
    mother id [ { concluded | dateConcluded = Just date, outcome = Just outcome } ]


peripartumTest : Test
peripartumTest =
    describe "generatePeripartumReportData"
        [ test "deliveries on FROM and on TO count, the days outside do not" <|
            \_ ->
                generatePeripartumReportData English
                    fromDate
                    toDate
                    [ delivered 1 (Date.fromCalendarDate 2026 Feb 28) OutcomeLiveAtTerm
                    , delivered 2 fromDate OutcomeLiveAtTerm
                    , delivered 3 toDate OutcomeLiveAtTerm
                    , delivered 4 (Date.fromCalendarDate 2026 Apr 1) OutcomeLiveAtTerm
                    ]
                    []
                    |> rowValues
                    |> Expect.equal [ [ "2" ], [ "2" ], [ "0" ], [ "0" ], [ "0" ] ]
        , test "a delivery with no visit in the range counts, by its outcome" <|
            \_ ->
                generatePeripartumReportData English
                    fromDate
                    toDate
                    [ delivered 1 (Date.fromCalendarDate 2026 Mar 5) OutcomeLiveAtTerm
                    , delivered 2 (Date.fromCalendarDate 2026 Mar 6) OutcomeLivePreTerm
                    , delivered 3 (Date.fromCalendarDate 2026 Mar 7) OutcomeStillAtTerm
                    , delivered 4 (Date.fromCalendarDate 2026 Mar 8) OutcomeAbortions
                    ]
                    []
                    |> rowValues
                    |> Expect.equal [ [ "3" ], [ "2" ], [ "1" ], [ "0" ], [ "0" ] ]
        , test "the visit rows count pregnancies with a visit in the range that recorded them" <|
            \_ ->
                generatePeripartumReportData English
                    fromDate
                    toDate
                    []
                    [ mother 1 [ pregnancy [ prenatalVisit NurseEncounter [ IndicatorBreastfedFirstHour ], prenatalVisit NurseEncounter [ IndicatorBreastfedFirstHour ] ] ]
                    , mother 2 [ pregnancy [ prenatalVisit NurseEncounter [ IndicatorPrematureOnsetContractions ] ] ]
                    , mother 3 [ pregnancy [ prenatalVisit NurseEncounter [] ] ]
                    ]
                    |> rowValues
                    |> Expect.equal [ [ "0" ], [ "0" ], [ "0" ], [ "1" ], [ "1" ] ]
        ]


{-| A child born this many days before TO.
-}
bornDaysBeforeTo : Int -> NominalDate
bornDaysBeforeTo days =
    Date.add Days -days toDate


{-| A well-child visit that gave the vaccines on the dates listed.
-}
spv : NominalDate -> List ( VaccineType, List NominalDate ) -> WellChildEncounterData
spv date doses =
    { startDate = date
    , nutritionData = Nothing
    , muacCm = Nothing
    , hasEdema = False
    , immunisationData =
        if List.isEmpty doses then
            Nothing

        else
            Just (Dict.fromList (List.map (Tuple.mapSecond EverySet.fromList) doses))
    }


childWithSpvs : PersonId -> NominalDate -> List WellChildEncounterData -> PatientData
childWithSpvs id birthDate visits =
    let
        patient =
            emptyPatient id birthDate
    in
    { patient | wellChildData = Just [ visits ] }


{-| Every dose of the Rwanda schedule, so the child is up to date at any age.
-}
fullCourse : NominalDate -> List ( VaccineType, List NominalDate )
fullCourse birthDate =
    let
        weeks n =
            Date.add Weeks n birthDate
    in
    [ ( VaccineBCG, [ birthDate ] )
    , ( VaccineOPV, [ birthDate, weeks 6, weeks 10, weeks 14 ] )
    , ( VaccineDTP, [ weeks 6, weeks 10, weeks 14 ] )
    , ( VaccinePCV13, [ weeks 6, weeks 10, weeks 14 ] )
    , ( VaccineRotarix, [ weeks 6, weeks 10 ] )
    , ( VaccineIPV, [ weeks 14, weeks 36 ] )
    , ( VaccineMR, [ weeks 36, weeks 62 ] )
    ]


{-| The birth doses, then the 6-week doses, so the next is due at 10 weeks.
-}
dosesTo6Weeks : NominalDate -> ( List ( VaccineType, List NominalDate ), List ( VaccineType, List NominalDate ) )
dosesTo6Weeks birthDate =
    let
        sixWeeks =
            Date.add Weeks 6 birthDate
    in
    ( [ ( VaccineBCG, [ birthDate ] ), ( VaccineOPV, [ birthDate ] ) ]
    , [ ( VaccineOPV, [ sixWeeks ] ), ( VaccineDTP, [ sixWeeks ] ), ( VaccinePCV13, [ sixWeeks ] ), ( VaccineRotarix, [ sixWeeks ] ) ]
    )


postnatalCare : List PatientData -> List (List String)
postnatalCare =
    (\records -> generatePostnatalCareReportData English SiteRwanda toDate records records) >> rowValues


postnatalCareTest : Test
postnatalCareTest =
    describe "generatePostnatalCareReportData"
        [ test "a first visit on the day of birth or the next counts as within 24 hours" <|
            \_ ->
                [ childWithSpvs 1 (bornDaysBeforeTo 10) [ spv (bornDaysBeforeTo 10) [] ]
                , childWithSpvs 2 (bornDaysBeforeTo 10) [ spv (bornDaysBeforeTo 5) [], spv (bornDaysBeforeTo 9) [] ]
                , childWithSpvs 3 (bornDaysBeforeTo 10) [ spv (bornDaysBeforeTo 8) [] ]
                ]
                    |> postnatalCare
                    |> List.head
                    |> Expect.equal (Just [ "2" ])
        , test "children up to date, by age at TO" <|
            \_ ->
                -- 6 and 7 weeks, 11 and 15 weeks, then 10, 19 and 24 months.
                (List.map bornDaysBeforeTo [ 48, 49, 77, 105 ]
                    ++ [ Date.fromCalendarDate 2025 May 31, Date.fromCalendarDate 2024 Aug 31, Date.fromCalendarDate 2024 Mar 31 ]
                )
                    |> List.indexedMap (\index birthDate -> childWithSpvs index birthDate [ spv toDate (fullCourse birthDate) ])
                    |> postnatalCare
                    |> Expect.equal [ [ "0" ], [ "1" ], [ "1" ], [ "1" ], [ "1" ], [ "1" ] ]
        , test "a dose due on TO is not up to date, one due the day after is" <|
            \_ ->
                [ 70, 69 ]
                    |> List.map
                        (\days ->
                            let
                                birthDate =
                                    bornDaysBeforeTo days

                                ( atBirth, atSixWeeks ) =
                                    dosesTo6Weeks birthDate
                            in
                            childWithSpvs days birthDate [ spv toDate (atBirth ++ atSixWeeks) ]
                        )
                    |> postnatalCare
                    |> List.drop 1
                    |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
        , test "doses are gathered from every visit" <|
            \_ ->
                let
                    birthDate =
                        bornDaysBeforeTo 69

                    ( atBirth, atSixWeeks ) =
                        dosesTo6Weeks birthDate
                in
                [ childWithSpvs 1 birthDate [ spv birthDate atBirth, spv (Date.add Weeks 6 birthDate) atSixWeeks ] ]
                    |> postnatalCare
                    |> List.drop 1
                    |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
        ]


{-| The middle of the month of FROM and TO, a later FROM still.
-}
midMonth : NominalDate
midMonth =
    Date.fromCalendarDate 2026 Mar 16


{-| The postnatal care rows as the report page builds them: every record of
the scope, and the records filtered to the FROM-TO range, on that day.
-}
postnatalCareOn : NominalDate -> Site -> NominalDate -> List PatientData -> List (List String)
postnatalCareOn currentDate site from records =
    generatePostnatalCareReportData English site toDate records (filterRecordsByDateRange currentDate from toDate records)
        |> rowValues


{-| Rows 2-6 (up to date with immunization, by age at TO) for Rwanda, from
the given FROM to TO, on the report date (after TO, so visits after TO
exist in the data).
-}
upToDateRowsFrom : NominalDate -> List PatientData -> List (List String)
upToDateRowsFrom from =
    postnatalCareOn reportDate SiteRwanda from >> List.drop 1


{-| The doses of the course given up to and including the date.
-}
courseUntil : NominalDate -> List ( VaccineType, List NominalDate ) -> List ( VaccineType, List NominalDate )
courseUntil untilDate =
    List.map (Tuple.mapSecond (List.filter (\date -> Date.compare date untilDate /= GT)))
        >> List.filter (Tuple.second >> List.isEmpty >> not)


{-| Each day the course gives a dose, up to and including the date given,
with the doses of that day, in date order.
-}
doseDays : List ( VaccineType, List NominalDate ) -> NominalDate -> List ( NominalDate, List ( VaccineType, List NominalDate ) )
doseDays course untilDate =
    List.concatMap Tuple.second (courseUntil untilDate course)
        |> List.Extra.uniqueBy Date.toRataDie
        |> List.sortWith Date.compare
        |> List.map
            (\date ->
                ( date
                , List.filterMap
                    (\( vaccine, dates ) ->
                        if List.member date dates then
                            Just ( vaccine, [ date ] )

                        else
                            Nothing
                    )
                    course
                )
            )


{-| One well-child visit on each dose day, recording the doses of its day.
-}
wellChildVisitsOn : List ( NominalDate, List ( VaccineType, List NominalDate ) ) -> List WellChildEncounterData
wellChildVisitsOn =
    List.map (\( date, doses ) -> spv date doses)


{-| One well-child visit on each day the course gives a dose, up to and
including the date given, each recording the doses of its own day.
-}
visitsGiving : List ( VaccineType, List NominalDate ) -> NominalDate -> List WellChildEncounterData
visitsGiving course =
    doseDays course >> wellChildVisitsOn


{-| The course with the dose of the vaccine on that date left out.
-}
withoutDose : VaccineType -> NominalDate -> List ( VaccineType, List NominalDate ) -> List ( VaccineType, List NominalDate )
withoutDose vaccine date =
    List.map
        (\( type_, dates ) ->
            if type_ == vaccine then
                ( type_, List.filter ((/=) date) dates )

            else
                ( type_, dates )
        )


{-| A child given every dose of `fullCourse` on time up to TO, at a visit on
each dose day, plus the extra visits listed.
-}
onTimeChild : PersonId -> NominalDate -> List WellChildEncounterData -> PatientData
onTimeChild id birthDate extraVisits =
    childWithSpvs id birthDate (visitsGiving (fullCourse birthDate) toDate ++ extraVisits)


{-| The child of the issue: born 21 January 2026, birth doses at the birth
visit, 6-week doses on 4 March 2026. At TO (31 March) they are 9 weeks and
6 days old, and their next doses are due at 10 weeks, on 1 April, so they
are up to date in the 7-11 weeks row.
-}
issueChildBirthDate : NominalDate
issueChildBirthDate =
    Date.fromCalendarDate 2026 Jan 21


{-| A child 30 weeks old at TO. Every dose up to the 14-week ones was given
by 9 December 2025, before FROM, and the next (IPV 2 and MR 1) is due at 36
weeks, after TO. Up to date, in the 15 weeks - 10 months row.
-}
thirtyWeeksBirthDate : NominalDate
thirtyWeeksBirthDate =
    bornDaysBeforeTo 210


{-| A visit inside every range used here (FROM up to the middle of the
month) that gave no vaccine: its immunisation data is Nothing.
-}
visitInRange : WellChildEncounterData
visitInRange =
    spv (Date.fromCalendarDate 2026 Mar 20) []


postnatalCareLaterEntryTest : Test
postnatalCareLaterEntryTest =
    describe "generatePostnatalCareReportData with doses entered after TO"
        [ test "doses given by TO but entered at a visit after TO count" <|
            \_ ->
                [ childWithSpvs 1
                    thirtyWeeksBirthDate
                    [ spv (Date.fromCalendarDate 2026 Apr 5) (courseUntil toDate (fullCourse thirtyWeeksBirthDate))
                    , visitInRange
                    ]
                ]
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal [ [ "0" ], [ "0" ], [ "1" ], [ "0" ], [ "0" ] ]
        ]


postnatalCareRangeTest : Test
postnatalCareRangeTest =
    describe "generatePostnatalCareReportData with FROM after the earlier doses"
        [ describe "a child with a well-child visit inside the range is counted as up to date when every dose due by TO was given, including doses given before FROM"
            [ test "the child of the issue, birth doses before FROM and 6-week doses inside the range" <|
                \_ ->
                    [ onTimeChild 1 issueChildBirthDate [] ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
            , test "every dose given before FROM, and the visit inside the range gave no vaccine" <|
                \_ ->
                    [ onTimeChild 1 thirtyWeeksBirthDate [ visitInRange ] ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal [ [ "0" ], [ "0" ], [ "1" ], [ "0" ], [ "0" ] ]
            , test "a visit on FROM and a visit on TO are both inside the range" <|
                \_ ->
                    [ onTimeChild 1 thirtyWeeksBirthDate [ spv fromDate [] ]
                    , onTimeChild 2 thirtyWeeksBirthDate [ spv toDate [] ]
                    ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal [ [ "0" ], [ "0" ], [ "2" ], [ "0" ], [ "0" ] ]
            , test "a dose due on TO and given on TO counts, with the birth doses before FROM" <|
                \_ ->
                    -- Born 70 days before TO: the 10-week doses fall due on TO
                    -- and are given that day, so the next is due at 14 weeks.
                    [ onTimeChild 1 (bornDaysBeforeTo 70) [] ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
            , test "doses dated before FROM but recorded at a visit inside the range count" <|
                \_ ->
                    -- The history of earlier doses is entered at the visit on
                    -- 20 March, the only well-child visit the child has.
                    [ childWithSpvs 1 issueChildBirthDate [ spv (Date.fromCalendarDate 2026 Mar 20) (courseUntil toDate (fullCourse issueChildBirthDate)) ] ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
            , test "the birth visit and the visit inside the range belong to different participations" <|
                \_ ->
                    let
                        child =
                            emptyPatient 1 issueChildBirthDate
                    in
                    [ { child | wellChildData = Just (List.map List.singleton (visitsGiving (fullCourse issueChildBirthDate) toDate)) } ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
            , test "Burundi: the child of the issue is counted too" <|
                \_ ->
                    [ onTimeChild 1 issueChildBirthDate [] ]
                        |> postnatalCareOn reportDate SiteBurundi fromDate
                        |> List.drop 1
                        |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
            ]
        , test "for that child, rows 2-6 give the same result whether FROM is the launch date or a later date such as the start of the month" <|
            \_ ->
                let
                    records =
                        [ -- Up to date, 7-11 weeks.
                          onTimeChild 1 issueChildBirthDate [ visitInRange ]

                        -- Up to date, 15 weeks - 10 months.
                        , onTimeChild 2 thirtyWeeksBirthDate [ visitInRange ]

                        -- Up to date, 10-19 months: 36-week doses given in
                        -- November 2025, MR 2 due six months later.
                        , onTimeChild 3 (bornDaysBeforeTo 380) [ visitInRange ]

                        -- Behind, 7-11 weeks: only the birth doses, the
                        -- 6-week ones were due on 4 March.
                        , childWithSpvs 4 issueChildBirthDate (visitsGiving (fullCourse issueChildBirthDate) issueChildBirthDate ++ [ visitInRange ])
                        ]

                    expected =
                        [ [ "1" ], [ "0" ], [ "1" ], [ "1" ], [ "0" ] ]
                in
                [ upToDateRowsFrom launchDate records
                , upToDateRowsFrom fromDate records
                , upToDateRowsFrom midMonth records

                -- The default range, launch date to today, where today is TO.
                , postnatalCareOn toDate SiteRwanda launchDate records |> List.drop 1
                ]
                    |> Expect.equal (List.repeat 4 expected)
        , test "a child missing a dose that was due by TO is not counted as up to date, whatever FROM is" <|
            \_ ->
                let
                    sixWeeks =
                        Date.add Weeks 6 issueChildBirthDate

                    records =
                        [ -- The 6-week doses, due on 4 March inside the range,
                          -- were never given.
                          childWithSpvs 1 issueChildBirthDate (visitsGiving (fullCourse issueChildBirthDate) issueChildBirthDate ++ [ visitInRange ])

                        -- BCG, due at birth before FROM, was never given.
                        , childWithSpvs 2 issueChildBirthDate (visitsGiving (withoutDose VaccineBCG issueChildBirthDate (fullCourse issueChildBirthDate)) toDate ++ [ visitInRange ])

                        -- Rotarix 1, due at 6 weeks, was never given; the rest
                        -- of the 6-week doses were.
                        , childWithSpvs 3 issueChildBirthDate (visitsGiving (withoutDose VaccineRotarix sixWeeks (fullCourse issueChildBirthDate)) toDate ++ [ visitInRange ])

                        -- Rotarix 2, due at 10 weeks in November 2025, before
                        -- FROM, was never given.
                        , childWithSpvs 4 thirtyWeeksBirthDate (visitsGiving (withoutDose VaccineRotarix (Date.add Weeks 10 thirtyWeeksBirthDate) (fullCourse thirtyWeeksBirthDate)) toDate ++ [ visitInRange ])
                        ]

                    nobody =
                        List.repeat 5 [ "0" ]
                in
                [ upToDateRowsFrom launchDate records
                , upToDateRowsFrom fromDate records
                , upToDateRowsFrom midMonth records
                ]
                    |> Expect.equal (List.repeat 3 nobody)
        , test "a dose given after TO does not count towards being up to date at TO" <|
            \_ ->
                let
                    -- Born 80 days before TO, on 10 January 2026: birth and
                    -- 6-week doses on time, the 10-week doses were due on 21
                    -- March but given on 5 April, at a visit after TO.
                    birthDate =
                        bornDaysBeforeTo 80

                    tenWeeks =
                        Date.add Weeks 10 birthDate

                    lateDate =
                        Date.fromCalendarDate 2026 Apr 5

                    lateDoses =
                        fullCourse birthDate
                            |> List.filterMap
                                (\( vaccine, dates ) ->
                                    if List.member tenWeeks dates then
                                        Just ( vaccine, [ lateDate ] )

                                    else
                                        Nothing
                                )

                    records =
                        [ childWithSpvs 1 birthDate (visitsGiving (fullCourse birthDate) (Date.add Weeks 6 birthDate) ++ [ spv (Date.fromCalendarDate 2026 Mar 10) [], spv lateDate lateDoses ]) ]
                in
                [ upToDateRowsFrom launchDate records
                , upToDateRowsFrom fromDate records
                ]
                    |> Expect.equal (List.repeat 2 (List.repeat 5 [ "0" ]))
        , describe "a child with no well-child visit inside the range is not counted in rows 2-6"
            [ test "children up to date at TO, none with a visit inside the range" <|
                \_ ->
                    let
                        noData =
                            emptyPatient 3 thirtyWeeksBirthDate

                        noParticipation =
                            emptyPatient 4 thirtyWeeksBirthDate

                        noVisit =
                            emptyPatient 5 thirtyWeeksBirthDate
                    in
                    [ -- Every visit before FROM, the last on 20 February.
                      onTimeChild 1 thirtyWeeksBirthDate [ spv (Date.fromCalendarDate 2026 Feb 20) [] ]

                    -- Visits before FROM and one after TO.
                    , onTimeChild 2 thirtyWeeksBirthDate [ spv (Date.fromCalendarDate 2026 Apr 5) [] ]

                    -- No well-child data at all, as an empty list of
                    -- participations, and as a participation with no visits.
                    , noData
                    , { noParticipation | wellChildData = Just [] }
                    , { noVisit | wellChildData = Just [ [] ] }
                    ]
                        |> upToDateRowsFrom fromDate
                        |> Expect.equal (List.repeat 5 [ "0" ])
            , test "a visit between the start of the month and its middle counts from the start of the month, not from its middle" <|
                \_ ->
                    let
                        records =
                            [ onTimeChild 1 thirtyWeeksBirthDate [ spv (Date.fromCalendarDate 2026 Mar 10) [] ] ]
                    in
                    ( upToDateRowsFrom fromDate records, upToDateRowsFrom midMonth records )
                        |> Expect.equal ( [ [ "0" ], [ "0" ], [ "1" ], [ "0" ], [ "0" ] ], List.repeat 5 [ "0" ] )
            ]
        , test "the age row a child falls in is still their age at TO" <|
            \_ ->
                -- Every child is up to date, with doses before FROM, and is
                -- in a different row (or none) at FROM than at TO.
                [ -- 9 weeks 6 days at TO, 5 weeks at FROM.
                  onTimeChild 1 issueChildBirthDate [ visitInRange ]

                -- 11 weeks at TO, 6 weeks 5 days at FROM.
                , onTimeChild 2 (Date.fromCalendarDate 2026 Jan 13) [ visitInRange ]

                -- 15 weeks at TO, 10 weeks 5 days at FROM.
                , onTimeChild 3 (Date.fromCalendarDate 2025 Dec 16) [ visitInRange ]

                -- 10 months 16 days at TO, 9 months 14 days at FROM.
                , onTimeChild 4 (Date.fromCalendarDate 2025 May 15) [ visitInRange ]

                -- 19 months 16 days at TO, 18 months 14 days at FROM.
                , onTimeChild 5 (Date.fromCalendarDate 2024 Aug 15) [ visitInRange ]

                -- 24 months 16 days at TO, in no row; 23 months at FROM.
                , onTimeChild 6 (Date.fromCalendarDate 2024 Mar 15) [ visitInRange ]
                ]
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal (List.repeat 5 [ "1" ])
        , test "row 1 (visit within 24 hours of birth) still counts only visits inside the range" <|
            \_ ->
                let
                    records =
                        [ -- Seen on the day of birth, before FROM, then again
                          -- inside the range.
                          childWithSpvs 1 (Date.fromCalendarDate 2026 Feb 20) [ spv (Date.fromCalendarDate 2026 Feb 20) [], spv (Date.fromCalendarDate 2026 Mar 10) [] ]

                        -- Born and seen the next day, inside the range.
                        , childWithSpvs 2 (Date.fromCalendarDate 2026 Mar 5) [ spv (Date.fromCalendarDate 2026 Mar 6) [] ]

                        -- Born on TO, seen the next day, after TO.
                        , childWithSpvs 3 toDate [ spv (Date.fromCalendarDate 2026 Apr 1) [] ]
                        ]

                    rowOne from =
                        postnatalCareOn reportDate SiteRwanda from records |> List.head
                in
                ( rowOne fromDate, rowOne launchDate )
                    |> Expect.equal ( Just [ "1" ], Just [ "2" ] )
        ]


{-| A Child Scoreboard visit that gave the vaccines on the dates listed. With
no vaccines its immunisation data is Nothing, as for a visit stored as its
date alone.
-}
scoreboardVisit : NominalDate -> List ( VaccineType, List NominalDate ) -> ChildScorecardEncounterData
scoreboardVisit date doses =
    { startDate = date, immunisationData = (spv date doses).immunisationData }


{-| One Child Scoreboard visit on each dose day, recording the doses of its day.
-}
scoreboardVisitsOn : List ( NominalDate, List ( VaccineType, List NominalDate ) ) -> List ChildScorecardEncounterData
scoreboardVisitsOn =
    List.map (\( date, doses ) -> scoreboardVisit date doses)


{-| One Child Scoreboard visit on each day the course gives a dose, up to and
including the date given.
-}
scoreboardVisitsGiving : List ( VaccineType, List NominalDate ) -> NominalDate -> List ChildScorecardEncounterData
scoreboardVisitsGiving course =
    doseDays course >> scoreboardVisitsOn


{-| A child with the well-child visits given, in one participation, and the
Child Scoreboard visits given, in another.
-}
scoreboardChild : PersonId -> NominalDate -> List WellChildEncounterData -> List ChildScorecardEncounterData -> PatientData
scoreboardChild id birthDate wellChildVisits scoreboardVisits =
    let
        patient =
            childWithSpvs id birthDate wellChildVisits
    in
    { patient | childScorecardData = Just [ scoreboardVisits ] }


{-| The 6-week day of the child of the issue: 4 March 2026, inside the range.
-}
issueChildSixWeeks : NominalDate
issueChildSixWeeks =
    Date.add Weeks 6 issueChildBirthDate


postnatalCareChildScoreboardTest : Test
postnatalCareChildScoreboardTest =
    describe "generatePostnatalCareReportData with doses recorded at Child Scoreboard visits"
        [ test "A child whose due doses were all recorded at Child Scoreboard visits counts as up to date in rows 2-6" <|
            \_ ->
                -- One child in each of rows 2-6 (7 weeks, 11 weeks, 15 weeks,
                -- 10 months and 19 months at TO). Every dose was given on
                -- time at a Child Scoreboard visit; the well-child visit
                -- inside the range gave no vaccine.
                (List.map bornDaysBeforeTo [ 49, 77, 105 ]
                    ++ [ Date.fromCalendarDate 2025 May 31, Date.fromCalendarDate 2024 Aug 31 ]
                )
                    |> List.indexedMap
                        (\index birthDate ->
                            scoreboardChild index birthDate [ visitInRange ] (scoreboardVisitsGiving (fullCourse birthDate) toDate)
                        )
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal (List.repeat 5 [ "1" ])
        , test "a child whose doses were all recorded at Child Scoreboard visits counts whatever FROM is, and whichever participation holds each visit" <|
            \_ ->
                let
                    separateParticipations =
                        emptyPatient 2 thirtyWeeksBirthDate

                    records =
                        [ -- The child of the issue: birth doses on 21 January,
                          -- before FROM, 6-week doses on 4 March, both at Child
                          -- Scoreboard visits. Up to date, 7-11 weeks.
                          scoreboardChild 1 issueChildBirthDate [ visitInRange ] (scoreboardVisitsGiving (fullCourse issueChildBirthDate) toDate)

                        -- Every dose before FROM, each Child Scoreboard visit
                        -- in a participation of its own. Up to date, 15 weeks
                        -- - 10 months.
                        , { separateParticipations
                            | wellChildData = Just [ [ visitInRange ] ]
                            , childScorecardData = Just (List.map List.singleton (scoreboardVisitsGiving (fullCourse thirtyWeeksBirthDate) toDate))
                          }

                        -- 36-week doses in November 2025, MR 2 due six months
                        -- later. Up to date, 10-19 months.
                        , scoreboardChild 3 (bornDaysBeforeTo 380) [ visitInRange ] (scoreboardVisitsGiving (fullCourse (bornDaysBeforeTo 380)) toDate)
                        ]

                    expected =
                        [ [ "1" ], [ "0" ], [ "1" ], [ "1" ], [ "0" ] ]
                in
                [ upToDateRowsFrom launchDate records
                , upToDateRowsFrom fromDate records
                , upToDateRowsFrom midMonth records

                -- The default range, launch date to today, where today is TO.
                , postnatalCareOn toDate SiteRwanda launchDate records |> List.drop 1
                ]
                    |> Expect.equal (List.repeat 4 expected)
        , test "A child with some doses recorded at Well Child visits and the rest at Child Scoreboard visits counts as up to date when together they are what is due" <|
            \_ ->
                let
                    ( atBirth, atSixWeeks ) =
                        dosesTo6Weeks issueChildBirthDate

                    -- Every other dose day of a child 30 weeks old at TO
                    -- went to each programme: birth, 10 and 36 weeks... at
                    -- Well Child visits, 6 and 14 weeks at Child Scoreboard.
                    ( evenDays, oddDays ) =
                        doseDays (fullCourse thirtyWeeksBirthDate) toDate
                            |> List.indexedMap Tuple.pair
                            |> List.partition (\( index, _ ) -> modBy 2 index == 0)
                            |> Tuple.mapBoth (List.map Tuple.second) (List.map Tuple.second)
                in
                [ -- The child of the issue: birth doses (BCG, OPV 0) at the
                  -- Well Child birth visit, 6-week doses (OPV 1 among them)
                  -- at a Child Scoreboard visit. OPV is split between the
                  -- two programmes.
                  scoreboardChild 1 issueChildBirthDate [ spv issueChildBirthDate atBirth, visitInRange ] [ scoreboardVisit issueChildSixWeeks atSixWeeks ]

                -- The other way round: birth doses at a Child Scoreboard
                -- visit, 6-week doses at the Well Child visit inside the range.
                , scoreboardChild 2 issueChildBirthDate [ spv issueChildSixWeeks atSixWeeks ] [ scoreboardVisit issueChildBirthDate atBirth ]

                -- Dose days alternating between the two programmes.
                , scoreboardChild 3 thirtyWeeksBirthDate (wellChildVisitsOn evenDays ++ [ visitInRange ]) (scoreboardVisitsOn oddDays)
                ]
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal [ [ "2" ], [ "0" ], [ "1" ], [ "0" ], [ "0" ] ]
        , test "Burundi: doses recorded at Child Scoreboard visits count too" <|
            \_ ->
                let
                    ( atBirth, atSixWeeks ) =
                        dosesTo6Weeks issueChildBirthDate
                in
                [ scoreboardChild 1 issueChildBirthDate [ visitInRange ] (scoreboardVisitsGiving (fullCourse issueChildBirthDate) toDate)
                , scoreboardChild 2 issueChildBirthDate [ spv issueChildBirthDate atBirth, visitInRange ] [ scoreboardVisit issueChildSixWeeks atSixWeeks ]
                ]
                    |> postnatalCareOn reportDate SiteBurundi fromDate
                    |> List.drop 1
                    |> Expect.equal [ [ "2" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
        , test "A child still behind once both programmes are counted stays not up to date" <|
            \_ ->
                let
                    ( atBirth, atSixWeeks ) =
                        dosesTo6Weeks issueChildBirthDate

                    birthDosesOfThirtyWeeks =
                        courseUntil thirtyWeeksBirthDate (fullCourse thirtyWeeksBirthDate)

                    records =
                        [ -- Birth doses at a Child Scoreboard visit; the 6-week
                          -- doses, due on 4 March, were never given.
                          scoreboardChild 1 issueChildBirthDate [ visitInRange ] [ scoreboardVisit issueChildBirthDate atBirth ]

                        -- Birth doses at Well Child, the 6-week doses but
                        -- Rotarix 1 at Child Scoreboard.
                        , scoreboardChild 2
                            issueChildBirthDate
                            [ spv issueChildBirthDate atBirth, visitInRange ]
                            [ scoreboardVisit issueChildSixWeeks (List.filter (Tuple.first >> (/=) VaccineRotarix) atSixWeeks) ]

                        -- Every dose but Rotarix 2 (due at 10 weeks, before
                        -- FROM) at Child Scoreboard; the birth doses recorded
                        -- again at Well Child do not fill the gap.
                        , scoreboardChild 3
                            thirtyWeeksBirthDate
                            [ spv thirtyWeeksBirthDate birthDosesOfThirtyWeeks, visitInRange ]
                            (scoreboardVisitsGiving (withoutDose VaccineRotarix (Date.add Weeks 10 thirtyWeeksBirthDate) (fullCourse thirtyWeeksBirthDate)) toDate)

                        -- Birth doses at Well Child, and a Child Scoreboard
                        -- visit on the 6-week day that recorded no dose.
                        , scoreboardChild 4 issueChildBirthDate [ spv issueChildBirthDate atBirth, visitInRange ] [ scoreboardVisit issueChildSixWeeks [] ]
                        ]
                in
                [ upToDateRowsFrom launchDate records
                , upToDateRowsFrom fromDate records
                , upToDateRowsFrom midMonth records
                ]
                    |> Expect.equal (List.repeat 3 (List.repeat 5 [ "0" ]))
        , test "A Child Scoreboard dose given after the report's TO date does not count, as for Well Child doses" <|
            \_ ->
                let
                    -- Born 80 days before TO, on 10 January 2026, so 11 weeks
                    -- 3 days old at TO. Birth and 6-week doses on time; the
                    -- 10-week doses are due on 21 March and the next at 14
                    -- weeks, on 18 April, after TO.
                    birthDate =
                        bornDaysBeforeTo 80

                    tenWeeks =
                        Date.add Weeks 10 birthDate

                    lateDate =
                        Date.fromCalendarDate 2026 Apr 5

                    tenWeekDosesOn date =
                        fullCourse birthDate
                            |> List.filterMap
                                (\( vaccine, dates ) ->
                                    if List.member tenWeeks dates then
                                        Just ( vaccine, [ date ] )

                                    else
                                        Nothing
                                )

                    toSixWeeks =
                        scoreboardVisitsGiving (fullCourse birthDate) (Date.add Weeks 6 birthDate)

                    records =
                        [ -- The 10-week doses given late, on 5 April, at a
                          -- Child Scoreboard visit after TO: behind at TO.
                          scoreboardChild 1 birthDate [ spv (Date.fromCalendarDate 2026 Mar 10) [] ] (toSixWeeks ++ [ scoreboardVisit lateDate (tenWeekDosesOn lateDate) ])

                        -- The same child given the 10-week doses on time, at
                        -- a Child Scoreboard visit on 21 March: up to date.
                        , scoreboardChild 2 birthDate [ spv (Date.fromCalendarDate 2026 Mar 10) [] ] (toSixWeeks ++ [ scoreboardVisit tenWeeks (tenWeekDosesOn tenWeeks) ])
                        ]
                in
                [ upToDateRowsFrom launchDate records
                , upToDateRowsFrom fromDate records
                ]
                    |> Expect.equal (List.repeat 2 [ [ "0" ], [ "1" ], [ "0" ], [ "0" ], [ "0" ] ])
        , test "a Child Scoreboard dose given on TO counts" <|
            \_ ->
                -- Born 70 days before TO: the 10-week doses fall due on TO
                -- and are given that day at a Child Scoreboard visit.
                [ scoreboardChild 1 (bornDaysBeforeTo 70) [ visitInRange ] (scoreboardVisitsGiving (fullCourse (bornDaysBeforeTo 70)) toDate) ]
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal [ [ "1" ], [ "0" ], [ "0" ], [ "0" ], [ "0" ] ]
        , test "doses given by TO but recorded at a Child Scoreboard visit after TO count, as for Well Child doses" <|
            \_ ->
                -- The whole history up to TO is entered at one Child
                -- Scoreboard visit on 5 April.
                [ scoreboardChild 1
                    thirtyWeeksBirthDate
                    [ visitInRange ]
                    [ scoreboardVisit (Date.fromCalendarDate 2026 Apr 5) (courseUntil toDate (fullCourse thirtyWeeksBirthDate)) ]
                ]
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal [ [ "0" ], [ "0" ], [ "1" ], [ "0" ], [ "0" ] ]
        , test "Which children appear in rows 2-6 does not change: a child needs a Well Child visit in the range, as today" <|
            \_ ->
                let
                    -- Every dose of the course on time at Child Scoreboard
                    -- visits, and a Child Scoreboard visit inside the range.
                    scoreboardVisits =
                        scoreboardVisitsGiving (fullCourse thirtyWeeksBirthDate) toDate ++ [ scoreboardVisit (Date.fromCalendarDate 2026 Mar 20) [] ]

                    withWellChildData id wellChildData =
                        let
                            patient =
                                emptyPatient id thirtyWeeksBirthDate
                        in
                        { patient | wellChildData = wellChildData, childScorecardData = Just [ scoreboardVisits ] }
                in
                [ -- No well-child data at all, as Nothing, as an empty list
                  -- of participations, and as a participation with no visits.
                  withWellChildData 1 Nothing
                , withWellChildData 2 (Just [])
                , withWellChildData 3 (Just [ [] ])

                -- A well-child visit before FROM only, and one after TO only.
                , withWellChildData 4 (Just [ [ spv (Date.fromCalendarDate 2026 Feb 20) [] ] ])
                , withWellChildData 5 (Just [ [ spv (Date.fromCalendarDate 2026 Apr 5) [] ] ])
                ]
                    |> upToDateRowsFrom fromDate
                    |> Expect.equal (List.repeat 5 [ "0" ])
        , test "Row 1 (visit within 24 hours of birth) does not change" <|
            \_ ->
                let
                    birthDate =
                        dayOf2026 Mar 5

                    seenOnBirthDayAtScoreboard id wellChildVisits =
                        scoreboardChild id birthDate wellChildVisits [ scoreboardVisit birthDate [ ( VaccineBCG, [ birthDate ] ) ] ]

                    noWellChild =
                        emptyPatient 3 birthDate
                in
                [ -- Seen at Child Scoreboard on the day of birth, first
                  -- Well Child visit five days later: not counted.
                  seenOnBirthDayAtScoreboard 1 [ spv (dayOf2026 Mar 10) [] ]

                -- Seen at Child Scoreboard on the day of birth, first Well
                -- Child visit the next day: counted, by that visit.
                , seenOnBirthDayAtScoreboard 2 [ spv (dayOf2026 Mar 6) [] ]

                -- Seen at Child Scoreboard on the day of birth only.
                , { noWellChild | childScorecardData = Just [ [ scoreboardVisit birthDate [] ] ] }
                ]
                    |> newbornsRowIn SiteRwanda [ march, ( launchDate, dayOf2026 Mar 31 ) ]
                    |> Expect.equal [ "1", "1" ]
        ]


{-| A FROM date before every patient was created.
-}
allTime : NominalDate
allTime =
    Date.fromCalendarDate 1900 Jan 1


registeredRows : NominalDate -> List PatientData -> Maybe (List (List String))
registeredRows limitDate records =
    generateDemographicsReportPatientsData English allTime limitDate records
        |> .tables
        |> List.head
        |> Maybe.map (.rows >> List.map (List.drop 1))


demographicsPatientsTest : Test
demographicsPatientsTest =
    describe "generateDemographicsReportPatientsData"
        [ test "age bands at TO, by gender" <|
            \_ ->
                let
                    girl =
                        emptyPatient 3 (Date.fromCalendarDate 2026 Mar 10)
                in
                [ emptyPatient 1 (Date.fromCalendarDate 2026 Mar 2)
                , emptyPatient 2 (Date.fromCalendarDate 2026 Feb 28)
                , { girl | gender = Female }
                , emptyPatient 4 (Date.fromCalendarDate 2021 Mar 31)
                , emptyPatient 5 (Date.fromCalendarDate 1976 Mar 31)
                ]
                    |> registeredRows toDate
                    |> Expect.equal (Just [ [ "1", "1" ], [ "1", "0" ], [ "0", "0" ], [ "1", "0" ], [ "0", "0" ], [ "0", "0" ], [ "1", "0" ] ])
        , test "a child born on 29 February is under two on 28 February" <|
            \_ ->
                [ emptyPatient 1 (Date.fromCalendarDate 2024 Feb 29) ]
                    |> registeredRows (Date.fromCalendarDate 2026 Feb 28)
                    |> Maybe.map (List.take 3)
                    |> Expect.equal (Just [ [ "0", "0" ], [ "1", "0" ], [ "0", "0" ] ])
        , test "a child born on 29 February is two on 1 March" <|
            \_ ->
                [ emptyPatient 1 (Date.fromCalendarDate 2024 Feb 29) ]
                    |> registeredRows (Date.fromCalendarDate 2026 Mar 1)
                    |> Maybe.map (List.take 3)
                    |> Expect.equal (Just [ [ "0", "0" ], [ "0", "0" ], [ "1", "0" ] ])
        , test "only patients created from FROM on are registered" <|
            \_ ->
                let
                    before =
                        emptyPatient 1 (Date.fromCalendarDate 2020 Jan 1)

                    onFrom =
                        emptyPatient 2 (Date.fromCalendarDate 2020 Jan 1)
                in
                [ { before | created = Date.fromCalendarDate 2026 Feb 28 }, { onFrom | created = fromDate } ]
                    |> generateDemographicsReportPatientsData English fromDate toDate
                    |> .tables
                    |> List.map .totals
                    |> Expect.equal [ ( "Total", "1" ), ( "Total", "0" ) ]
        , test "a patient with visits in two programs is impacted" <|
            \_ ->
                let
                    patient =
                        mother 1 [ pregnancy [ prenatalVisit NurseEncounter [] ] ]

                    illness =
                        { startDate = Date.fromCalendarDate 2026 Mar 12, encounterType = AcuteIllnessEncounterNurse, diagnosis = Nothing }
                in
                [ { patient | acuteIllnessData = Just [ [ illness ] ] }, mother 2 [ pregnancy [ prenatalVisit NurseEncounter [] ] ] ]
                    |> generateDemographicsReportPatientsData English allTime toDate
                    |> .tables
                    |> List.map .totals
                    |> Expect.equal [ ( "Total", "2" ), ( "Total", "1" ) ]
        ]


{-| The (all, unique) counts of the encounters table rows, and its totals.
-}
encounterCounts : List SiteFeature -> List PatientData -> ( List ( String, String, String ), ( String, String ) )
encounterCounts features records =
    let
        data =
            generateDemographicsReportEncountersData English (EverySet.fromList features) records
    in
    ( List.filterMap
        (\( cells, _ ) ->
            case cells of
                [ label, total, unique ] ->
                    Just ( label, total, unique )

                _ ->
                    Nothing
        )
        data.rows
    , ( data.totals.total, data.totals.unique )
    )


demographicsEncountersTest : Test
demographicsEncountersTest =
    describe "generateDemographicsReportEncountersData"
        [ test "all counts the visits, unique the patients" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 1990 Jan 1)

                    other =
                        emptyPatient 2 (Date.fromCalendarDate 1990 Jan 1)
                in
                [ { patient | ncdData = Just [ [ fromDate, toDate ] ] }, { other | ncdData = Just [ [ toDate ] ] } ]
                    |> encounterCounts []
                    |> Tuple.mapFirst (List.filter (\( label, _, _ ) -> label == translate English Translate.NCD))
                    |> Expect.equal ( [ ( translate English Translate.NCD, "3", "2" ) ], ( "3", "2" ) )
        , test "postpartum visits count with their health center or CHW row" <|
            \_ ->
                [ mother 1 [ pregnancy [ prenatalVisit NursePostpartumEncounter [] ] ]
                , mother 2 [ pregnancy [ prenatalVisit ChwPostpartumEncounter [], prenatalVisit ChwFirstEncounter [] ] ]
                ]
                    |> encounterCounts []
                    |> Tuple.first
                    |> List.take 3
                    |> List.map (\( _, total, unique ) -> ( total, unique ))
                    |> Expect.equal [ ( "3", "2" ), ( "1", "1" ), ( "2", "1" ) ]
        , test "family-nutrition visits have a row only where the feature is on" <|
            \_ ->
                let
                    patient =
                        mother 1 []

                    visit =
                        { startDate = fromDate, ahezaAmount = Nothing }

                    records =
                        [ { patient | familyNutritionData = Just [ [ visit, visit ] ] } ]

                    familyNutritionRow =
                        Tuple.mapFirst (List.filter (\( label, _, _ ) -> label == translate English Translate.FamilyNutrition))
                in
                Expect.equal
                    ( ( [ ( translate English Translate.FamilyNutrition, "2", "1" ) ], ( "2", "1" ) ), ( [], ( "0", "0" ) ) )
                    ( familyNutritionRow (encounterCounts [ FeatureFamilyNutrition ] records)
                    , familyNutritionRow (encounterCounts [] records)
                    )
        ]


{-| The visits of one illness, all on 2026-03-10.
-}
illnessVisits : List AcuteIllnessEncounterType -> List AcuteIllnessEncounterData
illnessVisits =
    List.map (\encounterType -> { startDate = Date.fromCalendarDate 2026 Mar 10, encounterType = encounterType, diagnosis = Nothing })


patientWithIllnesses : PersonId -> List (List AcuteIllnessEncounterType) -> PatientData
patientWithIllnesses id illnesses =
    let
        patient =
            emptyPatient id (Date.fromCalendarDate 1990 Jan 1)
    in
    { patient | acuteIllnessData = Just (List.map illnessVisits illnesses) }


{-| A woman with one list of antenatal visits per pregnancy.
-}
patientWithPregnancies : PersonId -> List (List PrenatalEncounterType) -> PatientData
patientWithPregnancies id =
    List.map (List.map (\encounterType -> prenatalVisit encounterType []) >> pregnancy)
        >> mother id


{-| The (all, unique) counts of three rows: total, Health Center and CHW.
-}
type alias ProgrammeCounts =
    { total : ( String, String )
    , healthCenter : ( String, String )
    , chw : ( String, String )
    }


{-| The counts of the programme whose total row has this label. The Health
Center and CHW rows are the two that follow it.
-}
programmeCounts : Translate.TranslationId -> List PatientData -> Maybe ProgrammeCounts
programmeCounts totalLabel records =
    let
        values ( _, total, unique ) =
            ( total, unique )

        fromTotalRow rows =
            case rows of
                total :: healthCenter :: chw :: _ ->
                    Just { total = values total, healthCenter = values healthCenter, chw = values chw }

                _ ->
                    Nothing
    in
    encounterCounts [] records
        |> Tuple.first
        |> List.Extra.dropWhile (\( label, _, _ ) -> label /= translate English totalLabel)
        |> fromTotalRow


ancCounts : List PatientData -> Maybe ProgrammeCounts
ancCounts =
    programmeCounts Translate.ANCTotal


illnessCounts : List PatientData -> Maybe ProgrammeCounts
illnessCounts =
    programmeCounts Translate.AcuteIllnessTotal


{-| A woman seen by a nurse and by a CHW, both for a pregnancy and for an
illness. She has 3 antenatal visits and 2 acute illness visits.
-}
seenByBothInBothProgrammes : PatientData
seenByBothInBothProgrammes =
    let
        patient =
            patientWithPregnancies 1 [ [ NurseEncounter, NurseEncounter, ChwFirstEncounter ] ]
    in
    { patient | acuteIllnessData = Just [ illnessVisits [ AcuteIllnessEncounterCHW, AcuteIllnessEncounterNurse ] ] }


{-| A child with one visit in every programme that is not split into Health
Center and CHW, and in two of the nutrition groups.
-}
childInOtherProgrammes : PatientData
childInOtherProgrammes =
    let
        child =
            emptyPatient 2 (Date.fromCalendarDate 2024 Mar 1)

        day =
            Date.fromCalendarDate 2026 Mar 10
    in
    { child
        | childScorecardData = Just [ [ { startDate = day, immunisationData = Nothing } ] ]
        , familyNutritionData = Just [ [ { startDate = day, ahezaAmount = Nothing } ] ]
        , groupNutritionChwData = Just [ stuntedVisit day ]
        , groupNutritionFbfData = Just [ stuntedVisit day, stuntedVisit (Date.fromCalendarDate 2026 Mar 17) ]
        , hivData = Just [ [ day ] ]
        , homeVisitData = Just [ [ day ] ]
        , ncdData = Just [ [ day ] ]
        , tuberculosisData = Just [ [ day ] ]
        , wellChildData = Just [ [ { startDate = day, nutritionData = Nothing, muacCm = Nothing, hasEdema = False, immunisationData = Nothing } ] ]
    }


{-| The Statistical Queries page of a health center, with the Demographics
report open for March 2026.
-}
demographicsPage : List PatientData -> Query.Single Msg
demographicsPage =
    reportPage ReportDemographics fromDate


{-| The Statistical Queries page of a health center, with this report open
from the given date to 31 March 2026.
-}
reportPage : ReportType -> NominalDate -> List PatientData -> Query.Single Msg
reportPage reportType startDate records =
    let
        reportsData =
            { site = SiteRwanda
            , features = EverySet.empty
            , entityName = "Nyange"
            , entityType = EntityHealthCenter
            , params = { province = Nothing, district = Nothing, sector = Nothing, cell = Nothing, village = Nothing, healthCenter = Nothing }
            , records = records
            , nutritionReportData = Nothing
            , remainingForDownload = Just 0
            , downloadError = Nothing
            }
    in
    view English
        reportDate
        ""
        { emptyModelBackend | reportsData = Just (Ok reportsData) }
        { emptyModel | reportType = Just reportType, startDate = Just startDate, limitDate = Just toDate }
        |> Query.fromHtml


{-| The page's encounters table row at this position shows these cells. The
captions are row 0.
-}
expectPageRow : Int -> List String -> Query.Single Msg -> Expect.Expectation
expectPageRow rowIndex cells page =
    let
        row =
            Query.find [ Selector.classes [ "table", "encounters" ] ] page
                |> Query.children []
                |> Query.index rowIndex
    in
    Expect.all
        (List.indexedMap
            (\index cell -> Query.children [] >> Query.index index >> Query.has [ Selector.exactText cell ])
            cells
        )
        row


demographicsEncountersSeenByBothTest : Test
demographicsEncountersSeenByBothTest =
    describe "generateDemographicsReportEncountersData, patients seen by a nurse and a CHW"
        [ describe "\"Unique\" of \"ANC (total)\" is the number of different patients with an antenatal visit, by a nurse, a CHW or both"
            [ test "one woman seen by a nurse, one by a CHW and one by both are 3 patients" <|
                \_ ->
                    [ patientWithPregnancies 1 [ [ NurseEncounter ] ]
                    , patientWithPregnancies 2 [ [ ChwFirstEncounter ] ]
                    , patientWithPregnancies 3 [ [ NurseEncounter, ChwSecondEncounter ] ]
                    ]
                        |> ancCounts
                        |> Expect.equal (Just { total = ( "4", "3" ), healthCenter = ( "2", "2" ), chw = ( "2", "2" ) })
            , test "a nurse visit in one pregnancy and a CHW visit in another are 1 patient" <|
                \_ ->
                    [ patientWithPregnancies 1 [ [ NurseEncounter ], [ ChwThirdPlusEncounter ] ] ]
                        |> ancCounts
                        |> Expect.equal (Just { total = ( "2", "1" ), healthCenter = ( "1", "1" ), chw = ( "1", "1" ) })
            , test "postpartum visits by a nurse and a CHW are 1 patient" <|
                \_ ->
                    [ patientWithPregnancies 1 [ [ NursePostpartumEncounter, ChwPostpartumEncounter ] ] ]
                        |> ancCounts
                        |> Expect.equal (Just { total = ( "2", "1" ), healthCenter = ( "1", "1" ), chw = ( "1", "1" ) })
            , test "a woman seen only by nurses and another seen only by CHWs are 2 patients" <|
                \_ ->
                    [ patientWithPregnancies 1 [ [ NurseEncounter, NursePostpartumEncounter ] ]
                    , patientWithPregnancies 2 [ [ ChwFirstEncounter, ChwSecondEncounter ] ]
                    ]
                        |> ancCounts
                        |> Expect.equal (Just { total = ( "4", "2" ), healthCenter = ( "2", "1" ), chw = ( "2", "1" ) })
            , test "patients without an antenatal visit are not counted" <|
                \_ ->
                    -- No antenatal data, no pregnancy, a pregnancy with no
                    -- visit, and a patient with only acute illness visits.
                    [ emptyPatient 1 (Date.fromCalendarDate 1990 Jan 1)
                    , patientWithPregnancies 2 []
                    , patientWithPregnancies 3 [ [] ]
                    , patientWithIllnesses 4 [ [ AcuteIllnessEncounterCHW, AcuteIllnessEncounterNurse ] ]
                    ]
                        |> ancCounts
                        |> Expect.equal (Just { total = ( "0", "0" ), healthCenter = ( "0", "0" ), chw = ( "0", "0" ) })
            ]
        , describe "\"Unique\" of \"Acute Illness (total)\" is the number of different patients with an acute illness visit, by a nurse, a CHW or both"
            [ test "one patient seen by a nurse, one by a CHW and one by both are 3 patients" <|
                \_ ->
                    [ patientWithIllnesses 1 [ [ AcuteIllnessEncounterNurse ] ]
                    , patientWithIllnesses 2 [ [ AcuteIllnessEncounterCHW ] ]
                    , patientWithIllnesses 3 [ [ AcuteIllnessEncounterCHW, AcuteIllnessEncounterNurse ] ]
                    ]
                        |> illnessCounts
                        |> Expect.equal (Just { total = ( "4", "3" ), healthCenter = ( "2", "2" ), chw = ( "2", "2" ) })
            , test "a CHW visit in one illness and a nurse visit in another are 1 patient" <|
                \_ ->
                    [ patientWithIllnesses 1 [ [ AcuteIllnessEncounterCHW ], [ AcuteIllnessEncounterNurse ] ] ]
                        |> illnessCounts
                        |> Expect.equal (Just { total = ( "2", "1" ), healthCenter = ( "1", "1" ), chw = ( "1", "1" ) })
            , test "a CHW visit and a nurse's subsequent visit are 1 patient" <|
                \_ ->
                    [ patientWithIllnesses 1 [ [ AcuteIllnessEncounterCHW, AcuteIllnessEncounterNurseSubsequent ] ] ]
                        |> illnessCounts
                        |> Expect.equal (Just { total = ( "2", "1" ), healthCenter = ( "1", "1" ), chw = ( "1", "1" ) })
            , test "a patient seen only by nurses and another seen only by CHWs are 2 patients" <|
                \_ ->
                    [ patientWithIllnesses 1 [ [ AcuteIllnessEncounterNurse, AcuteIllnessEncounterNurseSubsequent ] ]
                    , patientWithIllnesses 2 [ [ AcuteIllnessEncounterCHW ], [ AcuteIllnessEncounterCHW ] ]
                    ]
                        |> illnessCounts
                        |> Expect.equal (Just { total = ( "4", "2" ), healthCenter = ( "2", "1" ), chw = ( "2", "1" ) })
            , test "patients without an acute illness visit are not counted" <|
                \_ ->
                    -- No acute illness data, no illness, an illness with no
                    -- visit, and a woman with only antenatal visits.
                    [ emptyPatient 1 (Date.fromCalendarDate 1990 Jan 1)
                    , patientWithIllnesses 2 []
                    , patientWithIllnesses 3 [ [] ]
                    , patientWithPregnancies 4 [ [ NurseEncounter, ChwFirstEncounter ] ]
                    ]
                        |> illnessCounts
                        |> Expect.equal (Just { total = ( "0", "0" ), healthCenter = ( "0", "0" ), chw = ( "0", "0" ) })
            ]
        , test "a patient seen by both counts 1 in Health Center, 1 in CHW, and 1 in the total" <|
            \_ ->
                let
                    uniqueCounts =
                        Maybe.map (\counts -> List.map Tuple.second [ counts.healthCenter, counts.chw, counts.total ])
                in
                ( uniqueCounts (ancCounts [ seenByBothInBothProgrammes ])
                , uniqueCounts (illnessCounts [ seenByBothInBothProgrammes ])
                )
                    |> Expect.equal ( Just [ "1", "1", "1" ], Just [ "1", "1", "1" ] )
        , test "the \"All\" figures count every visit of a patient seen by both" <|
            \_ ->
                let
                    ( rows, totals ) =
                        encounterCounts [] [ seenByBothInBothProgrammes ]
                in
                ( List.take 6 rows |> List.map (\( _, total, _ ) -> total), Tuple.first totals )
                    |> Expect.equal ( [ "3", "2", "1", "2", "1", "1" ], "5" )
        , describe "\"Unique\" of the grand total adds the corrected \"ANC (total)\" and \"Acute Illness (total)\""
            [ test "a patient seen by both in both programmes adds 1 for each programme" <|
                \_ ->
                    encounterCounts [] [ seenByBothInBothProgrammes ]
                        |> Tuple.second
                        |> Expect.equal ( "5", "2" )
            , test "it equals the sum of the programme rows" <|
                \_ ->
                    -- The programme rows are those not indented under another.
                    -- The woman adds 2. The child adds 7 for the other
                    -- programmes, and 2 for the two nutrition groups.
                    let
                        data =
                            generateDemographicsReportEncountersData English
                                (EverySet.fromList [ FeatureFamilyNutrition ])
                                [ seenByBothInBothProgrammes, childInOtherProgrammes ]

                        programmeRowsSum =
                            List.filter (Tuple.second >> not) data.rows
                                |> List.filterMap (Tuple.first >> List.drop 2 >> List.head >> Maybe.andThen String.toInt)
                                |> List.sum
                    in
                    ( data.totals.unique, programmeRowsSum )
                        |> Expect.equal ( "11", 11 )
            ]
        , test "\"Nutrition (total)\" still adds the groups, so a child in two groups counts 2" <|
            \_ ->
                encounterCounts [] [ childInOtherProgrammes ]
                    |> Tuple.first
                    |> List.filter (\( label, _, _ ) -> label == translate English Translate.NutritionTotal)
                    |> Expect.equal [ ( translate English Translate.NutritionTotal, "3", "2" ) ]
        , describe "the CSV shows the same figures as the page"
            [ test "the page shows a patient seen by both once in each total" <|
                \_ ->
                    demographicsPage [ seenByBothInBothProgrammes ]
                        |> Expect.all
                            [ expectPageRow 1 [ translate English Translate.ANCTotal, "3", "1" ]
                            , expectPageRow 4 [ translate English Translate.AcuteIllnessTotal, "2", "1" ]
                            , Query.find [ Selector.class "encounters-totals" ]
                                >> Query.children []
                                >> Query.index 2
                                >> Query.has [ Selector.exactText "2" ]
                            ]
            , test "the downloaded CSV shows a patient seen by both once in each total" <|
                \_ ->
                    let
                        encounterLines msg =
                            case msg of
                                DownloadCSV _ content ->
                                    -- The encounters table is the last one of the file.
                                    String.lines content
                                        |> List.Extra.dropWhile ((/=) (csvRow [ translate English Translate.Encounters ++ ":" ]))
                                        |> List.filter (not << String.isEmpty)

                                _ ->
                                    []

                        rowsAndTotal lines =
                            ( List.drop 2 lines |> List.take 6, List.Extra.last lines )
                    in
                    demographicsPage [ seenByBothInBothProgrammes ]
                        |> Query.find [ Selector.class "download-csv" ]
                        |> Event.simulate Event.click
                        |> Event.toResult
                        |> Result.map (encounterLines >> rowsAndTotal)
                        |> Expect.equal
                            (Ok
                                ( [ csvRow [ translate English Translate.ANCTotal, "3", "1" ]
                                  , csvRow [ translate English Translate.HealthCenter, "2", "1" ]
                                  , csvRow [ translate English Translate.CHW, "1", "1" ]
                                  , csvRow [ translate English Translate.AcuteIllnessTotal, "2", "1" ]
                                  , csvRow [ translate English Translate.HealthCenter, "1", "1" ]
                                  , csvRow [ translate English Translate.CHW, "1", "1" ]
                                  ]
                                , Just (csvRow [ translate English Translate.Total, "5", "2" ])
                                )
                            )
            ]
        ]


acuteIllnessVisit : Int -> Maybe AcuteIllnessDiagnosis -> AcuteIllnessEncounterData
acuteIllnessVisit day diagnosis =
    { startDate = Date.fromCalendarDate 2026 Mar day, encounterType = AcuteIllnessEncounterNurse, diagnosis = diagnosis }


{-| The Uncomplicated Malaria, total and no diagnosis counts.
-}
acuteIllnessCounts : List (List AcuteIllnessEncounterData) -> List String
acuteIllnessCounts illnesses =
    let
        patient =
            emptyPatient 1 (Date.fromCalendarDate 1990 Jan 1)

        rows =
            generateAcuteIllnessReportData English fromDate [ { patient | acuteIllnessData = Just illnesses } ]
                |> .rows
    in
    List.filterMap
        (\label ->
            List.filter (List.head >> (==) (Just label)) rows
                |> List.head
                |> Maybe.andThen (List.drop 1 >> List.head)
        )
        [ translate English (Translate.AcuteIllnessDiagnosis DiagnosisMalariaUncomplicated)
        , translate English Translate.Total
        , translate English Translate.NoDiagnosis
        ]


acuteIllnessTest : Test
acuteIllnessTest =
    describe "generateAcuteIllnessReportData"
        [ test "each visit with a diagnosis counts in its row and the total" <|
            \_ ->
                acuteIllnessCounts
                    [ [ acuteIllnessVisit 5 (Just DiagnosisMalariaUncomplicated) ]
                    , [ acuteIllnessVisit 6 (Just DiagnosisMalariaUncomplicated), acuteIllnessVisit 9 (Just DiagnosisMalariaUncomplicated) ]
                    ]
                    |> Expect.equal [ "3", "3", "0" ]

        -- What the "no diagnosis" row should count is undecided. These pin
        -- what it counts today: an illness whose latest visit has no diagnosis.
        , test "no diagnosis: an illness whose latest visit has none counts, even when an earlier one had one" <|
            \_ ->
                acuteIllnessCounts
                    [ [ acuteIllnessVisit 5 (Just DiagnosisMalariaUncomplicated), acuteIllnessVisit 9 Nothing ]
                    , [ acuteIllnessVisit 6 Nothing ]
                    ]
                    |> Expect.equal [ "1", "1", "2" ]
        , test "no diagnosis: an illness whose latest visit is before FROM does not count" <|
            \_ ->
                acuteIllnessCounts [ [ { startDate = Date.fromCalendarDate 2026 Feb 20, encounterType = AcuteIllnessEncounterCHW, diagnosis = Nothing } ] ]
                    |> Expect.equal [ "0", "0", "0" ]
        ]


csvRowTest : Test
csvRowTest =
    describe "csvRow"
        [ test "a plain cell is written as it is, a cell with a comma, quote or line break is quoted" <|
            \_ ->
                csvRow [ "plain", "a, b", "say \"hi\"", "line\nbreak", "carriage\u{000D}return", "" ]
                    |> Expect.equal "plain,\"a, b\",\"say \"\"hi\"\"\",\"line\nbreak\",\"carriage\u{000D}return\","
        , test "an empty row is an empty line" <|
            \_ -> Expect.equal "" (csvRow [])
        , test "the ANC Contacts labels that hold commas stay in one column" <|
            \_ ->
                [ IndicatorHistoryOfAdversePregnancyOutcomes, IndicatorHistoryOfAdversePregnancyOutcomesReceivedAzithromycin ]
                    |> List.map (\indicator -> csvRow [ translate English (Translate.PrenatalIndicatorLabel indicator), "3" ])
                    |> Expect.equal
                        [ "\"Pregnant women with a history of preterm births, spontaneous abortion, stillbirth, or intrauterine fetal deaths\",3"
                        , "\"Pregnant women with a history of adverse pregnancy outcomes, who received Azithromycin\",3"
                        ]
        ]


{-| A pregnancy whose LMP is this many days before TO, with visits on
the given days after the LMP.
-}
pregnancyFromLmp : Int -> List ( Int, PrenatalEncounterType ) -> PrenatalParticipantData
pregnancyFromLmp lmpDaysBeforeTo visits =
    let
        lmpDate =
            Date.add Days -lmpDaysBeforeTo toDate

        dated =
            pregnancy
                (List.map
                    (\( day, encounterType ) ->
                        let
                            visit =
                                prenatalVisit encounterType []
                        in
                        { visit | startDate = Date.add Days day lmpDate }
                    )
                    visits
                )
    in
    { dated | eddDate = Just (Date.add Days 280 lmpDate) }


{-| A pregnancy whose EDD is this many days before TO, with this many
nurse visits.
-}
pregnancyFromEdd : Int -> Int -> PrenatalParticipantData
pregnancyFromEdd eddDaysBeforeTo visits =
    pregnancyFromLmp (280 + eddDaysBeforeTo) (List.map (\index -> ( 30 * index, NurseEncounter )) (List.range 1 visits))


{-| The "All" column of the active and completed pregnancies tables, by
row: 1 to 4 visits, 5 or more, then the total.
-}
ancActiveAndCompleted : List PrenatalParticipantData -> List (List String)
ancActiveAndCompleted pregnancies =
    generatePrenatalReportData English toDate [ mother 1 pregnancies ]
        |> List.drop 1
        |> List.take 2
        |> List.map (.rows >> List.take 6 >> List.filterMap (List.drop 3 >> List.head))


ancReportTest : Test
ancReportTest =
    describe "generatePrenatalReportData"
        [ test "a pregnancy whose EDD + 30 is TO is active, one a day older is completed" <|
            \_ ->
                [ ancActiveAndCompleted [ pregnancyFromEdd 30 1 ], ancActiveAndCompleted [ pregnancyFromEdd 31 1 ] ]
                    |> Expect.equal
                        [ [ [ "1", "0", "0", "0", "0", "1" ], [ "0", "0", "0", "0", "0", "0" ] ]
                        , [ [ "0", "0", "0", "0", "0", "0" ], [ "1", "0", "0", "0", "0", "1" ] ]
                        ]
        , test "a concluded pregnancy is completed" <|
            \_ ->
                let
                    concluded =
                        pregnancyFromEdd -60 2
                in
                ancActiveAndCompleted [ { concluded | dateConcluded = Just toDate } ]
                    |> Expect.equal [ [ "0", "0", "0", "0", "0", "0" ], [ "0", "1", "0", "0", "0", "1" ] ]
        , test "a pregnancy with no EDD is left out" <|
            \_ ->
                ancActiveAndCompleted [ pregnancy [ prenatalVisit NurseEncounter [] ] ]
                    |> Expect.equal [ [ "0", "0", "0", "0", "0", "0" ], [ "0", "0", "0", "0", "0", "0" ] ]
        , test "5 and 9 visits both count as 5 or more" <|
            \_ ->
                ancActiveAndCompleted [ pregnancyFromEdd -10 5, pregnancyFromEdd -10 9 ]
                    |> Expect.equal [ [ "0", "0", "0", "0", "2", "2" ], [ "0", "0", "0", "0", "0", "0" ] ]
        , test "postpartum visits are not counted" <|
            \_ ->
                ancActiveAndCompleted [ pregnancyFromLmp 200 [ ( 50, NurseEncounter ), ( 150, NursePostpartumEncounter ), ( 160, ChwPostpartumEncounter ) ] ]
                    |> Expect.equal [ [ "1", "0", "0", "0", "0", "1" ], [ "0", "0", "0", "0", "0", "0" ] ]
        , test "CHW and nurse visits have their own columns" <|
            \_ ->
                generatePrenatalReportData English toDate [ mother 1 [ pregnancyFromLmp 200 [ ( 50, NurseEncounter ), ( 60, ChwFirstEncounter ), ( 70, ChwSecondEncounter ) ] ] ]
                    |> List.head
                    |> Maybe.map (.rows >> List.take 3 >> List.map (List.drop 1))
                    |> Expect.equal (Just [ [ "0", "1", "0" ], [ "1", "0", "0" ], [ "0", "0", "1" ] ])
        , test "the first visit's trimester" <|
            \_ ->
                generatePrenatalReportData English toDate [ mother 1 [ pregnancyFromLmp 200 [ ( 90, NurseEncounter ) ], pregnancyFromLmp 200 [ ( 91, NurseEncounter ) ] ] ]
                    |> List.drop 3
                    |> List.head
                    |> Maybe.map rowValues
                    |> Expect.equal (Just [ [ "50.00%" ], [ "50.00%" ], [ "0.00%" ] ])
        , test "outcomes count only completed pregnancies" <|
            \_ ->
                let
                    withOutcome eddDaysBeforeTo =
                        let
                            withEdd =
                                pregnancyFromEdd eddDaysBeforeTo 1
                        in
                        { withEdd | outcome = Just OutcomeLiveAtTerm }
                in
                generatePrenatalReportData English toDate [ mother 1 [ withOutcome 40, withOutcome 10 ] ]
                    |> List.drop 4
                    |> List.head
                    |> Maybe.map (rowValues >> List.head)
                    |> Expect.equal (Just (Just [ "1" ]))
        ]


trimesterTest : Test
trimesterTest =
    describe "resolvePregnancyTrimester"
        [ test "weeks 0 to 12 are the first trimester, 13 to 27 the second, then the third" <|
            \_ ->
                let
                    lmpDate =
                        Date.fromCalendarDate 2026 Jan 1
                in
                [ 0, 90, 91, 195, 196 ]
                    |> List.map (\days -> resolvePregnancyTrimester (Date.add Days days lmpDate) lmpDate)
                    |> Expect.equal [ FirstTrimester, FirstTrimester, SecondTrimester, SecondTrimester, ThirdTrimester ]
        , test "the LMP is 280 days before the EDD" <|
            \_ ->
                eddToLmpDate (Date.fromCalendarDate 2026 Oct 8)
                    |> Expect.equal (Date.fromCalendarDate 2026 Jan 1)
        ]


{-| The ANC Contacts rows: contacts 1 to 8, first contact in the first
trimester, then at least 4, 6 and 8 visits.
-}
ancContacts : List PrenatalParticipantData -> List String
ancContacts pregnancies =
    generatePrenatalContactsReportData English toDate [ mother 1 pregnancies ]
        |> rowValues
        |> List.take 12
        |> List.concat


ancContactsTest : Test
ancContactsTest =
    describe "generatePrenatalContactsReportData"
        [ test "a visit on LMP + 84 days is contact 1, one on LMP + 85 is not" <|
            \_ ->
                [ ancContacts [ pregnancyFromLmp 200 [ ( 84, NurseEncounter ) ] ]
                , ancContacts [ pregnancyFromLmp 200 [ ( 85, NurseEncounter ) ] ]
                ]
                    |> List.map (List.take 1)
                    |> Expect.equal [ [ "1" ], [ "0" ] ]
        , test "a contact counts only once its week is reached by TO" <|
            \_ ->
                [ ancContacts [ pregnancyFromLmp 84 [ ( 10, NurseEncounter ) ] ]
                , ancContacts [ pregnancyFromLmp 83 [ ( 10, NurseEncounter ) ] ]
                ]
                    |> List.map List.head
                    |> Expect.equal [ Just "1", Just "0" ]
        , test "a contact needs exactly its number of visits by its week" <|
            \_ ->
                ancContacts [ pregnancyFromLmp 200 [ ( 30, NurseEncounter ), ( 60, NurseEncounter ) ] ]
                    |> List.take 2
                    |> Expect.equal [ "0", "1" ]
        , test "at least 4 visits counts completed pregnancies, without postpartum visits" <|
            \_ ->
                let
                    concluded visits =
                        let
                            withVisits =
                                pregnancyFromLmp 300 visits
                        in
                        { withVisits | dateConcluded = Just toDate }
                in
                [ ancContacts [ concluded [ ( 30, NurseEncounter ), ( 60, NurseEncounter ), ( 90, NurseEncounter ), ( 290, NursePostpartumEncounter ) ] ]
                , ancContacts [ concluded [ ( 30, NurseEncounter ), ( 60, NurseEncounter ), ( 90, NurseEncounter ), ( 120, ChwThirdPlusEncounter ) ] ]
                , ancContacts [ pregnancyFromLmp 200 [ ( 30, NurseEncounter ), ( 60, NurseEncounter ), ( 90, NurseEncounter ), ( 120, NurseEncounter ) ] ]
                ]
                    |> List.map (List.drop 9 >> List.head)
                    |> Expect.equal [ Just "0", Just "1", Just "0" ]
        ]


{-| Nurse visits on these days after the LMP.
-}
nurseVisits : List Int -> List ( Int, PrenatalEncounterType )
nurseVisits =
    List.map (\day -> ( day, NurseEncounter ))


{-| Five ANC visits, the last one in week 32. They reach contacts 1 to 5
in time: one visit by day 84, two by 140, three by 182, four by 210 and
five by 238.
-}
fiveAncVisits : List ( Int, PrenatalEncounterType )
fiveAncVisits =
    nurseVisits [ 50, 100, 150, 200, 230 ]


{-| A sixth ANC visit in week 34, after the week of contact 5 (day 238)
and before the week of contact 6 (day 252).
-}
sixAncVisits : List ( Int, PrenatalEncounterType )
sixAncVisits =
    fiveAncVisits ++ nurseVisits [ 240 ]


{-| The values of the rows of contacts 1 to 8, for one woman whose LMP is
290 days before TO, so that the week of each contact is reached.
-}
contactRows : List ( Int, PrenatalEncounterType ) -> List String
contactRows visits =
    ancContacts [ pregnancyFromLmp 290 visits ]
        |> List.take 8


ancContactsPostpartumTest : Test
ancContactsPostpartumTest =
    let
        postpartumTypes =
            [ NursePostpartumEncounter, ChwPostpartumEncounter ]

        -- The number of visits and the last day of each contact.
        contacts =
            [ ( 1, 84 ), ( 2, 140 ), ( 3, 182 ), ( 4, 210 ), ( 5, 238 ), ( 6, 252 ), ( 7, 266 ), ( 8, 280 ) ]

        -- The contact's own row, for a woman with this many ANC visits, and a
        -- postpartum visit on the last day of the contact.
        ownRow postpartumType difference ( number, lastDay ) =
            nurseVisits (List.map ((*) 7) (List.range 1 (number + difference)))
                ++ [ ( lastDay, postpartumType ) ]
                |> contactRows
                |> List.drop (number - 1)
                |> List.head
                |> Maybe.withDefault "no row"

        ownRows difference =
            List.map (\postpartumType -> List.map (ownRow postpartumType difference) contacts) postpartumTypes

        firstTrimesterAndContact1 visits =
            let
                rows =
                    ancContacts [ pregnancyFromLmp 290 visits ]
            in
            ( List.head rows, List.drop 8 rows |> List.head )
    in
    describe "generatePrenatalContactsReportData, rows of contacts 1 to 8 with postpartum visits"
        [ describe "the rows of contacts 1 to 8 count only ANC visits, by a nurse or a CHW"
            [ test "a postpartum visit of a nurse or a CHW does not remove a woman from the row of her ANC visits" <|
                \_ ->
                    ownRows 0
                        |> Expect.equal (List.repeat 2 (List.repeat 8 "1"))
            , test "a postpartum visit of a nurse or a CHW does not add a woman to a row she is one ANC visit short of" <|
                \_ ->
                    ownRows -1
                        |> Expect.equal (List.repeat 2 (List.repeat 8 "0"))
            , test "several postpartum visits, by a nurse and a CHW, are all left out" <|
                \_ ->
                    contactRows (fiveAncVisits ++ [ ( 245, NursePostpartumEncounter ), ( 247, ChwPostpartumEncounter ), ( 250, ChwPostpartumEncounter ) ])
                        |> Expect.equal [ "1", "1", "1", "1", "1", "0", "0", "0" ]
            , test "ANC visits of a nurse and of a CHW, of each type, are counted together" <|
                \_ ->
                    contactRows
                        [ ( 50, ChwFirstEncounter )
                        , ( 100, NurseEncounter )
                        , ( 150, ChwSecondEncounter )
                        , ( 200, ChwThirdPlusEncounter )
                        , ( 230, ChwThirdPlusEncounter )
                        , ( 245, ChwPostpartumEncounter )
                        ]
                        |> Expect.equal [ "1", "1", "1", "1", "1", "0", "0", "0" ]
            , test "a pregnancy with only postpartum visits is in no row" <|
                \_ ->
                    contactRows [ ( 70, NursePostpartumEncounter ), ( 130, ChwPostpartumEncounter ) ]
                        |> Expect.equal (List.repeat 8 "0")
            ]
        , test "a woman with five ANC visits and one postpartum visit by week 36 is not counted in the 6th contact row" <|
            \_ ->
                postpartumTypes
                    |> List.map (\postpartumType -> contactRows (fiveAncVisits ++ [ ( 247, postpartumType ) ]))
                    |> Expect.equal (List.repeat 2 [ "1", "1", "1", "1", "1", "0", "0", "0" ])
        , test "a woman with six ANC visits and one postpartum visit by week 36 is counted in the 6th contact row" <|
            \_ ->
                postpartumTypes
                    |> List.map (\postpartumType -> contactRows (sixAncVisits ++ [ ( 247, postpartumType ) ]))
                    |> Expect.equal (List.repeat 2 [ "1", "1", "1", "1", "1", "1", "0", "0" ])
        , describe "a row still counts women with exactly its number of visits by its week, not more"
            [ test "with seven ANC visits by week 36 she is not in the 6th contact row, but is in the 7th" <|
                \_ ->
                    contactRows (sixAncVisits ++ nurseVisits [ 245 ])
                        |> List.drop 5
                        |> Expect.equal [ "0", "1", "0" ]
            , test "with seven ANC visits and a postpartum visit by week 36 she is not in the 6th contact row, but is in the 7th" <|
                \_ ->
                    contactRows (sixAncVisits ++ [ ( 245, NurseEncounter ), ( 247, NursePostpartumEncounter ) ])
                        |> List.drop 5
                        |> Expect.equal [ "0", "1", "0" ]
            , test "a sixth ANC visit on the last day of week 36 is counted, one a day later is not" <|
                \_ ->
                    [ 252, 253 ]
                        |> List.map
                            (\day ->
                                contactRows (fiveAncVisits ++ [ ( day, NurseEncounter ), ( day, NursePostpartumEncounter ) ])
                                    |> List.drop 5
                                    |> List.head
                            )
                        |> Expect.equal [ Just "1", Just "0" ]
            ]
        , describe "\"Pregnant women who attended ANC contact within 1st trimester\" shows the same number as the first contact row"
            [ test "one ANC visit and a postpartum visit by week 12 count in both" <|
                \_ ->
                    postpartumTypes
                        |> List.map (\postpartumType -> firstTrimesterAndContact1 [ ( 50, NurseEncounter ), ( 70, postpartumType ) ])
                        |> Expect.equal (List.repeat 2 ( Just "1", Just "1" ))
            , test "only a postpartum visit by week 12 counts in neither" <|
                \_ ->
                    postpartumTypes
                        |> List.map (\postpartumType -> firstTrimesterAndContact1 [ ( 70, postpartumType ) ])
                        |> Expect.equal (List.repeat 2 ( Just "0", Just "0" ))
            ]
        , describe "a pregnancy with no postpartum visit is counted as before"
            [ test "five and six ANC visits, and none" <|
                \_ ->
                    [ fiveAncVisits, sixAncVisits, [] ]
                        |> List.map contactRows
                        |> Expect.equal
                            [ [ "1", "1", "1", "1", "1", "0", "0", "0" ]
                            , [ "1", "1", "1", "1", "1", "1", "0", "0" ]
                            , List.repeat 8 "0"
                            ]
            , test "pregnancies with and without a postpartum visit add up, and one with no EDD is left out" <|
                \_ ->
                    let
                        withPostpartum =
                            pregnancyFromLmp 290 (sixAncVisits ++ [ ( 247, NursePostpartumEncounter ) ])
                    in
                    generatePrenatalContactsReportData English
                        toDate
                        [ mother 1 [ pregnancyFromLmp 290 sixAncVisits ]
                        , mother 2 [ withPostpartum ]
                        , mother 3 [ { withPostpartum | eddDate = Nothing } ]
                        , mother 4 []
                        , emptyPatient 5 (Date.fromCalendarDate 1995 Jan 1)
                        ]
                        |> rowValues
                        |> List.take 8
                        |> List.concat
                        |> Expect.equal [ "2", "2", "2", "2", "2", "2", "0", "0" ]
            ]
        , describe "the other rows do not change"
            [ test "at least 4, 6 and 8 visits leave postpartum visits out" <|
                \_ ->
                    let
                        concluded visits =
                            let
                                withVisits =
                                    pregnancyFromLmp 290 visits
                            in
                            { withVisits | dateConcluded = Just toDate }
                    in
                    [ fiveAncVisits, sixAncVisits ]
                        |> List.map
                            (\visits ->
                                ancContacts [ concluded (visits ++ [ ( 247, NursePostpartumEncounter ) ]) ]
                                    |> List.drop 9
                            )
                        |> Expect.equal [ [ "1", "0", "0" ], [ "1", "1", "0" ] ]
            , test "what was recorded at a postpartum visit still counts in the indicator rows" <|
                \_ ->
                    -- The postpartum visit is in week 14, so that its
                    -- ultrasound referral is also before week 24.
                    let
                        lmpDate =
                            Date.add Days -290 toDate

                        visit =
                            prenatalVisit NursePostpartumEncounter
                                [ IndicatorAdequateGWG
                                , IndicatorAnemiaTest
                                , IndicatorPretermBirth
                                , IndicatorReceivedAspirin
                                , IndicatorReceivedAzithromycin
                                , IndicatorReceivedCalcium
                                , IndicatorReceivedMMS
                                , IndicatorReferredToUltrasound
                                ]

                        withVisit =
                            pregnancy
                                [ { visit
                                    | startDate = Date.add Days 100 lmpDate
                                    , diagnoses = [ DiagnosisModerateAnemia ]
                                  }
                                ]
                    in
                    generatePrenatalContactsReportData English
                        toDate
                        [ mother 1 [ { withVisit | eddDate = Just (Date.add Days 280 lmpDate) } ] ]
                        |> rowValues
                        |> List.drop 12
                        |> Expect.equal (List.repeat 10 [ "1" ])
            ]
        , describe "the CSV shows the same figures as the page"
            (let
                -- Contacts 5 to 7. The first woman reaches 5 contacts, the
                -- second 6, and both have a postpartum visit by week 36.
                page =
                    reportPage ReportPrenatalContacts
                        launchDate
                        [ mother 1 [ pregnancyFromLmp 290 (fiveAncVisits ++ [ ( 247, NursePostpartumEncounter ) ]) ]
                        , mother 2 [ pregnancyFromLmp 290 (sixAncVisits ++ [ ( 247, ChwPostpartumEncounter ) ]) ]
                        ]

                expectedRows =
                    [ ( PrenatalContact5, "2" ), ( PrenatalContact6, "1" ), ( PrenatalContact7, "0" ) ]
                        |> List.map (\( contact, value ) -> [ translate English (Translate.PrenatalContactType contact), value ])
             in
             [ test "the page shows contacts 5 to 7 without postpartum visits" <|
                \_ ->
                    let
                        expectRow index cells =
                            -- Row 0 has the captions, so contact 5 is row 5.
                            Query.find [ Selector.class "table" ]
                                >> Query.children []
                                >> Query.index (index + 5)
                                >> Expect.all
                                    (List.indexedMap
                                        (\cellIndex cell -> Query.children [] >> Query.index cellIndex >> Query.has [ Selector.exactText cell ])
                                        cells
                                    )
                    in
                    Expect.all (List.indexedMap expectRow expectedRows) page
             , test "the downloaded CSV shows contacts 5 to 7 without postpartum visits" <|
                \_ ->
                    let
                        contactLines msg =
                            case msg of
                                DownloadCSV _ content ->
                                    -- The heading and the captions come first.
                                    String.lines content
                                        |> List.drop 6
                                        |> List.take 3

                                _ ->
                                    []
                    in
                    page
                        |> Query.find [ Selector.class "download-csv" ]
                        |> Event.simulate Event.click
                        |> Event.toResult
                        |> Result.map contactLines
                        |> Expect.equal (Ok (List.map csvRow expectedRows))
             ]
            )
        ]


{-| The date ranges filter's current date, FROM and TO.
-}
filterInRange : List PatientData -> List PatientData
filterInRange =
    filterRecordsByDateRange (Date.fromCalendarDate 2026 Oct 20) fromDate toDate


dateRangeFilterTest : Test
dateRangeFilterTest =
    describe "filterRecordsByDateRange"
        [ test "patients created after TO are left out" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 2020 Jan 1)
                in
                [ { patient | created = toDate }, { patient | id = 2, created = Date.add Days 1 toDate } ]
                    |> filterInRange
                    |> List.map .id
                    |> Expect.equal [ 1 ]
        , test "visits on FROM and TO are kept, the days outside are not" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 2020 Jan 1)
                in
                [ { patient | ncdData = Just [ [ Date.add Days -1 fromDate, fromDate, toDate, Date.add Days 1 toDate ] ] } ]
                    |> filterInRange
                    |> List.map .ncdData
                    |> Expect.equal [ Just [ [ fromDate, toDate ] ] ]
        , test "a pregnancy with no visit in the range, or created after TO, is left out" <|
            \_ ->
                let
                    inRange =
                        pregnancy [ prenatalVisit NurseEncounter [] ]

                    noVisitInRange =
                        pregnancyFromLmp 200 [ ( 10, NurseEncounter ) ]
                in
                [ mother 1 [ inRange, noVisitInRange, { inRange | created = Date.add Days 1 toDate } ] ]
                    |> filterInRange
                    |> List.map (.prenatalData >> Maybe.map List.length)
                    |> Expect.equal [ Just 1 ]
        , test "a pregnancy concluded after TO reads as not concluded" <|
            \_ ->
                let
                    inRange =
                        pregnancy [ prenatalVisit NurseEncounter [] ]
                in
                [ mother 1 [ { inRange | dateConcluded = Just toDate }, { inRange | dateConcluded = Just (Date.add Days 1 toDate) } ] ]
                    |> filterInRange
                    |> List.map (.prenatalData >> Maybe.map (List.map .dateConcluded))
                    |> Expect.equal [ Just [ Just toDate, Nothing ] ]
        , test "the whole range, from the launch date to today, keeps every record as it is" <|
            \_ ->
                let
                    patient =
                        emptyPatient 1 (Date.fromCalendarDate 2010 Jan 1)

                    -- The range filter would drop the visit before the launch date.
                    records =
                        [ { patient | ncdData = Just [ [ Date.fromCalendarDate 2017 Jun 1, Date.fromCalendarDate 2026 Oct 20 ] ] } ]
                in
                filterRecordsByDateRange (Date.fromCalendarDate 2026 Oct 20) launchDate (Date.fromCalendarDate 2026 Oct 20) records
                    |> Expect.equal records
        ]


{-| A day of 2026 around the end of February, which is not a leap year: the
day after 28 February is 1 March.
-}
dayOf2026 : Month -> Int -> NominalDate
dayOf2026 month day =
    Date.fromCalendarDate 2026 month day


february : ( NominalDate, NominalDate )
february =
    ( dayOf2026 Feb 1, dayOf2026 Feb 28 )


march : ( NominalDate, NominalDate )
march =
    ( dayOf2026 Mar 1, dayOf2026 Mar 31 )


april : ( NominalDate, NominalDate )
april =
    ( dayOf2026 Apr 1, dayOf2026 Apr 30 )


{-| The postnatal care rows for the range FROM-TO, as the report page builds
them on the report date (after every range used here, so the records really
are filtered): the scope holds every visit of each child, the records only the
visits inside the range, and TO is the limit date.
-}
postnatalCareBetween : Site -> ( NominalDate, NominalDate ) -> List PatientData -> List (List String)
postnatalCareBetween site ( from, to ) records =
    generatePostnatalCareReportData English site to records (filterRecordsByDateRange reportDate from to records)
        |> rowValues


{-| The value of the row "Newborns who received Newborn Exam or SPV within
24 hours of birth", the first row of the table.
-}
newbornsRowBetween : Site -> ( NominalDate, NominalDate ) -> List PatientData -> String
newbornsRowBetween site range records =
    postnatalCareBetween site range records
        |> newbornsRow


{-| The first cell of the table: the newborns row's value.
-}
newbornsRow : List (List String) -> String
newbornsRow =
    List.head
        >> Maybe.andThen List.head
        >> Maybe.withDefault "no row"


{-| The newborns row for each range.
-}
newbornsRowIn : Site -> List ( NominalDate, NominalDate ) -> List PatientData -> List String
newbornsRowIn site ranges records =
    List.map (\range -> newbornsRowBetween site range records) ranges


{-| A child with one participation holding a visit (no vaccines) on each date.
-}
newbornSeenOn : PersonId -> NominalDate -> List NominalDate -> PatientData
newbornSeenOn id birthDate dates =
    childWithSpvs id birthDate (List.map (\date -> spv date []) dates)


{-| Five newborns around the end of February:

  - 1: born 28 Feb, seen 28 Feb and 1 Mar. First visit on the day of birth,
    in February.
  - 2: born 28 Feb, seen 1 and 2 Mar. First visit the next day, in March.
  - 3: born 27 Feb, seen 28 Feb and 1 Mar. First visit the next day, in
    February; the 1 March visit is two days after birth.
  - 4: born 26 Feb, seen 28 Feb. First visit two days after birth.
  - 5: born 28 Feb, seen 2 Mar. First visit two days after birth.

-}
newbornsAroundEndOfFebruary : List PatientData
newbornsAroundEndOfFebruary =
    [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Feb 28, dayOf2026 Mar 1 ]
    , newbornSeenOn 2 (dayOf2026 Feb 28) [ dayOf2026 Mar 1, dayOf2026 Mar 2 ]
    , newbornSeenOn 3 (dayOf2026 Feb 27) [ dayOf2026 Feb 28, dayOf2026 Mar 1 ]
    , newbornSeenOn 4 (dayOf2026 Feb 26) [ dayOf2026 Feb 28 ]
    , newbornSeenOn 5 (dayOf2026 Feb 28) [ dayOf2026 Mar 2 ]
    ]


postnatalCareFirstVisitTest : Test
postnatalCareFirstVisitTest =
    describe "generatePostnatalCareReportData, newborns seen within 24 hours of birth, by each child's first visit"
        [ describe "A newborn is counted in this row when their first Newborn Exam or SPV is on the day of birth or the next day, and only in a date range that holds that first visit"
            [ test "five newborns around the end of February: children 1 and 3 in February, child 2 in March" <|
                \_ ->
                    newbornsAroundEndOfFebruary
                        |> newbornsRowIn SiteRwanda [ february, march ]
                        |> Expect.equal [ "2", "1" ]
            , test "a one-day range on the first visit counts the child, a one-day range on the visit of the next day does not" <|
                \_ ->
                    [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Feb 28, dayOf2026 Mar 1 ] ]
                        |> newbornsRowIn SiteRwanda
                            [ ( dayOf2026 Feb 28, dayOf2026 Feb 28 )
                            , ( dayOf2026 Mar 1, dayOf2026 Mar 1 )
                            ]
                        |> Expect.equal [ "1", "0" ]
            , test "a range starting on the first visit and a range ending on it both hold it" <|
                \_ ->
                    [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Mar 1, dayOf2026 Mar 2 ] ]
                        |> newbornsRowIn SiteRwanda
                            [ ( dayOf2026 Mar 1, dayOf2026 Mar 15 )
                            , ( dayOf2026 Feb 15, dayOf2026 Mar 1 )
                            ]
                        |> Expect.equal [ "1", "1" ]
            , test "a range after the first visit is not counted, even when it holds later visits; a range holding the first visit and the later ones is" <|
                \_ ->
                    -- Seen on the day of birth, then at 6 weeks (11 April).
                    [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Feb 28, dayOf2026 Mar 1, dayOf2026 Apr 11 ] ]
                        |> newbornsRowIn SiteRwanda [ march, april, ( dayOf2026 Feb 1, dayOf2026 Apr 30 ) ]
                        |> Expect.equal [ "0", "0", "1" ]
            , test "the first visit is the earliest of all participations, whatever order they come in" <|
                \_ ->
                    -- The participation holding the 1 March visit comes
                    -- first; the 28 February visit is in a second one.
                    let
                        child =
                            emptyPatient 1 (dayOf2026 Feb 28)
                    in
                    [ { child | wellChildData = Just [ [ spv (dayOf2026 Mar 1) [] ], [ spv (dayOf2026 Feb 28) [] ] ] } ]
                        |> newbornsRowIn SiteRwanda [ february, march ]
                        |> Expect.equal [ "1", "0" ]
            , test "visits listed out of date order within a participation: the earliest is the first" <|
                \_ ->
                    [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Mar 1, dayOf2026 Feb 28 ] ]
                        |> newbornsRowIn SiteRwanda [ february, march ]
                        |> Expect.equal [ "1", "0" ]
            , test "across the end of a year: born 31 December 2025, seen that day and 1 January 2026, counted in December only" <|
                \_ ->
                    [ newbornSeenOn 1 (Date.fromCalendarDate 2025 Dec 31) [ Date.fromCalendarDate 2025 Dec 31, Date.fromCalendarDate 2026 Jan 1 ] ]
                        |> newbornsRowIn SiteRwanda
                            [ ( Date.fromCalendarDate 2025 Dec 1, Date.fromCalendarDate 2025 Dec 31 )
                            , ( Date.fromCalendarDate 2026 Jan 1, Date.fromCalendarDate 2026 Jan 31 )
                            ]
                        |> Expect.equal [ "1", "0" ]
            , test "a child with no well-child visit, or with empty participations, is not counted" <|
                \_ ->
                    let
                        child =
                            emptyPatient 1 (dayOf2026 Feb 28)
                    in
                    [ child
                    , { child | id = 2, wellChildData = Just [] }
                    , { child | id = 3, wellChildData = Just [ [] ] }
                    ]
                        |> newbornsRowIn SiteRwanda [ february, march, ( launchDate, toDate ) ]
                        |> Expect.equal [ "0", "0", "0" ]
            ]
        , test "Born 28 February, seen 28 February and 1 March: counted in February, not in March" <|
            \_ ->
                [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Feb 28, dayOf2026 Mar 1 ] ]
                    |> newbornsRowIn SiteRwanda [ february, march ]
                    |> Expect.equal [ "1", "0" ]
        , test "Burundi: born 28 February, seen 28 February and 1 March: counted in February, not in March" <|
            \_ ->
                [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Feb 28, dayOf2026 Mar 1 ] ]
                    |> newbornsRowIn SiteBurundi [ february, march ]
                    |> Expect.equal [ "1", "0" ]
        , test "Born 28 February, first seen 1 March: counted in March, not in February" <|
            \_ ->
                [ newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Mar 1, dayOf2026 Mar 15 ] ]
                    |> newbornsRowIn SiteRwanda [ february, march ]
                    |> Expect.equal [ "0", "1" ]
        , test "A newborn first seen two or more days after birth is not counted in any range, whatever their later visits" <|
            \_ ->
                [ -- Born 28 Feb, first seen 2 March, then 3 March and 11 April.
                  newbornSeenOn 1 (dayOf2026 Feb 28) [ dayOf2026 Mar 2, dayOf2026 Mar 3, dayOf2026 Apr 11 ]

                -- Born 27 Feb, first seen 1 March, across the month boundary.
                , newbornSeenOn 2 (dayOf2026 Feb 27) [ dayOf2026 Mar 1, dayOf2026 Mar 2 ]
                ]
                    |> newbornsRowIn SiteRwanda
                        [ february
                        , march
                        , april
                        , ( dayOf2026 Mar 2, dayOf2026 Mar 2 )
                        , ( dayOf2026 Mar 3, dayOf2026 Mar 3 )
                        , ( dayOf2026 Feb 1, dayOf2026 Apr 30 )
                        ]
                    |> Expect.equal [ "0", "0", "0", "0", "0", "0" ]
        , test "A date range that holds all of a child's visits counts the child as before" <|
            \_ ->
                -- Children 1, 2 and 3 of the five newborns have their first
                -- visit in every range below, so all three are counted. The ranges: launch date to TO on TO (the
                -- default range, records not filtered), launch date to TO on
                -- the report date, and 1 February to 31 March.
                [ generatePostnatalCareReportData English
                    SiteRwanda
                    toDate
                    newbornsAroundEndOfFebruary
                    (filterRecordsByDateRange toDate launchDate toDate newbornsAroundEndOfFebruary)
                    |> rowValues
                    |> newbornsRow
                , newbornsRowBetween SiteRwanda ( launchDate, toDate ) newbornsAroundEndOfFebruary
                , newbornsRowBetween SiteRwanda ( dayOf2026 Feb 1, toDate ) newbornsAroundEndOfFebruary
                ]
                    |> Expect.equal [ "3", "3", "3" ]
        , test "The other rows of the report are unchanged" <|
            \_ ->
                -- The five newborns, plus the up-to-date children of the
                -- range tests: one 7-11 weeks old at TO (seen on its birth
                -- day, 21 January), one 15 weeks - 10 months.
                (newbornsAroundEndOfFebruary
                    ++ [ onTimeChild 10 issueChildBirthDate []
                       , onTimeChild 11 thirtyWeeksBirthDate [ visitInRange ]
                       ]
                )
                    |> postnatalCareBetween SiteRwanda march
                    |> List.drop 1
                    |> Expect.equal [ [ "1" ], [ "0" ], [ "1" ], [ "0" ], [ "0" ] ]
        ]


{-| The start date is picked in a calendar that sends every day tapped and stays
open until Save, which closes it. The end date was chosen as March 31.
-}
startDateTest : Test
startDateTest =
    let
        endDate =
            Date.fromCalendarDate 2026 Mar 31

        endDateAfter msgs =
            List.foldl (\msg model -> (update allTime emptyModelBackend msg model).model)
                { emptyModel | startDate = Just (Date.fromCalendarDate 2026 Mar 1), limitDate = Just endDate }
                msgs
                |> .limitDate

        saved =
            SetStartDateSelectorState Nothing
    in
    describe "changing the start date of a Statistical Queries report"
        [ test "a start date after the end date clears the end date" <|
            \_ ->
                endDateAfter [ SetStartDate (Date.fromCalendarDate 2026 Apr 1), saved ]
                    |> Expect.equal Nothing
        , test "a start date on the end date keeps the end date" <|
            \_ ->
                endDateAfter [ SetStartDate endDate, saved ]
                    |> Expect.equal (Just endDate)
        , test "a start date before the end date keeps the end date" <|
            \_ ->
                endDateAfter [ SetStartDate (Date.fromCalendarDate 2026 Feb 1), saved ]
                    |> Expect.equal (Just endDate)
        , test "a later day tapped and then corrected before Save keeps the end date" <|
            \_ ->
                endDateAfter
                    [ SetStartDate (Date.fromCalendarDate 2026 Apr 1)
                    , SetStartDate (Date.fromCalendarDate 2026 Mar 15)
                    , saved
                    ]
                    |> Expect.equal (Just endDate)
        ]


all : Test
all =
    describe "Pages.Reports"
        [ acuteIllnessTest
        , ancContactsTest
        , ancContactsPostpartumTest
        , ancReportTest
        , bandsTest
        , calculateNutritionReportDataTest
        , csvRowTest
        , dateRangeFilterTest
        , demographicsEncountersSeenByBothTest
        , demographicsEncountersTest
        , demographicsPatientsTest
        , incidenceTest
        , periodWindowsTest
        , peripartumTest
        , postnatalCareChildScoreboardTest
        , postnatalCareFirstVisitTest
        , postnatalCareLaterEntryTest
        , postnatalCareRangeTest
        , postnatalCareTest
        , prevalenceTest
        , startDateTest
        , trimesterTest
        , underSixGateTest
        ]
