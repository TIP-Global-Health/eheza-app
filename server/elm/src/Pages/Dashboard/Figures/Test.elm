module Pages.Dashboard.Figures.Test exposing (all)

import Backend.Dashboard.Model
    exposing
        ( ChildRecord
        , DeliveryLocation(..)
        , PregnancyOutcome(..)
        , PregnancyRecord
        , PrenatalIndicator(..)
        , PrenatalVisit
        )
import Date
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate)
import List.Extra
import Pages.Dashboard.Figures exposing (facilityFigures, programFigures)
import Pages.Dashboard.Model exposing (DashboardLabel(..), Figures, TimePeriod(..))
import Test exposing (Test, describe, test)
import Time exposing (Month(..))


all : Test
all =
    describe "Pages.Dashboard.Figures"
        [ tilesTest
        , facilityIndicatorsTest
        , coverageTest
        , programBlocksTest
        , averageAndDeltaTest
        , facilityAlertsTest
        , firstDayRuleTest
        , zeroDataTest
        ]



-- FIXTURES


{-| Every test runs on Tuesday 20 October 2026. With the Month filter, the span
is 1 to 20 October and the previous span is September.
-}
today : NominalDate
today =
    Date.fromCalendarDate 2026 Oct 20


october : Int -> NominalDate
october day =
    Date.fromCalendarDate 2026 Oct day


september : Int -> NominalDate
september day =
    Date.fromCalendarDate 2026 Sep day


addDays : Int -> NominalDate -> NominalDate
addDays =
    Date.add Date.Days


{-| A pregnancy of site 1 with nothing recorded.
-}
blank : PregnancyRecord
blank =
    { healthCenter = 1
    , edd = Nothing
    , dateConcluded = Nothing
    , outcome = Nothing
    , deliveryLocation = Nothing
    , visits = []
    , ultrasounds = []
    , highRisk = False
    , preEclampsiaRisk = False
    , child = Nothing
    }


atSite : Int -> PregnancyRecord -> PregnancyRecord
atSite healthCenter record =
    { record | healthCenter = healthCenter }


{-| A pregnancy whose last menstrual period was on the given date: gestational
age on any day is the days since then.
-}
withLmp : NominalDate -> PregnancyRecord
withLmp lmp =
    { blank | edd = Just (addDays 280 lmp) }


{-| A pregnancy whose gestational age today is the given number of days.
-}
agedToday : Int -> PregnancyRecord
agedToday days =
    withLmp (addDays -days today)


chwVisit : NominalDate -> PrenatalVisit
chwVisit date =
    { date = date, antenatal = True, nurse = False, indicators = [] }


nurseVisit : NominalDate -> PrenatalVisit
nurseVisit date =
    { date = date, antenatal = True, nurse = True, indicators = [] }


postpartumVisit : NominalDate -> PrenatalVisit
postpartumVisit date =
    { date = date, antenatal = False, nurse = False, indicators = [] }


withVisits : List PrenatalVisit -> PregnancyRecord -> PregnancyRecord
withVisits visits record =
    { record | visits = visits }


concludedOn : NominalDate -> PregnancyRecord -> PregnancyRecord
concludedOn date record =
    { record | dateConcluded = Just date }


asHighRisk : PregnancyRecord -> PregnancyRecord
asHighRisk record =
    { record | highRisk = True }


withIndicators : List PrenatalIndicator -> PrenatalVisit -> PrenatalVisit
withIndicators indicators visit =
    { visit | indicators = indicators }


{-| A pregnancy seen once, by a health worker, on the given date.
-}
seenOn : NominalDate -> PregnancyRecord
seenOn date =
    { blank | visits = [ chwVisit date ] }


{-| A pregnancy first seen at the given gestational age, on a day in October.
-}
bookedAtAge : Int -> PregnancyRecord
bookedAtAge days =
    let
        visitDate =
            october 10
    in
    { blank | edd = Just (addDays (280 - days) visitDate), visits = [ chwVisit visitDate ] }


concluded : NominalDate -> PregnancyOutcome -> PregnancyRecord
concluded date outcome =
    { blank | dateConcluded = Just date, outcome = Just outcome }


newborn : NominalDate -> Maybe NominalDate -> ChildRecord
newborn birthDate weighedOn =
    { birthDate = Just birthDate
    , birthWeight = Maybe.map (always 3200) weighedOn
    , birthWeightDate = weighedOn
    , visits = []
    }


withChild : ChildRecord -> PregnancyRecord
withChild child =
    { blank | child = Just child }


{-| `count` copies of a record.
-}
times : Int -> PregnancyRecord -> List PregnancyRecord
times =
    List.repeat


facility : List PregnancyRecord -> Figures
facility records =
    facilityFigures today Nothing records (Just 1) PeriodMonth


program : List PregnancyRecord -> Figures
program records =
    programFigures today Nothing records PeriodMonth


tileValue : DashboardLabel -> Figures -> Maybe String
tileValue label =
    .tiles >> List.Extra.find (.label >> (==) label) >> Maybe.map .value


kpiCurrent : String -> Figures -> Maybe Float
kpiCurrent id =
    .kpis >> List.Extra.find (.id >> (==) id) >> Maybe.andThen .current


coveragePct : DashboardLabel -> Figures -> Maybe Float
coveragePct emphasis =
    .coverage >> List.Extra.find (.emphasis >> (==) emphasis) >> Maybe.andThen .pct


expectValue : Float -> Maybe Float -> Expectation
expectValue expected actual =
    case actual of
        Just value ->
            Expect.within (Expect.Absolute 0.0001) expected value

        Nothing ->
            Expect.fail ("Expected " ++ String.fromFloat expected ++ ", got Nothing")



-- SUMMARY TILES


tilesTest : Test
tilesTest =
    let
        -- In care: not concluded, gestational age today from 0 to 293 days.
        -- 90 days is 12w6d, 91 is 13w0d, 195 is 27w6d and 196 is 28w0d.
        inCareRecords =
            List.map agedToday [ 0, 90, 91, 195, 196, 293 ]
                ++ [ agedToday 294
                   , agedToday -1
                   , blank
                   , agedToday 100 |> concludedOn (october 2)
                   ]

        deliveries =
            [ { blank | dateConcluded = Just (october 5), outcome = Just OutcomeLiveAtTerm, deliveryLocation = Just FacilityDelivery }
            , { blank | dateConcluded = Just (october 6), outcome = Just OutcomeStillbirthPreterm, deliveryLocation = Just HomeDelivery }
            , { blank | dateConcluded = Just (september 30), outcome = Just OutcomeLiveAtTerm, deliveryLocation = Just FacilityDelivery }
            , concluded (october 7) OutcomeAbortion
            , { blank | dateConcluded = Just (october 8) }
            ]

        routineCare =
            [ withChild { birthDate = Just (september 1), birthWeight = Nothing, birthWeightDate = Nothing, visits = [ october 3 ] }
            , withChild { birthDate = Just (september 1), birthWeight = Nothing, birthWeightDate = Nothing, visits = [ september 20 ] }
            , blank
            ]
    in
    describe "Summary tiles"
        [ test "Women in ANC care count pregnancies not concluded and under 42 weeks today" <|
            \_ -> Expect.equal (Just "6") (tileValue WomenCurrentlyInAncCare (facility inCareRecords))
        , test "The first trimester ends before 13 weeks" <|
            \_ -> Expect.equal (Just "2") (tileValue PregnanciesFirstTrimester (facility inCareRecords))
        , test "The second trimester runs from 13 weeks to before 28" <|
            \_ -> Expect.equal (Just "2") (tileValue PregnanciesSecondTrimester (facility inCareRecords))
        , test "The third trimester starts at 28 weeks" <|
            \_ -> Expect.equal (Just "2") (tileValue PregnanciesThirdTrimester (facility inCareRecords))
        , test "Women in ANC care ignore the Time filter" <|
            \_ ->
                Expect.equal (tileValue WomenCurrentlyInAncCare (facility inCareRecords))
                    (tileValue WomenCurrentlyInAncCare (facilityFigures today Nothing inCareRecords (Just 1) PeriodYear))
        , test "Institutional deliveries count facility deliveries concluded in the period" <|
            \_ -> Expect.equal (Just "1") (tileValue TotalDeliveriesInstitutional (facility deliveries))
        , test "Program deliveries count births concluded in the period, wherever they happened" <|
            \_ -> Expect.equal (Just "2") (tileValue TotalDeliveriesProgram (program deliveries))
        , test "Children on routine care count newborns with a routine care visit in the period" <|
            \_ -> Expect.equal (Just "1") (tileValue TotalChildrenOnRoutineCare (facility routineCare))
        , test "Undefined tiles show a dash" <|
            \_ ->
                List.map (\label -> tileValue label (facility inCareRecords)) [ AncMissRate, GraduatedMotherChildPairs, LostToFollowUp ]
                    |> Expect.equal (List.repeat 3 (Just "—"))
        ]



-- FACILITY INDICATORS


facilityIndicatorsTest : Test
facilityIndicatorsTest =
    let
        -- Week twenty falls on 10 October.
        weekTwentyOnOctoberTen =
            withLmp (addDays -140 (october 10))

        ultrasoundRecords =
            [ -- A nurse on the 20-week day, scanned the day before: counted.
              { weekTwentyOnOctoberTen | visits = [ nurseVisit (october 10) ], ultrasounds = [ october 9 ] }

            -- A nurse before then, scanned on the 20-week day: eligible, not counted.
            , { weekTwentyOnOctoberTen | visits = [ nurseVisit (october 1) ], ultrasounds = [ october 10 ] }

            -- Only a health worker before then: not eligible.
            , { weekTwentyOnOctoberTen | visits = [ chwVisit (october 5) ], ultrasounds = [ october 1 ] }

            -- The nurse came after week twenty: not eligible.
            , { weekTwentyOnOctoberTen | visits = [ nurseVisit (october 11) ], ultrasounds = [ october 1 ] }

            -- Week twenty in September: outside the period.
            , { blank | edd = Just (addDays 140 (september 15)), visits = [ nurseVisit (september 1) ], ultrasounds = [ september 1 ] }
            ]

        completeAnc =
            [ { blank | dateConcluded = Just (october 5), visits = List.map (\day -> chwVisit (addDays (day * 28) (Date.fromCalendarDate 2026 Feb 1))) (List.range 0 7) }
            , { blank | dateConcluded = Just (october 5), visits = List.map (\day -> chwVisit (addDays (day * 28) (Date.fromCalendarDate 2026 Feb 1))) (List.range 0 6) ++ [ postpartumVisit (october 6) ] }

            -- Concluded in September: outside the period.
            , { blank | dateConcluded = Just (september 5), visits = [] }
            ]
    in
    describe "Facility indicator blocks"
        [ test "Early booking counts a first visit at 12w6d, not at 13w0d" <|
            \_ ->
                facility [ bookedAtAge 90, bookedAtAge 91 ]
                    |> kpiCurrent "anc-booking"
                    |> expectValue 50
        , test "Early booking leaves out pregnancies first seen before the period" <|
            \_ ->
                facility [ bookedAtAge 90, bookedAtAge 91 |> withVisits [ chwVisit (september 2), chwVisit (october 10) ] ]
                    |> kpiCurrent "anc-booking"
                    |> expectValue 100
        , test "Early booking ignores a postpartum visit" <|
            \_ ->
                facility [ bookedAtAge 90, { blank | edd = Just (october 1), visits = [ postpartumVisit (october 10) ] } ]
                    |> kpiCurrent "anc-booking"
                    |> expectValue 100
        , test "Early booking leaves out a pregnancy without an EDD first seen in the period" <|
            \_ ->
                facility [ bookedAtAge 90, bookedAtAge 91, seenOn (october 10) ]
                    |> kpiCurrent "anc-booking"
                    |> expectValue 50
        , test "Early booking with only pregnancies without an EDD shows no rate" <|
            \_ ->
                facility [ seenOn (october 10) ]
                    |> kpiCurrent "anc-booking"
                    |> Expect.equal Nothing
        , test "Early booking's inter-site average leaves out pregnancies without an EDD" <|
            \_ ->
                facility (bookedAtAge 90 :: List.map (atSite 2) [ bookedAtAge 90, seenOn (october 10) ])
                    |> .kpis
                    |> List.Extra.find (.id >> (==) "anc-booking")
                    |> Maybe.andThen .average
                    |> expectValue 100
        , test "Median GA of an odd count is the middle value" <|
            \_ ->
                facility (List.map bookedAtAge [ 105, 70, 84 ])
                    |> kpiCurrent "median-ga"
                    |> expectValue 12
        , test "Median GA of an even count is the mean of the two middle values" <|
            \_ ->
                facility (List.map bookedAtAge [ 112, 70, 105, 84 ])
                    |> kpiCurrent "median-ga"
                    |> expectValue 13.5
        , test "Early ultrasound counts only pregnancies a nurse saw by week twenty, scanned before it" <|
            \_ ->
                facility ultrasoundRecords
                    |> kpiCurrent "ultrasound"
                    |> expectValue 50
        , test "High-risk rate counts pregnancies seen in the period" <|
            \_ ->
                facility
                    [ asHighRisk (seenOn (october 3))
                    , seenOn (october 4)
                    , seenOn (october 5)
                    , seenOn (october 6)
                    , asHighRisk (seenOn (september 3))
                    ]
                    |> kpiCurrent "high-risk"
                    |> expectValue 25
        , test "Complete ANC counts 8 antenatal visits, not 7 and a postpartum one" <|
            \_ ->
                facility completeAnc
                    |> kpiCurrent "complete-anc"
                    |> expectValue 50
        , test "PPH is not captured and shows nothing" <|
            \_ ->
                facility ultrasoundRecords
                    |> kpiCurrent "pph"
                    |> Expect.equal Nothing
        ]



-- COVERAGE BARS


coverageTest : Test
coverageTest =
    let
        aspirinRecords =
            [ { blank | preEclampsiaRisk = True, visits = [ chwVisit (october 3) |> withIndicators [ IndicatorAspirin ] ] }
            , { blank | preEclampsiaRisk = True, visits = [ chwVisit (october 4) ] }

            -- No pre-eclampsia risk: not eligible.
            , { blank | visits = [ chwVisit (october 5) |> withIndicators [ IndicatorAspirin ] ] }

            -- Not seen in the period.
            , { blank | preEclampsiaRisk = True, visits = [ chwVisit (september 5) ] }
            ]

        calciumRecords =
            [ -- In care, calcium months before the period: counted.
              agedToday 150 |> withVisits [ chwVisit (Date.fromCalendarDate 2026 Jun 1) |> withIndicators [ IndicatorCalcium ] ]
            , agedToday 150 |> withVisits [ chwVisit (october 5) ]

            -- Concluded, or past 42 weeks: not in care.
            , agedToday 150 |> concludedOn (october 1) |> withVisits [ chwVisit (september 5) |> withIndicators [ IndicatorCalcium ] ]
            , agedToday 300 |> withVisits [ chwVisit (october 5) |> withIndicators [ IndicatorCalcium ] ]
            ]
    in
    describe "Coverage bars"
        [ test "Aspirin counts only pregnancies at risk of pre-eclampsia seen in the period" <|
            \_ -> expectValue 50 (coveragePct Aspirin (facility aspirinRecords))
        , test "Calcium counts the women in ANC care, calcium at any visit" <|
            \_ -> expectValue 50 (coveragePct Calcium (facility calciumRecords))
        , test "Calcium ignores the Time filter" <|
            \_ ->
                List.map (\period -> coveragePct Calcium (facilityFigures today Nothing calciumRecords (Just 1) period)) [ PeriodWeek, PeriodQuarter, PeriodYear ]
                    |> Expect.equal (List.repeat 3 (coveragePct Calcium (facility calciumRecords)))
        , test "Calcium counts on the Program dashboard too" <|
            \_ -> expectValue 50 (coveragePct Calcium (program (calciumRecords ++ List.map (atSite 2) calciumRecords)))
        , test "SQLNS shows nothing yet" <|
            \_ -> Expect.equal Nothing (coveragePct Sqlns (facility calciumRecords))
        ]



-- PROGRAM BLOCKS


{-| `count` records that meet a condition and `others` that do not, at a site.
-}
siteOf : Int -> Int -> PregnancyRecord -> Int -> PregnancyRecord -> List PregnancyRecord
siteOf healthCenter count meeting others notMeeting =
    List.map (atSite healthCenter) (times count meeting ++ times others notMeeting)


programBlocksTest : Test
programBlocksTest =
    let
        weekTwenty =
            withLmp (addDays -140 (october 10))

        scanned =
            { weekTwenty | visits = [ nurseVisit (october 1) ], ultrasounds = [ october 2 ] }

        notScanned =
            { weekTwenty | visits = [ nurseVisit (october 1) ] }

        gwg indicator =
            { blank | visits = [ chwVisit (october 3) |> withIndicators [ indicator ] ] }

        weighedLate =
            withChild (newborn (october 1) (Just (october 3)))

        weighedOnTime =
            withChild (newborn (october 1) (Just (october 2)))

        preterm =
            concluded (october 4) OutcomeLivePreterm

        atTerm =
            concluded (october 4) OutcomeLiveAtTerm
    in
    describe "Program blocks"
        [ test "Early ANC counts a site at 80%, not one at 75%, and leaves out a site with no rate" <|
            \_ ->
                program (siteOf 1 4 (bookedAtAge 90) 1 (bookedAtAge 91) ++ siteOf 2 3 (bookedAtAge 90) 1 (bookedAtAge 91) ++ [ atSite 3 (seenOn (september 3)) ])
                    |> kpiCurrent "anc-cov80"
                    |> expectValue 50
        , test "Early ANC leaves out pregnancies without an EDD from a site's rate" <|
            \_ ->
                program (siteOf 1 3 (bookedAtAge 90) 1 (seenOn (october 10)) ++ siteOf 2 3 (bookedAtAge 90) 1 (bookedAtAge 91))
                    |> kpiCurrent "anc-cov80"
                    |> expectValue 50
        , test "Early ultrasound counts a site at 85%, not one at 80%" <|
            \_ ->
                program (siteOf 1 17 scanned 3 notScanned ++ siteOf 2 16 scanned 4 notScanned)
                    |> kpiCurrent "ultrasound-p"
                    |> expectValue 50
        , test "Inadequate GWG counts a site over 10%, not one at 10%" <|
            \_ ->
                program (siteOf 1 1 (gwg IndicatorGwgInadequate) 9 (gwg IndicatorGwgAdequate) ++ siteOf 2 2 (gwg IndicatorGwgInadequate) 8 (gwg IndicatorGwgAdequate))
                    |> kpiCurrent "inadequate-gwg"
                    |> expectValue 50
        , test "Delayed birth weight counts a site over 5%, not one at 5%" <|
            \_ ->
                program (siteOf 1 1 weighedLate 19 weighedOnTime ++ siteOf 2 2 weighedLate 18 weighedOnTime)
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 50
        , test "Preterm counts a site over 15%, not one at 15%" <|
            \_ ->
                program (siteOf 1 3 preterm 17 atTerm ++ siteOf 2 4 preterm 16 atTerm)
                    |> kpiCurrent "preterm-sga"
                    |> expectValue 50
        , test "The alerts name how many sites cross the delayed birth weight and preterm thresholds" <|
            \_ ->
                program
                    (siteOf 1 1 weighedLate 19 weighedOnTime
                        ++ siteOf 2 2 weighedLate 18 weighedOnTime
                        ++ siteOf 3 4 preterm 16 atTerm
                        ++ siteOf 4 5 preterm 15 atTerm
                    )
                    |> .alerts
                    |> Expect.equal [ AlertSitesWithDelayedBirthWeightRecording 1, AlertSitesWithPretermRate 2 ]
        , test "No site over a threshold, no alert" <|
            \_ ->
                program (siteOf 1 1 weighedLate 19 weighedOnTime ++ siteOf 2 3 preterm 17 atTerm)
                    |> .alerts
                    |> Expect.equal []
        , test "Poor child growth is not built and shows nothing" <|
            \_ ->
                program (siteOf 1 1 preterm 1 atTerm)
                    |> kpiCurrent "poor-growth"
                    |> Expect.equal Nothing
        , test "Program blocks show no inter-site average" <|
            \_ ->
                program (siteOf 1 1 preterm 1 atTerm ++ siteOf 2 1 preterm 1 atTerm)
                    |> .kpis
                    |> List.map .average
                    |> Expect.equal (List.repeat 6 Nothing)
        ]



-- INTER SITE AVERAGE AND DELTA


averageAndDeltaTest : Test
averageAndDeltaTest =
    let
        highRiskOn date =
            asHighRisk (seenOn date)

        -- Site 1, on screen: 50% this month, 25% in September. Site 2 at
        -- 100%, site 3 at 0%, site 4 with no rate this month.
        records =
            [ highRiskOn (october 3)
            , seenOn (october 4)
            , highRiskOn (september 3)
            , seenOn (september 4)
            , seenOn (september 5)
            , seenOn (september 6)
            , atSite 2 (highRiskOn (october 5))
            , atSite 3 (seenOn (october 5))
            , atSite 4 (seenOn (september 5))
            ]

        highRiskKpi =
            facility records
                |> .kpis
                |> List.Extra.find (.id >> (==) "high-risk")
    in
    describe "Inter-site average and delta"
        [ test "The average is the mean of the other sites' rates, leaving out the site on screen" <|
            \_ -> expectValue 50 (Maybe.andThen .average highRiskKpi)
        , test "The average moves with the other sites, not the site on screen" <|
            \_ ->
                facility (records ++ [ atSite 3 (highRiskOn (october 6)) ])
                    |> .kpis
                    |> List.Extra.find (.id >> (==) "high-risk")
                    |> Maybe.andThen .average
                    |> expectValue 75
        , test "The delta is the change from the whole previous period" <|
            \_ -> expectValue 25 (Maybe.andThen .delta highRiskKpi)
        , test "No rate in the previous period, no delta" <|
            \_ ->
                facility [ highRiskOn (october 3) ]
                    |> .kpis
                    |> List.Extra.find (.id >> (==) "high-risk")
                    |> Maybe.andThen .delta
                    |> Expect.equal Nothing
        ]



-- FACILITY ALERTS


facilityAlertsTest : Test
facilityAlertsTest =
    let
        birthWeights =
            [ -- Born today or yesterday, not weighed: may still be.
              withChild (newborn (october 20) Nothing)
            , withChild (newborn (october 19) Nothing)

            -- Two days old, not weighed: missing.
            , withChild (newborn (october 18) Nothing)

            -- First of the 7 days, weighed two days after birth: delayed.
            , withChild (newborn (october 14) (Just (october 16)))

            -- Weighed the next day: on time.
            , withChild (newborn (october 15) (Just (october 16)))

            -- Before the 7 days.
            , withChild (newborn (october 13) Nothing)

            -- Another site's newborn.
            , atSite 2 (withChild (newborn (october 18) Nothing))
            ]

        births preterms terms =
            times preterms (concluded (october 4) OutcomeLivePreterm) ++ times terms (concluded (october 4) OutcomeLiveAtTerm)
    in
    describe "Facility alerts"
        [ test "Births missing a birth weight in the last 7 days, today included" <|
            \_ -> Expect.equal [ AlertBirthsMissingBirthWeight 2 ] (.alerts (facility birthWeights))
        , test "No birth missing a weight, no alert" <|
            \_ -> Expect.equal [] (.alerts (facility [ withChild (newborn (october 15) (Just (october 16))) ]))
        , test "Preterm rate over 15% this month raises the alert" <|
            \_ -> Expect.equal [ AlertPretermRateExceeded ] (.alerts (facility (births 4 16)))
        , test "Preterm rate at 15% raises no alert" <|
            \_ -> Expect.equal [] (.alerts (facility (births 3 17)))
        , test "Preterm births of last month do not count" <|
            \_ -> Expect.equal [] (.alerts (facility (births 0 4 ++ times 4 (concluded (september 30) OutcomeLivePreterm))))
        , test "Both alerts together, in order" <|
            \_ ->
                Expect.equal [ AlertBirthsMissingBirthWeight 2, AlertPretermRateExceeded ]
                    (.alerts (facility (birthWeights ++ births 1 1)))
        , test "The alerts ignore the Time filter" <|
            \_ ->
                List.map (\period -> .alerts (facilityFigures today Nothing (birthWeights ++ births 1 1) (Just 1) period)) [ PeriodWeek, PeriodQuarter, PeriodYear ]
                    |> Expect.equal (List.repeat 3 [ AlertBirthsMissingBirthWeight 2, AlertPretermRateExceeded ])
        ]



-- FIRST DAY RULE


firstDayRuleTest : Test
firstDayRuleTest =
    let
        onTime =
            times 3 (withChild (newborn (october 1) (Just (october 2))))
    in
    describe "A newborn is not missing a birth weight during its first day"
        [ test "Born today, not weighed: counts in the total but not as missing" <|
            \_ ->
                program (withChild (newborn today Nothing) :: onTime)
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 0
        , test "Born yesterday, not weighed: not missing" <|
            \_ ->
                program (withChild (newborn (addDays -1 today) Nothing) :: onTime)
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 0
        , test "Born two days ago, not weighed: missing" <|
            \_ ->
                program (withChild (newborn (addDays -2 today) Nothing) :: onTime)
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 100
        , test "Weighed more than a day after birth: delayed" <|
            \_ ->
                program (withChild (newborn (october 1) (Just (october 3))) :: onTime)
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 100
        , test "A newborn of today is in the total: 1 missing of 20 is 5%, not over" <|
            \_ ->
                program (withChild (newborn (october 1) Nothing) :: withChild (newborn today Nothing) :: times 18 (withChild (newborn (october 1) (Just (october 2)))))
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 0
        , test "Without it, 1 missing of 19 is over 5%" <|
            \_ ->
                program (withChild (newborn (october 1) Nothing) :: times 18 (withChild (newborn (october 1) (Just (october 2)))))
                    |> kpiCurrent "delayed-bw"
                    |> expectValue 100
        , test "A newborn of earlier this month never weighed raises the site alert" <|
            \_ ->
                program (withChild (newborn (october 1) Nothing) :: onTime)
                    |> .alerts
                    |> Expect.equal [ AlertSitesWithDelayedBirthWeightRecording 1 ]
        ]



-- ZERO DATA


zeroDataTest : Test
zeroDataTest =
    let
        expectEmpty figures =
            Expect.all
                [ \_ ->
                    List.map .value figures.tiles
                        |> List.filter (\value -> value /= "0" && value /= "—")
                        |> Expect.equal []
                , \_ -> Expect.equal [] (List.filterMap .current figures.kpis)
                , \_ -> Expect.equal [] (List.filterMap .average figures.kpis)
                , \_ -> Expect.equal [] (List.filterMap .delta figures.kpis)
                , \_ -> Expect.equal [] (List.filterMap .pct figures.coverage)
                , \_ -> Expect.equal [] figures.alerts
                , \_ ->
                    figures.kpis
                        |> List.concatMap (\kpi -> (figures.series kpi).performance 2026 ++ (figures.series kpi).average 2026)
                        |> List.filterMap identity
                        |> Expect.equal []
                ]
                ()
    in
    describe "No data"
        [ test "The Facility dashboard shows zeros and dashes" <|
            \_ -> expectEmpty (facility [])
        , test "The Facility dashboard with no site selected shows zeros and dashes" <|
            \_ -> expectEmpty (facilityFigures today Nothing [] Nothing PeriodWeek)
        , test "The Program dashboard shows zeros and dashes" <|
            \_ -> expectEmpty (program [])
        , test "Records with nothing recorded give no rate" <|
            \_ -> expectEmpty (program (times 3 blank))
        ]
