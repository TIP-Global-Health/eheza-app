module Pages.AcuteIllness.ProgressReport.Test exposing (all)

import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..), AcuteIllnessEncounterType(..))
import Backend.Measurement.Model exposing (MuacInCm(..))
import Backend.Person.Model exposing (Person)
import Date
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate, formatDDMMYYYY)
import Html
import Pages.AcuteIllness.Encounter.Model exposing (AcuteIllnessEncounterData)
import Pages.AcuteIllness.ProgressReport.Model exposing (Msg)
import Pages.AcuteIllness.ProgressReport.View exposing (viewPhysicalExamPane)
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, tag, text)
import TestFixtures exposing (emptyAcuteIllnessMeasurements, testChild, testPerson, vitalsValueWith)
import Time exposing (Month(..))
import Translate exposing (translate)
import Translate.Model exposing (Language(..))


all : Test
all =
    describe "Pages.AcuteIllness.ProgressReport"
        [ breathingRateTest
        , muacColumnTest
        , muacCellTest
        , bodyTemperatureTest
        , rowsTest
        ]



-- FIXTURES


{-| The day the report is opened. Every visit below is before it, and each
test's child has since passed the birthday that the test is about.
-}
today : NominalDate
today =
    Date.fromCalendarDate 2026 Dec 16


{-| The only place that calls the pane. Visits are given oldest first, as the
report gives them.
-}
renderSequences : Person -> List AcuteIllnessEncounterData -> List AcuteIllnessEncounterData -> Query.Single Msg
renderSequences person firstSequence secondSequence =
    viewPhysicalExamPane English today person firstSequence secondSequence
        |> List.singleton
        |> Html.div []
        |> Query.fromHtml


render : Person -> List AcuteIllnessEncounterData -> Query.Single Msg
render person visits =
    renderSequences person visits []


{-| Turns 1 on 15 January 2026, so is 23 months old when the report is opened.
-}
toddler : Person
toddler =
    testChild (Date.fromCalendarDate 2025 Jan 15)


at11Months : NominalDate
at11Months =
    Date.fromCalendarDate 2025 Dec 20


dayBeforeFirstBirthday : NominalDate
dayBeforeFirstBirthday =
    Date.fromCalendarDate 2026 Jan 14


firstBirthday : NominalDate
firstBirthday =
    Date.fromCalendarDate 2026 Jan 15


at13Months : NominalDate
at13Months =
    Date.fromCalendarDate 2026 Feb 20


{-| Turns 5 on 10 March 2025, so is 6 years old when the report is opened.
-}
sixYearOld : Person
sixYearOld =
    testChild (Date.fromCalendarDate 2020 Mar 10)


at4Years : NominalDate
at4Years =
    Date.fromCalendarDate 2025 Feb 1


dayBeforeFifthBirthday : NominalDate
dayBeforeFifthBirthday =
    Date.fromCalendarDate 2025 Mar 9


fifthBirthday : NominalDate
fifthBirthday =
    Date.fromCalendarDate 2025 Mar 10


at5Years : NominalDate
at5Years =
    Date.fromCalendarDate 2025 Apr 1


type alias Readings =
    { bodyTemperature : Maybe Float
    , respiratoryRate : Maybe Int
    , muac : Maybe Float
    }


noReadings : Readings
noReadings =
    { bodyTemperature = Nothing
    , respiratoryRate = Nothing
    , muac = Nothing
    }


visit : NominalDate -> Readings -> AcuteIllnessEncounterData
visit date readings =
    let
        vitals =
            vitalsValueWith 110 70
    in
    { id = toEntityUuid (Date.toIsoString date)
    , encounterType = AcuteIllnessEncounterNurse
    , startDate = date
    , sequenceNumber = 1
    , diagnosis = NoAcuteIllnessDiagnosis
    , measurements =
        { emptyAcuteIllnessMeasurements
            | vitals =
                TestFixtures.wrapMeasurement date
                    { vitals
                        | bodyTemperature = readings.bodyTemperature
                        , respiratoryRate = readings.respiratoryRate
                    }
            , muac =
                readings.muac
                    |> Maybe.andThen (MuacInCm >> TestFixtures.wrapMeasurement date)
        }
    }


withRate : Int -> NominalDate -> AcuteIllnessEncounterData
withRate rate date =
    visit date { noReadings | respiratoryRate = Just rate }


withMuac : Float -> NominalDate -> AcuteIllnessEncounterData
withMuac muac date =
    visit date { noReadings | muac = Just muac }


withTemperature : Float -> NominalDate -> AcuteIllnessEncounterData
withTemperature temperature date =
    visit date { noReadings | bodyTemperature = Just temperature }


withNoReadings : NominalDate -> AcuteIllnessEncounterData
withNoReadings date =
    visit date noReadings



-- QUERIES


rowOf : NominalDate -> Query.Single msg -> Query.Single msg
rowOf date =
    Query.find [ tag "tbody" ]
        >> Query.find [ tag "tr", containing [ text (formatDDMMYYYY date) ] ]


{-| A cell is found by its position, as a "Not taken" cell has no class.
-}
cellAt : Int -> NominalDate -> Query.Single msg -> Query.Single msg
cellAt position date =
    rowOf date
        >> Query.findAll [ tag "td" ]
        >> Query.index position


temperatureCell : NominalDate -> Query.Single msg -> Query.Single msg
temperatureCell =
    cellAt 1


rateCell : NominalDate -> Query.Single msg -> Query.Single msg
rateCell =
    cellAt 2


muacCell : NominalDate -> Query.Single msg -> Query.Single msg
muacCell =
    cellAt 3


expectUnmarked : String -> Query.Single msg -> Expectation
expectUnmarked value =
    Expect.all
        [ Query.has [ text value ]
        , Query.findAll [ class "alert" ] >> Query.count (Expect.equal 0)
        ]


expectMarked : String -> String -> Query.Single msg -> Expectation
expectMarked color value =
    Expect.all
        [ Query.has [ text value ]
        , Query.findAll [ class "alert", class color ] >> Query.count (Expect.equal 1)
        ]


expectRed : String -> Query.Single msg -> Expectation
expectRed =
    expectMarked "red"


notTaken : String
notTaken =
    translate English Translate.NotTaken


normalMuac : String
normalMuac =
    "(" ++ String.toLower (translate English Translate.Normal) ++ ")"


{-| No child elements, and no letter, digit or dash anywhere in the cell.
-}
expectEmptyCell : Query.Single msg -> Expectation
expectEmptyCell =
    let
        characters =
            "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-"
                |> String.toList
                |> List.map (\character -> Query.hasNot [ text (String.fromChar character) ])
    in
    Expect.all
        ([ Query.hasNot [ text notTaken ]
         , Query.findAll [ class "alert" ] >> Query.count (Expect.equal 0)
         ]
            ++ characters
        )


{-| The header is shown, and every row has a cell under it.
-}
expectMuacColumn : Query.Single msg -> Expectation
expectMuacColumn =
    Expect.all
        [ Query.findAll [ tag "th", class "muac" ] >> Query.count (Expect.equal 1)
        , Query.find [ tag "tbody" ]
            >> Query.findAll [ tag "tr" ]
            >> Query.each (Query.findAll [ tag "td" ] >> Query.count (Expect.equal 4))
        ]


{-| No header, and no row has a cell for it, "Not taken" or otherwise.
-}
expectNoMuacColumn : Query.Single msg -> Expectation
expectNoMuacColumn =
    Expect.all
        [ Query.findAll [ tag "th", class "muac" ] >> Query.count (Expect.equal 0)
        , Query.find [ tag "tbody" ]
            >> Query.findAll [ tag "tr" ]
            >> Query.each (Query.findAll [ tag "td" ] >> Query.count (Expect.equal 3))
        ]



-- TESTS


breathingRateTest : Test
breathingRateTest =
    describe "each breathing rate is judged by the patient's age on the day of that visit"
        [ test "a rate of 42 at 11 months stays unmarked after the first birthday" <|
            \_ ->
                render toddler [ withRate 42 at11Months ]
                    |> rateCell at11Months
                    |> expectUnmarked "42 bpm"
        , test "a rate of 42 at 13 months is red" <|
            \_ ->
                render toddler [ withRate 42 at13Months ]
                    |> rateCell at13Months
                    |> expectRed "42 bpm"
        , test "the same rate of 42 at 11 and at 13 months, in one illness: only the later one is red" <|
            \_ ->
                render toddler [ withRate 42 at11Months, withRate 42 at13Months ]
                    |> Expect.all
                        [ rateCell at11Months >> expectUnmarked "42 bpm"
                        , rateCell at13Months >> expectRed "42 bpm"
                        ]
        , test "the same, when the later visit is in the second sequence" <|
            \_ ->
                renderSequences toddler [ withRate 42 at11Months ] [ withRate 42 at13Months ]
                    |> Expect.all
                        [ rateCell at11Months >> expectUnmarked "42 bpm"
                        , rateCell at13Months >> expectRed "42 bpm"
                        ]
        , test "a rate of 42 is unmarked the day before the first birthday, and red on it" <|
            \_ ->
                render toddler [ withRate 42 dayBeforeFirstBirthday, withRate 42 firstBirthday ]
                    |> Expect.all
                        [ rateCell dayBeforeFirstBirthday >> expectUnmarked "42 bpm"
                        , rateCell firstBirthday >> expectRed "42 bpm"
                        ]
        , test "a rate of 50 at 11 months is red" <|
            \_ ->
                render toddler [ withRate 50 at11Months ]
                    |> rateCell at11Months
                    |> expectRed "50 bpm"
        , test "a low rate of 28 at 11 months stays red after the first birthday, and 28 at 13 months is unmarked" <|
            \_ ->
                render toddler [ withRate 28 at11Months, withRate 28 at13Months ]
                    |> Expect.all
                        [ rateCell at11Months >> expectRed "28 bpm"
                        , rateCell at13Months >> expectUnmarked "28 bpm"
                        ]
        , test "a rate of 35 is unmarked the day before the fifth birthday, and red on it" <|
            \_ ->
                render sixYearOld [ withRate 35 dayBeforeFifthBirthday, withRate 35 fifthBirthday ]
                    |> Expect.all
                        [ rateCell dayBeforeFifthBirthday >> expectUnmarked "35 bpm"
                        , rateCell fifthBirthday >> expectRed "35 bpm"
                        ]
        , test "a low rate of 20 at 4 years stays red after the fifth birthday, and 20 at 5 years is unmarked" <|
            \_ ->
                render sixYearOld [ withRate 20 at4Years, withRate 20 at5Years ]
                    |> Expect.all
                        [ rateCell at4Years >> expectRed "20 bpm"
                        , rateCell at5Years >> expectUnmarked "20 bpm"
                        ]
        , test "a rate not recorded is Not taken, at any age" <|
            \_ ->
                render sixYearOld [ withNoReadings at4Years, withNoReadings at5Years ]
                    |> Expect.all
                        [ rateCell at4Years >> expectUnmarked notTaken
                        , rateCell at5Years >> expectUnmarked notTaken
                        ]
        , test "a rate is unmarked when the birth date is not known" <|
            \_ ->
                render { testPerson | birthDate = Nothing } [ withRate 42 at13Months ]
                    |> rateCell at13Months
                    |> expectUnmarked "42 bpm"
        ]


muacColumnTest : Test
muacColumnTest =
    describe "the MUAC column"
        [ test "shows if the child was under 5 at the only listed visit, even if they are older now" <|
            \_ ->
                render sixYearOld [ withMuac 12 at4Years ]
                    |> expectMuacColumn
        , test "shows if the child was under 5 at one listed visit and 5 at a later one" <|
            \_ ->
                render sixYearOld [ withMuac 12 at4Years, withNoReadings at5Years ]
                    |> expectMuacColumn
        , test "shows if the child was under 5 in the first sequence only" <|
            \_ ->
                renderSequences sixYearOld [ withMuac 12 at4Years ] [ withNoReadings at5Years ]
                    |> expectMuacColumn
        , test "shows if the only visit under 5 is in the second sequence" <|
            \_ ->
                renderSequences sixYearOld [] [ withMuac 12 at4Years ]
                    |> expectMuacColumn
        , test "shows if no MUAC was taken at the visit under 5" <|
            \_ ->
                render sixYearOld [ withNoReadings at4Years ]
                    |> expectMuacColumn
        , test "shows for a visit the day before the fifth birthday" <|
            \_ ->
                render sixYearOld [ withMuac 12 dayBeforeFifthBirthday ]
                    |> expectMuacColumn
        , test "shows for a child who is still under 5" <|
            \_ ->
                render toddler [ withMuac 12 at11Months, withNoReadings at13Months ]
                    |> expectMuacColumn
        , test "is not there if every listed visit was at age 5 or older" <|
            \_ ->
                render sixYearOld [ withNoReadings fifthBirthday, withNoReadings at5Years ]
                    |> expectNoMuacColumn
        , test "is not there if every visit of both sequences was at age 5 or older" <|
            \_ ->
                renderSequences sixYearOld [ withNoReadings fifthBirthday ] [ withNoReadings at5Years ]
                    |> expectNoMuacColumn
        , test "is not there for an adult" <|
            \_ ->
                render testPerson [ withNoReadings at5Years ]
                    |> expectNoMuacColumn
        , test "is not there when the birth date is not known" <|
            \_ ->
                render { testPerson | birthDate = Nothing } [ withNoReadings at5Years ]
                    |> expectNoMuacColumn
        ]


muacCellTest : Test
muacCellTest =
    describe "the MUAC cells"
        [ test "a visit at age 5 or older has an empty cell, not Not taken" <|
            \_ ->
                render sixYearOld [ withMuac 12 at4Years, withNoReadings at5Years ]
                    |> muacCell at5Years
                    |> expectEmptyCell
        , test "a visit at age 5 or older in the second sequence has an empty cell" <|
            \_ ->
                renderSequences sixYearOld [ withMuac 12 at4Years ] [ withNoReadings at5Years ]
                    |> muacCell at5Years
                    |> expectEmptyCell
        , test "the day before the fifth birthday a missing MUAC is Not taken, and on it the cell is empty" <|
            \_ ->
                render sixYearOld [ withNoReadings dayBeforeFifthBirthday, withNoReadings fifthBirthday ]
                    |> Expect.all
                        [ muacCell dayBeforeFifthBirthday >> Query.has [ text notTaken ]
                        , muacCell fifthBirthday >> expectEmptyCell
                        ]
        , test "the readings taken under 5 are still shown after the fifth birthday" <|
            \_ ->
                render sixYearOld
                    [ withMuac 11 at4Years
                    , withMuac 12 (Date.add Date.Days 7 at4Years)
                    , withMuac 13 (Date.add Date.Days 14 at4Years)
                    ]
                    |> Expect.all
                        [ muacCell at4Years >> expectRed "11"
                        , muacCell (Date.add Date.Days 7 at4Years) >> expectMarked "orange" "12"
                        , muacCell (Date.add Date.Days 14 at4Years) >> expectUnmarked normalMuac
                        ]

        -- Adult MUAC limits are higher: 12 and 13 are both red for an adult.
        -- A reading taken at 4 years keeps the child limits for good.
        , test "the readings taken under 5 keep the child limits once the patient is an adult" <|
            \_ ->
                let
                    secondVisit =
                        Date.fromCalendarDate 2012 Feb 8

                    firstVisit =
                        Date.fromCalendarDate 2012 Feb 1
                in
                render (testChild (Date.fromCalendarDate 2007 Mar 10))
                    [ withMuac 12 firstVisit, withMuac 13 secondVisit ]
                    |> Expect.all
                        [ muacCell firstVisit >> expectMarked "orange" "12"
                        , muacCell secondVisit >> expectUnmarked normalMuac
                        ]
        , test "a missing MUAC is Not taken for a child who is still under 5" <|
            \_ ->
                render toddler [ withNoReadings at13Months ]
                    |> muacCell at13Months
                    |> Query.has [ text notTaken ]
        ]


bodyTemperatureTest : Test
bodyTemperatureTest =
    let
        dates =
            [ at4Years, at5Years ]

        eachVisit temperature expectation =
            render sixYearOld (List.map (withTemperature temperature) dates)
                |> Expect.all (List.map (\date -> temperatureCell date >> expectation) dates)
    in
    describe "body temperature does not change: the limits are the same at every age"
        [ test "37.5 is red" <|
            \_ -> eachVisit 37.5 (expectRed "37.5 °C")
        , test "37.4 is unmarked" <|
            \_ -> eachVisit 37.4 (expectUnmarked "37.4 °C")
        , test "35 is unmarked" <|
            \_ -> eachVisit 35 (expectUnmarked "35 °C")
        , test "34.9 is red" <|
            \_ -> eachVisit 34.9 (expectRed "34.9 °C")
        , test "a temperature not recorded is Not taken" <|
            \_ ->
                render sixYearOld (List.map withNoReadings dates)
                    |> Expect.all (List.map (\date -> temperatureCell date >> expectUnmarked notTaken) dates)
        ]


rowsTest : Test
rowsTest =
    describe "the rows"
        [ test "every visit of both sequences has a row, newest first" <|
            \_ ->
                let
                    expectDateAt position date =
                        Query.find [ tag "tbody" ]
                            >> Query.findAll [ tag "tr" ]
                            >> Query.index position
                            >> Query.has [ text (formatDDMMYYYY date) ]
                in
                renderSequences sixYearOld
                    [ withNoReadings at4Years, withNoReadings dayBeforeFifthBirthday ]
                    [ withNoReadings at5Years ]
                    |> Expect.all
                        [ Query.find [ tag "tbody" ]
                            >> Query.findAll [ tag "tr" ]
                            >> Query.count (Expect.equal 3)
                        , expectDateAt 0 at5Years
                        , expectDateAt 1 dayBeforeFifthBirthday
                        , expectDateAt 2 at4Years
                        ]
        ]
