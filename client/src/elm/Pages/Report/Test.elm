module Pages.Report.Test exposing (all)

import Backend.Measurement.Model
    exposing
        ( BilirubinValue(..)
        , BloodSmearResult(..)
        , GlucoseValue(..)
        , HaemoglobinValue(..)
        , KetoneValue(..)
        , LeukocytesValue(..)
        , LipidPanelTestValue
        , MalariaTestValue
        , NitriteValue(..)
        , PHValue(..)
        , ProteinValue(..)
        , TestExecutionNote(..)
        , TestResult(..)
        , TestVariant(..)
        , UrineDipstickTestValue
        , UrobilinogenValue(..)
        )
import Date
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate, formatDDMMYYYY)
import Pages.Report.Model exposing (LabResultsCurrentMode(..), LabResultsMode(..), LabsResultsDisplayConfig, LabsResultsValues)
import Pages.Report.Utils exposing (earlierVisitsChartData, generateBloodSmearTestResults, malariaRapidTestValues)
import Pages.Report.View exposing (viewLabResultsPane)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, exactText)
import TestFixtures exposing (earlierVisit, emptyLabsResultsValues, urineGlucoseValue)
import Time
import Translate.Model exposing (Language(..))
import ZScore.Model exposing (Centimetres(..), Days(..), Kilograms(..), Length(..), Months(..))



-- Issue #632 sets the rule the pane follows: a blood smear "will only show up
-- on the progress report if it has been run".


dummyDate : NominalDate
dummyDate =
    Date.fromCalendarDate 2020 Time.Jun 1


{-| The date a measurement was last saved, which stands in for a smear that
carries no execution date of its own. Deliberately not `dummyDate`, so a test
cannot pass by confusing the two.
-}
dateMeasured : NominalDate
dateMeasured =
    Date.fromCalendarDate 2020 Time.Jul 15


{-| A malaria test where the rapid test was not performed and a blood smear was
taken instead, which is the only way a smear is recorded.
-}
smearValue : Maybe NominalDate -> BloodSmearResult -> ( NominalDate, MalariaTestValue )
smearValue executionDate bloodSmearResult =
    ( dateMeasured
    , { executionNote = TestNoteNotIndicated
      , executionDate = executionDate
      , testPrerequisites = Nothing
      , testResult = Nothing
      , bloodSmearResult = bloodSmearResult
      , bloodSmearOrdered = True
      }
    )


{-| A malaria test that was run as a rapid test, which is the only way a rapid
test result is recorded.
-}
rapidTestValue : TestResult -> ( NominalDate, MalariaTestValue )
rapidTestValue testResult =
    ( dateMeasured
    , { executionNote = TestNoteRunToday
      , executionDate = Just dummyDate
      , testPrerequisites = Nothing
      , testResult = Just testResult
      , bloodSmearResult = BloodSmearNotTaken
      , bloodSmearOrdered = False
      }
    )


malariaRapidTestValuesTest : Test
malariaRapidTestValuesTest =
    describe "malariaRapidTestValues"
        [ test "a rapid test is kept" <|
            \_ ->
                malariaRapidTestValues [ rapidTestValue TestNegative ]
                    |> Expect.equal [ rapidTestValue TestNegative ]
        , -- Once the lab confirms the run, a smear carries an execution note
          -- that reads as performed, and a date. Left in, it shows on the rapid
          -- test's history as an entry with no result.
          test "a blood smear is not a rapid test" <|
            \_ ->
                malariaRapidTestValues [ smearValue (Just dummyDate) BloodSmearNegative ]
                    |> Expect.equal []
        , -- Records made before `bloodSmearOrdered` existed decode as not
          -- ordered, so the result is what says the record is a smear.
          test "a smear from before the ordered flag is not a rapid test" <|
            \_ ->
                malariaRapidTestValues
                    [ ( dateMeasured
                      , { executionNote = TestNoteNotIndicated
                        , executionDate = Nothing
                        , testPrerequisites = Nothing
                        , testResult = Nothing
                        , bloodSmearResult = BloodSmearNegative
                        , bloodSmearOrdered = False
                        }
                      )
                    ]
                    |> Expect.equal []
        , test "a smear is dropped from among rapid tests" <|
            \_ ->
                malariaRapidTestValues
                    [ rapidTestValue TestNegative
                    , smearValue (Just dummyDate) BloodSmearPlus
                    ]
                    |> Expect.equal [ rapidTestValue TestNegative ]
        ]


bloodSmearTestResultsTest : Test
bloodSmearTestResultsTest =
    describe "generateBloodSmearTestResults"
        [ test "a smear that was read is listed" <|
            \_ ->
                generateBloodSmearTestResults [ smearValue (Just dummyDate) BloodSmearNegative ]
                    |> Expect.equal [ ( dummyDate, Just BloodSmearNegative ) ]
        , test "a positive smear is listed" <|
            \_ ->
                generateBloodSmearTestResults [ smearValue (Just dummyDate) BloodSmearPlus ]
                    |> Expect.equal [ ( dummyDate, Just BloodSmearPlus ) ]
        , test "a smear still awaiting its result is not listed" <|
            \_ ->
                generateBloodSmearTestResults [ smearValue (Just dummyDate) BloodSmearPendingInput ]
                    |> Expect.equal []
        , test "a test with no smear is not listed" <|
            \_ ->
                generateBloodSmearTestResults [ smearValue (Just dummyDate) BloodSmearNotTaken ]
                    |> Expect.equal []
        , -- A smear recorded before the date was written carries none. It is
          -- listed under the date its measurement was last saved, which is the
          -- day someone read it rather than the day it was taken.
          test "a smear with no date of its own is listed under the date it was last saved" <|
            \_ ->
                generateBloodSmearTestResults [ smearValue Nothing BloodSmearNegative ]
                    |> Expect.equal [ ( dateMeasured, Just BloodSmearNegative ) ]
        , test "smears are listed most recent first" <|
            \_ ->
                generateBloodSmearTestResults
                    [ smearValue (Just <| Date.add Date.Months -2 dummyDate) BloodSmearNegative
                    , smearValue (Just dummyDate) BloodSmearPlusPlus
                    ]
                    |> Expect.equal
                        [ ( dummyDate, Just BloodSmearPlusPlus )
                        , ( Date.add Date.Months -2 dummyDate, Just BloodSmearNegative )
                        ]
        ]



-- Summary rows of the tests that have several results: urine dipstick, short
-- and long, and lipid panel. Each row sums up all the results of its test.


{-| One of the summary rows: how it is labelled, the page its arrow opens, and
how to place its test values on the pane.
-}
type alias SummaryRow value =
    { label : String
    , detailsPage : LabResultsCurrentMode
    , toData : List value -> LabsResultsValues ()
    , pending : NominalDate -> value
    , results : List (ResultField value)
    }


{-| One result of a test, as a pair of ways to enter it.
-}
type alias ResultField value =
    { name : String
    , enterNormal : value -> value
    , enterAbnormal : value -> value
    }


shortDipstick : SummaryRow UrineDipstickTestValue
shortDipstick =
    { label = "Urine Dipstick Short"
    , detailsPage = LabResultsCurrentDipstickShort
    , toData = \values -> { emptyLabsResultsValues | urineDipstick = values }
    , pending = pendingDipstick VariantShortTest
    , results = shortDipstickResults
    }


longDipstick : SummaryRow UrineDipstickTestValue
longDipstick =
    { label = "Urine Dipstick Long"
    , detailsPage = LabResultsCurrentDipstickLong
    , toData = \values -> { emptyLabsResultsValues | urineDipstick = values }
    , pending = pendingDipstick VariantLongTest
    , results =
        shortDipstickResults
            ++ [ ResultField "leukocytes"
                    (\value -> { value | leukocytes = Just LeukocytesNegative })
                    (\value -> { value | leukocytes = Just LeukocytesSmall })
               , ResultField "nitrite"
                    (\value -> { value | nitrite = Just NitriteNegative })
                    (\value -> { value | nitrite = Just NitritePlus })
               , ResultField "urobilinogen"
                    (\value -> { value | urobilinogen = Just Urobilinogen10 })
                    (\value -> { value | urobilinogen = Just Urobilinogen20 })
               , ResultField "haemoglobin"
                    (\value -> { value | haemoglobin = Just HaemoglobinNegative })
                    (\value -> { value | haemoglobin = Just HaemoglobinSmall })
               , ResultField "ketone"
                    (\value -> { value | ketone = Just KetoneNegative })
                    (\value -> { value | ketone = Just Ketone5 })
               , ResultField "bilirubin"
                    (\value -> { value | bilirubin = Just BilirubinNegative })
                    (\value -> { value | bilirubin = Just BilirubinSmall })
               ]
    }


lipidPanel : SummaryRow LipidPanelTestValue
lipidPanel =
    { label = "Lipid Panel"
    , detailsPage = LabResultsCurrentLipidPanel
    , toData = \values -> { emptyLabsResultsValues | lipidPanel = values }
    , pending =
        \date ->
            { executionNote = TestNoteRunToday
            , executionDate = Just date
            , unitOfMeasurement = Nothing
            , totalCholesterolResult = Nothing
            , ldlCholesterolResult = Nothing
            , hdlCholesterolResult = Nothing
            , triglyceridesResult = Nothing
            }
    , results =
        [ ResultField "total cholesterol"
            (\value -> { value | totalCholesterolResult = Just 150 })
            (\value -> { value | totalCholesterolResult = Just 250 })
        , ResultField "LDL cholesterol"
            (\value -> { value | ldlCholesterolResult = Just 140 })
            (\value -> { value | ldlCholesterolResult = Just 200 })
        , ResultField "HDL cholesterol"
            (\value -> { value | hdlCholesterolResult = Just 50 })
            (\value -> { value | hdlCholesterolResult = Just 20 })
        , ResultField "triglycerides"
            (\value -> { value | triglyceridesResult = Just 100 })
            (\value -> { value | triglyceridesResult = Just 300 })
        ]
    }


shortDipstickResults : List (ResultField UrineDipstickTestValue)
shortDipstickResults =
    [ ResultField "protein"
        (\value -> { value | protein = Just Protein0 })
        (\value -> { value | protein = Just ProteinPlus1 })
    , ResultField "pH"
        (\value -> { value | ph = Just Ph60 })
        (\value -> { value | ph = Just Ph85 })
    , ResultField "glucose"
        (\value -> { value | glucose = Just Glucose0 })
        (\value -> { value | glucose = Just GlucosePlus1 })
    ]


pendingDipstick : TestVariant -> NominalDate -> UrineDipstickTestValue
pendingDipstick variant date =
    let
        value =
            urineGlucoseValue Glucose0
    in
    { value | testVariant = Just variant, executionDate = Just date, glucose = Nothing }


allNormal : SummaryRow value -> NominalDate -> value
allNormal row date =
    List.foldl .enterNormal (row.pending date) row.results


{-| All results are normal, except for the named one, which is changed as asked.
-}
normalExcept : SummaryRow value -> String -> (ResultField value -> value -> value) -> NominalDate -> value
normalExcept row name change date =
    List.foldl
        (\field ->
            if field.name == name then
                change field

            else
                field.enterNormal
        )
        (row.pending date)
        row.results


{-| Leaves a result out.
-}
notEntered : ResultField value -> value -> value
notEntered _ =
    identity


daysAgo : Int -> NominalDate
daysAgo days =
    Date.add Date.Days -days dummyDate


showAllTests : LabsResultsDisplayConfig
showAllTests =
    { bloodGpRs = True
    , hemoglobin = True
    , hepatitisB = True
    , hivPCR = True
    , partnerHIV = True
    , malaria = True
    , syphilis = True
    , creatinine = True
    , liverFunction = True
    , pregnancy = True
    , hba1c = True
    , lipidPanel = True
    }


{-| The pane as it is seen on `dummyDate`. Its messages are the page to open.
-}
pane : Bool -> LabResultsCurrentMode -> LabsResultsValues () -> Query.Single (Maybe LabResultsMode)
pane viewForConfirmation mode =
    viewLabResultsPane English dummyDate viewForConfirmation mode identity showAllTests
        >> Query.fromHtml


findRow : String -> Query.Single msg -> Query.Single msg
findRow label =
    Query.find [ class "entry", containing [ exactText label ] ]


{-| The result is looked up in its own cell, as "Normal" is also the text of the
row's normal range.
-}
expectResult : { result : String, warning : Bool } -> Query.Single msg -> Expectation
expectResult { result, warning } =
    Expect.all
        [ Query.find [ class "result" ] >> Query.has [ exactText result ]
        , if warning then
            Query.has [ class "warning" ]

          else
            Query.hasNot [ class "warning" ]
        ]


expectAbnormal : Query.Single msg -> Expectation
expectAbnormal =
    expectResult { result = "Abnormal", warning = True }


expectMissing : Query.Single msg -> Expectation
expectMissing =
    expectResult { result = "Results Missing", warning = False }


expectNormal : Query.Single msg -> Expectation
expectNormal =
    expectResult { result = "Normal", warning = False }


expectPending : Query.Single msg -> Expectation
expectPending =
    expectResult { result = "Results Pending", warning = False }


expectDate : NominalDate -> Query.Single msg -> Expectation
expectDate date =
    Query.find [ class "date" ]
        >> Query.has [ exactText (formatDDMMYYYY date) ]


expectOpens : LabResultsCurrentMode -> Query.Single (Maybe LabResultsMode) -> Expectation
expectOpens page =
    Query.find [ class "icon-forward" ]
        >> Event.simulate Event.click
        >> Event.expect (Just (LabResultsCurrent page))


expectDashes : Query.Single msg -> Expectation
expectDashes =
    Expect.all
        [ expectResult { result = "---", warning = False }
        , Query.find [ class "date" ] >> Query.has [ exactText "--/--/----" ]
        , Query.findAll [ class "icon-forward" ] >> Query.count (Expect.equal 0)
        ]


{-| The row's behaviour, both on the progress report and in the view where the
results of the current encounter are confirmed.
-}
summaryRowTest : SummaryRow value -> Test
summaryRowTest row =
    describe row.label
        [ summaryRowInViewTest "on the progress report" False row
        , summaryRowInViewTest "in the confirmation view" True row
        ]


summaryRowInViewTest : String -> Bool -> SummaryRow value -> Test
summaryRowInViewTest description viewForConfirmation row =
    let
        rowOf values =
            row.toData values
                |> pane viewForConfirmation LabResultsCurrentMain
                |> findRow row.label

        forEachResult title toTest =
            List.map (\field -> test field.name <| \_ -> toTest field) row.results
                |> describe title
    in
    describe description
        [ describe "with no results"
            [ test "shows Results Pending on the day of the test" <|
                \_ -> rowOf [ row.pending dummyDate ] |> expectPending
            , test "shows Results Pending 34 days after the test" <|
                \_ -> rowOf [ row.pending (daysAgo 34) ] |> expectPending
            , test "shows Results Missing from 35 days after the test" <|
                \_ -> rowOf [ row.pending (daysAgo 35) ] |> expectMissing
            , test "shows Results Missing long after the test" <|
                \_ -> rowOf [ row.pending (daysAgo 200) ] |> expectMissing
            ]
        , forEachResult "shows Abnormal when the only entered result is abnormal" <|
            \field -> rowOf [ field.enterAbnormal (row.pending dummyDate) ] |> expectAbnormal
        , forEachResult "shows Abnormal, and not Results Missing, 35 days after the test when the only entered result is abnormal" <|
            \field -> rowOf [ field.enterAbnormal (row.pending (daysAgo 35)) ] |> expectAbnormal
        , forEachResult "shows Abnormal when all results are entered and one is abnormal" <|
            \field -> rowOf [ normalExcept row field.name .enterAbnormal dummyDate ] |> expectAbnormal
        , forEachResult "shows Results Pending when the only entered result is normal" <|
            \field -> rowOf [ field.enterNormal (row.pending dummyDate) ] |> expectPending
        , forEachResult "shows Results Pending when one result is missing and the others are normal" <|
            \field -> rowOf [ normalExcept row field.name notEntered (daysAgo 34) ] |> expectPending
        , forEachResult "shows Results Missing from 35 days when one result is missing and the others are normal" <|
            \field -> rowOf [ normalExcept row field.name notEntered (daysAgo 35) ] |> expectMissing
        , test "shows Normal when all the results are entered and normal" <|
            \_ -> rowOf [ allNormal row dummyDate ] |> expectNormal
        , test "shows Normal when all the results are entered and normal, however old the test is" <|
            \_ -> rowOf [ allNormal row (daysAgo 200) ] |> expectNormal
        , describe "date and arrow"
            (List.concatMap
                (\( name, value ) ->
                    [ test ("shows the date of the test, " ++ name) <|
                        \_ -> rowOf [ value ] |> expectDate (daysAgo 3)
                    , test ("arrow opens the page with the results, " ++ name) <|
                        \_ -> rowOf [ value ] |> expectOpens row.detailsPage
                    ]
                )
                [ ( "with no results", row.pending (daysAgo 3) )
                , ( "with normal results", allNormal row (daysAgo 3) )
                ]
            )
        , -- The row speaks of the latest test. Values come in no particular
          -- order, so the latest one is not always given first.
          describe "with an earlier test"
            [ test "shows Results Pending when the latest test has no results and the earlier one was normal" <|
                \_ ->
                    rowOf [ allNormal row (daysAgo 60), row.pending (daysAgo 2) ]
                        |> Expect.all [ expectPending, expectDate (daysAgo 2) ]
            , test "shows Results Pending when the latest test has no results and the earlier one was abnormal" <|
                \_ ->
                    rowOf (row.pending (daysAgo 2) :: List.map (\field -> field.enterAbnormal (row.pending (daysAgo 60))) row.results)
                        |> expectPending
            , test "shows Normal when the latest test is normal and the earlier one never got its results" <|
                \_ ->
                    rowOf [ row.pending (daysAgo 60), allNormal row (daysAgo 2) ]
                        |> Expect.all [ expectNormal, expectDate (daysAgo 2) ]
            ]
        ]


{-| Reasons a test was not performed. A value recorded with one of them, or with
no date, is not listed as a test.
-}
notPerformedTest : Test
notPerformedTest =
    let
        notes =
            [ ( "lack of reagents", TestNoteLackOfReagents )
            , ( "lack of other supplies", TestNoteLackOfOtherSupplies )
            , ( "no equipment", TestNoteNoEquipment )
            , ( "broken equipment", TestNoteBrokenEquipment )
            , ( "not indicated", TestNoteNotIndicated )
            ]

        showsDashes row name values =
            test (row.label ++ ", " ++ name) <|
                \_ ->
                    row.toData values
                        |> pane False LabResultsCurrentMain
                        |> findRow row.label
                        |> expectDashes

        rowTests row withNote withoutDate =
            showsDashes row "nothing recorded" []
                :: showsDashes row "no date" [ withoutDate (row.pending dummyDate) ]
                :: List.map (\( name, note ) -> showsDashes row name [ withNote note (row.pending dummyDate) ]) notes

        dipstickTests row =
            rowTests row
                (\note value -> { value | executionNote = note })
                (\value -> { value | executionDate = Nothing })
    in
    describe "a test that was never performed shows dashes"
        (dipstickTests shortDipstick
            ++ dipstickTests longDipstick
            ++ rowTests lipidPanel
                (\note value -> { value | executionNote = note })
                (\value -> { value | executionDate = Nothing })
            ++ [ test "Lipid Panel, in the confirmation view" <|
                    \_ ->
                        pane True LabResultsCurrentMain emptyLabsResultsValues
                            |> findRow lipidPanel.label
                            |> expectDashes
               ]
        )


{-| Results sent to the lab are confirmed by the lab technician, and a test may
be recorded as done earlier. Both count as performed.
-}
performedNotesTest : Test
performedNotesTest =
    let
        waits row withNote =
            List.map
                (\( name, note ) ->
                    test (row.label ++ ", " ++ name) <|
                        \_ ->
                            row.toData [ withNote note (row.pending dummyDate) ]
                                |> pane False LabResultsCurrentMain
                                |> findRow row.label
                                |> expectPending
                )
                [ ( "run previously", TestNoteRunPreviously )
                , ( "run confirmed by lab technician", TestNoteRunConfirmedByLabTech )
                ]
    in
    describe "a performed test with no results shows Results Pending"
        (waits shortDipstick (\note value -> { value | executionNote = note })
            ++ waits longDipstick (\note value -> { value | executionNote = note })
            ++ waits lipidPanel (\note value -> { value | executionNote = note })
        )


{-| The short row reads protein, pH and glucose from the latest dipstick of
either kind. The long row reads those three the same way, and the rest from the
latest long dipstick.
-}
combinedDipsticksTest : Test
combinedDipsticksTest =
    let
        mainPane viewForConfirmation values =
            shortDipstick.toData values
                |> pane viewForConfirmation LabResultsCurrentMain

        expectRows { short, long } =
            Expect.all
                [ findRow shortDipstick.label >> short
                , findRow longDipstick.label >> long
                ]

        expectRowCount count row =
            Query.findAll [ class "entry", containing [ exactText row.label ] ]
                >> Query.count (Expect.equal count)

        expectOnlyRow shown hidden =
            Expect.all [ expectRowCount 1 shown, expectRowCount 0 hidden ]

        shortWith =
            normalExcept shortDipstick

        longWith =
            normalExcept longDipstick
    in
    describe "short and long urine dipstick tests are combined"
        [ test "a normal long test alone fills both rows" <|
            \_ ->
                mainPane False [ allNormal longDipstick (daysAgo 5) ]
                    |> expectRows
                        { short = Expect.all [ expectNormal, expectDate (daysAgo 5) ]
                        , long = Expect.all [ expectNormal, expectDate (daysAgo 5) ]
                        }
        , test "a short test alone leaves dashes on the long row" <|
            \_ ->
                mainPane False [ allNormal shortDipstick dummyDate ]
                    |> expectRows { short = expectNormal, long = expectDashes }
        , test "a test with no variant recorded shows on the short row only" <|
            \_ ->
                let
                    value =
                        allNormal shortDipstick dummyDate
                in
                mainPane False [ { value | testVariant = Nothing } ]
                    |> expectRows { short = expectNormal, long = expectDashes }
        , test "an abnormal result that only a long test has does not reach the short row" <|
            \_ ->
                mainPane False [ longWith "nitrite" .enterAbnormal dummyDate ]
                    |> expectRows { short = expectNormal, long = expectAbnormal }
        , test "each row shows the date of its own latest test" <|
            \_ ->
                mainPane False [ allNormal longDipstick (daysAgo 20), allNormal shortDipstick (daysAgo 5) ]
                    |> expectRows { short = expectDate (daysAgo 5), long = expectDate (daysAgo 20) }
        , test "an abnormal protein on a later short test shows on both rows" <|
            \_ ->
                mainPane False [ allNormal longDipstick (daysAgo 20), shortWith "protein" .enterAbnormal (daysAgo 5) ]
                    |> expectRows { short = expectAbnormal, long = expectAbnormal }
        , test "a normal protein on a later short test replaces the abnormal one of the long test" <|
            \_ ->
                mainPane False [ longWith "protein" .enterAbnormal (daysAgo 20), allNormal shortDipstick (daysAgo 5) ]
                    |> expectRows { short = expectNormal, long = expectNormal }
        , test "a later short test does not replace the results that only a long test has" <|
            \_ ->
                mainPane False [ longWith "leukocytes" .enterAbnormal (daysAgo 20), allNormal shortDipstick (daysAgo 5) ]
                    |> expectRows { short = expectNormal, long = expectAbnormal }
        , test "an earlier abnormal short test does not count after a normal long one" <|
            \_ ->
                mainPane False [ shortWith "glucose" .enterAbnormal (daysAgo 20), allNormal longDipstick (daysAgo 5) ]
                    |> expectRows { short = expectNormal, long = expectNormal }
        , test "a later short test with no results does not hide an abnormal long test" <|
            \_ ->
                mainPane False [ longWith "protein" .enterAbnormal (daysAgo 20), shortDipstick.pending dummyDate ]
                    |> expectRows { short = expectPending, long = expectAbnormal }
        , test "a later short test with no results leaves an old normal long test as normal" <|
            \_ ->
                mainPane False [ allNormal longDipstick (daysAgo 60), shortDipstick.pending dummyDate ]
                    |> expectRows { short = expectPending, long = expectNormal }
        , test "a later short test with no results leaves the results of an earlier short test on the long row" <|
            \_ ->
                mainPane False
                    [ allNormal longDipstick (daysAgo 20)
                    , shortWith "protein" .enterAbnormal (daysAgo 5)
                    , shortDipstick.pending dummyDate
                    ]
                    |> expectRows { short = expectPending, long = expectAbnormal }
        , test "a later long test with no results waits on both rows" <|
            \_ ->
                mainPane False [ allNormal shortDipstick (daysAgo 20), longDipstick.pending dummyDate ]
                    |> expectRows { short = expectPending, long = expectPending }
        , test "the confirmation view lists only the short row after a short test" <|
            \_ ->
                mainPane True [ shortDipstick.pending dummyDate ]
                    |> expectOnlyRow shortDipstick longDipstick
        , test "the confirmation view lists only the long row after a long test" <|
            \_ ->
                mainPane True [ longDipstick.pending dummyDate ]
                    |> expectOnlyRow longDipstick shortDipstick
        , test "the confirmation view lists neither row when no dipstick test was performed" <|
            \_ ->
                mainPane True []
                    |> Expect.all [ expectRowCount 0 shortDipstick, expectRowCount 0 longDipstick ]
        ]


{-| The page behind the row's arrow, with a line for each result.
-}
detailsPageTest : SummaryRow value -> Test
detailsPageTest row =
    let
        expectLines { waiting, warnings } values =
            row.toData values
                |> pane False row.detailsPage
                |> Expect.all
                    [ Query.findAll [ class "entry" ] >> Query.count (Expect.equal (List.length row.results))
                    , Query.findAll [ class "entry", containing [ exactText waiting.text ] ] >> Query.count (Expect.equal waiting.count)
                    , Query.findAll [ class "entry", class "warning" ] >> Query.count (Expect.equal warnings)
                    ]

        total =
            List.length row.results
    in
    describe ("the page behind " ++ row.label)
        [ test "shows Results Pending on every line when there are no results" <|
            \_ ->
                [ row.pending (daysAgo 34) ]
                    |> expectLines { waiting = { text = "Results Pending", count = total }, warnings = 0 }
        , test "shows Results Missing on every line from 35 days after the test" <|
            \_ ->
                [ row.pending (daysAgo 35) ]
                    |> expectLines { waiting = { text = "Results Missing", count = total }, warnings = 0 }
        , describe "marks only the abnormal line when the others wait for results"
            (List.map
                (\field ->
                    test field.name <|
                        \_ ->
                            [ field.enterAbnormal (row.pending dummyDate) ]
                                |> expectLines { waiting = { text = "Results Pending", count = total - 1 }, warnings = 1 }
                )
                row.results
            )
        ]


all : Test
all =
    describe "Progress report"
        [ labResultsTests
        , earlierVisitsChartDataTest
        ]


labResultsTests : Test
labResultsTests =
    describe "Progress report lab results"
        [ bloodSmearTestResultsTest
        , combinedDipsticksTest
        , detailsPageTest lipidPanel
        , detailsPageTest longDipstick
        , detailsPageTest shortDipstick
        , malariaRapidTestValuesTest
        , notPerformedTest
        , performedNotesTest
        , summaryRowTest lipidPanel
        , summaryRowTest longDipstick
        , summaryRowTest shortDipstick
        ]


{-| Where visits made outside E-Heza appear on the growth charts, by the child's
age at the visit. The order of the points is not checked.
-}
earlierVisitsChartDataTest : Test
earlierVisitsChartDataTest =
    let
        birthDate =
            Date.fromCalendarDate 2026 Time.Oct 15

        aged days =
            earlierVisit (Date.add Date.Days days birthDate)

        points visits =
            earlierVisitsChartData birthDate visits
                |> (\data ->
                        { heightForAge =
                            List.map (\( Days days, Months months, Centimetres cm ) -> ( days, months, cm )) data.heightForAge
                                |> List.sort
                        , weightForAge =
                            List.map (\( Days days, Months months, Kilograms kg ) -> ( days, months, kg )) data.weightForAge
                                |> List.sort
                        , weightForLengthAndHeight =
                            List.map (\( Length length, ZScore.Model.Height height, Kilograms kg ) -> ( length, height, kg )) data.weightForLengthAndHeight
                                |> List.sort
                        , headCircumferenceForAge =
                            List.map (\( Days days, Centimetres cm ) -> ( days, cm )) data.headCircumferenceForAge
                                |> List.sort
                        }
                   )

        fourVisits =
            [ aged 2 (Just 3.1) (Just 49) (Just 34.5)
            , aged 7 (Just 3.2) (Just 50) (Just 35)
            , aged 14 (Just 3.5) (Just 51) (Just 35.5)
            , aged 42 (Just 4.6) (Just 55) (Just 38)
            ]

        fourVisitsPoints =
            { heightForAge = [ ( 2, 0, 49 ), ( 7, 0, 50 ), ( 14, 0, 51 ), ( 42, 1, 55 ) ]
            , weightForAge = [ ( 2, 0, 3.1 ), ( 7, 0, 3.2 ), ( 14, 0, 3.5 ), ( 42, 1, 4.6 ) ]
            , weightForLengthAndHeight = [ ( 49, 49, 3.1 ), ( 50, 50, 3.2 ), ( 51, 51, 3.5 ), ( 55, 55, 4.6 ) ]
            , headCircumferenceForAge = [ ( 2, 34.5 ), ( 7, 35 ), ( 14, 35.5 ), ( 42, 38 ) ]
            }

        noPoints =
            { heightForAge = [], weightForAge = [], weightForLengthAndHeight = [], headCircumferenceForAge = [] }
    in
    describe "Earlier visits on the growth charts"
        [ test "all four earlier visits appear at the right ages on the growth charts" <|
            \_ -> points fourVisits |> Expect.equal fourVisitsPoints
        , test "whatever the order of the visits" <|
            \_ -> points (List.reverse fourVisits) |> Expect.equal fourVisitsPoints
        , test "with no earlier visits there are no points" <|
            \_ -> points [] |> Expect.equal noPoints
        , test "a visit on the day of birth is at age 0" <|
            \_ ->
                points [ aged 0 (Just 3) Nothing Nothing ]
                    |> Expect.equal { noPoints | weightForAge = [ ( 0, 0, 3 ) ] }
        , test "a visit at 23 months is at 23 months" <|
            \_ ->
                -- 2028-09-15, 701 days after the birth.
                points [ earlierVisit (Date.add Date.Months 23 birthDate) Nothing (Just 84) Nothing ]
                    |> Expect.equal { noPoints | heightForAge = [ ( 701, 23, 84 ) ] }
        , test "a visit with only a head circumference appears only on that chart" <|
            \_ ->
                points [ aged 7 Nothing Nothing (Just 35) ]
                    |> Expect.equal { noPoints | headCircumferenceForAge = [ ( 7, 35 ) ] }
        , test "a weight and a length from different visits give no weight-for-length point" <|
            \_ ->
                points [ aged 7 (Just 3.2) Nothing Nothing, aged 14 Nothing (Just 51) Nothing ]
                    |> Expect.equal { noPoints | weightForAge = [ ( 7, 0, 3.2 ) ], heightForAge = [ ( 14, 0, 51 ) ] }
        ]
