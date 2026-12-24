module Pages.HIV.Activity.Test exposing (all)

import App.Model
import AssocList as Dict
import Backend.Entities exposing (HIVEncounterId, IndividualEncounterParticipantId)
import Backend.HIVEncounter.Model
import Backend.IndividualEncounterParticipant.Model exposing (HIVOutcome(..))
import Backend.Measurement.Model exposing (HIVDiagnosisSign(..), HIVDiagnosticsValue, HIVMeasurements, TestResult(..))
import Backend.Model exposing (emptyModelIndexedDb)
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Pages.HIV.Activity.Model exposing (DiagnosticsForm, Model, Msg(..), emptyModel)
import Pages.HIV.Activity.Update exposing (update)
import Pages.HIV.Activity.Utils exposing (diagnosticsFormWithDefault, endEncounterDialogRequired, setResultPositive, setRunHIVTest, toDiagnosticsValue)
import Pages.Page exposing (Page(..), UserPage(..))
import RemoteData
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures
import Time


all : Test
all =
    describe "HIV Activity tests"
        [ diagnosticsCorrectionTest
        , endEncounterQuestionTest
        ]


currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2026 Time.Sep 22


emptyHIVMeasurements : HIVMeasurements
emptyHIVMeasurements =
    { diagnostics = Nothing
    , followUp = Nothing
    , healthEducation = Nothing
    , medication = Nothing
    , referral = Nothing
    , symptomReview = Nothing
    , treatmentReview = Nothing
    }


{-| Diagnostics is edited on a record that is already saved, so the form in
the page starts empty and every answer shown comes from the record. Each case
sends the messages the page sends: an answer, then Save, which asks to end the
encounter first when the patient is not diagnosed, then the confirmed save.
-}
diagnosticsCorrectionTest : Test
diagnosticsCorrectionTest =
    let
        encounterId =
            toEntityUuid "encounter"

        personId =
            toEntityUuid "person"

        participantId =
            toEntityUuid "participant"

        withSaved value =
            let
                measurement =
                    TestFixtures.wrapMeasurement currentDate value
            in
            ( { emptyModelIndexedDb
                | hivMeasurements =
                    Dict.singleton encounterId
                        (RemoteData.Success { emptyHIVMeasurements | diagnostics = measurement })
              }
            , measurement
            )

        -- The page's messages in order, the last being the confirmed save;
        -- what it sends to the app is returned.
        runOn value msgs =
            let
                ( db, measurement ) =
                    withSaved value

                step msg ( model, _ ) =
                    let
                        ( updated, _, appMsgs ) =
                            update currentDate encounterId db msg model
                    in
                    ( updated, appMsgs )
            in
            List.foldl step ( emptyModel, [] ) (msgs ++ [ SaveDiagnostics personId participantId False measurement ])
                |> Tuple.second

        -- The form the page shows after the given messages.
        shownAfter value msgs =
            let
                ( db, measurement ) =
                    withSaved value

                step msg model =
                    update currentDate encounterId db msg model
                        |> (\( updated, _, _ ) -> updated)
            in
            List.foldl step emptyModel msgs
                |> .diagnosticsData
                |> .form
                |> (\form -> diagnosticsFormWithDefault form (Maybe.map (Tuple.second >> .value) measurement))

        saved value =
            Backend.HIVEncounter.Model.SaveDiagnostics personId (Just (toEntityUuid "dummy-id")) value
                |> Backend.Model.MsgHIVEncounter encounterId
                |> App.Model.MsgIndexedDb

        closed =
            [ Backend.IndividualEncounterParticipant.Model.CloseHIVSession HIVOutcomeNotDiagnosed
                |> Backend.Model.MsgIndividualEncounterParticipant participantId
                |> App.Model.MsgIndexedDb
            , App.Model.SetActivePage PinCodePage
            ]

        stayOpen =
            [ App.Model.SetActivePage <| UserPage <| HIVEncounterPage encounterId ]

        notReported signs testResult =
            { signs = EverySet.fromList signs
            , positiveResultDate = Nothing
            , testResult = testResult
            }

        testRunPositive =
            { signs = EverySet.singleton HIVTestRun
            , positiveResultDate = Just currentDate
            , testResult = Just TestPositive
            }

        askToEnd =
            SetEndEncounterDialogState True Nothing
    in
    describe "HIV Diagnostics: correcting a saved answer"
        [ test "a Positive corrected to test not run is saved without a result, and the participant is closed" <|
            \_ ->
                runOn testRunPositive [ SetDiagnosticsBoolInput setRunHIVTest False, askToEnd ]
                    |> Expect.equal (saved (notReported [] Nothing) :: closed)
        , test "a record with a result but no test run saves no result, and the participant is closed" <|
            \_ ->
                runOn (notReported [] (Just TestPositive)) [ askToEnd ]
                    |> Expect.equal (saved (notReported [] Nothing) :: closed)
        , test "repeating Yes on test run keeps the saved Positive, and the encounter stays open" <|
            \_ ->
                runOn testRunPositive [ SetDiagnosticsBoolInput setRunHIVTest True ]
                    |> Expect.equal (saved testRunPositive :: stayOpen)
        , test "repeating No on diagnosed positive keeps the saved Positive, and the encounter stays open" <|
            \_ ->
                runOn testRunPositive [ SetDiagnosticsBoolInput setResultPositive False ]
                    |> Expect.equal (saved testRunPositive :: stayOpen)
        , test "a saved Negative is kept when saved again, and the participant is closed" <|
            \_ ->
                runOn (notReported [ HIVTestRun ] (Just TestNegative)) [ askToEnd ]
                    |> Expect.equal (saved (notReported [ HIVTestRun ] (Just TestNegative)) :: closed)
        , -- A later message must not bring the withdrawn result back.
          test "answering test run No and then Yes asks for the result again" <|
            \_ ->
                shownAfter testRunPositive
                    [ SetDiagnosticsBoolInput setRunHIVTest False
                    , SetDiagnosticsBoolInput setRunHIVTest True
                    , SetDateSelectorState Nothing
                    ]
                    |> .testResult
                    |> Expect.equal Nothing
        , test "a new diagnosis of positive is saved without a test result" <|
            \_ ->
                let
                    form =
                        emptyModel.diagnosticsData.form
                in
                toDiagnosticsValue False
                    { form
                        | resultPositive = Just True
                        , positiveResultDate = Just currentDate
                        , testResult = Just TestNegative
                    }
                    |> Maybe.map .testResult
                    |> Expect.equal (Just Nothing)
        ]


{-| What the CHW does on the Diagnostics page. Save, Continue and Cancel are the
buttons; Reload drops everything the page remembers and keeps only the saved
record. Leaving the page and opening it again keeps the page's model, so it
needs no action of its own.
-}
type PageAction
    = Answer Msg
    | Cancel
    | Continue
    | Reload
    | Save


type alias DiagnosticsPage =
    { model : Model
    , saved : Maybe HIVDiagnosticsValue

    -- What the last action sent to the app.
    , appMsgs : List App.Model.Msg
    }


{-| Runs the actions the way the page does: the form shown is the answers given
over the saved record, Save asks the question or saves according to that form,
and a value sent for saving becomes the saved record.

The flag says whether the patient has a positive result from another visit.

-}
runPage : Bool -> Maybe HIVDiagnosticsValue -> List PageAction -> DiagnosticsPage
runPage positiveResultRecorded initiallySaved actions =
    let
        send msg page =
            let
                db =
                    { emptyModelIndexedDb
                        | hivMeasurements =
                            Dict.singleton questionEncounterId
                                (RemoteData.Success
                                    { emptyHIVMeasurements
                                        | diagnostics = Maybe.andThen (TestFixtures.wrapMeasurement currentDate) page.saved
                                    }
                                )
                    }

                ( model, _, appMsgs ) =
                    update currentDate questionEncounterId db msg page.model
            in
            { model = model
            , saved =
                List.filterMap savedValue appMsgs
                    |> List.head
                    |> Maybe.map Just
                    |> Maybe.withDefault page.saved
            , appMsgs = appMsgs
            }

        savedValue appMsg =
            case appMsg of
                App.Model.MsgIndexedDb (Backend.Model.MsgHIVEncounter _ (Backend.HIVEncounter.Model.SaveDiagnostics _ _ value)) ->
                    Just value

                _ ->
                    Nothing

        saveMsg page =
            Maybe.andThen (TestFixtures.wrapMeasurement currentDate) page.saved
                |> SaveDiagnostics (toEntityUuid "person") questionParticipantId positiveResultRecorded

        -- Same as the page: the answer that raised the question is cleared.
        clearAnswer form =
            if form.runHIVTest == Just False then
                { form | runHIVTest = Nothing, runHIVTestDirty = True }

            else
                { form | testResult = Nothing, testResultDirty = True }

        step action page =
            case action of
                Answer msg ->
                    send msg page

                Cancel ->
                    send (SetEndEncounterDialogState False (Just clearAnswer)) page

                Continue ->
                    send (saveMsg page) page

                Reload ->
                    { page | model = emptyModel, appMsgs = [] }

                Save ->
                    if endEncounterDialogRequired positiveResultRecorded (shownForm page) then
                        send (SetEndEncounterDialogState True Nothing) page

                    else
                        send (saveMsg page) page
    in
    List.foldl step { model = emptyModel, saved = initiallySaved, appMsgs = [] } actions


questionEncounterId : HIVEncounterId
questionEncounterId =
    toEntityUuid "encounter"


questionParticipantId : IndividualEncounterParticipantId
questionParticipantId =
    toEntityUuid "participant"


shownForm : DiagnosticsPage -> DiagnosticsForm
shownForm page =
    diagnosticsFormWithDefault page.model.diagnosticsData.form page.saved


questionShown : DiagnosticsPage -> Bool
questionShown page =
    page.model.diagnosticsData.showEndEncounterDialog


closesRecord : DiagnosticsPage -> Bool
closesRecord page =
    Backend.IndividualEncounterParticipant.Model.CloseHIVSession HIVOutcomeNotDiagnosed
        |> Backend.Model.MsgIndividualEncounterParticipant questionParticipantId
        |> App.Model.MsgIndexedDb
        |> (\closeMsg -> List.member closeMsg page.appMsgs)


{-| The question states that the patient has no HIV diagnosis, so it is asked
only when that is what the form says.
-}
endEncounterQuestionTest : Test
endEncounterQuestionTest =
    let
        otherDate =
            Date.fromCalendarDate 2025 Time.Mar 4

        value signs positiveResultDate testResult =
            { signs = EverySet.fromList signs
            , positiveResultDate = positiveResultDate
            , testResult = testResult
            }

        confirmDate =
            Answer (ConfirmPositiveResultDate otherDate True)

        correctDate =
            [ Answer (ConfirmPositiveResultDate otherDate False)
            , Answer (SetPositiveResultDate (Date.fromCalendarDate 2025 Time.Feb 1))
            ]

        reportPositive =
            [ Answer (SetDiagnosticsBoolInput setResultPositive True)
            , Answer (SetPositiveResultDate otherDate)
            ]

        reportNotPositive =
            Answer (SetDiagnosticsBoolInput setResultPositive False)

        notRun =
            [ reportNotPositive, Answer (SetDiagnosticsBoolInput setRunHIVTest False) ]

        testedWith result =
            [ reportNotPositive
            , Answer (SetDiagnosticsBoolInput setRunHIVTest True)
            , Answer (SetHIVTestResult result)
            ]

        -- Save goes through: no question, the record is stored, nothing closed.
        expectSavedAndOpen page =
            Expect.equal
                { asked = False, closes = False, saves = True }
                { asked = questionShown page, closes = closesRecord page, saves = not (List.isEmpty page.appMsgs) }

        savesWithoutAsking name recorded saved actions =
            test name <|
                \_ ->
                    runPage recorded saved actions
                        |> expectSavedAndOpen

        expectAsked page =
            Expect.equal
                { asked = True, sent = [] }
                { asked = questionShown page, sent = page.appMsgs }

        asks name saved actions =
            test name <|
                \_ ->
                    runPage False saved actions
                        |> expectAsked

        continueSavesAndCloses name answers expected =
            test name <|
                \_ ->
                    runPage False Nothing (answers ++ [ Save, Continue ])
                        |> (\page ->
                                Expect.equal
                                    { saved = Just expected, closes = True }
                                    { saved = page.saved, closes = closesRecord page }
                           )

        hiddenAfterContinue name answers =
            test name <|
                \_ ->
                    runPage False Nothing (answers ++ [ Save, Continue ])
                        |> questionShown
                        |> Expect.equal False

        cancelled answers =
            runPage False Nothing (answers ++ [ Save, Cancel ])
                |> (\page ->
                        { asked = questionShown page
                        , sent = page.appMsgs
                        , resultPositive = (shownForm page).resultPositive
                        , runHIVTest = (shownForm page).runHIVTest
                        , testResult = (shownForm page).testResult
                        }
                   )
    in
    describe "HIV Diagnostics: the question to close the encounter"
        [ describe "a patient with a positive result from another visit is not asked"
            [ savesWithoutAsking "first save, date confirmed" True Nothing [ confirmDate, Save ]
            , savesWithoutAsking "first save, date corrected" True Nothing (correctDate ++ [ Save ])
            , savesWithoutAsking "later save, date confirmed" True Nothing [ confirmDate, Save, Save ]
            , savesWithoutAsking "later save, date corrected" True Nothing (correctDate ++ [ Save, Save ])
            , savesWithoutAsking "later save after a reload, date confirmed" True Nothing [ confirmDate, Save, Reload, Save ]
            , savesWithoutAsking "later save after a reload, date corrected" True Nothing (correctDate ++ [ Save, Reload, Save ])
            , savesWithoutAsking "date confirmed and corrected on a later save" True Nothing ([ confirmDate, Save, Reload ] ++ correctDate ++ [ Save ])
            , -- The other visit's result can reach the device after Diagnostics
              -- was saved with a negative test.
              savesWithoutAsking "a Negative was saved before the other visit's result was known"
                True
                (Just (value [ HIVTestRun ] Nothing (Just TestNegative)))
                [ confirmDate, Save ]
            ]
        , describe "a patient reported as positive is not asked"
            [ savesWithoutAsking "first save" False Nothing (reportPositive ++ [ Save ])
            , savesWithoutAsking "saving again" False Nothing (reportPositive ++ [ Save, Save ])
            , savesWithoutAsking "saving again after a reload" False Nothing (reportPositive ++ [ Save, Reload, Save ])
            , savesWithoutAsking "saving again after a reload, date estimated"
                False
                (Just (value [ HIVResultPositiveReported, HIVResultDateEstimated ] (Just otherDate) Nothing))
                [ Save ]
            , -- A result left on the record does not outweigh the reported diagnosis.
              savesWithoutAsking "saving again a record that also holds a Negative"
                False
                (Just (value [ HIVResultPositiveReported ] (Just otherDate) (Just TestNegative)))
                [ Save ]
            , savesWithoutAsking "a saved Negative corrected to reported as positive"
                False
                (Just (value [ HIVTestRun ] Nothing (Just TestNegative)))
                (reportPositive ++ [ Save ])
            ]
        , describe "a positive result of a test run at this visit is not asked"
            [ savesWithoutAsking "first save" False Nothing (testedWith "positive" ++ [ Save ])
            , savesWithoutAsking "saving again" False Nothing (testedWith "positive" ++ [ Save, Save ])
            , savesWithoutAsking "saving again after a reload" False Nothing (testedWith "positive" ++ [ Save, Reload, Save ])
            ]
        , describe "a patient not reported as positive is asked"
            [ asks "no test is run" Nothing (notRun ++ [ Save ])
            , asks "the result is negative" Nothing (testedWith "negative" ++ [ Save ])
            , asks "the result is indeterminate" Nothing (testedWith "indeterminate" ++ [ Save ])
            , asks "no test was run, record without signs" (Just (value [] Nothing Nothing)) [ Save ]
            , asks "no test was run, record with the no signs value" (Just (value [ NoHIVDiagnosisSigns ] Nothing Nothing)) [ Save ]
            , asks "the saved result is negative" (Just (value [ HIVTestRun ] Nothing (Just TestNegative))) [ Save ]
            , asks "the saved result is indeterminate" (Just (value [ HIVTestRun ] Nothing (Just TestIndeterminate))) [ Save ]
            , asks "reported as positive corrected to not positive and no test"
                (Just (value [ HIVResultPositiveReported ] (Just otherDate) Nothing))
                (notRun ++ [ Save ])
            ]
        , describe "Continue saves and closes the record"
            [ continueSavesAndCloses "no test is run" notRun (value [] Nothing Nothing)
            , continueSavesAndCloses "the result is negative" (testedWith "negative") (value [ HIVTestRun ] Nothing (Just TestNegative))
            , continueSavesAndCloses "the result is indeterminate" (testedWith "indeterminate") (value [ HIVTestRun ] Nothing (Just TestIndeterminate))
            ]
        , describe "after Continue the question is not shown until the form is saved again"
            [ hiddenAfterContinue "no test is run" notRun
            , hiddenAfterContinue "the result is negative" (testedWith "negative")
            , hiddenAfterContinue "the result is indeterminate" (testedWith "indeterminate")
            , test "changing an answer after Continue does not show it" <|
                \_ ->
                    runPage False Nothing (notRun ++ [ Save, Continue, Answer (SetDiagnosticsBoolInput setRunHIVTest True) ])
                        |> questionShown
                        |> Expect.equal False
            , asks "saving again after Continue shows it" Nothing (notRun ++ [ Save, Continue, Save ])
            ]
        , describe "Cancel closes the question and clears the answer that raised it"
            [ test "no test is run" <|
                \_ ->
                    cancelled notRun
                        |> Expect.equal
                            { asked = False, sent = [], resultPositive = Just False, runHIVTest = Nothing, testResult = Nothing }
            , test "the result is negative" <|
                \_ ->
                    cancelled (testedWith "negative")
                        |> Expect.equal
                            { asked = False, sent = [], resultPositive = Just False, runHIVTest = Just True, testResult = Nothing }
            , test "the result is indeterminate" <|
                \_ ->
                    cancelled (testedWith "indeterminate")
                        |> Expect.equal
                            { asked = False, sent = [], resultPositive = Just False, runHIVTest = Just True, testResult = Nothing }
            ]
        ]
