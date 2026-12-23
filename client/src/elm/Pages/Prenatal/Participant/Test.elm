module Pages.Prenatal.Participant.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (HealthCenterId, IndividualEncounterParticipantId, PersonId)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterParticipantOutcome(..), IndividualEncounterType(..), IndividualParticipantInitiator(..), PregnancyOutcome(..), allPregnancyOutcome)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounter, PrenatalEncounterType(..), RecordPreganancyInitiator(..), emptyPrenatalEncounter)
import Date
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate)
import Pages.Page exposing (Page(..), UserPage(..))
import Pages.Prenatal.Participant.Model exposing (Model, Msg(..), emptyModel)
import Pages.Prenatal.Participant.View exposing (view)
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, text)
import TestFixtures exposing (testParticipant)
import Time exposing (Month(..))
import Translate exposing (translate)
import Translate.Model exposing (Language(..))


today : NominalDate
today =
    Date.fromCalendarDate 2026 Dec 1


yesterday : NominalDate
yesterday =
    Date.fromCalendarDate 2026 Nov 30


lastMonth : NominalDate
lastMonth =
    Date.fromCalendarDate 2026 Nov 1


personId : PersonId
personId =
    toEntityUuid "woman"


healthCenterId : HealthCenterId
healthCenterId =
    toEntityUuid "health-center"


pregnancyId : IndividualEncounterParticipantId
pregnancyId =
    toEntityUuid "pregnancy"


olderPregnancyId : IndividualEncounterParticipantId
olderPregnancyId =
    toEntityUuid "older-pregnancy"


{-| A pregnancy registered last month, with no end date and no outcome.
-}
openPregnancy : IndividualEncounterParticipant
openPregnancy =
    testParticipant lastMonth AntenatalEncounter


{-| The outcome is stored without an end date, so the page still counts the
pregnancy as active. For a CHW with no visit of her own, this is the only
stored shape in which the popup shows for a pregnancy that has an outcome.
-}
withOutcome : PregnancyOutcome -> IndividualEncounterParticipant
withOutcome outcome =
    { openPregnancy | outcome = Just (Pregnancy outcome) }


{-| Outcome recorded today through the app, which sets the end date as well.
-}
concludedToday : IndividualEncounterParticipant
concludedToday =
    { openPregnancy
        | endDate = Just today
        , dateConcluded = Just yesterday
        , outcome = Just (Pregnancy OutcomeLiveAtTerm)
    }


visit : PrenatalEncounterType -> NominalDate -> Maybe NominalDate -> PrenatalEncounter
visit encounterType startDate endDate =
    let
        encounter =
            emptyPrenatalEncounter pregnancyId startDate encounterType (Just healthCenterId)
    in
    { encounter | endDate = endDate }


type alias Pregnancies =
    List ( IndividualEncounterParticipantId, IndividualEncounterParticipant, List PrenatalEncounter )


dbWith : Pregnancies -> ModelIndexedDb
dbWith pregnancies =
    { emptyModelIndexedDb
        | individualParticipantsByPerson =
            List.map (\( id, pregnancy, _ ) -> ( id, pregnancy )) pregnancies
                |> Dict.fromList
                |> Success
                |> Dict.singleton personId
        , prenatalEncountersByParticipant =
            List.map
                (\( id, _, visits ) ->
                    ( id
                    , List.indexedMap
                        (\index encounter ->
                            ( toEntityUuid ("visit-" ++ String.fromInt index)
                            , { encounter | participant = id }
                            )
                        )
                        visits
                        |> Dict.fromList
                        |> Success
                    )
                )
                pregnancies
                |> Dict.fromList
    }


renderAs : Bool -> Model -> Pregnancies -> Query.Single Msg
renderAs isChw model pregnancies =
    view English today healthCenterId personId isChw InitiatorParticipantsPage (dbWith pregnancies) model
        |> Query.fromHtml


chwPage : Pregnancies -> Query.Single Msg
chwPage =
    renderAs True emptyModel


popupButton : String -> Query.Single Msg -> Query.Single Msg
popupButton label =
    Query.find [ class "open-pregnancy-popup" ]
        >> Query.find [ class "button", containing [ text label ] ]


documentOutcomeButton : Query.Single Msg -> Query.Single Msg
documentOutcomeButton =
    popupButton (translate English Translate.LabelDocumentPregnancyOutcome)


recordOutcomeButton : Query.Single Msg -> Query.Single Msg
recordOutcomeButton =
    Query.find [ class "button", containing [ text (translate English Translate.RecordPregnancyOutcome) ] ]


expectNoPopup : Query.Single Msg -> Expectation
expectNoPopup =
    Query.hasNot [ class "open-pregnancy-popup" ]


{-| Shown as disabled, and pressing it does nothing.
-}
expectDisabled : Query.Single Msg -> Expectation
expectDisabled =
    Expect.all
        [ Query.has [ class "disabled" ]
        , Event.simulate Event.click >> Event.toResult >> Expect.err
        ]


{-| Not shown as disabled, and pressing it opens the Pregnancy Outcome page.
-}
expectOpensOutcomePage : RecordPreganancyInitiator -> IndividualEncounterParticipantId -> Query.Single Msg -> Expectation
expectOpensOutcomePage initiator sessionId =
    Expect.all
        [ Query.hasNot [ class "disabled" ]
        , Event.simulate Event.click
            >> Event.expect (SetActivePage (UserPage (PregnancyOutcomePage initiator sessionId)))
        ]


expectBothDisabled : Pregnancies -> Expectation
expectBothDisabled =
    chwPage
        >> Expect.all
            [ documentOutcomeButton >> expectDisabled
            , recordOutcomeButton >> expectDisabled
            ]


expectBothEnabled : IndividualEncounterParticipantId -> Pregnancies -> Expectation
expectBothEnabled sessionId =
    chwPage
        >> Expect.all
            [ documentOutcomeButton >> expectOpensOutcomePage InitiatorWarningPopup sessionId
            , recordOutcomeButton >> expectOpensOutcomePage InitiatorParticipantPage sessionId
            ]


noEndedVisitCases : List ( String, List PrenatalEncounter )
noEndedVisitCases =
    [ ( "no visits at all", [] )
    , ( "a nurse visit opened today", [ visit NurseEncounter today Nothing ] )
    , ( "a nurse visit opened last month and never ended", [ visit NurseEncounter lastMonth Nothing ] )
    , ( "an open nurse postpartum visit", [ visit NursePostpartumEncounter yesterday Nothing ] )
    , ( "two nurse visits, both open"
      , [ visit NurseEncounter lastMonth Nothing, visit NurseEncounter yesterday Nothing ]
      )
    ]


endedVisitCases : List ( String, List PrenatalEncounter )
endedVisitCases =
    [ ( "a nurse visit ended last month", [ visit NurseEncounter lastMonth (Just lastMonth) ] )
    , ( "a nurse visit ended today", [ visit NurseEncounter today (Just today) ] )
    , ( "a nurse postpartum visit ended yesterday", [ visit NursePostpartumEncounter yesterday (Just yesterday) ] )
    , ( "an ended visit followed by an open one"
      , [ visit NurseEncounter lastMonth (Just lastMonth), visit NurseEncounter today Nothing ]
      )
    , ( "an open visit followed by an ended one"
      , [ visit NurseEncounter lastMonth Nothing, visit NurseEncounter yesterday (Just yesterday) ]
      )
    ]


noEndedVisitTest : Test
noEndedVisitTest =
    describe "When no visit of the pregnancy has ended, 'No - document pregnancy outcome' is shown as disabled"
        (List.map
            (\( label, visits ) ->
                test label <|
                    \_ ->
                        chwPage [ ( pregnancyId, openPregnancy, visits ) ]
                            |> documentOutcomeButton
                            |> expectDisabled
            )
            noEndedVisitCases
            ++ [ test "ended visits of an older, concluded pregnancy do not count" <|
                    \_ ->
                        chwPage
                            [ ( pregnancyId, openPregnancy, [ visit NurseEncounter yesterday Nothing ] )
                            , olderConcludedPregnancy
                            ]
                            |> documentOutcomeButton
                            |> expectDisabled
               ]
        )


{-| Registered in 2024 and concluded in 2025, with an ended nurse visit.
-}
olderConcludedPregnancy : ( IndividualEncounterParticipantId, IndividualEncounterParticipant, List PrenatalEncounter )
olderConcludedPregnancy =
    let
        registered =
            Date.fromCalendarDate 2024 Sep 1

        concluded =
            Date.fromCalendarDate 2025 Mar 1

        pregnancy =
            testParticipant registered AntenatalEncounter
    in
    ( olderPregnancyId
    , { pregnancy | endDate = Just concluded, outcome = Just (Pregnancy OutcomeLiveAtTerm) }
    , [ visit NurseEncounter registered (Just registered) ]
    )


outcomeRecordedTest : Test
outcomeRecordedTest =
    describe "When the outcome of the pregnancy is already recorded, the button is shown as disabled"
        (List.map
            (\outcome ->
                test ("a visit has ended, outcome " ++ translate English (Translate.PregnancyOutcome outcome)) <|
                    \_ ->
                        chwPage [ ( pregnancyId, withOutcome outcome, [ visit NurseEncounter lastMonth (Just lastMonth) ] ) ]
                            |> documentOutcomeButton
                            |> expectDisabled
            )
            allPregnancyOutcome
            ++ [ test "no visit has ended" <|
                    \_ ->
                        chwPage [ ( pregnancyId, withOutcome OutcomeLiveAtTerm, [ visit NurseEncounter lastMonth Nothing ] ) ]
                            |> documentOutcomeButton
                            |> expectDisabled
               ]
        )


enabledTest : Test
enabledTest =
    describe "When a visit of the pregnancy has ended and no outcome is recorded, the button is enabled and opens the Pregnancy Outcome page"
        (List.map
            (\( label, visits ) ->
                test label <|
                    \_ ->
                        chwPage [ ( pregnancyId, openPregnancy, visits ) ]
                            |> documentOutcomeButton
                            |> expectOpensOutcomePage InitiatorWarningPopup pregnancyId
            )
            endedVisitCases
            ++ [ test "the pregnancy has an end date but no outcome" <|
                    \_ ->
                        chwPage
                            [ ( pregnancyId
                              , { openPregnancy | endDate = Just yesterday }
                              , [ visit NurseEncounter lastMonth (Just lastMonth) ]
                              )
                            ]
                            |> documentOutcomeButton
                            |> expectOpensOutcomePage InitiatorWarningPopup pregnancyId
               , test "it opens the page for the open pregnancy, not for an older concluded one" <|
                    \_ ->
                        chwPage
                            [ olderConcludedPregnancy
                            , ( pregnancyId, openPregnancy, [ visit NurseEncounter lastMonth (Just lastMonth) ] )
                            ]
                            |> documentOutcomeButton
                            |> expectOpensOutcomePage InitiatorWarningPopup pregnancyId
               ]
        )


enabledTogetherTest : Test
enabledTogetherTest =
    describe "The button in the popup and the Record Pregnancy Outcome button on the page are always enabled or disabled together"
        (List.map
            (\( label, visits ) ->
                test ("both disabled: " ++ label) <|
                    \_ -> expectBothDisabled [ ( pregnancyId, openPregnancy, visits ) ]
            )
            noEndedVisitCases
            ++ List.map
                (\( label, visits ) ->
                    test ("both enabled: " ++ label) <|
                        \_ -> expectBothEnabled pregnancyId [ ( pregnancyId, openPregnancy, visits ) ]
                )
                endedVisitCases
            ++ List.map
                (\( label, visits ) ->
                    test ("both disabled, outcome recorded: " ++ label) <|
                        \_ -> expectBothDisabled [ ( pregnancyId, withOutcome OutcomeLiveAtTerm, visits ) ]
                )
                (noEndedVisitCases ++ endedVisitCases)
        )


{-| The page's own button where there is no popup to compare it with.
-}
pageButtonTest : Test
pageButtonTest =
    describe "Record Pregnancy Outcome button without the popup"
        [ test "CHW: pregnancy concluded today in her postpartum visit shows no popup, and the button is disabled" <|
            \_ ->
                chwPage
                    [ ( pregnancyId
                      , concludedToday
                      , [ visit NurseEncounter lastMonth (Just lastMonth), visit ChwPostpartumEncounter today Nothing ]
                      )
                    ]
                    |> Expect.all [ expectNoPopup, recordOutcomeButton >> expectDisabled ]
        , test "CHW: pregnancy with an ended CHW visit shows no popup, and the button is enabled" <|
            \_ ->
                chwPage [ ( pregnancyId, openPregnancy, [ visit ChwFirstEncounter lastMonth (Just lastMonth) ] ) ]
                    |> Expect.all
                        [ expectNoPopup
                        , recordOutcomeButton >> expectOpensOutcomePage InitiatorParticipantPage pregnancyId
                        ]
        , test "CHW: without a pregnancy there is no popup, and the button is disabled" <|
            \_ ->
                chwPage []
                    |> Expect.all [ expectNoPopup, recordOutcomeButton >> expectDisabled ]
        , test "nurse: no popup, and the button is disabled when no visit has ended" <|
            \_ ->
                renderAs False emptyModel [ ( pregnancyId, openPregnancy, [ visit NurseEncounter lastMonth Nothing ] ) ]
                    |> Expect.all [ expectNoPopup, recordOutcomeButton >> expectDisabled ]
        , test "nurse: no popup, and the button is enabled when a visit has ended" <|
            \_ ->
                renderAs False emptyModel [ ( pregnancyId, openPregnancy, [ visit NurseEncounter lastMonth (Just lastMonth) ] ) ]
                    |> Expect.all
                        [ expectNoPopup
                        , recordOutcomeButton >> expectOpensOutcomePage InitiatorParticipantPage pregnancyId
                        ]
        , test "nurse: the button is disabled when the outcome is recorded" <|
            \_ ->
                renderAs False emptyModel [ ( pregnancyId, withOutcome OutcomeLiveAtTerm, [ visit NurseEncounter lastMonth (Just lastMonth) ] ) ]
                    |> recordOutcomeButton
                    |> expectDisabled
        ]


yesTest : Test
yesTest =
    let
        expectYesCloses pregnancy visits =
            chwPage [ ( pregnancyId, pregnancy, visits ) ]
                |> popupButton (translate English Translate.Yes)
                |> Expect.all
                    [ Query.hasNot [ class "disabled" ]
                    , Event.simulate Event.click >> Event.expect CloseWarningPopup
                    ]
    in
    describe "'Yes' closes the popup, as today"
        [ test "when no visit has ended" <|
            \_ -> expectYesCloses openPregnancy [ visit NurseEncounter lastMonth Nothing ]
        , test "when a visit has ended" <|
            \_ -> expectYesCloses openPregnancy [ visit NurseEncounter lastMonth (Just lastMonth) ]
        , test "when the outcome is recorded" <|
            \_ -> expectYesCloses (withOutcome OutcomeLiveAtTerm) [ visit NurseEncounter lastMonth (Just lastMonth) ]
        , test "once closed, the popup is not shown" <|
            \_ ->
                renderAs True { emptyModel | showWarningPopup = False } [ ( pregnancyId, openPregnancy, [ visit NurseEncounter lastMonth Nothing ] ) ]
                    |> expectNoPopup
        ]


all : Test
all =
    describe "Antenatal participant page tests"
        [ noEndedVisitTest
        , outcomeRecordedTest
        , enabledTest
        , enabledTogetherTest
        , pageButtonTest
        , yesTest
        ]
