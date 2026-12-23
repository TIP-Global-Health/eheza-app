module Pages.Prenatal.Participant.View exposing (view)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (..)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterType(..), IndividualParticipantInitiator(..), emptyIndividualEncounterParticipant)
import Backend.Model exposing (ModelIndexedDb)
import Backend.PrenatalEncounter.Model
    exposing
        ( PrenatalEncounter
        , PrenatalEncounterPostCreateDestination(..)
        , PrenatalEncounterType(..)
        , RecordPreganancyInitiator(..)
        , emptyPrenatalEncounter
        )
import Gizra.Html exposing (emptyNode)
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Maybe.Extra exposing (isJust)
import Pages.Page exposing (Page(..), UserPage(..))
import Pages.Prenatal.Encounter.Utils exposing (generatePostCreateDestination, getPrenatalEncountersForParticipantDesc)
import Pages.Prenatal.Participant.Model exposing (Model, Msg(..))
import Pages.Prenatal.Participant.Utils exposing (resolveChwVisitButtons, resolveNurseVisitButtons, resolveShownPregnancy)
import RemoteData exposing (RemoteData(..))
import Translate exposing (Language, TranslationId, translate)
import Utils.Html exposing (viewModal)
import Utils.WebData exposing (viewWebData)


view : Language -> NominalDate -> HealthCenterId -> PersonId -> Bool -> IndividualParticipantInitiator -> ModelIndexedDb -> Model -> Html Msg
view language currentDate selectedHealthCenter id isChw initiator db model =
    let
        prenatalSessions =
            Dict.get id db.individualParticipantsByPerson
                |> Maybe.withDefault NotAsked
    in
    div
        [ class "wrap wrap-alt-2 page-participant individual prenatal" ]
        [ viewHeader language isChw initiator
        , div
            [ class "ui full segment" ]
            [ viewWebData language (viewActions language currentDate selectedHealthCenter id isChw db model) identity prenatalSessions
            ]
        ]


viewHeader : Language -> Bool -> IndividualParticipantInitiator -> Html Msg
viewHeader language isChw initiator =
    let
        goBackPage =
            case initiator of
                InitiatorParticipantsPage ->
                    IndividualEncounterParticipantsPage AntenatalEncounter

                InitiatorPatientRecord patientRecordInitiator personId ->
                    PatientRecordPage patientRecordInitiator personId
    in
    div
        [ class "ui basic segment head" ]
        [ h1
            [ class "ui header" ]
            [ text <| translate language <| Translate.IndividualEncounterLabel AntenatalEncounter isChw ]
        , span
            [ class "link-back"
            , onClick <| SetActivePage <| UserPage goBackPage
            ]
            [ span [ class "icon-back" ] [] ]
        ]


viewActions :
    Language
    -> NominalDate
    -> HealthCenterId
    -> PersonId
    -> Bool
    -> ModelIndexedDb
    -> Model
    -> Dict IndividualEncounterParticipantId IndividualEncounterParticipant
    -> Html Msg
viewActions language currentDate selectedHealthCenter id isChw db model prenatalSessions =
    let
        shownPregnancy =
            resolveShownPregnancy currentDate isChw (getPrenatalEncountersForParticipantDesc db) prenatalSessions

        maybeSessionId =
            Maybe.map .sessionId shownPregnancy

        allEncounters =
            Maybe.map .encounters shownPregnancy
                |> Maybe.withDefault []

        -- A kept pregnancy already holds its outcome.
        pregnancyKeptForPostpartumVisit =
            Maybe.map .keptForPostpartumVisit shownPregnancy
                |> Maybe.withDefault False

        ( nurseEncounters, chwEncounters ) =
            List.partition
                (\( _, encouter ) ->
                    List.member encouter.encounterType [ NurseEncounter, NursePostpartumEncounter ]
                )
                allEncounters

        completedEncounts =
            List.filter (\( _, encounter ) -> isJust encounter.endDate) allEncounters

        recordPrenatalOutcomeButton =
            viewButton language
                navigateToPregnancyOutcomeActionForButton
                Translate.RecordPregnancyOutcome
                (List.isEmpty navigateToPregnancyOutcomeActionForButton)

        navigateToPregnancyOutcomeActionForButton =
            navigateToPregnancyOutcomeAction InitiatorParticipantPage

        navigateToPregnancyOutcomeAction destinationPage =
            if not (List.isEmpty completedEncounts) && not pregnancyKeptForPostpartumVisit then
                maybeSessionId
                    |> Maybe.map
                        (Pages.Page.PregnancyOutcomePage destinationPage
                            >> UserPage
                            >> SetActivePage
                            >> onClick
                            >> List.singleton
                        )
                    |> Maybe.withDefault []

            else
                []

        label =
            p [ class "label-visit" ] [ text <| translate language <| Translate.IndividualEncounterSelectVisit AntenatalEncounter isChw ]

        encounterTypeSpecificButtons =
            if isChw then
                let
                    hasNurseEncounter =
                        not <| List.isEmpty nurseEncounters
                in
                viewActionsForChw language currentDate selectedHealthCenter id maybeSessionId chwEncounters hasNurseEncounter

            else
                viewActionsForNurse language currentDate selectedHealthCenter id maybeSessionId nurseEncounters

        recordPregnancyOutcomeSection =
            [ div [ class "separator" ] []
            , p [ class "label-pregnancy-concluded" ] [ text <| translate language Translate.PregnancyConcludedLabel ]
            , recordPrenatalOutcomeButton
            ]

        showWarningPopup =
            isChw && model.showWarningPopup && isJust maybeSessionId && List.isEmpty chwEncounters

        popup =
            if showWarningPopup then
                viewModal <|
                    warningPopup language
                        (navigateToPregnancyOutcomeAction InitiatorWarningPopup)

            else
                emptyNode
    in
    [ label, popup ]
        ++ encounterTypeSpecificButtons
        ++ recordPregnancyOutcomeSection
        |> div []


warningPopup : Language -> List (Attribute Msg) -> Maybe (Html Msg)
warningPopup language navigateToPregnancyOutcomeAction =
    Just <|
        div [ class "ui active modal open-pregnancy-popup" ]
            [ div [ class "content" ]
                [ div [ class "popup-heading-wrapper" ]
                    [ img [ src "assets/images/exclamation-red.png" ] []
                    , div [ class "popup-heading warning" ] [ text <| translate language Translate.Warning ++ "!" ]
                    ]
                , div [ class "popup-action" ] [ text <| translate language Translate.LabelOnePregnancyEpisodeOpen ++ "." ]
                , div [ class "popup-action" ] [ text <| translate language Translate.LabelSeenHealthcareProviderForPregnancy ++ "?" ]
                ]
            , div
                [ class "actions" ]
                [ div [ class "two ui buttons" ]
                    [ button
                        [ class "ui primary fluid button"
                        , onClick CloseWarningPopup
                        ]
                        [ text <| translate language Translate.Yes ]
                    , button
                        ([ class "ui primary fluid button"
                         , classList [ ( "disabled", List.isEmpty navigateToPregnancyOutcomeAction ) ]
                         ]
                            ++ navigateToPregnancyOutcomeAction
                        )
                        [ text <| translate language Translate.LabelDocumentPregnancyOutcome ]
                    ]
                ]
            ]


viewActionsForNurse :
    Language
    -> NominalDate
    -> HealthCenterId
    -> PersonId
    -> Maybe IndividualEncounterParticipantId
    -> List ( PrenatalEncounterId, PrenatalEncounter )
    -> List (Html Msg)
viewActionsForNurse language currentDate selectedHealthCenter id maybeSessionId encounters =
    let
        buttons =
            resolveNurseVisitButtons currentDate encounters

        -- An open visit is resumed. Otherwise a new visit is created for the
        -- prenatal session; without one, a new session only when allowed.
        visitButtonAction visitToResume encounterType mayCreateSession =
            Maybe.map navigateToEncounterAction visitToResume
                |> Maybe.withDefault
                    (Maybe.map
                        (\sessionId ->
                            createNewEncounterMsg currentDate selectedHealthCenter sessionId encounterType DestinationEncounterPage
                        )
                        maybeSessionId
                        |> Maybe.withDefault
                            (if mayCreateSession then
                                createNewSessionMsg currentDate selectedHealthCenter id encounterType

                             else
                                []
                            )
                    )
    in
    [ viewButton language
        (visitButtonAction buttons.visitToResume NurseEncounter True)
        (Translate.IndividualEncounterFirstVisit Backend.IndividualEncounterParticipant.Model.AntenatalEncounter)
        (not buttons.firstVisitEnabled)
    , viewButton language
        (visitButtonAction buttons.visitToResume NurseEncounter False)
        (Translate.IndividualEncounterSubsequentVisit Backend.IndividualEncounterParticipant.Model.AntenatalEncounter)
        (not buttons.subsequentVisitEnabled)
    , viewButton language
        (visitButtonAction buttons.postpartumVisitToResume NursePostpartumEncounter True)
        (Translate.PrenatalEncounterType NursePostpartumEncounter)
        (not buttons.postpartumVisitEnabled)
    ]


viewActionsForChw :
    Language
    -> NominalDate
    -> HealthCenterId
    -> PersonId
    -> Maybe IndividualEncounterParticipantId
    -> List ( PrenatalEncounterId, PrenatalEncounter )
    -> Bool
    -> List (Html Msg)
viewActionsForChw language currentDate selectedHealthCenter id maybeSessionId encounters hasNurseEncounter =
    let
        buttons =
            resolveChwVisitButtons currentDate encounters

        encounterTypeButtonAction encounterType =
            buttons.visitToResume
                -- If there's an active encounter, navigate to it.
                |> Maybe.map navigateToEncounterAction
                |> Maybe.withDefault
                    (maybeSessionId
                        |> Maybe.map
                            -- If prenatal session exists, create new encounter for it.
                            (\sessionId ->
                                let
                                    postCreateDestination =
                                        generatePostCreateDestination encounterType hasNurseEncounter
                                in
                                createNewEncounterMsg currentDate selectedHealthCenter sessionId encounterType postCreateDestination
                            )
                        |> Maybe.withDefault
                            -- Prenatal session does not exist. Create it, if it's a first or postpartum encounter.
                            (if encounterType == ChwFirstEncounter || encounterType == ChwPostpartumEncounter then
                                createNewSessionMsg currentDate selectedHealthCenter id encounterType

                             else
                                -- There must be a session, as this is not the first encounter.
                                []
                            )
                    )

        createFirstEncounterButton =
            viewButton language
                (encounterTypeButtonAction ChwFirstEncounter)
                (Translate.PrenatalEncounterType ChwFirstEncounter)
                (not buttons.firstVisitEnabled)

        createSubsequentEncounterButton =
            viewButton language
                (encounterTypeButtonAction buttons.subsequentVisitType)
                (Translate.IndividualEncounterSubsequentVisit Backend.IndividualEncounterParticipant.Model.AntenatalEncounter)
                (not buttons.subsequentVisitEnabled)

        createPostpartumEncounterButton =
            viewButton language
                (encounterTypeButtonAction ChwPostpartumEncounter)
                (Translate.PrenatalEncounterType ChwPostpartumEncounter)
                (not buttons.postpartumVisitEnabled)
    in
    [ createFirstEncounterButton
    , createSubsequentEncounterButton
    , createPostpartumEncounterButton
    ]


createNewSessionMsg : NominalDate -> HealthCenterId -> PersonId -> PrenatalEncounterType -> List (Attribute Msg)
createNewSessionMsg currentDate selectedHealthCenter personId encounterType =
    emptyIndividualEncounterParticipant currentDate personId Backend.IndividualEncounterParticipant.Model.AntenatalEncounter selectedHealthCenter
        |> Backend.Model.PostIndividualEncounterParticipant (Backend.IndividualEncounterParticipant.Model.AntenatalData encounterType)
        |> MsgBackend
        |> onClick
        |> List.singleton


createNewEncounterMsg : NominalDate -> HealthCenterId -> IndividualEncounterParticipantId -> PrenatalEncounterType -> PrenatalEncounterPostCreateDestination -> List (Attribute Msg)
createNewEncounterMsg currentDate selectedHealthCenter sessionId encounterType postCreateDestination =
    emptyPrenatalEncounter sessionId currentDate encounterType (Just selectedHealthCenter)
        |> Backend.Model.PostPrenatalEncounter postCreateDestination
        |> MsgBackend
        |> onClick
        |> List.singleton


navigateToEncounterAction : PrenatalEncounterId -> List (Attribute Msg)
navigateToEncounterAction encounterId =
    Pages.Page.PrenatalEncounterPage encounterId
        |> UserPage
        |> SetActivePage
        |> onClick
        |> List.singleton


viewButton : Language -> List (Attribute Msg) -> TranslationId -> Bool -> Html Msg
viewButton language action lablelTransId disabled =
    let
        attributes =
            [ class "ui primary button"
            , classList [ ( "disabled", disabled ) ]
            ]
                ++ action
    in
    div attributes
        [ div [ class "button-label" ]
            [ text <| translate language lablelTransId ]
        , div [ class "icon-back" ] []
        ]
