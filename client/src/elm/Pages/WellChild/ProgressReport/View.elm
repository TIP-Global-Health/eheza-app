module Pages.WellChild.ProgressReport.View exposing
    ( assembleProgresReportData
    , distributeByListIndex
    , generatePartitionedWarningEntries
    , generateUniversalInterventionsValues
    , heightCellValuesByAgeInMonths
    , malnutritionTreatmentsByAgeInMonthsFromQuestionnaires
    , resolveDateOfLastNutritionAssessment
    , resolveLastDayForMonthX
    , view
    , viewNutritionSigns
    , viewProgressReport
    , weightCellValuesByAgeInMonths
    )

import AssocList as Dict exposing (Dict)
import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..), AcuteIllnessProgressReportInitiator(..))
import Backend.Entities exposing (..)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant)
import Backend.Measurement.Model exposing (..)
import Backend.Measurement.Utils exposing (getMeasurementDateMeasuredFunc, getMeasurementValueFunc, headCircumferenceTakenValue, mergeEarlierVisits, muacIndicationForChild, nutritionAssessmentToComparable)
import Backend.Model exposing (ModelIndexedDb)
import Backend.NutritionEncounter.Model exposing (NutritionEncounter)
import Backend.NutritionEncounter.Utils
    exposing
        ( generateIndividualChildScoreboardMeasurementsForChild
        , generateIndividualNutritionMeasurementsForChild
        , getNewbornExamPregnancySummary
        , getNutritionEncountersForPerson
        , getWellChildEncountersForPerson
        )
import Backend.PatientRecord.Model
import Backend.Person.Model exposing (Initiator(..), Person)
import Backend.Person.Utils exposing (ageInMonths, getHealthCenterName, graduatingAgeInMonth, personAgeInMonthsReached)
import Backend.PrenatalEncounter.Utils exposing (eddToLmpDate)
import Backend.Relationship.Model exposing (MyRelatedBy(..))
import Backend.Utils exposing (ncdaEnabled)
import Backend.WellChildEncounter.Model
    exposing
        ( EncounterWarning(..)
        , PediatricCareMilestone(..)
        , WellChildEncounter
        , ecdMilestoneWarnings
        , hasWarningFrom
        , headCircumferenceWarnings
        , pediatricCareMilestones
        )
import Components.ReportToWhatsAppDialog.Model
import Components.ReportToWhatsAppDialog.Utils
import Components.ReportToWhatsAppDialog.View
import Date
import EverySet exposing (EverySet)
import Gizra.Html exposing (emptyNode, showIf)
import Gizra.NominalDate exposing (NominalDate, diffMonths, diffWeeks, formatDDMMYYYY)
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import List.Extra
import Maybe.Extra exposing (isJust, isNothing)
import Measurement.Model exposing (VaccinationProgressDict)
import Measurement.Utils
    exposing
        ( bornUnderweightByBirthWeight
        , generateFutureVaccinationsData
        , generateGroupNutritionAssessmentEntries
        , generateIndividualNutritionAssessmentEntries
        , generateVaccinationProgressDictByChildScoreboard
        , generateVaccinationProgressDictByWellChild
        , getPreviousMeasurements
        , mergeVaccinationProgressDicts
        , resolveChildANCPregnancyData
        )
import Pages.AcuteIllness.Participant.Utils exposing (isAcuteIllnessActive)
import Pages.Nutrition.Activity.View exposing (translateNutritionAssement)
import Pages.Page exposing (Page(..), SessionPage(..), UserPage(..))
import Pages.Report.Model exposing (DiagnosisMode(..), PaneEntryStatus(..), ReportTab(..))
import Pages.Report.Utils
    exposing
        ( diagnosisEntryStatusToString
        , earlierVisitsChartData
        , getAcuteIllnessEncountersForParticipant
        )
import Pages.Report.View exposing (viewAcuteIllnessDiagnosisEntry, viewEntries)
import Pages.Utils
    exposing
        ( viewConfirmationDialog
        , viewEncounterActionButton
        , viewEndEncounterButton
        , viewEndEncounterMenuForProgressReport
        , viewPaneHeading
        , viewPersonInfoPane
        , viewStartEncounterButton
        )
import Pages.WellChild.Activity.Utils
    exposing
        ( expectedECDSignsOnMilestone
        , generateCompletedECDSigns
        , mandatoryNutritionAssessmentTasksCompleted
        , resolveFirstEncounterDateAfterMilestone
        )
import Pages.WellChild.Activity.View exposing (viewVaccinationOverview)
import Pages.WellChild.Encounter.Model exposing (AssembledData)
import Pages.WellChild.Encounter.Utils
    exposing
        ( allowEndingEncounter
        , generateAssembledData
        , pediatricCareMilestoneToComparable
        , resolveDateForPediatricCareMilestone
        , resolvePediatricCareMilestoneOnDate
        )
import Pages.WellChild.Encounter.View exposing (partitionActivities)
import Pages.WellChild.ProgressReport.Model exposing (BottomActionData, ECDStatus(..), Model, Msg(..), NCDAANCNewbornItem(..), NCDACellValue(..), NCDAFillTheBlanksItem(..), NCDANutritionBehaviorItem(..), NCDATargetedInterventionsItem(..), NCDAUniversalInterventionsItem(..), WellChildProgressReportInitiator(..))
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (fromEntityUuid)
import SyncManager.Model exposing (Site(..), SiteFeature)
import Translate exposing (TranslationId, translate, translateText)
import Translate.Model exposing (Language)
import Utils.Html exposing (viewModal)
import Utils.NominalDate
    exposing
        ( sortByDateDesc
        , sortDatesDesc
        , sortEncounterTuplesDesc
        , sortTuplesByDate
        , sortTuplesByDateDesc
        )
import Utils.WebData exposing (viewWebData)
import ZScore.Model exposing (Centimetres(..), Days, Kilograms(..), Length(..), Months(..), ZScore)
import ZScore.Utils exposing (diffDays, zScoreLengthHeightForAge, zScoreWeightForAge)
import ZScore.View


view :
    Language
    -> NominalDate
    -> ZScore.Model.Model
    -> Site
    -> EverySet SiteFeature
    -> WellChildEncounterId
    -> Bool
    -> ModelIndexedDb
    -> Model
    -> Html Msg
view language currentDate zscores site features id isChw db model =
    let
        encounter =
            Dict.get id db.wellChildEncounters
                |> Maybe.withDefault NotAsked

        participant =
            RemoteData.andThen
                (\encounter_ ->
                    Dict.get encounter_.participant db.individualParticipants
                        |> Maybe.withDefault NotAsked
                )
                encounter

        childData =
            participant
                |> RemoteData.andThen
                    (\participant_ ->
                        Dict.get participant_.person db.people
                            |> Maybe.withDefault NotAsked
                            |> RemoteData.map (\child_ -> ( participant_.person, child_ ))
                    )

        assembledData =
            generateAssembledData site id db
                |> RemoteData.toMaybe

        ( bottomActionData, mandatoryNutritionAssessmentMeasurementsTaken ) =
            Maybe.map
                (\assembled ->
                    let
                        ( _, pendingActivities ) =
                            partitionActivities currentDate zscores site features isChw db assembled
                    in
                    ( Just
                        { showEndEncounterDialog = model.showEndEncounterDialog
                        , allowEndEncounter = allowEndingEncounter currentDate pendingActivities assembled
                        , closeEncounterMsg = CloseEncounter id
                        , setEndEncounterDialogStateMsg = SetEndEncounterDialogState
                        , startEncounterMsg = NoOp
                        }
                    , mandatoryNutritionAssessmentTasksCompleted currentDate assembled
                    )
                )
                assembledData
                |> Maybe.withDefault ( Nothing, False )

        initiator =
            InitiatorWellChild id

        componentsConfig =
            Just { setReportComponentsMsg = SetReportComponents }
    in
    viewWebData language
        (viewProgressReport language
            currentDate
            zscores
            site
            features
            initiator
            mandatoryNutritionAssessmentMeasurementsTaken
            db
            model.diagnosisMode
            model.reportToWhatsAppDialog
            model.activeTab
            SetActivePage
            SetActiveTab
            SetDiagnosisMode
            MsgReportToWhatsAppDialog
            componentsConfig
            model.components
            bottomActionData
        )
        identity
        childData


viewProgressReport :
    Language
    -> NominalDate
    -> ZScore.Model.Model
    -> Site
    -> EverySet SiteFeature
    -> WellChildProgressReportInitiator
    -> Bool
    -> ModelIndexedDb
    -> DiagnosisMode
    -> Components.ReportToWhatsAppDialog.Model.Model
    -> ReportTab
    -> (Page -> msg)
    -> (ReportTab -> msg)
    -> (DiagnosisMode -> msg)
    -> (Components.ReportToWhatsAppDialog.Model.Msg msg -> msg)
    -> Maybe (Components.ReportToWhatsAppDialog.Model.ReportComponentsConfig msg)
    -> Maybe (EverySet Components.ReportToWhatsAppDialog.Model.ReportComponentWellChild)
    -> Maybe (BottomActionData msg)
    -> ( PersonId, Person )
    -> Html msg
viewProgressReport language currentDate zscores site features initiator mandatoryNutritionAssessmentMeasurementsTaken db diagnosisMode reportToWhatsAppDialog activeTab setActivePageMsg setActiveTabMsg setDiagnosisModeMsg msgReportToWhatsAppDialogMsg componentsConfig selectedComponents bottomActionData ( childId, child ) =
    let
        content =
            case activeTab of
                TabSPVReport ->
                    viewContent language
                        currentDate
                        zscores
                        site
                        initiator
                        mandatoryNutritionAssessmentMeasurementsTaken
                        db
                        diagnosisMode
                        reportToWhatsAppDialog
                        setActivePageMsg
                        setDiagnosisModeMsg
                        msgReportToWhatsAppDialogMsg
                        componentsConfig
                        selectedComponents
                        ( childId, child )

                TabNCDAScoreboard ->
                    viewNCDAScorecard language currentDate zscores site ( childId, child ) db

        tabs =
            if ncdaEnabled features then
                viewTabs language setActiveTabMsg activeTab

            else
                emptyNode

        actions =
            if isNothing selectedComponents then
                viewActions language features initiator activeTab msgReportToWhatsAppDialogMsg bottomActionData

            else
                -- Actions are hidden when viewing for sharing via WhatsApp.
                []
    in
    div [ class "page-report well-child" ]
        [ viewHeader language initiator diagnosisMode setActivePageMsg setDiagnosisModeMsg
        , tabs
        , div
            [ class "ui report unstackable items"
            , Html.Attributes.id "report-content"
            ]
          <|
            content
                ++ actions
        ]


viewHeader : Language -> WellChildProgressReportInitiator -> DiagnosisMode -> (Page -> msg) -> (DiagnosisMode -> msg) -> Html msg
viewHeader language initiator diagnosisMode setActivePageMsg setDiagnosisModeMsg =
    let
        label =
            case initiator of
                Pages.WellChild.ProgressReport.Model.InitiatorPatientRecord _ _ ->
                    Translate.PatientRecord

                _ ->
                    Translate.ProgressReport

        goBackAction =
            if diagnosisMode == ModeCompletedDiagnosis then
                setDiagnosisModeMsg ModeActiveDiagnosis

            else
                let
                    targetPage =
                        case initiator of
                            InitiatorNutritionIndividual nutritionEncounterId ->
                                UserPage (NutritionEncounterPage nutritionEncounterId)

                            InitiatorWellChild wellChildEncounterId ->
                                UserPage (WellChildEncounterPage wellChildEncounterId)

                            InitiatorNutritionGroup sessionId personId ->
                                UserPage (SessionPage sessionId (ChildPage personId))

                            Pages.WellChild.ProgressReport.Model.InitiatorPatientRecord patientRecordInitiator _ ->
                                case patientRecordInitiator of
                                    Backend.PatientRecord.Model.InitiatorParticipantDirectory ->
                                        UserPage (PersonsPage Nothing ParticipantDirectoryOrigin)

                                    Backend.PatientRecord.Model.InitiatorPatientRecord personId ->
                                        UserPage (PatientRecordPage Backend.PatientRecord.Model.InitiatorParticipantDirectory personId)

                            Pages.WellChild.ProgressReport.Model.InitiatorChildScoreboard childScoreboardEncounterId ->
                                UserPage (ChildScoreboardEncounterPage childScoreboardEncounterId)
                in
                setActivePageMsg targetPage
    in
    div [ class "ui basic segment head" ]
        [ h1 [ class "ui header" ]
            [ translateText language label ]
        , span
            [ class "link-back"
            , onClick goBackAction
            ]
            [ span [ class "icon-back" ] [] ]
        ]


viewTabs : Language -> (ReportTab -> msg) -> ReportTab -> Html msg
viewTabs language setActiveTabMsg activeTab =
    let
        renderButton tab =
            button
                [ classList
                    [ ( "active", tab == activeTab )
                    , ( "primary ui button", True )
                    ]
                , onClick <| setActiveTabMsg tab
                ]
                [ translateText language <| Translate.ReportTab tab ]
    in
    List.map renderButton [ TabSPVReport, TabNCDAScoreboard ]
        |> div [ class "ui segment tabs" ]


assembleProgresReportData site ( childId, child ) db =
    let
        individualParticipants =
            Dict.get childId db.individualParticipantsByPerson
                |> Maybe.andThen RemoteData.toMaybe
                |> Maybe.map Dict.toList
                |> Maybe.withDefault []

        wellChildEncounters =
            getWellChildEncountersForPerson db childId

        lastWellChildEncounterId =
            -- Sort DESC
            List.sortWith sortEncounterTuplesDesc wellChildEncounters
                |> List.head
                |> Maybe.map Tuple.first

        maybeAssembled =
            Maybe.andThen
                (\id ->
                    generateAssembledData site id db
                        |> RemoteData.toMaybe
                )
                lastWellChildEncounterId

        expectedSessions =
            Dict.get childId db.expectedSessions
                |> Maybe.andThen RemoteData.toMaybe
                |> Maybe.withDefault Dict.empty

        -- Doses recorded at every Well Child and Child Scoreboard encounter.
        vaccinationProgress =
            mergeVaccinationProgressDicts
                (generateVaccinationProgressDictByWellChild site child db childId)
                (generateVaccinationProgressDictByChildScoreboard site db childId)
    in
    { maybeAssembled = maybeAssembled
    , expectedSessions = expectedSessions
    , vaccinationProgress = vaccinationProgress
    , acuteIllnesses =
        List.filter
            (\( _, participant ) ->
                participant.encounterType == Backend.IndividualEncounterParticipant.Model.AcuteIllnessEncounter
            )
            individualParticipants
    , groupNutritionMeasurements =
        Dict.get childId db.childMeasurements
            |> Maybe.andThen RemoteData.toMaybe
            |> Maybe.withDefault emptyChildMeasurementList
    , nutritionEncounters = getNutritionEncountersForPerson db childId
    , individualNutritionMeasurementsWithDates = generateIndividualNutritionMeasurementsForChild childId db
    , wellChildEncounters = wellChildEncounters
    , individualWellChildMeasurementsWithDates =
        Maybe.map measurementsOfAllVisits maybeAssembled
            |> Maybe.withDefault []
    , individualChildScoreboardMeasurementsWithDates =
        generateIndividualChildScoreboardMeasurementsForChild childId db
    }


viewContent :
    Language
    -> NominalDate
    -> ZScore.Model.Model
    -> Site
    -> WellChildProgressReportInitiator
    -> Bool
    -> ModelIndexedDb
    -> DiagnosisMode
    -> Components.ReportToWhatsAppDialog.Model.Model
    -> (Page -> msg)
    -> (DiagnosisMode -> msg)
    -> (Components.ReportToWhatsAppDialog.Model.Msg msg -> msg)
    -> Maybe (Components.ReportToWhatsAppDialog.Model.ReportComponentsConfig msg)
    -> Maybe (EverySet Components.ReportToWhatsAppDialog.Model.ReportComponentWellChild)
    -> ( PersonId, Person )
    -> List (Html msg)
viewContent language currentDate zscores site initiator mandatoryNutritionAssessmentMeasurementsTaken db diagnosisMode reportToWhatsAppDialog setActivePageMsg setDiagnosisModeMsg msgReportToWhatsAppDialogMsg componentsConfig selectedComponents ( childId, child ) =
    let
        reportData =
            assembleProgresReportData site ( childId, child ) db

        derivedContent =
            case diagnosisMode of
                ModeActiveDiagnosis ->
                    let
                        -- Drawing SVG charts causes major slowness, specially when
                        -- typing new phone number. Therefore, we do not show it when
                        -- 'Send via WhatsApp' dialog is open, until its final
                        -- confirmation steps.
                        showGrowthPaneByWhatsAppDialog =
                            Maybe.map
                                (\state ->
                                    case state of
                                        Components.ReportToWhatsAppDialog.Model.ConfirmationBeforeExecuting _ ->
                                            True

                                        Components.ReportToWhatsAppDialog.Model.ExecutionResult _ ->
                                            True

                                        _ ->
                                            False
                                )
                                reportToWhatsAppDialog.state
                                |> Maybe.withDefault True

                        growthPane =
                            if showGrowthPaneByWhatsAppDialog then
                                viewGrowthPane language
                                    currentDate
                                    zscores
                                    child
                                    reportData.groupNutritionMeasurements
                                    reportData.individualNutritionMeasurementsWithDates
                                    reportData.individualWellChildMeasurementsWithDates
                                    |> showIf (showComponent Components.ReportToWhatsAppDialog.Model.ComponentWellChildGrowth)

                            else
                                emptyNode
                    in
                    [ viewVaccinationHistoryPane language
                        currentDate
                        site
                        child
                        reportData.vaccinationProgress
                        |> showIf (showComponent Components.ReportToWhatsAppDialog.Model.ComponentWellChildImmunizationHistory)
                    , viewECDPane language
                        currentDate
                        child
                        reportData.wellChildEncounters
                        reportData.individualWellChildMeasurementsWithDates
                        |> showIf (showComponent Components.ReportToWhatsAppDialog.Model.ComponentWellChildECD)
                    , growthPane
                    , viewNextAppointmentPane language
                        child
                        (getPreviousMeasurements reportData.individualWellChildMeasurementsWithDates)
                        db
                        |> showIf (showComponent Components.ReportToWhatsAppDialog.Model.ComponentWellChildNextAppointment)
                    ]

                ModeCompletedDiagnosis ->
                    []

        showDiagnosisPaneForReportToWhatsApp =
            Maybe.map (EverySet.member Components.ReportToWhatsAppDialog.Model.ComponentWellChildActiveDiagnoses) selectedComponents
                |> Maybe.withDefault False

        showComponent =
            Components.ReportToWhatsAppDialog.Utils.showComponent selectedComponents
    in
    [ viewPersonInfoPane language currentDate site child
    , viewDiagnosisPane language
        currentDate
        initiator
        mandatoryNutritionAssessmentMeasurementsTaken
        child
        reportData.acuteIllnesses
        reportData.nutritionEncounters
        reportData.wellChildEncounters
        reportData.groupNutritionMeasurements
        reportData.individualNutritionMeasurementsWithDates
        reportData.individualWellChildMeasurementsWithDates
        db
        diagnosisMode
        setActivePageMsg
        setDiagnosisModeMsg
        showDiagnosisPaneForReportToWhatsApp
        reportData.maybeAssembled
        |> showIf (showComponent Components.ReportToWhatsAppDialog.Model.ComponentWellChildActiveDiagnoses)
    ]
        ++ derivedContent
        ++ [ Html.map msgReportToWhatsAppDialogMsg
                (Components.ReportToWhatsAppDialog.View.view
                    language
                    site
                    ( childId, child )
                    Components.ReportToWhatsAppDialog.Model.ReportWellChild
                    componentsConfig
                    reportToWhatsAppDialog
                )
           ]


viewActions :
    Language
    -> EverySet SiteFeature
    -> WellChildProgressReportInitiator
    -> ReportTab
    -> (Components.ReportToWhatsAppDialog.Model.Msg msg -> msg)
    -> Maybe (BottomActionData msg)
    -> List (Html msg)
viewActions language features initiator activeTab msgReportToWhatsAppDialogMsg bottomActionData =
    Maybe.map
        (\data ->
            let
                bottomActionButton =
                    case initiator of
                        Pages.WellChild.ProgressReport.Model.InitiatorPatientRecord _ _ ->
                            viewStartEncounterButton language data.startEncounterMsg

                        Pages.WellChild.ProgressReport.Model.InitiatorNutritionGroup _ _ ->
                            case activeTab of
                                TabSPVReport ->
                                    viewEncounterActionButton language
                                        Translate.ReportToWhatsApp
                                        "velvet"
                                        True
                                        (msgReportToWhatsAppDialogMsg <|
                                            Components.ReportToWhatsAppDialog.Model.SetState <|
                                                Just Components.ReportToWhatsAppDialog.Model.Consent
                                        )

                                TabNCDAScoreboard ->
                                    emptyNode

                        _ ->
                            case activeTab of
                                TabSPVReport ->
                                    viewEndEncounterMenuForProgressReport language
                                        features
                                        data.allowEndEncounter
                                        data.setEndEncounterDialogStateMsg
                                        (msgReportToWhatsAppDialogMsg <|
                                            Components.ReportToWhatsAppDialog.Model.SetState <|
                                                Just Components.ReportToWhatsAppDialog.Model.Consent
                                        )

                                TabNCDAScoreboard ->
                                    viewEndEncounterButton language data.allowEndEncounter (data.setEndEncounterDialogStateMsg True)

                endEncounterDialog =
                    if data.showEndEncounterDialog then
                        Just <|
                            viewConfirmationDialog language
                                Translate.EndEncounterQuestion
                                Translate.OnceYouEndTheEncounter
                                data.closeEncounterMsg
                                (data.setEndEncounterDialogStateMsg False)

                    else
                        Nothing
            in
            [ bottomActionButton
            , viewModal endEncounterDialog
            ]
        )
        bottomActionData
        |> Maybe.withDefault []


viewDiagnosisPane :
    Language
    -> NominalDate
    -> WellChildProgressReportInitiator
    -> Bool
    -> Person
    -> List ( IndividualEncounterParticipantId, IndividualEncounterParticipant )
    -> List ( NutritionEncounterId, NutritionEncounter )
    -> List ( WellChildEncounterId, WellChildEncounter )
    -> ChildMeasurementList
    -> List ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> ModelIndexedDb
    -> DiagnosisMode
    -> (Page -> msg)
    -> (DiagnosisMode -> msg)
    -> Bool
    -> Maybe AssembledData
    -> Html msg
viewDiagnosisPane language currentDate initiator mandatoryNutritionAssessmentMeasurementsTaken child acuteIllnesses nutritionEncounters wellChildEncounters groupNutritionMeasurements individualNutritionMeasurementsWithDates individualWellChildMeasurementsWithDates db diagnosisMode setActivePageMsg setDiagnosisModeMsg viewForReportToWhatsApp maybeAssembled =
    let
        ( activeIllnesses, completedIllnesses ) =
            List.partition (Tuple.second >> isAcuteIllnessActive) acuteIllnesses

        groupNutritionEntries =
            generateGroupNutritionAssessmentEntries groupNutritionMeasurements

        individualNutritionEntries =
            generateIndividualNutritionAssessmentEntries (getPreviousMeasurements individualNutritionMeasurementsWithDates)

        individuaWellChildEntries =
            generateIndividualNutritionAssessmentEntries (getPreviousMeasurements individualWellChildMeasurementsWithDates)

        allNutritionAssessmentEntries =
            individualNutritionEntries ++ groupNutritionEntries ++ individuaWellChildEntries

        ( activeWarningEntries, completedWarningEntries ) =
            generatePartitionedWarningEntries wellChildEncounters maybeAssembled

        ( activeAssessmentEntries, completedAssessmentEntries ) =
            resolveDateOfLastNutritionAssessment
                currentDate
                initiator
                mandatoryNutritionAssessmentMeasurementsTaken
                child
                nutritionEncounters
                wellChildEncounters
                individualNutritionMeasurementsWithDates
                individualWellChildMeasurementsWithDates
                groupNutritionMeasurements
                |> Maybe.map
                    (\lastNutritionAssessmentDate ->
                        List.partition
                            (\( date, _ ) ->
                                Date.compare date lastNutritionAssessmentDate == EQ
                            )
                            allNutritionAssessmentEntries
                    )
                |> Maybe.withDefault ( allNutritionAssessmentEntries, [] )

        entriesHeading =
            div [ class "heading diagnosis" ]
                [ div [ class "assesment" ] [ text <| translate language Translate.Assessment ]
                , div [ class "status" ] [ text <| translate language Translate.StatusLabel ]
                , div [ class "date" ] [ text <| translate language Translate.DiagnosisDate ]
                , div [ class "see-more" ] [ text <| translate language Translate.SeeMore ]
                ]

        ( label, priorDiagniosisButton ) =
            if viewForReportToWhatsApp || diagnosisMode == ModeActiveDiagnosis then
                ( Translate.ActiveDiagnosis
                , div [ class "pane-action" ]
                    [ button
                        [ class "ui primary button"
                        , onClick <| setDiagnosisModeMsg ModeCompletedDiagnosis
                        ]
                        [ text <| translate language Translate.ReviewPriorDiagnosis ]
                    ]
                )

            else
                ( Translate.PriorDiagnosis
                , emptyNode
                )

        ( selectedDiagnosisEntries, selectedAssessmentEntries, selectedWarningEntries ) =
            if viewForReportToWhatsApp || diagnosisMode == ModeActiveDiagnosis then
                ( List.map (\( participantId, data ) -> ( ( participantId, StatusOngoing ), data )) activeIllnesses
                , List.map (\( date, data ) -> ( date, ( data, StatusOngoing ) )) activeAssessmentEntries
                , List.map (\( date, milestone, data ) -> ( date, ( milestone, data, StatusOngoing ) )) activeWarningEntries
                )

            else
                ( List.map (\( participantId, data ) -> ( ( participantId, StatusResolved ), data )) completedIllnesses
                , List.map (\( date, data ) -> ( date, ( data, StatusResolved ) )) completedAssessmentEntries
                , List.map (\( date, milestone, data ) -> ( date, ( milestone, data, StatusResolved ) )) completedWarningEntries
                )

        entries =
            (daignosisEntries ++ assessmentEntries ++ warningEntries)
                |> List.sortWith sortTuplesByDateDesc
                |> List.map Tuple.second

        daignosisEntries =
            List.map
                (\( data, _ ) ->
                    let
                        acuteIllnessProgressReportInitiator =
                            case initiator of
                                InitiatorNutritionIndividual nutritionEncounterId ->
                                    InitiatorIndividualNutritionProgressReport nutritionEncounterId

                                InitiatorWellChild wellChildEncounterId ->
                                    InitiatorWellChildProgressReport wellChildEncounterId

                                InitiatorNutritionGroup sessionId personId ->
                                    InitiatorGroupNutritionProgressReport sessionId personId

                                Pages.WellChild.ProgressReport.Model.InitiatorPatientRecord patientRecordInitiator personId ->
                                    Backend.AcuteIllnessEncounter.Types.InitiatorPatientRecord patientRecordInitiator personId

                                InitiatorChildScoreboard childScoreboardEncounterId ->
                                    InitiatorChildScoreboardProgressReport childScoreboardEncounterId
                    in
                    viewAcuteIllnessDiagnosisEntry language acuteIllnessProgressReportInitiator db setActivePageMsg data
                )
                selectedDiagnosisEntries
                |> Maybe.Extra.values

        assessmentEntries =
            List.map (viewNutritionAssessmentEntry language) selectedAssessmentEntries

        warningEntries =
            List.map (viewWarningEntry language) selectedWarningEntries
    in
    div [ class "pane diagnosis" ]
        [ viewPaneHeading language label
        , div [ class "pane-content" ] <|
            entriesHeading
                :: viewEntries language entries
        , priorDiagniosisButton |> showIf (not viewForReportToWhatsApp)
        ]


resolveDateOfLastNutritionAssessment :
    NominalDate
    -> WellChildProgressReportInitiator
    -> Bool
    -> Person
    -> List ( NutritionEncounterId, NutritionEncounter )
    -> List ( WellChildEncounterId, WellChildEncounter )
    -> List ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> ChildMeasurementList
    -> Maybe NominalDate
resolveDateOfLastNutritionAssessment currentDate initiator mandatoryNutritionAssessmentMeasurementsTaken child nutritionEncounters wellChildEncounters nutritionMeasurementsWithDates wellChildMeasurementsWithDates groupNutritionMeasurements =
    let
        -- An assessment that found no malnutrition counts only when the
        -- encounter also has what it is worked out from: weight and MUAC.
        isAssessmentComplete resolveAge signsDate weightTakenOrSkipped muacTaken =
            weightTakenOrSkipped
                && (muacTaken
                        || (resolveAge signsDate child
                                |> Maybe.map (\ageMonths -> ageMonths < 6)
                                |> Maybe.withDefault True
                           )
                   )

        resolveAssessmentDates resolveAge encounters measurementsWithDates =
            let
                isWeightSkipped encounterId =
                    List.any
                        (\( id, encounter ) -> id == encounterId && EverySet.member SkippedWeight encounter.skippedForms)
                        encounters
            in
            List.filterMap
                (\( _, ( encounterId, measurements ) ) ->
                    getMeasurementDateMeasuredFunc measurements.nutrition
                        |> Maybe.Extra.filter
                            (\signsDate ->
                                isAssessmentComplete resolveAge
                                    signsDate
                                    (isJust measurements.weight || isWeightSkipped encounterId)
                                    (isJust measurements.muac)
                            )
                )
                measurementsWithDates
                ++ List.map Tuple.first
                    (generateIndividualNutritionAssessmentEntries (getPreviousMeasurements measurementsWithDates))

        individualNutritionDates =
            resolveAssessmentDates ageInMonths nutritionEncounters nutritionMeasurementsWithDates

        wellChildDates =
            -- The Well Child form asks for MUAC by this age.
            resolveAssessmentDates personAgeInMonthsReached wellChildEncounters wellChildMeasurementsWithDates

        groupNutritionDates =
            let
                takenAt encounterId =
                    Dict.values >> List.any (.encounterId >> (==) encounterId)
            in
            List.filterMap
                (\nutrition ->
                    if
                        isAssessmentComplete ageInMonths
                            nutrition.dateMeasured
                            (takenAt nutrition.encounterId groupNutritionMeasurements.weights)
                            (takenAt nutrition.encounterId groupNutritionMeasurements.muacs)
                    then
                        Just nutrition.dateMeasured

                    else
                        Nothing
                )
                (Dict.values groupNutritionMeasurements.nutritions)
                ++ List.map Tuple.first (generateGroupNutritionAssessmentEntries groupNutritionMeasurements)

        allDates =
            individualNutritionDates ++ groupNutritionDates ++ wellChildDates
    in
    if mandatoryNutritionAssessmentMeasurementsTaken && List.member currentDate allDates then
        Just currentDate

    else
        let
            beforeToday =
                List.filter ((/=) currentDate)
        in
        (case initiator of
            InitiatorChildScoreboard _ ->
                allDates

            InitiatorNutritionGroup _ _ ->
                individualNutritionDates ++ beforeToday groupNutritionDates ++ wellChildDates

            InitiatorNutritionIndividual _ ->
                beforeToday individualNutritionDates ++ groupNutritionDates ++ wellChildDates

            Pages.WellChild.ProgressReport.Model.InitiatorPatientRecord _ _ ->
                allDates

            InitiatorWellChild _ ->
                individualNutritionDates ++ groupNutritionDates ++ beforeToday wellChildDates
        )
            |> List.sortWith sortDatesDesc
            |> List.head


measurementsOfAllVisits : AssembledData -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
measurementsOfAllVisits assembled =
    ( assembled.encounter.startDate, ( assembled.id, assembled.measurements ) )
        :: assembled.previousMeasurementsWithDates


generatePartitionedWarningEntries :
    List ( WellChildEncounterId, WellChildEncounter )
    -> Maybe AssembledData
    -> ( List ( NominalDate, PediatricCareMilestone, EncounterWarning ), List ( NominalDate, PediatricCareMilestone, EncounterWarning ) )
generatePartitionedWarningEntries encounters maybeAssembled =
    Maybe.map
        (\assembled ->
            let
                wellChildEncounters =
                    -- Sort DESC
                    List.sortWith sortEncounterTuplesDesc encounters

                allWarnings =
                    List.filterMap
                        (\( _, encounter ) ->
                            let
                                warnings =
                                    EverySet.toList encounter.encounterWarnings
                                        |> List.filterMap
                                            (\warning ->
                                                if List.member warning [ NoECDMilstoneWarning, NoHeadCircumferenceWarning, NoEncounterWarnings ] then
                                                    Nothing

                                                else
                                                    let
                                                        ecdMilestone =
                                                            if List.member warning ecdMilestoneWarnings then
                                                                Maybe.andThen (resolvePediatricCareMilestoneOnDate encounter.startDate) assembled.person.birthDate

                                                            else
                                                                -- Giving dummy value here, because ecd milestone is
                                                                -- not applicable for Head Circumference warnings.
                                                                Just Milestone4Years
                                                    in
                                                    Maybe.map
                                                        (\milestone ->
                                                            ( encounter.startDate, milestone, warning )
                                                        )
                                                        ecdMilestone
                                            )
                            in
                            if List.isEmpty warnings then
                                Nothing

                            else
                                Just warnings
                        )
                        wellChildEncounters
                        |> List.concat

                lastECDActivityDate =
                    dateOfLastEncounterWithWarningFrom ecdMilestoneWarnings

                lastHeadCircumferenceActivityDate =
                    -- A reading within range stores no warning, so readings count too.
                    Maybe.Extra.toList (dateOfLastEncounterWithWarningFrom headCircumferenceWarnings)
                        ++ datesOfHeadCircumferenceReadings
                        |> List.Extra.maximumBy Date.toRataDie

                datesOfHeadCircumferenceReadings =
                    measurementsOfAllVisits assembled
                        |> List.filterMap
                            (\( date, ( _, measurements ) ) ->
                                getMeasurementValueFunc measurements.headCircumference
                                    |> Maybe.andThen headCircumferenceTakenValue
                                    |> Maybe.map (always date)
                            )

                dateOfLastEncounterWithWarningFrom warningsSet =
                    List.filterMap
                        (\( _, encounter ) ->
                            if hasWarningFrom warningsSet encounter.encounterWarnings then
                                Just encounter.startDate

                            else
                                Nothing
                        )
                        wellChildEncounters
                        |> List.head
            in
            List.partition
                (\( date, _, warning ) ->
                    if List.member warning ecdMilestoneWarnings then
                        Maybe.map (\lastAtivityDate -> Date.compare date lastAtivityDate == EQ) lastECDActivityDate
                            |> Maybe.withDefault True

                    else
                        Maybe.map (\lastAtivityDate -> Date.compare date lastAtivityDate == EQ) lastHeadCircumferenceActivityDate
                            |> Maybe.withDefault True
                )
                allWarnings
        )
        maybeAssembled
        |> Maybe.withDefault ( [], [] )


viewNutritionAssessmentEntry : Language -> ( NominalDate, ( List NutritionAssessment, PaneEntryStatus ) ) -> ( NominalDate, Html any )
viewNutritionAssessmentEntry language ( date, ( assessments, status ) ) =
    let
        orderedAssessments =
            List.sortBy nutritionAssessmentToComparable assessments
    in
    ( date
    , div [ class "entry diagnosis" ]
        [ div [ class "cell assesment" ] <|
            List.map (translateNutritionAssement language >> List.singleton >> p []) orderedAssessments
        , div [ class <| "cell status " ++ diagnosisEntryStatusToString status ]
            [ text <| translate language <| Translate.EntryStatusDiagnosis status ]
        , div [ class "cell date" ] [ text <| formatDDMMYYYY date ]
        ]
    )


viewWarningEntry : Language -> ( NominalDate, ( PediatricCareMilestone, EncounterWarning, PaneEntryStatus ) ) -> ( NominalDate, Html any )
viewWarningEntry language ( date, ( milestone, warning, status ) ) =
    let
        milestoneForDaignosisPane =
            translate language <| Translate.WellChildECDMilestoneForDiagnosisPane milestone
    in
    ( date
    , div [ class "entry diagnosis" ]
        [ div [ class "cell assesment" ] [ text <| translate language <| Translate.EncounterWarningForDiagnosisPane warning milestoneForDaignosisPane ]
        , div [ class <| "cell status " ++ diagnosisEntryStatusToString status ]
            [ text <| translate language <| Translate.EntryStatusDiagnosis status ]
        , div [ class "cell date" ] [ text <| formatDDMMYYYY date ]
        ]
    )


viewVaccinationHistoryPane : Language -> NominalDate -> Site -> Person -> VaccinationProgressDict -> Html any
viewVaccinationHistoryPane language currentDate site child vaccinationProgress =
    div [ class "pane vaccination-history" ]
        [ viewPaneHeading language Translate.ImmunizationHistory
        , div [ class "pane-content" ] <|
            viewVaccinationOverview language currentDate site child vaccinationProgress
        ]


viewECDPane :
    Language
    -> NominalDate
    -> Person
    -> List ( WellChildEncounterId, WellChildEncounter )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> Html any
viewECDPane language currentDate child wellChildEncounters individualWellChildMeasurementsWithDates =
    Maybe.map
        (\_ ->
            let
                milestonesToCurrentDateWithStatus =
                    generateECDMilestonesWithStatus currentDate child wellChildEncounters individualWellChildMeasurementsWithDates

                viewMilestone ( milestone, status ) =
                    let
                        statusClass =
                            case status of
                                StatusOnTrack ->
                                    "on-track"

                                StatusECDBehind ->
                                    "ecd-behind"

                                StatusOffTrack ->
                                    "off-track"

                                NoECDStatus ->
                                    "no-status"
                    in
                    div [ class "milestone" ]
                        [ div [ class <| "status " ++ statusClass ]
                            [ text <| translate language <| Translate.ECDStatus status ]
                        , div [ class "description" ]
                            [ text <| translate language <| Translate.PediatricCareMilestone milestone ]
                        ]

                entries =
                    List.map viewMilestone milestonesToCurrentDateWithStatus
            in
            div [ class "pane ecd" ]
                [ viewPaneHeading language Translate.EarlyChildhoodDevelopment
                , div [ class "pane-content overflow" ]
                    [ div [ class "ecd-milestones" ] <|
                        viewEntries language entries
                    ]
                ]
        )
        child.birthDate
        |> Maybe.withDefault emptyNode


generateECDMilestonesWithStatus :
    NominalDate
    -> Person
    -> List ( WellChildEncounterId, WellChildEncounter )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> List ( PediatricCareMilestone, ECDStatus )
generateECDMilestonesWithStatus currentDate child wellChildEncounters individualWellChildMeasurementsWithDates =
    Maybe.map
        (\birthDate ->
            let
                milestoneForCurrentDateAsComparable =
                    resolvePediatricCareMilestoneOnDate currentDate birthDate
                        |> Maybe.map pediatricCareMilestoneToComparable

                milestonesToCurrentDate =
                    Maybe.map
                        (\currentMilestoneAsComparable ->
                            List.filter
                                (\milestone ->
                                    pediatricCareMilestoneToComparable milestone <= currentMilestoneAsComparable
                                )
                                pediatricCareMilestones
                        )
                        milestoneForCurrentDateAsComparable
                        |> Maybe.withDefault []

                performedMilestonesWithStatus =
                    List.filterMap
                        (\( _, encounter ) ->
                            let
                                milestoneStatus =
                                    if EverySet.member WarningECDMilestoneReferToSpecialist encounter.encounterWarnings then
                                        Just StatusOffTrack

                                    else if EverySet.member WarningECDMilestoneBehind encounter.encounterWarnings then
                                        Just StatusECDBehind

                                    else if EverySet.member NoECDMilstoneWarning encounter.encounterWarnings then
                                        Just StatusOnTrack

                                    else
                                        Nothing
                            in
                            Maybe.map2
                                (\milestone status -> ( milestone, status ))
                                (resolvePediatricCareMilestoneOnDate encounter.startDate birthDate)
                                milestoneStatus
                        )
                        wellChildEncounters
                        |> Dict.fromList
            in
            List.map
                (\milestone ->
                    let
                        status =
                            Dict.get milestone performedMilestonesWithStatus
                                |> Maybe.withDefault (genrateDefaultECDStatus birthDate milestone individualWellChildMeasurementsWithDates)
                    in
                    ( milestone, status )
                )
                milestonesToCurrentDate
        )
        child.birthDate
        |> Maybe.withDefault []


genrateDefaultECDStatus :
    NominalDate
    -> PediatricCareMilestone
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> ECDStatus
genrateDefaultECDStatus birthDate milestone individualWellChildMeasurementsWithDates =
    let
        milestoneDate =
            resolveDateForPediatricCareMilestone birthDate milestone

        firstEncounterDateAfterMilestone =
            resolveFirstEncounterDateAfterMilestone milestoneDate
                (List.map Tuple.first individualWellChildMeasurementsWithDates)

        -- Take all measurements that were taken before the milestone,
        -- and, these of first encounter after milestone.
        measurementsForPeriod =
            Maybe.map
                (\firstEncounterAfterMilestoneDate ->
                    List.filterMap
                        (\( date, ( _, measurements ) ) ->
                            if Date.compare date firstEncounterAfterMilestoneDate == GT then
                                Nothing

                            else
                                Just measurements
                        )
                        individualWellChildMeasurementsWithDates
                )
                firstEncounterDateAfterMilestone
                |> Maybe.withDefault
                    -- There were no encounters after milestone date, so we just
                    -- take all existing measurements.
                    (List.map (Tuple.second >> Tuple.second) individualWellChildMeasurementsWithDates)

        expectedSigns =
            expectedECDSignsOnMilestone birthDate milestoneDate firstEncounterDateAfterMilestone

        completedSigns =
            generateCompletedECDSigns measurementsForPeriod
    in
    if List.all (\sign -> List.member sign completedSigns) expectedSigns then
        StatusOnTrack

    else
        StatusOffTrack


viewGrowthPane :
    Language
    -> NominalDate
    -> ZScore.Model.Model
    -> Person
    -> ChildMeasurementList
    -> List ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> Html any
viewGrowthPane language currentDate zscores child historical nutritionMeasurements wellChildMeasurements =
    let
        --
        -- GROUP CONTEXT
        --
        -- Do we have any kind of measurement for the child for the specified session?
        -- This includes any edits that have been saved locally, but not as-you-type
        -- in the UI before you hit "Save" or "Update".
        valuesIndexedBySession func =
            Dict.values (func historical)
                |> List.filterMap
                    (\measurement ->
                        measurement.encounterId
                            |> Maybe.map
                                (\encounterId ->
                                    ( fromEntityUuid encounterId
                                    , { dateMeasured = measurement.dateMeasured
                                      , encounterId = fromEntityUuid encounterId
                                      , value = measurement.value
                                      }
                                    )
                                )
                    )
                |> Dict.fromList

        photoValuesBySession =
            valuesIndexedBySession .photos

        nutritionValuesBySession =
            valuesIndexedBySession .nutritions

        --
        -- INDIVIDUAL CONTEXT
        --
        -- Do we have any kind of measurement for the child for the specified encounter?
        valuesIndexedByEncounter func =
            List.filterMap
                (\( _, ( _, measurements ) ) ->
                    func measurements
                        |> Maybe.andThen
                            (Tuple.second
                                >> (\measurement ->
                                        measurement.encounterId
                                            |> Maybe.map
                                                (\encounterId ->
                                                    ( fromEntityUuid encounterId
                                                    , { dateMeasured = measurement.dateMeasured
                                                      , encounterId = fromEntityUuid encounterId
                                                      , value = measurement.value
                                                      }
                                                    )
                                                )
                                   )
                            )
                )
                >> Dict.fromList

        photoValuesByEncounter =
            Dict.union
                (valuesIndexedByEncounter .photo nutritionMeasurements)
                (valuesIndexedByEncounter .photo wellChildMeasurements)

        nutritionValuesByEncounter =
            Dict.union
                (valuesIndexedByEncounter .nutrition nutritionMeasurements)
                (valuesIndexedByEncounter .nutrition wellChildMeasurements)

        --
        -- COMMON CONTEXT
        --
        nutritionValues =
            Dict.values nutritionValuesBySession
                ++ Dict.values nutritionValuesByEncounter
                |> List.map (\measurement -> ( measurement.dateMeasured, measurement.value.signs ))

        photoValues =
            Dict.values photoValuesBySession ++ Dict.values photoValuesByEncounter

        charts =
            Maybe.map
                (\birthDate ->
                    let
                        heightValuesBySession =
                            valuesIndexedBySession .heights

                        weightValuesBySession =
                            valuesIndexedBySession .weights

                        heightValuesByEncounter =
                            Dict.union
                                (valuesIndexedByEncounter .height nutritionMeasurements)
                                (valuesIndexedByEncounter .height wellChildMeasurements)

                        weightValuesByEncounter =
                            Dict.union
                                (valuesIndexedByEncounter .weight nutritionMeasurements)
                                (valuesIndexedByEncounter .weight wellChildMeasurements)

                        heightValues =
                            Dict.values heightValuesBySession ++ Dict.values heightValuesByEncounter

                        weightValues =
                            Dict.values weightValuesBySession ++ Dict.values weightValuesByEncounter

                        chartData toPoint recordedInEHeza recordedOutside =
                            { recordedInEHeza = List.map toPoint recordedInEHeza
                            , recordedOutside = List.map toPoint recordedOutside
                            }

                        earlierVisits =
                            List.map (Tuple.second >> Tuple.second) wellChildMeasurements
                                |> mergeEarlierVisits

                        earlierVisitsData =
                            earlierVisitsChartData birthDate earlierVisits

                        -- Given what the charts on display plot from the earlier visits.
                        legend plotted =
                            showIf (not <| List.isEmpty plotted) <|
                                div [ class "growth-legend" ]
                                    [ span [ class "hollow-point" ] []
                                    , text <| translate language Translate.RecordedOutsideEHeza
                                    ]

                        heightForAgeData =
                            List.filterMap (chartHeightForAge child) heightValues

                        weightForAgeData =
                            List.filterMap (chartWeightForAge child) weightValues

                        weightForLengthAndHeightData =
                            List.filterMap (chartWeightForLengthAndHeight heightValues) weightValues

                        headCircumferenceValuesByEncounter =
                            valuesIndexedByEncounter .headCircumference wellChildMeasurements

                        headCircumferenceValues =
                            Dict.values headCircumferenceValuesByEncounter

                        zScoreViewCharts =
                            case child.gender of
                                Male ->
                                    { heightForAge = ZScore.View.viewHeightForAgeBoys
                                    , heightForAge0To5 = ZScore.View.viewHeightForAgeBoys0To5
                                    , heightForAge5To19 = ZScore.View.viewHeightForAgeBoys5To19
                                    , weightForAge = ZScore.View.viewWeightForAgeBoys
                                    , weightForAge0To5 = ZScore.View.viewWeightForAgeBoys0To5
                                    , weightForAge5To10 = ZScore.View.viewWeightForAgeBoys5To10
                                    , weightForHeight = ZScore.View.viewWeightForHeightBoys
                                    , weightForHeight0To5 = ZScore.View.viewWeightForHeight0To5Boys
                                    , viewHeadCircumferenceForAge0To13Weeks = ZScore.View.viewHeadCircumferenceForAge0To13WeeksBoys
                                    , headCircumferenceForAge0To2 = ZScore.View.viewHeadCircumferenceForAge0To2Boys
                                    , headCircumferenceForAge0To5 = ZScore.View.viewHeadCircumferenceForAge0To5Boys
                                    }

                                Female ->
                                    { heightForAge = ZScore.View.viewHeightForAgeGirls
                                    , heightForAge0To5 = ZScore.View.viewHeightForAgeGirls0To5
                                    , heightForAge5To19 = ZScore.View.viewHeightForAgeGirls5To19
                                    , weightForAge = ZScore.View.viewWeightForAgeGirls
                                    , weightForAge0To5 = ZScore.View.viewWeightForAgeGirls0To5
                                    , weightForAge5To10 = ZScore.View.viewWeightForAgeGirls5To10
                                    , weightForHeight = ZScore.View.viewWeightForHeightGirls
                                    , weightForHeight0To5 = ZScore.View.viewWeightForHeight0To5Girls
                                    , viewHeadCircumferenceForAge0To13Weeks = ZScore.View.viewHeadCircumferenceForAge0To13WeeksGirls
                                    , headCircumferenceForAge0To2 = ZScore.View.viewHeadCircumferenceForAge0To2Girls
                                    , headCircumferenceForAge0To5 = ZScore.View.viewHeadCircumferenceForAge0To5Girls
                                    }

                        headCircumferenceForAgeData =
                            chartData identity
                                (List.filterMap (chartHeadCircumferenceForAge child) headCircumferenceValues)
                                earlierVisitsData.headCircumferenceForAge

                        childAgeInMonths =
                            diffMonths birthDate currentDate

                        weightForAgeDaysData =
                            chartData (\( days, _, weight ) -> ( days, weight )) weightForAgeData earlierVisitsData.weightForAge

                        heightForAgeDaysData =
                            chartData (\( days, _, height ) -> ( days, height )) heightForAgeData earlierVisitsData.heightForAge
                    in
                    -- With exception of Sortwathe, children graduate from all
                    -- groups at the age of 26 month. Therefore, we will show
                    -- 0-2 chart for all children that are less than 26 month old.
                    -- For head circumference, we'll show 0 - 13 weeks chart for
                    -- childern with age below 13 weeks.
                    if childAgeInMonths < graduatingAgeInMonth then
                        let
                            childAgeInWeeks =
                                diffWeeks birthDate currentDate

                            headCircumferenceChart =
                                if childAgeInWeeks < 13 then
                                    zScoreViewCharts.viewHeadCircumferenceForAge0To13Weeks language zscores headCircumferenceForAgeData

                                else
                                    zScoreViewCharts.headCircumferenceForAge0To2 language zscores headCircumferenceForAgeData

                            weightForLengthData =
                                chartData (\( length, _, weight ) -> ( length, weight ))
                                    weightForLengthAndHeightData
                                    earlierVisitsData.weightForLengthAndHeight
                        in
                        [ ZScore.View.viewMarkers
                        , zScoreViewCharts.heightForAge language zscores heightForAgeDaysData
                        , zScoreViewCharts.weightForAge language zscores weightForAgeDaysData
                        , zScoreViewCharts.weightForHeight language zscores weightForLengthData
                        , headCircumferenceChart
                        , legend earlierVisits
                        ]

                    else if childAgeInMonths < 60 then
                        let
                            weightForHeightData =
                                chartData (\( _, height, weight ) -> ( height, weight ))
                                    weightForLengthAndHeightData
                                    earlierVisitsData.weightForLengthAndHeight
                        in
                        [ ZScore.View.viewMarkers
                        , zScoreViewCharts.heightForAge0To5 language zscores heightForAgeDaysData
                        , zScoreViewCharts.weightForAge0To5 language zscores weightForAgeDaysData
                        , zScoreViewCharts.weightForHeight0To5 language zscores weightForHeightData
                        , zScoreViewCharts.headCircumferenceForAge0To5 language zscores headCircumferenceForAgeData
                        , legend earlierVisits
                        ]

                    else
                        let
                            weightForAgeMonthsData =
                                chartData (\( _, month, weight ) -> ( month, weight )) weightForAgeData earlierVisitsData.weightForAge

                            heightForAgeMonthsData =
                                chartData (\( _, month, height ) -> ( month, height )) heightForAgeData earlierVisitsData.heightForAge
                        in
                        -- Child is older than 5 years.
                        [ ZScore.View.viewMarkers
                        , zScoreViewCharts.heightForAge5To19 language zscores heightForAgeMonthsData
                        , zScoreViewCharts.weightForAge5To10 language zscores weightForAgeMonthsData
                        , zScoreViewCharts.headCircumferenceForAge0To5 language zscores headCircumferenceForAgeData
                        , legend earlierVisitsData.headCircumferenceForAge
                        ]
                )
                child.birthDate
                |> Maybe.withDefault []
    in
    div [ class "pane growth" ]
        [ viewPaneHeading language Translate.Growth
        , div [ class "pane-content" ]
            [ div [ class "growth-nutrition-signs" ] <|
                viewNutritionSigns language nutritionValues
            , div [ class "growth-charts" ]
                charts
            , div [ class "growth-photos" ] <|
                viewPhotos photoValues
            ]
        ]


chartHeightForAge : Person -> { dateMeasured : NominalDate, encounterId : String, value : HeightInCm } -> Maybe ( Days, Months, Centimetres )
chartHeightForAge child height =
    child.birthDate
        |> Maybe.map
            (\birthDate ->
                ( diffDays birthDate height.dateMeasured
                , diffMonths birthDate height.dateMeasured |> Months
                , case height.value of
                    HeightInCm cm ->
                        Centimetres cm
                )
            )


chartWeightForAge : Person -> { dateMeasured : NominalDate, encounterId : String, value : WeightInKg } -> Maybe ( Days, Months, Kilograms )
chartWeightForAge child weight =
    child.birthDate
        |> Maybe.map
            (\birthDate ->
                ( diffDays birthDate weight.dateMeasured
                , diffMonths birthDate weight.dateMeasured |> Months
                , case weight.value of
                    WeightInKg kg ->
                        Kilograms kg
                )
            )


chartHeadCircumferenceForAge : Person -> { dateMeasured : NominalDate, encounterId : String, value : HeadCircumferenceValue } -> Maybe ( Days, Centimetres )
chartHeadCircumferenceForAge child headCircumference =
    Maybe.map2
        (\birthDate cm ->
            ( diffDays birthDate headCircumference.dateMeasured
            , Centimetres cm
            )
        )
        child.birthDate
        (headCircumferenceTakenValue headCircumference.value)


chartWeightForLengthAndHeight :
    List { dateMeasured : NominalDate, encounterId : String, value : HeightInCm }
    -> { dateMeasured : NominalDate, encounterId : String, value : WeightInKg }
    -> Maybe ( Length, ZScore.Model.Height, Kilograms )
chartWeightForLengthAndHeight heights weight =
    -- For each weight, we try to find a height with a matching sessionID.
    heights
        |> List.Extra.find (\height -> height.encounterId == weight.encounterId)
        |> Maybe.map
            (\height ->
                let
                    cm =
                        case height.value of
                            HeightInCm val ->
                                val
                in
                ( Length cm
                , ZScore.Model.Height cm
                , case weight.value of
                    WeightInKg kg ->
                        Kilograms kg
                )
            )


viewNutritionSigns : Language -> List ( NominalDate, EverySet ChildNutritionSign ) -> List (Html any)
viewNutritionSigns language measurements =
    let
        entriesHeading =
            div [ class "heading nutrition-signs" ]
                [ div [ class "name" ] [ text <| translate language Translate.NutritionSigns ]
                , div [ class "date" ] [ text <| translate language Translate.Date ]
                ]

        entries =
            List.sortWith (sortByDateDesc Tuple.first) measurements
                |> List.filterMap
                    (\( dateMeasured, signs ) ->
                        case EverySet.toList signs of
                            [] ->
                                Nothing

                            [ NormalChildNutrition ] ->
                                Nothing

                            signs_ ->
                                div [ class "entry nutrition-signs" ]
                                    [ List.map (Translate.ChildNutritionSignLabel >> translate language) signs_
                                        |> List.sort
                                        |> String.join ", "
                                        |> text
                                        |> List.singleton
                                        |> div [ class "cell name" ]
                                    , div [ class "cell date" ]
                                        [ text <| formatDDMMYYYY dateMeasured ]
                                    ]
                                    |> Just
                    )
    in
    entriesHeading :: viewEntries language entries


viewPhotos : List { a | dateMeasured : NominalDate, value : ImageUrl } -> List (Html any)
viewPhotos measurements =
    let
        viewImageUrl (ImageUrl url) =
            div
                [ classList
                    [ ( "image", True )
                    , ( "cache-upload", String.contains "cache-upload/images" url )
                    ]
                ]
                [ img [ src url, class "orientation" ] [] ]
    in
    List.sortWith (sortByDateDesc .dateMeasured) measurements
        |> List.map
            (\photo ->
                div
                    [ class "report card" ]
                    [ div [ class "content" ]
                        [ text <| formatDDMMYYYY photo.dateMeasured ]
                    , viewImageUrl photo.value
                    ]
            )
        |> div [ class "ui cards" ]
        |> List.singleton


viewNextAppointmentPane : Language -> Person -> List WellChildMeasurements -> ModelIndexedDb -> Html any
viewNextAppointmentPane language child individualWellChildMeasurements db =
    let
        entriesHeading =
            div [ class "heading next-appointment" ]
                [ div [ class "type" ] [ text <| translate language Translate.Type ]
                , div [ class "location" ] [ text <| translate language Translate.Location ]
                , div [ class "date" ] [ text <| translate language Translate.Date ]
                ]

        entries =
            List.head individualWellChildMeasurements
                |> Maybe.andThen
                    (.nextVisit >> getMeasurementValueFunc)
                |> Maybe.map
                    (\value ->
                        let
                            healthCenter =
                                getHealthCenterName child.healthCenterId db
                                    |> Maybe.withDefault ""

                            immunisationEntry =
                                Maybe.map (viewEntry Translate.Immunisation)
                                    value.immunisationDate

                            pediatricVisitDate =
                                Maybe.map (viewEntry Translate.PediatricVisit)
                                    value.pediatricVisitDate

                            viewEntry label date =
                                div [ class "entry next-appointment" ]
                                    [ div [ class "cell type" ] [ text <| translate language label ]
                                    , div [ class "cell location" ] [ text healthCenter ]
                                    , div [ class "cell date" ] [ text <| formatDDMMYYYY date ]
                                    ]
                        in
                        Maybe.Extra.values [ immunisationEntry, pediatricVisitDate ]
                    )
                |> Maybe.withDefault []
    in
    div [ class "pane next-appointment" ]
        [ viewPaneHeading language Translate.NextAppointment
        , div [ class "pane-content" ] <|
            entriesHeading
                :: viewEntries language entries
        ]


viewNCDAScorecard :
    Language
    -> NominalDate
    -> ZScore.Model.Model
    -> Site
    -> ( PersonId, Person )
    -> ModelIndexedDb
    -> List (Html msg)
viewNCDAScorecard language currentDate zscores site ( childId, child ) db =
    let
        reportData =
            assembleProgresReportData site ( childId, child ) db

        groupNCDAs =
            Dict.values reportData.groupNutritionMeasurements.ncda

        nutritionNCDAs =
            List.map (Tuple.second >> Tuple.second >> .ncda >> Maybe.map Tuple.second)
                reportData.individualNutritionMeasurementsWithDates
                |> Maybe.Extra.values

        wellChildNCDAs =
            List.map (Tuple.second >> Tuple.second >> .ncda >> Maybe.map Tuple.second)
                reportData.individualWellChildMeasurementsWithDates
                |> Maybe.Extra.values

        childScoreboardNCDAs =
            List.map (Tuple.second >> Tuple.second >> .ncda >> Maybe.map Tuple.second)
                reportData.individualChildScoreboardMeasurementsWithDates
                |> Maybe.Extra.values

        nurseNCDAQuestionnaires =
            List.map (\ncda -> ( ncda.dateMeasured, ncda.value )) groupNCDAs
                ++ List.map (\ncda -> ( ncda.dateMeasured, ncda.value )) nutritionNCDAs
                ++ List.map (\ncda -> ( ncda.dateMeasured, ncda.value )) wellChildNCDAs

        chwNCDAQuestionnaires =
            List.map (\ncda -> ( ncda.dateMeasured, ncda.value )) childScoreboardNCDAs

        allNCDAQuestionnaires =
            nurseNCDAQuestionnaires ++ chwNCDAQuestionnaires

        allQuestionnairesByAgeInMonths =
            distributeByAgeInMonths child allNCDAQuestionnaires

        nurseQuestionnairesByAgeInMonths =
            distributeByAgeInMonths child nurseNCDAQuestionnaires

        chwQuestionnairesByAgeInMonthsWithDate =
            distributeByAgeInMonthsWithDate child chwNCDAQuestionnaires
    in
    [ viewChildIdentificationPane language site allNCDAQuestionnaires db ( childId, child )
    , viewANCNewbornPane language db childId child allNCDAQuestionnaires
    , viewUniversalInterventionsPane language
        currentDate
        site
        child
        nurseQuestionnairesByAgeInMonths
        chwQuestionnairesByAgeInMonthsWithDate
        reportData.vaccinationProgress
    , viewNutritionBehaviorPane language currentDate child allNCDAQuestionnaires allQuestionnairesByAgeInMonths
    , viewTargetedInterventionsPane language
        currentDate
        child
        db
        allQuestionnairesByAgeInMonths
        chwNCDAQuestionnaires
        reportData.groupNutritionMeasurements
        reportData.individualNutritionMeasurementsWithDates
        reportData.individualWellChildMeasurementsWithDates
        reportData.acuteIllnesses
    , viewInfrastructureEnvironmentWashPane language currentDate child allQuestionnairesByAgeInMonths
    , viewFillTheBlanksPane language
        currentDate
        zscores
        child
        allNCDAQuestionnaires
        reportData.groupNutritionMeasurements
        reportData.individualNutritionMeasurementsWithDates
        reportData.individualWellChildMeasurementsWithDates
    ]


viewChildIdentificationPane :
    Language
    -> Site
    -> List ( NominalDate, NCDAValue )
    -> ModelIndexedDb
    -> ( PersonId, Person )
    -> Html any
viewChildIdentificationPane language site allNCDAQuestionnaires db ( childId, child ) =
    let
        ( mother, father ) =
            let
                parentsIds =
                    Dict.get childId db.relationshipsByPerson
                        |> Maybe.andThen RemoteData.toMaybe
                        |> Maybe.map
                            (Dict.values
                                >> List.filter (.relatedBy >> (==) MyParent)
                                >> EverySet.fromList
                                >> EverySet.toList
                                >> List.map .relatedTo
                            )
                        |> Maybe.withDefault []

                parents =
                    List.filterMap
                        (\personId ->
                            Dict.get personId db.people
                                |> Maybe.andThen RemoteData.toMaybe
                        )
                        parentsIds
            in
            ( List.filter (.gender >> (==) Female) parents
                |> List.head
            , List.filter (.gender >> (==) Male) parents
                |> List.head
            )

        dateOfBirthEntry =
            Maybe.map
                (\birthDate ->
                    viewEntry Translate.DateOfBirth (formatDDMMYYYY birthDate)
                )
                child.birthDate
                |> Maybe.withDefault emptyNode

        motherInfoEntry =
            Maybe.map
                (\person ->
                    [ viewEntry Translate.MotherNameLabel person.name
                    , viewEntry Translate.MotherId (Maybe.withDefault "" person.nationalIdNumber)
                    ]
                )
                mother
                |> Maybe.withDefault []

        fatherInfoEntry =
            Maybe.map
                (\person ->
                    [ viewEntry Translate.FatherOrChiefName person.name
                    , viewEntry Translate.FatherOrChiefId (Maybe.withDefault "" person.nationalIdNumber)
                    ]
                )
                father
                |> Maybe.withDefault []

        childNameEntry =
            viewEntry Translate.ChildName child.name

        bornUnderweightByNewbornExam =
            Maybe.andThen (.birthWeight >> bornUnderweightByBirthWeight)
                newbornExamPregnancySummary

        birthDefectByNewbornExam =
            Maybe.map
                (\value ->
                    (not <| EverySet.isEmpty value.birthDefects)
                        && (not <| value.birthDefects == EverySet.singleton NoBirthDefects)
                )
                newbornExamPregnancySummary

        newbornExamPregnancySummary =
            getNewbornExamPregnancySummary childId db

        bornUnderweightByNCDA =
            List.filterMap (\( _, value ) -> value.birthWeight)
                allNCDAQuestionnaires
                |> List.head
                |> bornUnderweightByBirthWeight

        birthDefectByNCDA =
            if List.isEmpty allNCDAQuestionnaires then
                Nothing

            else
                List.any
                    (\( _, value ) -> EverySet.member BornWithBirthDefect value.signs)
                    allNCDAQuestionnaires
                    |> Just

        bornUnderweighEntry =
            Maybe.Extra.or bornUnderweightByNewbornExam bornUnderweightByNCDA
                |> Maybe.map
                    (\confirmed ->
                        let
                            answer =
                                if confirmed then
                                    Translate.Yes

                                else
                                    Translate.No
                        in
                        [ viewEntry Translate.BornUnderweight (translate language answer) ]
                    )
                |> Maybe.withDefault []

        birthDefectEntry =
            Maybe.Extra.or birthDefectByNewbornExam birthDefectByNCDA
                |> Maybe.map
                    (\confirmed ->
                        let
                            answer =
                                if confirmed then
                                    Translate.Yes

                                else
                                    Translate.No
                        in
                        [ viewEntry Translate.BirthDefectLabel (translate language answer) ]
                    )
                |> Maybe.withDefault []

        genderEntry =
            viewEntry Translate.GenderLabel (translate language <| Translate.Gender child.gender)

        ubudeheEntry =
            if site == SiteRwanda then
                Maybe.map
                    (Translate.UbudeheNumber
                        >> translate language
                        >> viewEntry Translate.UbudeheLabel
                        >> List.singleton
                    )
                    child.ubudehe
                    |> Maybe.withDefault []

            else
                []

        viewEntry labelTransId content =
            p []
                [ span [ class "label" ] [ text <| translate language labelTransId ++ ": " ]
                , span [] [ text content ]
                ]
    in
    div [ class "pane child-identification" ]
        [ viewPaneHeading language Translate.ChildIdentification
        , div [ class "pane-content" ]
            [ div [ class "column" ] <|
                [ childNameEntry
                , genderEntry
                , dateOfBirthEntry
                ]
                    ++ bornUnderweighEntry
                    ++ birthDefectEntry
                    ++ ubudeheEntry
            , div [ class "column" ] <|
                motherInfoEntry
                    ++ fatherInfoEntry
            ]
        ]


viewANCNewbornPane :
    Language
    -> ModelIndexedDb
    -> PersonId
    -> Person
    -> List ( NominalDate, NCDAValue )
    -> Html any
viewANCNewbornPane language db childId child allNCDAQuestionnaires =
    let
        pregnancyValuesForRegularPrenatalVisits =
            Maybe.map
                (\birthDate ->
                    let
                        ( eddDate, encountersDatesFromANCData ) =
                            resolveChildANCPregnancyData childId db

                        encountersDatesFromNCDAdata =
                            List.filterMap
                                (\( _, value ) ->
                                    if EverySet.isEmpty value.ancVisitsDates then
                                        Nothing

                                    else
                                        Just value.ancVisitsDates
                                )
                                allNCDAQuestionnaires
                                |> List.head
                                |> Maybe.withDefault EverySet.empty

                        allEncountersDates =
                            EverySet.union encountersDatesFromANCData encountersDatesFromNCDAdata
                                |> EverySet.toList
                    in
                    if List.isEmpty allEncountersDates then
                        List.repeat 9 NCDACellValueEmpty

                    else
                        let
                            pregnancyStartDate =
                                Maybe.map eddToLmpDate eddDate
                                    |> Maybe.withDefault
                                        -- If we don't have LMP date, we'll assume that
                                        -- pregnancy was complete (lasted 9 months).
                                        (eddToLmpDate birthDate)

                            cellValueForMonth =
                                -- Per requirements, if there were at least 4 encounters, we put
                                -- green V. If less, red X.
                                if List.length allEncountersDates < 4 then
                                    NCDACellValueX

                                else
                                    NCDACellValueV
                        in
                        List.repeat 9 NCDACellValueDash
                            |> List.indexedMap
                                (\index cellValue ->
                                    if
                                        List.any
                                            (\encounterDate ->
                                                diffMonths pregnancyStartDate encounterDate == index
                                            )
                                            allEncountersDates
                                    then
                                        cellValueForMonth

                                    else
                                        cellValue
                                )
                )
                child.birthDate
                |> Maybe.withDefault (List.repeat 9 NCDACellValueEmpty)

        pregnancyValuesForIron =
            if List.isEmpty allNCDAQuestionnaires then
                List.repeat 9 NCDACellValueEmpty

            else
                let
                    takenSupplements =
                        List.any (Tuple.second >> .signs >> EverySet.member TakenSupplementsPerGuidance)
                            allNCDAQuestionnaires
                in
                if takenSupplements then
                    List.repeat 9 NCDACellValueV

                else
                    List.repeat 9 NCDACellValueX

        zeroToFiveValues =
            List.repeat 6 NCDACellValueDash

        sixToTwentyFourValues =
            List.repeat 19 NCDACellValueDash
    in
    div [ class "pane anc-newborn" ]
        [ viewPaneHeading language Translate.ANCNewborn
        , div [ class "pane-content" ]
            [ viewTableHeader language
            , viewTableRow language
                (Translate.NCDAANCNewbornItemLabel RegularCheckups)
                pregnancyValuesForRegularPrenatalVisits
                zeroToFiveValues
                sixToTwentyFourValues
            , viewTableRow language
                (Translate.NCDAANCNewbornItemLabel IronDuringPregnancy)
                pregnancyValuesForIron
                zeroToFiveValues
                sixToTwentyFourValues
            ]
        ]


viewNutritionBehaviorPane :
    Language
    -> NominalDate
    -> Person
    -> List ( NominalDate, NCDAValue )
    -> Maybe (Dict Int NCDAValue)
    -> Html any
viewNutritionBehaviorPane language currentDate child allNCDAQuestionnaires allQuestionnairesByAgeInMonths =
    let
        pregnancyValues =
            List.repeat 9 NCDACellValueDash

        appropriateComplementaryFeedingValues =
            generateValues currentDate
                child
                allQuestionnairesByAgeInMonths
                (.signs >> EverySet.member Backend.Measurement.Model.AppropriateComplementaryFeeding)

        diverseDietValues =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member FiveFoodGroups)

        mealsADayValues =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member MealsAtRecommendedTimes)

        -- Here we are interested only at 0 to 5 months period.
        -- Months after that, will show dahses, in case child has
        -- reached the age for which value is given (empty value otherwise).
        ( breastfedForSixMonthsFirstPeriod, breastfedForSixMonthsSecondPeriod ) =
            let
                breastfedForSixMonthsByAgeInMonths =
                    if List.isEmpty allNCDAQuestionnaires then
                        Dict.empty

                    else
                        let
                            breastfedForSixMonths =
                                List.map (Tuple.second >> .signs >> EverySet.member BreastfedForSixMonths) allNCDAQuestionnaires
                                    |> List.member True

                            firstPeriodIndicator =
                                if breastfedForSixMonths then
                                    NCDACellValueV

                                else
                                    NCDACellValueX

                            first =
                                List.range 0 5
                                    |> List.map (\month -> ( month, firstPeriodIndicator ))

                            second =
                                List.range 6 24
                                    |> List.map (\month -> ( month, NCDACellValueDash ))
                        in
                        first
                            ++ second
                            |> Dict.fromList

                breastfedForSixMonthsValues =
                    generateValues currentDate child (Just breastfedForSixMonthsByAgeInMonths) ((==) NCDACellValueV)

                firstPeriod =
                    List.take 6 breastfedForSixMonthsValues

                secondPeriod =
                    List.drop 6 breastfedForSixMonthsValues
                        |> List.map setDashIfNotEmpty
            in
            ( firstPeriod, secondPeriod )

        -- generateValues() may generate values at certain periods that are
        -- not relevant, which we want to replace them with dashes.
        -- However, if child has not yet reach the age of month for which
        -- value is presented, generateValues() will preperly set
        -- NCDACellValueEmpty there, and we want to keep it.
        setDashIfNotEmpty value =
            if value == NCDACellValueEmpty then
                value

            else
                NCDACellValueDash
    in
    div [ class "pane nutrition-behavior" ]
        [ viewPaneHeading language Translate.NutritionBehavior
        , div [ class "pane-content" ]
            [ viewTableHeader language
            , viewTableRow language
                (Translate.NCDANutritionBehaviorItemLabel Pages.WellChild.ProgressReport.Model.BreastfedSixMonths)
                pregnancyValues
                breastfedForSixMonthsFirstPeriod
                breastfedForSixMonthsSecondPeriod
            , viewTableRow language
                (Translate.NCDANutritionBehaviorItemLabel Pages.WellChild.ProgressReport.Model.AppropriateComplementaryFeeding)
                pregnancyValues
                (List.take 6 appropriateComplementaryFeedingValues)
                (List.drop 6 appropriateComplementaryFeedingValues)
            , viewTableRow language
                (Translate.NCDANutritionBehaviorItemLabel DiverseDiet)
                pregnancyValues
                (List.take 6 diverseDietValues)
                (List.drop 6 diverseDietValues)
            , viewTableRow language
                (Translate.NCDANutritionBehaviorItemLabel MealsADay)
                pregnancyValues
                (List.take 6 mealsADayValues)
                (List.drop 6 mealsADayValues)
            ]
        ]


viewInfrastructureEnvironmentWashPane :
    Language
    -> NominalDate
    -> Person
    -> Maybe (Dict Int NCDAValue)
    -> Html any
viewInfrastructureEnvironmentWashPane language currentDate child allQuestionnairesByAgeInMonths =
    let
        pregnancyValues =
            List.repeat 9 NCDACellValueDash

        hasToilets =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member Backend.Measurement.Model.HasToilets)

        hasCleanWater =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member Backend.Measurement.Model.HasCleanWater)

        hasHandwashingFacility =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member Backend.Measurement.Model.HasHandwashingFacility)

        hasKitchenGarden =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member Backend.Measurement.Model.HasKitchenGarden)

        insecticideTreatedBedNets =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member Backend.Measurement.Model.InsecticideTreatedBednets)
    in
    div [ class "pane infrastructure-environment-wash" ]
        [ viewPaneHeading language Translate.InfrastructureEnvironmentWash
        , div [ class "pane-content" ]
            [ viewTableHeader language
            , viewTableRow language
                (Translate.NCDAInfrastructureEnvironmentWashItemLabel Pages.WellChild.ProgressReport.Model.HasToilets)
                pregnancyValues
                (List.take 6 hasToilets)
                (List.drop 6 hasToilets)
            , viewTableRow language
                (Translate.NCDAInfrastructureEnvironmentWashItemLabel Pages.WellChild.ProgressReport.Model.HasCleanWater)
                pregnancyValues
                (List.take 6 hasCleanWater)
                (List.drop 6 hasCleanWater)
            , viewTableRow language
                (Translate.NCDAInfrastructureEnvironmentWashItemLabel Pages.WellChild.ProgressReport.Model.HasHandwashingFacility)
                pregnancyValues
                (List.take 6 hasHandwashingFacility)
                (List.drop 6 hasHandwashingFacility)
            , viewTableRow language
                (Translate.NCDAInfrastructureEnvironmentWashItemLabel Pages.WellChild.ProgressReport.Model.InsecticideTreatedBedNets)
                pregnancyValues
                (List.take 6 insecticideTreatedBedNets)
                (List.drop 6 insecticideTreatedBedNets)
            , viewTableRow language
                (Translate.NCDAInfrastructureEnvironmentWashItemLabel Pages.WellChild.ProgressReport.Model.HasKitchenGarden)
                pregnancyValues
                (List.take 6 hasKitchenGarden)
                (List.drop 6 hasKitchenGarden)
            ]
        ]


viewTargetedInterventionsPane :
    Language
    -> NominalDate
    -> Person
    -> ModelIndexedDb
    -> Maybe (Dict Int NCDAValue)
    -> List ( NominalDate, NCDAValue )
    -> ChildMeasurementList
    -> List ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> List ( IndividualEncounterParticipantId, IndividualEncounterParticipant )
    -> Html any
viewTargetedInterventionsPane language currentDate child db allQuestionnairesByAgeInMonths chwNCDAQuestionnaires groupNutritionMeasurements individualNutritionMeasurementsWithDates individualWellChildMeasurementsWithDates acuteIllnesses =
    let
        pregnancyValues =
            List.repeat 9 NCDACellValueDash

        chwQuestionnairesByAgeInMonths =
            distributeByAgeInMonths child chwNCDAQuestionnaires

        -- Treatment data from Nutrition encounters that diagnosed acute
        -- malnutrition, oldest first.
        malnutritionTreatmentData =
            groupMalnutritionTreatmentData
                ++ individualMalnutritionTreatmentData
                |> List.sortWith sortTuplesByDate

        -- Distribute data by age of child, in months.
        malnutritionTreatmentsByAgeInMonthsWithDate =
            distributeByAgeInMonthsWithDate child malnutritionTreatmentData

        -- Treatment data from the CHW questionnaires that asked about it.
        malnutritionTreatmentsByAgeInMonthsWithDateFromQuestionnaire =
            malnutritionTreatmentsByAgeInMonthsFromQuestionnaires child chwNCDAQuestionnaires

        -- Resolve date of first malnutrition diagnosis.
        firstMalnutritionDiagnosisDate =
            List.head malnutritionTreatmentData
                |> Maybe.map Tuple.first

        malnutritionTreatmentsByAgeInMonthsWithDateBeforeFirstDiagnosis =
            case firstMalnutritionDiagnosisDate of
                Just firstDiagnosisDate ->
                    -- Since first malnutrition diagnosis exists filter out all
                    -- malnutrition data from questionnaires, that was generated
                    -- after first diagnosis was made.
                    Maybe.map
                        (Dict.filter
                            (\_ ( date, _ ) ->
                                Date.compare date firstDiagnosisDate == LT
                            )
                        )
                        malnutritionTreatmentsByAgeInMonthsWithDateFromQuestionnaire

                Nothing ->
                    malnutritionTreatmentsByAgeInMonthsWithDateFromQuestionnaire

        -- Generate final malnutrition data.
        malnutritionTreatmentsByAgeInMonths =
            mergeValuesByAgeInMonthsWithDateDicts
                malnutritionTreatmentsByAgeInMonthsWithDate
                malnutritionTreatmentsByAgeInMonthsWithDateBeforeFirstDiagnosis

        groupMalnutritionTreatmentData =
            let
                malnutritionAssessmentDates =
                    Dict.values groupNutritionMeasurements.nutritions
                        |> List.filterMap
                            (\nutrition ->
                                if
                                    List.any (\assessment -> EverySet.member assessment nutrition.value.assesment)
                                        [ AssesmentAcuteMalnutritionModerate
                                        , AssesmentAcuteMalnutritionSevere
                                        ]
                                then
                                    Just nutrition.dateMeasured

                                else
                                    Nothing
                            )
            in
            Dict.values groupNutritionMeasurements.sendToHC
                |> List.filterMap
                    (\sendToHC ->
                        if
                            -- Sent to HC measurement was taken on same day
                            -- malnutrition assessment was made.
                            List.member sendToHC.dateMeasured malnutritionAssessmentDates
                        then
                            if EverySet.member ReferToHealthCenter sendToHC.value.signs then
                                Just ( sendToHC.dateMeasured, NCDACellValueV )

                            else
                                Just ( sendToHC.dateMeasured, NCDACellValueX )

                        else
                            Nothing
                    )

        individualMalnutritionTreatmentData =
            generateIndividualMalnutritionTreatmentData individualNutritionMeasurementsWithDates
                ++ generateIndividualMalnutritionTreatmentData individualWellChildMeasurementsWithDates

        generateIndividualMalnutritionTreatmentData measurementsWithDates =
            List.filterMap
                (\( date, ( _, measurements ) ) ->
                    getMeasurementValueFunc measurements.nutrition
                        |> Maybe.andThen
                            (\nutritionValue ->
                                if
                                    List.any (\assessment -> EverySet.member assessment nutritionValue.assesment)
                                        [ AssesmentAcuteMalnutritionModerate
                                        , AssesmentAcuteMalnutritionSevere
                                        ]
                                then
                                    getMeasurementValueFunc measurements.sendToHC
                                        |> Maybe.map
                                            (\sendToHCValue ->
                                                if EverySet.member ReferToHealthCenter sendToHCValue.signs then
                                                    ( date, NCDACellValueV )

                                                else
                                                    ( date, NCDACellValueX )
                                            )

                                else
                                    Nothing
                            )
                )
                measurementsWithDates

        diarrheaTreatmenByAgeInMonths =
            Maybe.andThen
                (\birthDate ->
                    List.filter
                        (\( _, participant ) ->
                            diffMonths birthDate participant.startDate < 24
                        )
                        acuteIllnesses
                        |> List.concatMap
                            (\( participantId, _ ) ->
                                getAcuteIllnessEncountersForParticipant db participantId
                                    |> List.filterMap
                                        (\( encounterId, encounter ) ->
                                            -- We need to fetch measurements of encounters where Uncomplicated
                                            -- Gastrointestinal Infection was diagnosed, to check if treatment was given.
                                            if encounter.diagnosis == DiagnosisGastrointestinalInfectionUncomplicated then
                                                Dict.get encounterId db.acuteIllnessMeasurements
                                                    |> Maybe.andThen RemoteData.toMaybe
                                                    |> Maybe.andThen
                                                        (.medicationDistribution
                                                            >> getMeasurementValueFunc
                                                            >> Maybe.map
                                                                (\value ->
                                                                    if
                                                                        List.any (\sign -> EverySet.member sign value.distributionSigns)
                                                                            [ ORS, Zinc ]
                                                                    then
                                                                        ( encounter.startDate, NCDACellValueV )

                                                                    else
                                                                        ( encounter.startDate, NCDACellValueX )
                                                                )
                                                        )

                                            else
                                                Nothing
                                        )
                            )
                        |> distributeByAgeInMonths child
                )
                child.birthDate

        fbfValues =
            generateValues currentDate child chwQuestionnairesByAgeInMonths (.signs >> EverySet.member ChildTakingFBF)

        malnutritionTreatmentValues =
            generateValues currentDate child malnutritionTreatmentsByAgeInMonths ((==) NCDACellValueV)

        diarrheaTreatmentValues =
            generateValues currentDate child diarrheaTreatmenByAgeInMonths ((==) NCDACellValueV)

        supportChildWithDisabilityValues =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member ReceivingSupport)

        conditionalCashTransferValues =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member ReceivingCashTransfer)

        conditionalFoodItemsValues =
            generateValues currentDate child allQuestionnairesByAgeInMonths (.signs >> EverySet.member Backend.Measurement.Model.ConditionalFoodItems)
    in
    div [ class "pane targeted-interventions" ]
        [ viewPaneHeading language Translate.TargetedInterventions
        , div [ class "pane-content" ]
            [ viewTableHeader language
            , viewTableRow language
                (Translate.NCDATargetedInterventionsItemLabel FBFGiven)
                pregnancyValues
                (List.take 6 fbfValues)
                (List.drop 6 fbfValues)
            , viewTableRow language
                (Translate.NCDATargetedInterventionsItemLabel TreatmentForAcuteMalnutrition)
                pregnancyValues
                (List.take 6 malnutritionTreatmentValues)
                (List.drop 6 malnutritionTreatmentValues)
            , viewTableRow language
                (Translate.NCDATargetedInterventionsItemLabel TreatmentForDiarrhea)
                pregnancyValues
                (List.take 6 diarrheaTreatmentValues)
                (List.drop 6 diarrheaTreatmentValues)
            , viewTableRow language
                (Translate.NCDATargetedInterventionsItemLabel SupportChildWithDisability)
                pregnancyValues
                (List.take 6 supportChildWithDisabilityValues)
                (List.drop 6 supportChildWithDisabilityValues)
            , viewTableRow language
                (Translate.NCDATargetedInterventionsItemLabel ConditionalCashTransfer)
                pregnancyValues
                (List.take 6 conditionalCashTransferValues)
                (List.drop 6 conditionalCashTransferValues)
            , viewTableRow language
                (Translate.NCDATargetedInterventionsItemLabel Pages.WellChild.ProgressReport.Model.ConditionalFoodItems)
                pregnancyValues
                (List.take 6 conditionalFoodItemsValues)
                (List.drop 6 conditionalFoodItemsValues)
            ]
        ]


viewUniversalInterventionsPane :
    Language
    -> NominalDate
    -> Site
    -> Person
    -> Maybe (Dict Int NCDAValue)
    -> Maybe (Dict Int ( NominalDate, NCDAValue ))
    -> VaccinationProgressDict
    -> Html any
viewUniversalInterventionsPane language currentDate site child nurseQuestionnairesByAgeInMonths chwQuestionnairesByAgeInMonthsWithDate vaccinationProgress =
    let
        pregnancyValues =
            List.repeat 9 NCDACellValueDash

        chwQuestionnairesByAgeInMonths =
            Maybe.map (Dict.map (\_ value -> Tuple.second value)) chwQuestionnairesByAgeInMonthsWithDate

        immunizationByAgeInMonths =
            Maybe.map
                (\birthDate ->
                    List.repeat 25 ""
                        |> List.indexedMap
                            (\index _ ->
                                let
                                    referenceDate =
                                        -- We use it to determine if child was
                                        -- behind on any of vaccines at that month.
                                        resolveLastDayForMonthX index birthDate

                                    -- Filter out vaccinations that were performed
                                    -- after the reference date.
                                    vaccinationProgressOnReferrenceDate =
                                        Dict.map
                                            (\_ dosesDict ->
                                                Dict.filter
                                                    (\_ administeredDate ->
                                                        Date.compare administeredDate referenceDate /= GT
                                                    )
                                                    dosesDict
                                            )
                                            vaccinationProgress

                                    futureVaccinations =
                                        generateFutureVaccinationsData currentDate site child.birthDate child.gender False vaccinationProgressOnReferrenceDate

                                    closestDateForVaccination =
                                        List.filterMap (Tuple.second >> Maybe.map Tuple.second) futureVaccinations
                                            |> List.sortWith Date.compare
                                            |> List.head
                                in
                                Maybe.map
                                    (\closestDate ->
                                        if Date.compare closestDate referenceDate == GT then
                                            -- Closest date when vaccine is required is after
                                            -- current month, which means that at current month
                                            -- we're not behind on vaccination.
                                            ( referenceDate, NCDACellValueV )

                                        else
                                            ( referenceDate, NCDACellValueX )
                                    )
                                    closestDateForVaccination
                                    |> Maybe.withDefault
                                        -- This indicates that there're no future vaccinations to be
                                        -- done, and therefore, we're on track at current month.
                                        ( referenceDate, NCDACellValueV )
                            )
                        -- The values are built one per age-in-months, in order,
                        -- so the list position IS the month bucket. Keying by the
                        -- index (rather than re-deriving the month from the
                        -- reference date) avoids mis-bucketing children born on
                        -- day 29/30/31, whose reference dates land in shorter
                        -- months and collapse a bucket.
                        |> distributeByListIndex
                )
                child.birthDate

        immunizationValues =
            generateValues currentDate child immunizationByAgeInMonths ((==) NCDACellValueV)

        interventionsValues =
            generateUniversalInterventionsValues currentDate
                child
                nurseQuestionnairesByAgeInMonths
                chwQuestionnairesByAgeInMonths
    in
    div [ class "pane universal-interventions" ]
        [ viewPaneHeading language Translate.UniversalInterventions
        , div [ class "pane-content" ]
            [ viewTableHeader language
            , viewTableRow language
                (Translate.NCDAUniversalInterventionsItemLabel Immunization)
                pregnancyValues
                (List.take 6 immunizationValues)
                (List.drop 6 immunizationValues)
            , viewTableRow language
                (Translate.NCDAUniversalInterventionsItemLabel Pages.WellChild.ProgressReport.Model.VitaminA)
                pregnancyValues
                (List.take 6 interventionsValues.vitaminA)
                (List.drop 6 interventionsValues.vitaminA)
            , viewTableRow language
                (Translate.NCDAUniversalInterventionsItemLabel Deworming)
                pregnancyValues
                (List.take 6 interventionsValues.dewormer)
                (List.drop 6 interventionsValues.dewormer)
            , viewTableRow language
                (Translate.NCDAUniversalInterventionsItemLabel Pages.WellChild.ProgressReport.Model.OngeraMNP)
                pregnancyValues
                (List.take 6 interventionsValues.ongeraMNP)
                (List.drop 6 interventionsValues.ongeraMNP)
            , viewTableRow language
                (Translate.NCDAUniversalInterventionsItemLabel ECDServices)
                pregnancyValues
                (List.take 6 interventionsValues.ecd)
                (List.drop 6 interventionsValues.ecd)
            ]
        ]


{-| Resolves the Vitamin A, Dewormer, Ongera-MNP and ECD rows of the
Universal Interventions pane.

Vitamin A, Dewormer and ECD are asked only when a CHW conducts the NCDA
questionnaire, at the Child Scoreboard encounter. The questionnaire a nurse
fills at the health center asks only whether Ongera-MNP was distributed.
Therefore, the Vitamin A, Dewormer and ECD rows are resolved from the CHW
questionnaires alone. If they consulted the nurse questionnaire as well, a
month at which only a nurse filled the questionnaire would show an X (the
intervention was not provided), where the correct value is a dash (we have no
data for that month).

The Ongera-MNP row does consult the nurse questionnaire, since that is the one
question a nurse is asked.

-}
generateUniversalInterventionsValues :
    NominalDate
    -> Person
    -> Maybe (Dict Int NCDAValue)
    -> Maybe (Dict Int NCDAValue)
    ->
        { vitaminA : List NCDACellValue
        , dewormer : List NCDACellValue
        , ongeraMNP : List NCDACellValue
        , ecd : List NCDACellValue
        }
generateUniversalInterventionsValues currentDate child nurseQuestionnairesByAgeInMonths chwQuestionnairesByAgeInMonths =
    let
        -- When CHW conducts NCDA, at Vitamin A section, there's an option for marking as not
        -- applicable. The requirements if this option is selected is to have dash on scorecard.
        -- Dash is set also in case there's no questionnaire for the month, so, if in case
        -- 'not applicable', is selected, we filter out the questionnaire.
        chwQuestionnairesByAgeInMonthsEliminatingVitaminANotApplicable =
            Maybe.map (Dict.filter (\_ value -> value.receivesVitaminA /= Just OptionNotApplicable))
                chwQuestionnairesByAgeInMonths

        postProcessMedicineRawValue startingMonth processingMonth value =
            if List.member value [ NCDACellValueV, NCDACellValueEmpty ] then
                value

            else if processingMonth < startingMonth then
                -- Child is not eligible - too young.
                NCDACellValueDash

            else
                value

        -- When nurse conducts NCDA, questionnaire only asks if Ongera-MNP was
        -- distributed. There's no follow up question asking if it was actually
        -- consumed, while this data is what we need to map.
        -- Therefore, in case we have YES answer for Ongera-MNP distributed question,
        -- we don't know if it was consumed.
        -- To prevent 'false negative' results, we'll filter out nurse questionnaires
        -- that got YES answer for 'Ongera-MNP distributed' question.
        nurseQuestionnairesByAgeInMonthsEliminatingFalseNegatives =
            Maybe.map
                (Dict.filter
                    (\_ value ->
                        not <| EverySet.member Backend.Measurement.Model.OngeraMNP value.signs
                    )
                )
                nurseQuestionnairesByAgeInMonths

        questionnairesByAgeInMonths =
            case ( nurseQuestionnairesByAgeInMonthsEliminatingFalseNegatives, chwQuestionnairesByAgeInMonths ) of
                ( Just nurseDict, Just chwDict ) ->
                    Dict.merge
                        (\key value -> Dict.insert key value)
                        -- In case we got both values for months, we give preference to
                        -- CHW value, because it's the one that can tell us if supplement was
                        -- taken, or not.
                        (\key _ chwValue -> Dict.insert key chwValue)
                        (\key value -> Dict.insert key value)
                        nurseDict
                        chwDict
                        Dict.empty
                        |> Just

                _ ->
                    Maybe.Extra.or nurseQuestionnairesByAgeInMonthsEliminatingFalseNegatives chwQuestionnairesByAgeInMonths
    in
    { vitaminA =
        generateValues currentDate
            child
            chwQuestionnairesByAgeInMonthsEliminatingVitaminANotApplicable
            (.receivesVitaminA >> (==) (Just OptionReceive))
            |> List.indexedMap
                -- Vitamin A should not be administered before age of 6 months.
                (postProcessMedicineRawValue 6)
    , dewormer =
        generateValues currentDate child chwQuestionnairesByAgeInMonths (.signs >> EverySet.member ChildReceivesDewormer)
            |> List.indexedMap
                -- Dewormer should not be administered before age of 12 months.
                (postProcessMedicineRawValue 12)
    , ongeraMNP =
        generateValues currentDate child questionnairesByAgeInMonths (.signs >> EverySet.member TakingOngeraMNP)
    , ecd =
        generateValues currentDate child chwQuestionnairesByAgeInMonths (.signs >> EverySet.member ChildReceivesECD)
    }


viewFillTheBlanksPane :
    Language
    -> NominalDate
    -> ZScore.Model.Model
    -> Person
    -> List ( NominalDate, NCDAValue )
    -> ChildMeasurementList
    -> List ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
    -> Html any
viewFillTheBlanksPane language currentDate zscores child allNCDAQuestionnaires groupNutritionMeasurements individualNutritionMeasurementsWithDates individualWellChildMeasurementsWithDates =
    let
        pregnancyValues =
            List.repeat 9 NCDACellValueDash

        heightsValues =
            generateFillTheBlanksValues heightsByAgeInMonths

        weightsValues =
            generateFillTheBlanksValues weightsByAgeInMonths

        muacsValues =
            generateFillTheBlanksValues muacsByAgeInMonths

        nutritionsValues =
            generateFillTheBlanksValues nutritionsByAgeInMonths

        generateFillTheBlanksValues valuesByAgeInMonths =
            Maybe.map2
                (\values ageMonths ->
                    List.indexedMap
                        (\month _ ->
                            if ageMonths < month then
                                NCDACellValueEmpty

                            else
                                Dict.get month values
                                    |> Maybe.withDefault NCDACellValueDash
                        )
                        emptyNCDAValuesForChild
                )
                valuesByAgeInMonths
                (ageInMonths currentDate child)
                |> Maybe.withDefault emptyNCDAValuesForChild

        heightsByAgeInMonths =
            mergeValuesByAgeInMonthsWithDateDicts
                heightsByAgeInMonthsWithDateFromNutrition
                heightsByAgeInMonthsWithDateFromNCDA

        heightsByAgeInMonthsWithDateFromNutrition =
            heightCellValuesByAgeInMonths zscores child allValuesSetFromNutrition

        heightsByAgeInMonthsWithDateFromNCDA =
            List.filterMap
                (\( date, set ) ->
                    Maybe.map
                        (\stuntingLevel ->
                            case stuntingLevel of
                                LevelRed ->
                                    ( date, NCDACellValueT )

                                LevelYellow ->
                                    ( date, NCDACellValueH )

                                LevelGreen ->
                                    ( date, NCDACellValueC )
                        )
                        set.stuntingLevel
                )
                ncdaValuesSet
                |> distributeByAgeInMonthsWithDate child

        weightsByAgeInMonths =
            mergeValuesByAgeInMonthsWithDateDicts
                (weightCellValuesByAgeInMonths zscores child allValuesSetFromNutrition)
                (weightCellValuesByAgeInMonths zscores child ncdaValuesSet)

        muacsByAgeInMonths =
            mergeValuesByAgeInMonthsWithDateDicts
                muacsByAgeInMonthsWithDateFromNutrition
                muacsByAgeInMonthsWithDateFromNCDA

        muacsByAgeInMonthsWithDateFromNutrition =
            List.filterMap
                (\( date, set ) ->
                    Maybe.map
                        (\value ->
                            let
                                cellValue =
                                    case muacIndicationForChild value of
                                        ColorAlertRed ->
                                            NCDACellValueT

                                        ColorAlertYellow ->
                                            NCDACellValueH

                                        ColorAlertGreen ->
                                            NCDACellValueC
                            in
                            ( date, cellValue )
                        )
                        set.muac
                )
                allValuesSetFromNutrition
                |> distributeByAgeInMonthsWithDate child

        muacsByAgeInMonthsWithDateFromNCDA =
            List.filterMap
                (\( date, set ) ->
                    Maybe.map
                        (\value ->
                            let
                                cellValue =
                                    case muacIndicationForChild value of
                                        ColorAlertRed ->
                                            NCDACellValueT

                                        ColorAlertYellow ->
                                            NCDACellValueH

                                        ColorAlertGreen ->
                                            NCDACellValueC
                            in
                            ( date, cellValue )
                        )
                        set.muac
                )
                ncdaValuesSet
                |> distributeByAgeInMonthsWithDate child

        nutritionsByAgeInMonths =
            mergeValuesByAgeInMonthsWithDateDicts
                nutritionsByAgeInMonthsWithDateFromNutrition
                nutritionsByAgeInMonthsWithDateFromNCDA

        nutritionsByAgeInMonthsWithDateFromNutrition =
            List.filterMap
                (\( date, set ) ->
                    Maybe.map
                        (\value ->
                            let
                                cellValue =
                                    if EverySet.member Edema value.signs then
                                        NCDACellValueT

                                    else
                                        NCDACellValueC
                            in
                            ( date, cellValue )
                        )
                        set.nutrition
                )
                allValuesSetFromNutrition
                |> distributeByAgeInMonthsWithDate child

        nutritionsByAgeInMonthsWithDateFromNCDA =
            List.filterMap
                (\( date, set ) ->
                    Maybe.map
                        (\signs ->
                            let
                                cellValue =
                                    if List.member Edema signs then
                                        NCDACellValueT

                                    else
                                        NCDACellValueC
                            in
                            ( date, cellValue )
                        )
                        set.nutrition
                )
                ncdaValuesSet
                |> distributeByAgeInMonthsWithDate child

        ncdaValuesSet =
            List.map
                (\( date, value ) ->
                    ( date
                    , { stuntingLevel = value.stuntingLevel
                      , weight = value.weight
                      , muac = value.muac
                      , nutrition =
                            if EverySet.member ShowsEdemaSigns value.signs then
                                Just [ Edema ]

                            else
                                Nothing
                      }
                    )
                )
                allNCDAQuestionnaires

        allValuesSetFromNutrition =
            nutritionValuesSets ++ wellChildValuesSets ++ groupsValuesSets

        nutritionValuesSets =
            List.map
                (\( date, ( _, measurements ) ) ->
                    generateIndividualValuesSet date measurements
                )
                individualNutritionMeasurementsWithDates

        wellChildValuesSets =
            List.map
                (\( date, ( _, measurements ) ) ->
                    generateIndividualValuesSet date measurements
                )
                individualWellChildMeasurementsWithDates

        generateIndividualValuesSet date measurements =
            ( date
            , { height = getMeasurementValueFunc measurements.height
              , weight = getMeasurementValueFunc measurements.weight
              , muac = getMeasurementValueFunc measurements.muac
              , nutrition = getMeasurementValueFunc measurements.nutrition
              }
            )

        groupsValuesSets =
            List.map
                (\date ->
                    ( date
                    , { height = Dict.get date groupHeightsByDate
                      , weight = Dict.get date groupWeightsByDate
                      , muac = Dict.get date groupMuacsByDate
                      , nutrition = Dict.get date groupNutritionsByDate
                      }
                    )
                )
                groupEncounterDates

        groupEncounterDates =
            Dict.keys groupHeightsByDate
                ++ Dict.keys groupWeightsByDate
                ++ Dict.keys groupMuacsByDate
                ++ Dict.keys groupNutritionsByDate
                |> Pages.Utils.unique

        groupHeightsByDate =
            Dict.values groupNutritionMeasurements.heights
                |> List.map (\height -> ( height.dateMeasured, height.value ))
                |> Dict.fromList

        groupWeightsByDate =
            Dict.values groupNutritionMeasurements.weights
                |> List.map (\weight -> ( weight.dateMeasured, weight.value ))
                |> Dict.fromList

        groupMuacsByDate =
            Dict.values groupNutritionMeasurements.muacs
                |> List.map (\muac -> ( muac.dateMeasured, muac.value ))
                |> Dict.fromList

        groupNutritionsByDate =
            Dict.values groupNutritionMeasurements.nutritions
                |> List.map (\nutrition -> ( nutrition.dateMeasured, nutrition.value ))
                |> Dict.fromList
    in
    div [ class "pane fill-the-blanks" ]
        [ viewPaneHeading language Translate.FillTheBlanks
        , div [ class "pane-content" ]
            [ viewTableHeader language
            , viewTableRow language
                (Translate.NCDAFillTheBlanksItemLabel HeightToAge)
                pregnancyValues
                (List.take 6 heightsValues)
                (List.drop 6 heightsValues)
            , viewTableRow language
                (Translate.NCDAFillTheBlanksItemLabel WeightToAge)
                pregnancyValues
                (List.take 6 weightsValues)
                (List.drop 6 weightsValues)
            , viewTableRow language
                (Translate.NCDAFillTheBlanksItemLabel MuacValue)
                pregnancyValues
                (List.take 6 muacsValues)
                (List.drop 6 muacsValues)
            , viewTableRow language
                (Translate.NCDAFillTheBlanksItemLabel EdemaPresent)
                pregnancyValues
                (List.take 6 nutritionsValues)
                (List.drop 6 nutritionsValues)
            ]
        ]


viewTableHeader : Language -> Html any
viewTableHeader language =
    div [ class "table-header" ]
        [ div [ class "activity" ] [ text <| translate language Translate.Activity ]
        , div [ class "flex-column pregnancy" ]
            [ div [ class "column-heading" ] [ text <| translate language Translate.Pregnancy ]
            , List.repeat 9 ""
                |> List.indexedMap
                    (\index _ ->
                        div [ class "month" ] [ text <| String.fromInt <| index + 1 ]
                    )
                |> div [ class "months" ]
            ]
        , div [ class "flex-column age-0-5" ]
            [ div [ class "column-heading" ] [ text <| translate language Translate.Child0to5 ]
            , List.repeat 6 ""
                |> List.indexedMap
                    (\index _ ->
                        div [ class "month" ] [ text <| String.fromInt index ]
                    )
                |> div [ class "months" ]
            ]
        , div [ class "flex-column 6-24" ]
            [ div [ class "column-heading" ] [ text <| translate language Translate.Child6to24 ]
            , List.repeat 19 ""
                |> List.indexedMap
                    (\index _ ->
                        div [ class "month" ] [ text <| String.fromInt <| index + 6 ]
                    )
                |> div [ class "months" ]
            ]
        ]


viewTableRow : Language -> TranslationId -> List NCDACellValue -> List NCDACellValue -> List NCDACellValue -> Html any
viewTableRow language itemTransId pregnancyValues zeroToFiveValues sixToTwentyFourValues =
    let
        viewCellValue cellValue =
            case cellValue of
                NCDACellValueV ->
                    span [ class "green" ] [ text "v" ]

                NCDACellValueX ->
                    span [ class "red" ] [ text "x" ]

                NCDACellValueDash ->
                    span [] [ text "-" ]

                NCDACellValueC ->
                    span [ class "green" ] [ text "c" ]

                NCDACellValueH ->
                    span [ class "orange" ] [ text "h" ]

                NCDACellValueT ->
                    span [ class "red" ] [ text "t" ]

                NCDACellValueEmpty ->
                    emptyNode
    in
    div [ class "table-row" ]
        [ div [ class "activity" ] [ text <| translate language itemTransId ]
        , List.indexedMap
            (\index value ->
                div [ class "month" ]
                    [ span [ class "hidden" ] [ text <| String.fromInt <| index + 1 ]
                    , viewCellValue value
                    ]
            )
            pregnancyValues
            |> div [ class "months" ]
        , List.indexedMap
            (\index value ->
                div [ class "month" ]
                    [ span [ class "hidden" ] [ text <| String.fromInt index ]
                    , viewCellValue value
                    ]
            )
            zeroToFiveValues
            |> div [ class "months" ]
        , List.indexedMap
            (\index value ->
                div [ class "month" ]
                    [ span [ class "hidden" ] [ text <| String.fromInt <| index + 6 ]
                    , viewCellValue value
                    ]
            )
            sixToTwentyFourValues
            |> div [ class "months" ]
        ]


{-| Grades every height against the child's age on the day it was taken,
which is the age the height-for-age chart uses for the same values.
-}
heightCellValuesByAgeInMonths :
    ZScore.Model.Model
    -> Person
    -> List ( NominalDate, { a | height : Maybe HeightInCm } )
    -> Maybe (Dict Int ( NominalDate, NCDACellValue ))
heightCellValuesByAgeInMonths zscores child valuesSet =
    Maybe.map
        (\birthDate ->
            List.filterMap
                (\( date, set ) ->
                    Maybe.andThen
                        (\(HeightInCm height) ->
                            zScoreLengthHeightForAge zscores (diffDays birthDate date) child.gender (Centimetres height)
                                |> Maybe.map (\zscore -> ( date, cellValueByZscore zscore ))
                        )
                        set.height
                )
                valuesSet
        )
        child.birthDate
        |> Maybe.withDefault []
        |> distributeByAgeInMonthsWithDate child


{-| Grades every weight against the child's age on the day it was taken,
which is the age the weight-for-age chart uses for the same values.
-}
weightCellValuesByAgeInMonths :
    ZScore.Model.Model
    -> Person
    -> List ( NominalDate, { a | weight : Maybe WeightInKg } )
    -> Maybe (Dict Int ( NominalDate, NCDACellValue ))
weightCellValuesByAgeInMonths zscores child valuesSet =
    Maybe.map
        (\birthDate ->
            List.filterMap
                (\( date, set ) ->
                    Maybe.andThen
                        (\(WeightInKg weight) ->
                            zScoreWeightForAge zscores (diffDays birthDate date) child.gender (Kilograms weight)
                                |> Maybe.map (\zscore -> ( date, cellValueByZscore zscore ))
                        )
                        set.weight
                )
                valuesSet
        )
        child.birthDate
        |> Maybe.withDefault []
        |> distributeByAgeInMonthsWithDate child


cellValueByZscore : ZScore -> NCDACellValue
cellValueByZscore zscore =
    if zscore < -3 then
        NCDACellValueT

    else if zscore < -2 then
        NCDACellValueH

    else
        NCDACellValueC


distributeByAgeInMonthsWithDate : Person -> List ( NominalDate, a ) -> Maybe (Dict Int ( NominalDate, a ))
distributeByAgeInMonthsWithDate child values =
    Maybe.map
        (\birthDate ->
            List.sortWith sortTuplesByDateDesc values
                |> List.foldl
                    (\( date, value ) accum ->
                        let
                            ageMonths =
                                diffMonths birthDate date
                        in
                        Dict.get ageMonths accum
                            |> Maybe.map
                                -- We want to get most recent value for a month.
                                -- Since values are sorted DESC by date, we
                                -- know that if we already recorded value for that
                                -- month, it's more recent than the one we are checking,
                                -- and therefore this value can be skipped.
                                (always accum)
                            |> Maybe.withDefault (Dict.insert ageMonths ( date, value ) accum)
                    )
                    Dict.empty
        )
        child.birthDate


distributeByAgeInMonths : Person -> List ( NominalDate, a ) -> Maybe (Dict Int a)
distributeByAgeInMonths child values =
    distributeByAgeInMonthsWithDate child values
        |> Maybe.map (Dict.map (\_ value -> Tuple.second value))


{-| Key an index-ordered list of `( _, value )` pairs by their list position.

Unlike `distributeByAgeInMonths`, this does NOT re-derive the month from a date.
The immunization row builds exactly one value per age-in-months, in order, so
the position is the month. Re-bucketing by `diffMonths` on a synthetic reference
date mis-counts children born on day 29/30/31 (whose reference dates fall in
shorter months), collapsing a bucket - this keeps all months distinct.

-}
distributeByListIndex : List ( x, a ) -> Dict Int a
distributeByListIndex values =
    List.indexedMap (\index ( _, value ) -> ( index, value )) values
        |> Dict.fromList


{-| The last day of the month that is `monthX` whole months after the child's
birth month - i.e. the day before the child turns `monthX + 1` months old.
-}
resolveLastDayForMonthX : Int -> NominalDate -> NominalDate
resolveLastDayForMonthX monthX childBirthDate =
    -- Get to first day of the birth month.
    Date.floor Date.Month childBirthDate
        |> -- Add required number of months.
           Date.add Date.Months (monthX + 1)
        |> -- Subtract one day.
           Date.add Date.Days -1


generateValues : NominalDate -> Person -> Maybe (Dict Int a) -> (a -> Bool) -> List NCDACellValue
generateValues currentDate child valuesByAgeInMonths resolutionFunc =
    Maybe.map2
        (\values ageMonths ->
            List.indexedMap
                (\month _ ->
                    if ageMonths < month then
                        NCDACellValueEmpty

                    else
                        Dict.get month values
                            |> Maybe.map
                                (\value ->
                                    if resolutionFunc value then
                                        NCDACellValueV

                                    else
                                        NCDACellValueX
                                )
                            |> Maybe.withDefault NCDACellValueDash
                )
                emptyNCDAValuesForChild
        )
        valuesByAgeInMonths
        (ageInMonths currentDate child)
        |> Maybe.withDefault emptyNCDAValuesForChild


emptyNCDAValuesForChild : List NCDACellValue
emptyNCDAValuesForChild =
    List.repeat 25 NCDACellValueEmpty


{-| Treatment cells from the CHW questionnaires that asked the question, the
newest per month. It is asked only when the MUAC is off, so an unasked month
shows a dash.
-}
malnutritionTreatmentsByAgeInMonthsFromQuestionnaires : Person -> List ( NominalDate, NCDAValue ) -> Maybe (Dict Int ( NominalDate, NCDACellValue ))
malnutritionTreatmentsByAgeInMonthsFromQuestionnaires child =
    List.filter (\( _, value ) -> Measurement.Utils.muacMeasurementIsOff value.muac)
        >> distributeByAgeInMonthsWithDate child
        >> Maybe.map
            (Dict.map
                (\_ ( date, value ) ->
                    if EverySet.member TreatedForAcuteMalnutrition value.signs then
                        ( date, NCDACellValueV )

                    else
                        ( date, NCDACellValueX )
                )
            )


mergeValuesByAgeInMonthsWithDateDicts : Maybe (Dict Int ( NominalDate, a )) -> Maybe (Dict Int ( NominalDate, a )) -> Maybe (Dict Int a)
mergeValuesByAgeInMonthsWithDateDicts dict1 dict2 =
    case ( dict1, dict2 ) of
        ( Just dict1_, Just dict2_ ) ->
            Dict.merge
                (\key value -> Dict.insert key (Tuple.second value))
                -- In case we got both values for months, we give preference to
                -- the one with more recent date.
                (\key value1 value2 ->
                    if Date.compare (Tuple.first value1) (Tuple.first value2) == GT then
                        Dict.insert key (Tuple.second value1)

                    else
                        Dict.insert key (Tuple.second value2)
                )
                (\key value -> Dict.insert key (Tuple.second value))
                dict1_
                dict2_
                Dict.empty
                |> Just

        _ ->
            Maybe.Extra.or dict1 dict2
                |> Maybe.map (Dict.map (\_ value -> Tuple.second value))
