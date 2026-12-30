module Pages.Prenatal.ProgressReport.Utils exposing (allCHWActions, chwActionToColor, diagnosisForProgressReportToString, generateAllNurseEncountersData, gestationalAgeCountedTo, gestationalAgeCountedToOnReport, outsideCareMedicationsForReport, resolveBackMsg, resolveMedicationHistoryDate, thumbnailDimensions, updateChronicHypertensionDiagnoses, weightGainChartClassification, weightGainChartData, wrapWithLI)

import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant)
import Backend.Measurement.Model exposing (MedicationDistributionSign(..), OutsideCareMedication, OutsideCareSign(..), OutsideCareValue, PrenatalMeasurements)
import Backend.Measurement.Utils exposing (getHeightValue, getMeasurementValueFunc, weightValueFunc)
import Backend.PatientRecord.Model exposing (PatientRecordInitiator(..))
import Backend.PrenatalActivity.Model exposing (PrenatalRecurrentActivity(..))
import Backend.PrenatalEncounter.Model exposing (PrenatalProgressReportInitiator(..))
import Backend.PrenatalEncounter.Types exposing (PrenatalDiagnosis)
import Backend.PrenatalEncounter.Utils exposing (lmpToEDDDate)
import Date
import EverySet exposing (EverySet)
import Gizra.NominalDate exposing (NominalDate, diffDays)
import Html exposing (..)
import List.Extra
import Maybe.Extra
import Pages.Page exposing (Page(..), UserPage(..))
import Pages.Prenatal.Activity.Types exposing (PrePregnancyClassification)
import Pages.Prenatal.Activity.Utils exposing (resolveBookingWeight, resolveBookingWeightWithDate, resolveMeasuredHeight, resolvePrePregnancyClassification, resolvePrePregnancyWeight, resolvePreviouslyMeasuredHeight)
import Pages.Prenatal.Encounter.Utils exposing (calculateBmi)
import Pages.Prenatal.Model exposing (AssembledData, PreviousEncounterData)
import Pages.Prenatal.Participant.Utils exposing (isPregnancyActive)
import Pages.Prenatal.ProgressReport.Model exposing (CHWAction(..), Model, Msg(..), WeightGainChartData)
import Pages.Prenatal.Utils
    exposing
        ( applyHypertensionlikeDiagnosesHierarchy
        , mebendazoleDistributed
        , medicationAdministered
        , resolvePreviousHypertensionDiagnosis
        )
import Pages.Report.Model exposing (LabResultsCurrentMode(..), LabResultsMode(..))
import Pages.Utils exposing (filterPreviousEncountersDataToDate)
import Translate exposing (Language, translate)
import ZScore.Model


thumbnailDimensions : { width : Int, height : Int }
thumbnailDimensions =
    { width = 120
    , height = 120
    }


{-| The day up to which the report counts the pregnancy's gestational age: today,
or the day the pregnancy ended. Nothing when it expired and that day is not known.
-}
gestationalAgeCountedTo : NominalDate -> IndividualEncounterParticipant -> Maybe NominalDate
gestationalAgeCountedTo currentDate participant =
    if isPregnancyActive currentDate participant then
        Just currentDate

    else
        participant.dateConcluded


{-| The report's due date decides whether the pregnancy expired. The stored one
can differ: saving Pregnancy Dating after an ultrasound overwrites it.
-}
gestationalAgeCountedToOnReport : NominalDate -> AssembledData -> Maybe NominalDate
gestationalAgeCountedToOnReport currentDate assembled =
    let
        participant =
            assembled.participant
    in
    gestationalAgeCountedTo currentDate
        { participant
            | eddDate =
                Maybe.Extra.or (Maybe.map lmpToEDDDate assembled.globalLmpDate) participant.eddDate
        }


{-| The medicines the progress report lists as treatment for a saved Outside
Care record's diagnoses: none unless the record says medicine was given.
-}
outsideCareMedicationsForReport : OutsideCareValue diagnosis -> Maybe (EverySet OutsideCareMedication)
outsideCareMedicationsForReport value =
    if EverySet.member GivenMedicine value.signs then
        value.medications

    else
        Nothing


updateChronicHypertensionDiagnoses : NominalDate -> EverySet PrenatalDiagnosis -> AssembledData -> List PrenatalDiagnosis -> List PrenatalDiagnosis
updateChronicHypertensionDiagnoses encounterDate encounterDiagnoses assembled filterList =
    -- We want to be looking at encounters performed
    -- before the encounter we're processing, to be able to locate
    -- previous chronic diagnosis.
    filterPreviousEncountersDataToDate encounterDate assembled.nursePreviousEncountersData
        |> resolvePreviousHypertensionDiagnosis
        |> Maybe.map
            (\previousHypertensionDiagnosis ->
                EverySet.insert previousHypertensionDiagnosis encounterDiagnoses
                    |> -- Adding this to avoid a situation where we have 2 hypetensionlike diagnoses.
                       -- For example, if we had chronic Moderate Preeclampsia, and at current
                       -- encounter we diagnosed Severe Preeclampsia.
                       applyHypertensionlikeDiagnosesHierarchy
            )
        |> Maybe.withDefault encounterDiagnoses
        |> EverySet.toList
        |> List.filter (\diagnosis -> List.member diagnosis filterList)


diagnosisForProgressReportToString : Language -> PrenatalDiagnosis -> String
diagnosisForProgressReportToString language diagnosis =
    translate language <| Translate.PrenatalDiagnosisForProgressReport diagnosis


wrapWithLI : String -> List (Html any)
wrapWithLI =
    text >> List.singleton >> li [] >> List.singleton


chwActionToColor : CHWAction -> String
chwActionToColor action =
    case action of
        ActionPregnancyDating ->
            "purple"

        ActionLabs ->
            "purple"

        ActionDangerSignsPresent ->
            "velvet"

        ActionReferredToHealthCenter ->
            "velvet"

        ActionAppointmentConfirmation ->
            "cyan"

        ActionHealthEducation ->
            "cyan"

        ActionBirthPlan ->
            "cyan"


allCHWActions : List CHWAction
allCHWActions =
    [ ActionPregnancyDating
    , ActionLabs
    , ActionDangerSignsPresent
    , ActionReferredToHealthCenter
    , ActionAppointmentConfirmation
    , ActionHealthEducation
    , ActionBirthPlan
    ]


generateAllNurseEncountersData : Bool -> AssembledData -> List PreviousEncounterData
generateAllNurseEncountersData isChw assembled =
    assembled.nursePreviousEncountersData
        ++ (if isChw then
                []

            else
                [ { startDate = assembled.encounter.startDate
                  , diagnoses = assembled.encounter.diagnoses
                  , pastDiagnoses = assembled.encounter.pastDiagnoses
                  , measurements = assembled.measurements
                  }
                ]
           )


{-| The Medication History date of a medication: the latest date it was
handed over at a nurse visit, in the Medication activity or, for Mebendazole,
in Next Steps.
-}
resolveMedicationHistoryDate : Bool -> AssembledData -> MedicationDistributionSign -> Maybe NominalDate
resolveMedicationHistoryDate isChw assembled =
    let
        allMeasurements =
            generateAllNurseEncountersData isChw assembled
                |> List.map .measurements

        latestDate routes =
            List.concatMap (\measurements -> List.filterMap (\route -> route measurements) routes) allMeasurements
                |> List.Extra.maximumWith Date.compare

        dateMeasuredWhen given measurement =
            if given then
                Maybe.map (Tuple.second >> .dateMeasured) measurement

            else
                Nothing

        administered measurementFunc measurements =
            let
                measurement =
                    measurementFunc measurements
            in
            dateMeasuredWhen (medicationAdministered measurement) measurement

        distributedMebendazole measurements =
            dateMeasuredWhen (mebendazoleDistributed measurements) measurements.medicationDistribution
    in
    \medication ->
        case medication of
            Calcium ->
                latestDate [ administered .calcium ]

            Fefol ->
                latestDate [ administered .fefol ]

            FolicAcid ->
                latestDate [ administered .folate ]

            Iron ->
                latestDate [ administered .iron ]

            Mebendezole ->
                latestDate [ administered .mebendazole, distributedMebendazole ]

            MMS ->
                latestDate [ administered .mms ]

            _ ->
                Nothing


{-| The nutrition group setting the expected-gain line on the progress report's
weight gain chart. Under Healthy Start it comes from the weight and height
measured at booking.
-}
weightGainChartClassification : ZScore.Model.Model -> Bool -> AssembledData -> Maybe PrePregnancyClassification
weightGainChartClassification zscores isHealthyStart assembled =
    let
        ( weight, height ) =
            if isHealthyStart then
                ( resolveBookingWeight assembled
                , Maybe.Extra.or (resolvePreviouslyMeasuredHeight assembled) (resolveMeasuredHeight assembled)
                )

            else
                ( resolvePrePregnancyWeight assembled
                , resolveMeasuredHeight assembled
                )
    in
    Maybe.map weightValueFunc weight
        |> calculateBmi (Maybe.map getHeightValue height)
        |> resolvePrePregnancyClassification zscores isHealthyStart assembled


{-| The weight gain chart's points, from nurse visits oldest first, and where its
line starts. Under Healthy Start both come from the booking weight.
-}
weightGainChartData : Bool -> AssembledData -> List ( NominalDate, PrenatalMeasurements ) -> Maybe WeightGainChartData
weightGainChartData isHealthyStart assembled allNurseEncountersData =
    let
        daysSinceLmp date =
            Maybe.map (\lmpDate -> diffDays lmpDate date) assembled.globalLmpDate

        -- The weight gains are measured from, and the day the line starts.
        baseline =
            if isHealthyStart then
                resolveBookingWeightWithDate assembled
                    |> Maybe.map
                        (\( date, weight ) ->
                            ( weight, daysSinceLmp date |> Maybe.withDefault 0 )
                        )

            else
                resolvePrePregnancyWeight assembled
                    |> Maybe.map (\weight -> ( weight, 0 ))
    in
    Maybe.map
        (\( weight, lineStartDays ) ->
            let
                baselineWeight =
                    weightValueFunc weight
            in
            { baselineWeight = baselineWeight
            , lineStartDays = lineStartDays
            , points =
                List.filterMap
                    (\( date, measurements ) ->
                        Maybe.map2
                            (\days value -> ( days, weightValueFunc value.weight - baselineWeight ))
                            (daysSinceLmp date)
                            (getMeasurementValueFunc measurements.nutrition)
                    )
                    allNurseEncountersData
            }
        )
        baseline


{-| Where the report's back arrow leads. Nothing when the report has none.
-}
resolveBackMsg : Bool -> Bool -> PrenatalProgressReportInitiator -> Model -> Maybe Msg
resolveBackMsg isLabTech isResultsReviewer initiator model =
    let
        goBackActionByLabResultsState defaultAction =
            Maybe.map
                (\mode ->
                    let
                        backToCurrentMsg targetMode =
                            SetLabResultsMode (Just (LabResultsCurrent targetMode))
                    in
                    case mode of
                        LabResultsCurrent currentMode ->
                            case currentMode of
                                LabResultsCurrentMain ->
                                    if isLabTech then
                                        defaultAction

                                    else
                                        SetLabResultsMode Nothing

                                LabResultsCurrentDipstickShort ->
                                    backToCurrentMsg LabResultsCurrentMain

                                LabResultsCurrentDipstickLong ->
                                    backToCurrentMsg LabResultsCurrentMain

                                LabResultsCurrentLipidPanel ->
                                    backToCurrentMsg LabResultsCurrentMain

                        LabResultsHistory _ ->
                            SetLabResultsMode model.labResultsHistoryOrigin
                )
                model.labResultsMode
                |> Maybe.withDefault defaultAction
    in
    case initiator of
        InitiatorEncounterPage prenatalEncounterId ->
            Just <| goBackActionByLabResultsState (SetActivePage <| UserPage <| PrenatalEncounterPage prenatalEncounterId)

        InitiatorRecurrentEncounterPage prenatalEncounterId ->
            let
                action =
                    if isLabTech then
                        SetActivePage <|
                            UserPage <|
                                PrenatalRecurrentActivityPage prenatalEncounterId LabResults

                    else
                        SetActivePage <|
                            UserPage <|
                                PrenatalRecurrentEncounterPage prenatalEncounterId
            in
            Just <| goBackActionByLabResultsState action

        InitiatorNewEncounter _ ->
            Nothing

        Backend.PrenatalEncounter.Model.InitiatorPatientRecord patientId ->
            Just <| goBackActionByLabResultsState (SetActivePage <| UserPage <| PatientRecordPage InitiatorParticipantDirectory patientId)

        InitiatorCaseManagement _ ->
            Just <|
                SetActivePage <|
                    UserPage
                        GlobalCaseManagementPage
