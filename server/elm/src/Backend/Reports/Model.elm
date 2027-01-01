module Backend.Reports.Model exposing (AcuteIllnessDiagnosis(..), AcuteIllnessEncounterData, AcuteIllnessEncounterType(..), BackendGeneratedNutritionReportTableDate, ChildScorecardEncounterData, DeliveryLocation(..), FamilyNutritionEncounterData, FamilyNutritionMotherEncounterData, Gender(..), HIVEncounterData, HomeVisitEncounterData, MotherFbfEncounterData, Msg(..), NCDEncounterData, NutritionData, NutritionEncounterData, NutritionMetricsResults, NutritionRate, NutritionReportTableType(..), PatientData, PregnancyOutcome(..), PrenatalDiagnosis(..), PrenatalEncounterData, PrenatalEncounterType(..), PrenatalIndicator(..), PrenatalParticipantData, ReportsData, TuberculosisEncounterData, WellChildEncounterData)

import App.Types exposing (Site, SiteFeature)
import AssocList exposing (Dict)
import Backend.Components.Model exposing (PersonId, ReportParams, SelectedEntity, SyncResponse)
import Backend.Scoreboard.Model exposing (VaccineType)
import EverySet exposing (EverySet)
import Gizra.NominalDate exposing (NominalDate)
import Http
import Json.Encode exposing (Value)
import RemoteData exposing (WebData)


type alias ReportsData =
    { site : Site
    , features : EverySet SiteFeature
    , entityName : String
    , entityType : SelectedEntity
    , params : ReportParams
    , records : List PatientData
    , nutritionReportData : Maybe (List BackendGeneratedNutritionReportTableDate)
    , remainingForDownload : Maybe Int
    , downloadError : Maybe Http.Error
    }


type alias PatientData =
    { id : PersonId
    , created : NominalDate
    , birthDate : NominalDate
    , gender : Gender
    , acuteIllnessData : Maybe (List (List AcuteIllnessEncounterData))
    , prenatalData : Maybe (List PrenatalParticipantData)
    , familyNutritionData : Maybe (List (List FamilyNutritionMotherEncounterData))
    , familyNutritionMuacData : Maybe (List (List FamilyNutritionEncounterData))
    , homeVisitData : Maybe (List (List HomeVisitEncounterData))
    , wellChildData : Maybe (List (List WellChildEncounterData))
    , childScorecardData : Maybe (List (List ChildScorecardEncounterData))
    , ncdData : Maybe (List (List NCDEncounterData))
    , hivData : Maybe (List (List HIVEncounterData))
    , tuberculosisData : Maybe (List (List TuberculosisEncounterData))
    , individualNutritionData : Maybe (List (List NutritionEncounterData))
    , groupNutritionPmtctData : Maybe (List NutritionEncounterData)
    , groupNutritionFbfData : Maybe (List NutritionEncounterData)
    , groupNutritionSorwatheData : Maybe (List NutritionEncounterData)
    , groupNutritionChwData : Maybe (List NutritionEncounterData)
    , groupNutritionAchiData : Maybe (List NutritionEncounterData)
    , groupNutritionFbfMotherData : Maybe (List MotherFbfEncounterData)
    }


type Gender
    = Female
    | Male


type alias AcuteIllnessEncounterData =
    { startDate : NominalDate
    , encounterType : AcuteIllnessEncounterType
    , diagnosis : Maybe AcuteIllnessDiagnosis
    }


type AcuteIllnessEncounterType
    = AcuteIllnessEncounterNurse
    | AcuteIllnessEncounterNurseSubsequent
    | AcuteIllnessEncounterCHW


type AcuteIllnessDiagnosis
    = DiagnosisCovid19Suspect
    | DiagnosisSevereCovid19
    | DiagnosisPneuminialCovid19
    | DiagnosisLowRiskCovid19
    | DiagnosisMalariaComplicated
    | DiagnosisMalariaUncomplicated
    | DiagnosisMalariaUncomplicatedAndPregnant
    | DiagnosisGastrointestinalInfectionComplicated
    | DiagnosisGastrointestinalInfectionUncomplicated
    | DiagnosisSimpleColdAndCough
    | DiagnosisRespiratoryInfectionComplicated
    | DiagnosisRespiratoryInfectionUncomplicated
    | DiagnosisFeverOfUnknownOrigin
    | DiagnosisUndeterminedMoreEvaluationNeeded
    | DiagnosisTuberculosisSuspect


type alias PrenatalParticipantData =
    { created : NominalDate
    , eddDate : Maybe NominalDate
    , dateConcluded : Maybe NominalDate
    , outcome : Maybe PregnancyOutcome
    , deliveryLocation : Maybe DeliveryLocation
    , encounters : List PrenatalEncounterData
    }


type PregnancyOutcome
    = OutcomeLiveAtTerm
    | OutcomeLivePreTerm
    | OutcomeStillAtTerm
    | OutcomeStillPreTerm
    | OutcomeAbortions


type DeliveryLocation
    = FacilityDelivery
    | HomeDelivery


type alias PrenatalEncounterData =
    { startDate : NominalDate
    , encounterType : PrenatalEncounterType
    , diagnoses : List PrenatalDiagnosis
    , indicators : List PrenatalIndicator
    }


type PrenatalEncounterType
    = NurseEncounter
    | NursePostpartumEncounter
    | ChwFirstEncounter
    | ChwSecondEncounter
    | ChwThirdPlusEncounter
    | ChwPostpartumEncounter


type PrenatalDiagnosis
    = DiagnosisChronicHypertension
    | DiagnosisGestationalHypertension
    | DiagnosisHighRiskOfPreeclampsia
    | DiagnosisModerateRiskOfPreeclampsia
    | DiagnosisModeratePreeclampsia
    | DiagnosisSeverePreeclampsia
    | DiagnosisEclampsia
    | DiagnosisHIV
    | DiagnosisHIVDetectableViralLoad
    | DiagnosisDiscordantPartnership
    | DiagnosisSyphilis
    | DiagnosisSyphilisWithComplications
    | DiagnosisNeurosyphilis
    | DiagnosisHepatitisB
    | DiagnosisMalaria
    | DiagnosisMalariaWithAnemia
    | DiagnosisMalariaWithSevereAnemia
    | DiagnosisModerateAnemia
    | DiagnosisSevereAnemia
    | DiagnosisSevereAnemiaWithComplications
    | DiagnosisMiscarriage
    | DiagnosisMolarPregnancy
    | DiagnosisPlacentaPrevia
    | DiagnosisPlacentalAbruption
    | DiagnosisUterineRupture
    | DiagnosisObstructedLabor
    | DiagnosisPostAbortionSepsis
    | DiagnosisEctopicPregnancy
    | DiagnosisPROM
    | DiagnosisPPROM
    | DiagnosisHyperemesisGravidum
    | DiagnosisSevereVomiting
    | DiagnosisMaternalComplications
    | DiagnosisInfection
    | DiagnosisImminentDelivery
    | DiagnosisLaborAndDelivery
    | DiagnosisHeartburn
    | DiagnosisDeepVeinThrombosis
    | DiagnosisPelvicPainIntense
    | DiagnosisUrinaryTractInfection
    | DiagnosisPyelonephritis
    | DiagnosisCandidiasis
    | DiagnosisGonorrhea
    | DiagnosisTrichomonasOrBacterialVaginosis
    | DiagnosisTuberculosis
    | DiagnosisDiabetes
    | DiagnosisGestationalDiabetes
    | DiagnosisRhesusNegative
    | DiagnosisDepressionNotLikely
    | DiagnosisDepressionPossible
    | DiagnosisDepressionHighlyPossible
    | DiagnosisDepressionProbable
    | DiagnosisSuicideRisk
    | DiagnosisOther
      -- For Postpartum only:
    | DiagnosisPostpartumAbdominalPain
    | DiagnosisPostpartumUrinaryIncontinence
    | DiagnosisPostpartumHeadache
    | DiagnosisPostpartumFatigue
    | DiagnosisPostpartumFever
    | DiagnosisPostpartumPerinealPainOrDischarge
    | DiagnosisPostpartumInfection
    | DiagnosisPostpartumExcessiveBleeding
    | DiagnosisPostpartumEarlyMastitisOrEngorgment
    | DiagnosisPostpartumMastitis
    | NoPrenatalDiagnosis


type PrenatalIndicator
    = IndicatorAbortion
    | IndicatorAdequateGWG
    | IndicatorAnemiaTest
    | IndicatorIntrauterineDeath
    | IndicatorReceivedAspirin
    | IndicatorReceivedAzithromycin
    | IndicatorReceivedCalcium
    | IndicatorReceivedMMS
    | IndicatorPretermBirth
    | IndicatorReferredToUltrasound
    | IndicatorStillbirth
    | IndicatorBreastfedFirstHour
    | IndicatorPrematureOnsetContractions
    | -- Indicators bellow are not passed from backend.
      IndicatorDiagnosedAnemia
    | IndicatorHistoryOfAdversePregnancyOutcomes
    | IndicatorHistoryOfAdversePregnancyOutcomesReceivedAzithromycin
    | IndicatorReferredToUltrasoundBeforeEGA24


type alias NutritionEncounterData =
    { startDate : NominalDate
    , nutritionData : Maybe NutritionData
    , muacCm : Maybe Float
    , hasEdema : Bool
    , fbfAmount : Maybe Float
    }


type alias NutritionData =
    { stunting : Maybe Float
    , underweight : Maybe Float
    , wasting : Maybe Float
    }


type alias WellChildEncounterData =
    { startDate : NominalDate
    , nutritionData : Maybe NutritionData
    , muacCm : Maybe Float
    , hasEdema : Bool
    , immunisationData : Maybe (Dict VaccineType (EverySet NominalDate))
    }


type alias FamilyNutritionEncounterData =
    { startDate : NominalDate
    , muacCm : Maybe Float
    , ahezaAmount : Maybe Float
    }


type alias FamilyNutritionMotherEncounterData =
    { startDate : NominalDate
    , ahezaAmount : Maybe Float
    }


type alias MotherFbfEncounterData =
    { startDate : NominalDate
    , fbfAmount : Float
    }


type alias HomeVisitEncounterData =
    NominalDate


type alias ChildScorecardEncounterData =
    { startDate : NominalDate
    , immunisationData : Maybe (Dict VaccineType (EverySet NominalDate))
    }


type alias NCDEncounterData =
    NominalDate


type alias HIVEncounterData =
    NominalDate


type alias TuberculosisEncounterData =
    NominalDate


type alias BackendGeneratedNutritionReportTableDate =
    { tableType : NutritionReportTableType
    , captions : List String
    , results : List NutritionMetricsResults
    }


{-| One column of a Nutrition report table: a rate per indicator.
-}
type alias NutritionMetricsResults =
    { stuntingModerate : NutritionRate
    , stuntingSevere : NutritionRate
    , wastingModerate : NutritionRate
    , wastingSevere : NutritionRate
    , underweightModerate : NutritionRate
    , underweightSevere : NutritionRate
    , acuteMalnutritionMam : NutritionRate
    , acuteMalnutritionSam : NutritionRate
    }


{-| A rate as the two counts it is built from. Example: 85 children
with the condition out of 496 measured is { count = 85, total = 496 }.
-}
type alias NutritionRate =
    { count : Int
    , total : Int
    }


type NutritionReportTableType
    = NutritionTablePrevalanceOneOrMore
    | NutritionTablePrevalanceTwoOrMore
    | NutritionTableIncidenceMonthOneOrMore
    | NutritionTableIncidenceMonthTwoOrMore
    | NutritionTableIncidenceQuarterOneOrMore
    | NutritionTableIncidenceQuarterTwoOrMore
    | NutritionTableIncidenceYearOneOrMore
    | NutritionTableIncidenceYearTwoOrMore


type Msg
    = SetData Value
    | SendSyncRequest PersonId
    | HandleSyncResponse (WebData (SyncResponse PatientData))
