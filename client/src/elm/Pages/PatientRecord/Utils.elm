module Pages.PatientRecord.Utils exposing (familyPlanningEntries)

import AssocList as Dict
import Backend.Entities exposing (..)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..))
import Backend.Measurement.Model exposing (FamilyPlanningSign)
import Backend.Model exposing (ModelIndexedDb)
import Backend.NutritionEncounter.Utils exposing (getNCDEncountersForParticipant)
import Backend.Utils exposing (resolveIndividualParticipantsForPerson)
import EverySet exposing (EverySet)
import Gizra.NominalDate exposing (NominalDate)
import Pages.Prenatal.Encounter.Utils exposing (getPrenatalEncountersForParticipantDesc)
import RemoteData
import Utils.NominalDate exposing (sortTuplesByDateDesc)


{-| The rows of the adult Family Planning pane: the date each method was
recorded at a group session, an antenatal or an NCD encounter, and the methods,
newest first.
-}
familyPlanningEntries : PersonId -> List IndividualEncounterParticipantId -> ModelIndexedDb -> List ( NominalDate, EverySet FamilyPlanningSign )
familyPlanningEntries personId prenatalParticipantsIds db =
    let
        groupFamilyPlannings =
            Dict.get personId db.motherMeasurements
                |> Maybe.andThen RemoteData.toMaybe
                |> Maybe.map (.familyPlannings >> Dict.values)
                |> Maybe.withDefault []
                |> List.map prepareEntryData

        prenatalFamilyPlannings =
            List.concatMap (getPrenatalEncountersForParticipantDesc db >> List.map Tuple.first)
                prenatalParticipantsIds
                |> encounterFamilyPlannings db.prenatalMeasurements

        ncdFamilyPlannings =
            resolveIndividualParticipantsForPerson personId NCDEncounter db
                |> List.concatMap (getNCDEncountersForParticipant db >> List.map Tuple.first)
                |> encounterFamilyPlannings db.ncdMeasurements

        encounterFamilyPlannings measurementsByEncounter =
            List.filterMap
                (\encounterId ->
                    Dict.get encounterId measurementsByEncounter
                        |> Maybe.andThen RemoteData.toMaybe
                        |> Maybe.andThen .familyPlanning
                )
                >> List.map (Tuple.second >> prepareEntryData)

        prepareEntryData familyPlanning =
            ( familyPlanning.dateMeasured, familyPlanning.value )
    in
    groupFamilyPlannings
        ++ prenatalFamilyPlannings
        ++ ncdFamilyPlannings
        |> List.sortWith sortTuplesByDateDesc
