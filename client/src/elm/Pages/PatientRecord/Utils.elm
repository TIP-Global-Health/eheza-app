module Pages.PatientRecord.Utils exposing (familyPlanningEntries)

import AssocList as Dict
import Backend.Entities exposing (..)
import Backend.Measurement.Model exposing (FamilyPlanningSign)
import Backend.Model exposing (ModelIndexedDb)
import EverySet exposing (EverySet)
import Gizra.NominalDate exposing (NominalDate)
import Maybe.Extra
import Pages.Prenatal.Encounter.Utils exposing (getPrenatalEncountersForParticipantDesc)
import RemoteData
import Utils.NominalDate exposing (sortTuplesByDateDesc)


{-| The rows of the adult Family Planning pane: the date each method was
recorded, and the methods, newest first.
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
            List.map
                (\encounterId ->
                    Dict.get encounterId db.prenatalMeasurements
                        |> Maybe.andThen RemoteData.toMaybe
                        |> Maybe.map .familyPlanning
                )
                prenatalEncountersIds
                |> Maybe.Extra.values
                |> Maybe.Extra.values
                |> List.map (Tuple.second >> prepareEntryData)

        prepareEntryData familyPlanning =
            ( familyPlanning.dateMeasured, familyPlanning.value )

        prenatalEncountersIds =
            List.concatMap (getPrenatalEncountersForParticipantDesc db >> List.map Tuple.first)
                prenatalParticipantsIds
    in
    groupFamilyPlannings
        ++ prenatalFamilyPlannings
        |> List.sortWith sortTuplesByDateDesc
