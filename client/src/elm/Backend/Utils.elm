module Backend.Utils exposing (clearFinishedPost, editMeasurementCmd, everySetsEqual, familyNutritionEnabled, gpsCoordinatesEnabled, groupEducationEnabled, healthyStartEnabled, hivManagementEnabled, isPostInFlight, mapAcuteIllnessMeasurements, mapChildMeasurements, mapChildScoreboardMeasurements, mapFamilyNutritionMeasurements, mapFollowUpMeasurements, mapHIVMeasurements, mapHomeVisitMeasurements, mapMotherMeasurements, mapNCDMeasurements, mapNutritionMeasurements, mapPrenatalMeasurements, mapStockManagementMeasurements, mapTuberculosisMeasurements, mapWellChildMeasurements, ncdaEnabled, reportToWhatsAppEnabled, resolveFamilyParticipantForPerson, resolveFamilyParticipantsForPerson, resolveIndividualParticipantForPerson, resolveIndividualParticipantWithDuplicates, resolveIndividualParticipantsForPerson, resolveMeasurementSlot, saveMeasurementCmd, stockManagementHCEnabled, stockManagementVillageEnabled, storedDiagnosesEqual, sw, tuberculosisManagementEnabled, updatePersonCaches, updateVillageStockManagementCaches)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (..)
import Backend.FamilyEncounterParticipant.Model exposing (FamilyEncounterType)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType)
import Backend.IndividualEncounterParticipant.Utils exposing (resolveMainParticipant)
import Backend.Measurement.Model
    exposing
        ( AcuteIllnessMeasurements
        , ChildMeasurementList
        , ChildScoreboardMeasurements
        , FamilyNutritionMeasurements
        , FollowUpMeasurements
        , HIVMeasurements
        , HomeVisitMeasurements
        , Measurement
        , MotherMeasurementList
        , NCDMeasurements
        , NutritionMeasurements
        , PrenatalMeasurements
        , StockManagementMeasurements
        , TuberculosisMeasurements
        , VillageStockManagementMeasurements
        , WellChildMeasurements
        )
import Backend.Model exposing (ModelIndexedDb)
import Backend.Person.Model exposing (Person)
import Backend.Village.Utils exposing (getVillageById, isVillageResident)
import EverySet exposing (EverySet)
import Gizra.NominalDate exposing (NominalDate)
import Maybe.Extra
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (ReadWriteEndPoint, applyBackendUrl, toCmd, withoutDecoder)
import SyncManager.Model exposing (SiteFeature(..))


sw : Restful.Endpoint.CrudOperations w e k v c p
sw =
    applyBackendUrl "/sw"


{-| Is a create for this key already on its way to the backend?

Entities are created optimistically: we mark the slot `Loading`, POST, and only
navigate away once the response lands in the `HandlePosted...` handler. Until
then the button that triggered the create is still on screen and still live, so
a second tap would POST a second entity. Callers use this to ignore that tap.

Only `Loading` blocks: a create that failed can be retried, and a key that
already holds a `Success` from an earlier create is free to create again (a
participant may legitimately get another encounter later on).

-}
isPostInFlight : k -> Dict k (RemoteData e a) -> Bool
isPostInFlight key dict =
    Dict.get key dict
        |> Maybe.map RemoteData.isLoading
        |> Maybe.withDefault False


{-| Forget a finished save for this key, so a page opened again does
not show its result. A save still on its way is kept: it blocks a second one.
-}
clearFinishedPost : k -> Dict k (RemoteData e a) -> Dict k (RemoteData e a)
clearFinishedPost key dict =
    if isPostInFlight key dict then
        dict

    else
        Dict.remove key dict


mapChildMeasurements : PersonId -> (ChildMeasurementList -> ChildMeasurementList) -> ModelIndexedDb -> ModelIndexedDb
mapChildMeasurements childId func model =
    let
        mapped =
            Dict.get childId model.childMeasurements
                |> Maybe.withDefault NotAsked
                |> RemoteData.toMaybe
                |> Maybe.map
                    (\measurements ->
                        Dict.insert childId (func measurements |> Success) model.childMeasurements
                    )
                |> Maybe.withDefault model.childMeasurements
    in
    { model | childMeasurements = mapped }


mapMotherMeasurements : PersonId -> (MotherMeasurementList -> MotherMeasurementList) -> ModelIndexedDb -> ModelIndexedDb
mapMotherMeasurements motherId func model =
    let
        mapped =
            Dict.get motherId model.motherMeasurements
                |> Maybe.withDefault NotAsked
                |> RemoteData.toMaybe
                |> Maybe.map
                    (\measurements ->
                        Dict.insert motherId (func measurements |> Success) model.motherMeasurements
                    )
                |> Maybe.withDefault model.motherMeasurements
    in
    { model | motherMeasurements = mapped }


mapPrenatalMeasurements : Maybe PrenatalEncounterId -> (PrenatalMeasurements -> PrenatalMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapPrenatalMeasurements id func model =
    case id of
        Just encounterId ->
            { model | prenatalMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.prenatalMeasurements }

        Nothing ->
            model


mapNutritionMeasurements : Maybe NutritionEncounterId -> (NutritionMeasurements -> NutritionMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapNutritionMeasurements id func model =
    case id of
        Just encounterId ->
            { model | nutritionMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.nutritionMeasurements }

        Nothing ->
            model


mapAcuteIllnessMeasurements : Maybe AcuteIllnessEncounterId -> (AcuteIllnessMeasurements -> AcuteIllnessMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapAcuteIllnessMeasurements id func model =
    case id of
        Just encounterId ->
            { model | acuteIllnessMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.acuteIllnessMeasurements }

        Nothing ->
            model


mapFollowUpMeasurements : Maybe HealthCenterId -> (FollowUpMeasurements -> FollowUpMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapFollowUpMeasurements id func model =
    case id of
        Just healthCenterId ->
            let
                mapped =
                    Dict.get healthCenterId model.followUpMeasurements
                        |> Maybe.withDefault NotAsked
                        |> RemoteData.toMaybe
                        |> Maybe.map
                            (\measurements ->
                                Dict.insert healthCenterId (func measurements |> Success) model.followUpMeasurements
                            )
                        |> Maybe.withDefault model.followUpMeasurements
            in
            { model | followUpMeasurements = mapped }

        Nothing ->
            model


mapHomeVisitMeasurements : Maybe HomeVisitEncounterId -> (HomeVisitMeasurements -> HomeVisitMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapHomeVisitMeasurements id func model =
    case id of
        Just encounterId ->
            { model | homeVisitMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.homeVisitMeasurements }

        Nothing ->
            model


mapWellChildMeasurements : Maybe WellChildEncounterId -> (WellChildMeasurements -> WellChildMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapWellChildMeasurements id func model =
    case id of
        Just encounterId ->
            { model | wellChildMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.wellChildMeasurements }

        Nothing ->
            model


mapNCDMeasurements : Maybe NCDEncounterId -> (NCDMeasurements -> NCDMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapNCDMeasurements id func model =
    case id of
        Just encounterId ->
            { model | ncdMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.ncdMeasurements }

        Nothing ->
            model


mapChildScoreboardMeasurements : Maybe ChildScoreboardEncounterId -> (ChildScoreboardMeasurements -> ChildScoreboardMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapChildScoreboardMeasurements id func model =
    case id of
        Just encounterId ->
            { model | childScoreboardMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.childScoreboardMeasurements }

        Nothing ->
            model


mapTuberculosisMeasurements : Maybe TuberculosisEncounterId -> (TuberculosisMeasurements -> TuberculosisMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapTuberculosisMeasurements id func model =
    case id of
        Just encounterId ->
            { model | tuberculosisMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.tuberculosisMeasurements }

        Nothing ->
            model


mapHIVMeasurements : Maybe HIVEncounterId -> (HIVMeasurements -> HIVMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapHIVMeasurements id func model =
    case id of
        Just encounterId ->
            { model | hivMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.hivMeasurements }

        Nothing ->
            model


mapFamilyNutritionMeasurements : Maybe FamilyNutritionEncounterId -> (FamilyNutritionMeasurements -> FamilyNutritionMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapFamilyNutritionMeasurements id func model =
    case id of
        Just encounterId ->
            { model | familyNutritionMeasurements = Dict.update encounterId (Maybe.map (RemoteData.map func)) model.familyNutritionMeasurements }

        Nothing ->
            model


mapStockManagementMeasurements : Maybe HealthCenterId -> (StockManagementMeasurements -> StockManagementMeasurements) -> ModelIndexedDb -> ModelIndexedDb
mapStockManagementMeasurements id func model =
    case id of
        Just healthCenterId ->
            let
                mapped =
                    Dict.get healthCenterId model.stockManagementMeasurements
                        |> Maybe.andThen RemoteData.toMaybe
                        |> Maybe.map
                            (\measurements ->
                                Dict.insert healthCenterId (func measurements |> Success) model.stockManagementMeasurements
                            )
                        |> Maybe.withDefault model.stockManagementMeasurements
            in
            { model | stockManagementMeasurements = mapped }

        Nothing ->
            model


{-| Call after `people` is updated with a person revision. Brings the person
searches and the village residents lists up to date with that person.
-}
updatePersonCaches : PersonId -> Person -> ModelIndexedDb -> ModelIndexedDb
updatePersonCaches personId person model =
    let
        -- Whether the person lives in the village now. Unknown while the
        -- village record is not loaded.
        residesIn villageId =
            getVillageById model villageId
                |> Maybe.map (\village -> not person.deleted && isVillageResident person village)

        -- Each loaded residents list gains, keeps or loses the person, paired
        -- with whether its membership changed.
        updated =
            Dict.map
                (\villageId data ->
                    case ( data, residesIn villageId ) of
                        ( Success residents, Just resident ) ->
                            let
                                wasResident =
                                    Dict.member personId residents
                            in
                            if resident then
                                ( Success (Dict.insert personId person residents), not wasResident )

                            else if wasResident then
                                ( Success (Dict.remove personId residents), True )

                            else
                                ( data, False )

                        -- An answer still on its way may be from before this
                        -- person was saved, so it is asked for again.
                        ( Loading, Just True ) ->
                            ( NotAsked, False )

                        _ ->
                            ( data, False )
                )
                model.peopleInVillage

        -- Village stock counts Aheza given to residents, so it is calculated
        -- again when a residents list changed.
        villageStockManagementData =
            if List.any Tuple.second (Dict.values updated) then
                Dict.empty

            else
                model.villageStockManagementData
    in
    { model
        | personSearchesByName = Dict.empty
        , personSearchesByNationalId = Dict.empty
        , peopleInVillage = Dict.map (\_ -> Tuple.first) updated
        , villageStockManagementData = villageStockManagementData
    }


{-| A revision that affects village stock management: merge it into the
village measurements cache and mark the village data for recalculation,
the way the health-center caches are kept current.
-}
updateVillageStockManagementCaches : Maybe HealthCenterId -> (VillageStockManagementMeasurements -> VillageStockManagementMeasurements) -> ModelIndexedDb -> ModelIndexedDb
updateVillageStockManagementCaches healthCenterId func model =
    case healthCenterId of
        Just id ->
            { model
                | villageStockManagementMeasurements = Dict.update id (Maybe.map (RemoteData.map func)) model.villageStockManagementMeasurements
                , villageStockManagementData = Dict.insert id NotAsked model.villageStockManagementData
            }

        Nothing ->
            model


saveMeasurementCmd :
    NominalDate
    -> encounterId
    -> PersonId
    -> Maybe NurseId
    -> Maybe HealthCenterId
    -> Maybe valueId
    -> value
    -> ReadWriteEndPoint e valueId (Measurement encounterId value) (Measurement encounterId value) params
    -> (RemoteData e () -> msg)
    -> Cmd msg
saveMeasurementCmd date encounter person nurse healthCenter savedValueId savedValue endpoint handleSavedMsg =
    let
        measurement =
            { participantId = person
            , dateMeasured = date
            , encounterId = Just encounter
            , nurse = nurse
            , healthCenter = healthCenter
            , deleted = False
            , value = savedValue
            }

        requestData =
            case savedValueId of
                Nothing ->
                    measurement
                        |> sw.post endpoint
                        |> withoutDecoder

                Just id ->
                    measurement
                        |> sw.patchFull endpoint id
                        |> withoutDecoder
    in
    toCmd (RemoteData.fromResult >> handleSavedMsg) requestData


editMeasurementCmd :
    valueId
    -> value
    -> ReadWriteEndPoint e valueId { record | value : value } c params
    -> (RemoteData e () -> msg)
    -> { record | value : value }
    -> Cmd msg
editMeasurementCmd id updatedValue endpoint handleSavedMsg measurement =
    { measurement | value = updatedValue }
        |> sw.patchFull endpoint id
        |> withoutDecoder
        |> toCmd (RemoteData.fromResult >> handleSavedMsg)


resolveIndividualParticipantsForPerson : PersonId -> IndividualEncounterType -> ModelIndexedDb -> List IndividualEncounterParticipantId
resolveIndividualParticipantsForPerson personId encounterType db =
    Dict.get personId db.individualParticipantsByPerson
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.map
            (Dict.toList
                >> List.filterMap
                    (\( participantId, participant ) ->
                        if participant.encounterType == encounterType then
                            Just participantId

                        else
                            Nothing
                    )
            )
        |> Maybe.withDefault []


{-| The participant that new encounters go on, for programmes with one
participant per person (Nutrition, Home Visit, Well Child, Child Scoreboard,
NCD). Other programmes pick their open participant instead.
-}
resolveIndividualParticipantForPerson : PersonId -> IndividualEncounterType -> ModelIndexedDb -> Maybe IndividualEncounterParticipantId
resolveIndividualParticipantForPerson personId encounterType db =
    Dict.get personId db.individualParticipantsByPerson
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.andThen (resolveMainParticipant encounterType)


{-| The participant followed by the other participants of its person and
type. A second participant of a one-per-person programme is a duplicate
holding part of the history.
-}
resolveIndividualParticipantWithDuplicates : IndividualEncounterParticipantId -> ModelIndexedDb -> List IndividualEncounterParticipantId
resolveIndividualParticipantWithDuplicates participantId db =
    Dict.get participantId db.individualParticipants
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.map
            (\participant ->
                resolveIndividualParticipantsForPerson participant.person participant.encounterType db
                    |> List.filter ((/=) participantId)
            )
        |> Maybe.withDefault []
        |> (::) participantId


resolveFamilyParticipantsForPerson : PersonId -> FamilyEncounterType -> ModelIndexedDb -> List FamilyEncounterParticipantId
resolveFamilyParticipantsForPerson personId encounterType db =
    Dict.get personId db.familyParticipantsByPerson
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.map
            (Dict.toList
                >> List.filterMap
                    (\( participantId, participant ) ->
                        if participant.encounterType == encounterType then
                            Just participantId

                        else
                            Nothing
                    )
            )
        |> Maybe.withDefault []


resolveFamilyParticipantForPerson : PersonId -> FamilyEncounterType -> ModelIndexedDb -> Maybe FamilyEncounterParticipantId
resolveFamilyParticipantForPerson personId encounterType db =
    resolveFamilyParticipantsForPerson personId encounterType db
        |> List.head


everySetsEqual : EverySet a -> EverySet a -> Bool
everySetsEqual set1 set2 =
    let
        size1 =
            EverySet.size set1

        size2 =
            EverySet.size set2

        sizeIntersect =
            EverySet.intersect set1 set2
                |> EverySet.size
    in
    (size1 == size2) && (size1 == sizeIntersect)


{-| An encounter without diagnoses is stored as "none", which is never
generated, so "none" is ignored on both sides. Stored {none} equals generated {}.
-}
storedDiagnosesEqual : a -> EverySet a -> EverySet a -> Bool
storedDiagnosesEqual noDiagnosis set1 set2 =
    everySetsEqual (EverySet.remove noDiagnosis set1) (EverySet.remove noDiagnosis set2)



-- FEATURES ON/OFF


ncdaEnabled : EverySet SiteFeature -> Bool
ncdaEnabled =
    EverySet.member FeatureNCDA


reportToWhatsAppEnabled : EverySet SiteFeature -> Bool
reportToWhatsAppEnabled =
    EverySet.member FeatureReportToWhatsApp


stockManagementHCEnabled : EverySet SiteFeature -> Bool
stockManagementHCEnabled =
    EverySet.member FeatureStockManagementHC


stockManagementVillageEnabled : EverySet SiteFeature -> Bool
stockManagementVillageEnabled =
    EverySet.member FeatureStockManagementVillage


tuberculosisManagementEnabled : EverySet SiteFeature -> Bool
tuberculosisManagementEnabled =
    EverySet.member FeatureTuberculosisManagement


groupEducationEnabled : EverySet SiteFeature -> Bool
groupEducationEnabled =
    EverySet.member FeatureGroupEducation


gpsCoordinatesEnabled : EverySet SiteFeature -> Bool
gpsCoordinatesEnabled =
    EverySet.member FeatureGPSCoordinates


hivManagementEnabled : EverySet SiteFeature -> Bool
hivManagementEnabled =
    EverySet.member FeatureHIVManagement


healthyStartEnabled : EverySet SiteFeature -> Bool
healthyStartEnabled =
    EverySet.member FeatureHealthyStart


familyNutritionEnabled : EverySet SiteFeature -> Bool
familyNutritionEnabled =
    EverySet.member FeatureFamilyNutrition


{-| A single-record measurement field after a downloaded revision. A deletion
clears the field only when it deletes the record held there, so a deleted
duplicate leaves the kept copy.
-}
resolveMeasurementSlot : id -> { a | deleted : Bool } -> Maybe ( id, { a | deleted : Bool } ) -> Maybe ( id, { a | deleted : Bool } )
resolveMeasurementSlot uuid data stored =
    if data.deleted then
        Maybe.Extra.filter (Tuple.first >> (/=) uuid) stored

    else
        Just ( uuid, data )
