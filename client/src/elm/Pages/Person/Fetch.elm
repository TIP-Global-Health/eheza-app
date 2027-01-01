module Pages.Person.Fetch exposing (fetch, fetchForCreateOrEdit, fetchNationalIdCheck, fetchSessionForInitiator)

import AssocList as Dict
import Backend.Entities exposing (..)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..))
import Backend.Person.Form exposing (PersonForm)
import Backend.Person.Model exposing (Initiator(..))
import EverySet
import Pages.Person.Utils exposing (nationalIdToCheck)
import RemoteData exposing (RemoteData(..))
import SyncManager.Model exposing (Site)


fetch : PersonId -> Initiator -> ModelIndexedDb -> List MsgIndexedDb
fetch id initiator db =
    let
        addParticipants participant accum =
            -- We add them both, and then as a final step remove the id itself,
            -- since we'll fetch that anyway.
            accum
                |> EverySet.insert participant.child
                |> EverySet.insert participant.adult
                |> EverySet.remove id

        -- We also need to fetch the person data for the other half of
        -- participant pairings even if not a family member.
        participantMembers =
            Dict.get id db.participantsByPerson
                |> Maybe.withDefault NotAsked
                |> RemoteData.map
                    (Dict.values
                        >> List.foldl addParticipants EverySet.empty
                        >> EverySet.toList
                        >> List.map FetchPerson
                    )
                |> RemoteData.withDefault []
    in
    fetchFamilyMembers id db
        ++ participantMembers
        ++ fetchSessionForInitiator initiator
        ++ [ FetchPerson id
           , FetchRelationshipsForPerson id
           , FetchParticipantsForPerson id
           , FetchClinics
           ]


fetchForCreateOrEdit : Maybe PersonId -> Initiator -> ModelIndexedDb -> List MsgIndexedDb
fetchForCreateOrEdit related initiator db =
    let
        newbornEnrolmentData =
            -- Saving a baby registered from Enrol newborn links it to the
            -- encounter's pregnancy, so the encounter and the pregnancy must
            -- both stay loaded.
            case initiator of
                PrenatalNextStepsNewbornEnrolmentOrigin _ encounterId ->
                    FetchPrenatalEncounter encounterId
                        :: (Dict.get encounterId db.prenatalEncounters
                                |> Maybe.andThen RemoteData.toMaybe
                                |> Maybe.map (.participant >> FetchIndividualEncounterParticipant >> List.singleton)
                                |> Maybe.withDefault []
                           )

                _ ->
                    []
    in
    [ FetchHealthCenters
    , FetchVillages
    , FetchClinics
    ]
        ++ (related
                |> Maybe.map (\id -> FetchPerson id :: fetchFamilyMembers id db)
                |> Maybe.withDefault []
           )
        ++ fetchSessionForInitiator initiator
        ++ newbornEnrolmentData


{-| The registration form's national ID check against existing people.
-}
fetchNationalIdCheck : Site -> PersonForm -> List MsgIndexedDb
fetchNationalIdCheck site =
    nationalIdToCheck site >> Maybe.map (FetchPeopleByNationalId >> List.singleton) >> Maybe.withDefault []


{-| Fetches the session a page was opened from, when it was opened from a group
encounter. The pages that use this read the session to decide what to offer:
which group to add someone to, and which children are the right age for it.
-}
fetchSessionForInitiator : Initiator -> List MsgIndexedDb
fetchSessionForInitiator initiator =
    case initiator of
        GroupEncounterOrigin sessionId ->
            [ FetchSession sessionId ]

        _ ->
            []


fetchFamilyMembers : PersonId -> ModelIndexedDb -> List MsgIndexedDb
fetchFamilyMembers id db =
    Dict.get id db.relationshipsByPerson
        |> Maybe.withDefault NotAsked
        |> RemoteData.map (Dict.values >> List.map (.relatedTo >> FetchPerson))
        |> RemoteData.withDefault []
