module Pages.Person.Utils exposing (nationalIdCheckPending, nationalIdToCheck, personWithSameNationalId)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (PersonId)
import Backend.Model exposing (ModelIndexedDb)
import Backend.Person.Form exposing (PersonForm, nationalIdIsFreeText, nationalIdNumber)
import Backend.Person.Model exposing (Person)
import Form
import List.Extra
import Maybe.Extra
import RemoteData exposing (RemoteData(..))
import SyncManager.Model exposing (Site)


{-| The national ID typed on the form, once it can be checked against existing
people: any free-text ID, or a Rwandan ID from its 14th digit.
-}
nationalIdToCheck : Site -> PersonForm -> Maybe String
nationalIdToCheck site form =
    let
        checkable nationalId =
            if nationalIdIsFreeText site then
                not (String.isEmpty nationalId)

            else
                String.length nationalId > 13
    in
    (Form.getFieldAsString nationalIdNumber form).value
        |> Maybe.map String.trim
        |> Maybe.Extra.filter checkable


{-| True while the registration form's national ID has not yet been checked
against existing people, so Save waits for the duplicate warning.
-}
nationalIdCheckPending : Site -> PersonForm -> ModelIndexedDb -> Bool
nationalIdCheckPending site form db =
    nationalIdToCheck site form
        |> Maybe.map
            (\nationalId ->
                case Dict.get nationalId db.personSearchesByNationalId of
                    Just (Success _) ->
                        False

                    Just (Failure _) ->
                        False

                    _ ->
                        True
            )
        |> Maybe.withDefault False


{-| The search result whose national ID is the given one, ignoring case and
spaces around it. The search also returns longer IDs that start with it.
-}
personWithSameNationalId : String -> Dict PersonId Person -> Maybe Person
personWithSameNationalId nationalId results =
    let
        normalize =
            String.trim >> String.toLower

        normalizedId =
            normalize nationalId
    in
    Dict.values results
        |> List.Extra.find (.nationalIdNumber >> Maybe.map normalize >> (==) (Just normalizedId))
