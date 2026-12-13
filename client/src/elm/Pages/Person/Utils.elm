module Pages.Person.Utils exposing (nationalIdCheckPending, nationalIdToCheck, personWithSameNationalId)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (PersonId)
import Backend.Model exposing (ModelIndexedDb)
import Backend.Person.Form exposing (PersonForm, nationalIdNumber)
import Backend.Person.Model exposing (Person)
import Form
import List.Extra
import Maybe.Extra
import RemoteData exposing (RemoteData(..))
import SyncManager.Model exposing (Site)


{-| The national ID typed on the form, once long enough to check against
existing people, e.g. a 16-digit Rwandan ID.
-}
nationalIdToCheck : Site -> PersonForm -> Maybe String
nationalIdToCheck _ form =
    (Form.getFieldAsString nationalIdNumber form).value
        |> Maybe.map String.trim
        |> Maybe.Extra.filter (\nationalId -> String.length nationalId > 13)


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
