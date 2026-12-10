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


{-| The national ID typed on the form, once long enough to check against
existing people, e.g. a 16-digit Rwandan ID.
-}
nationalIdToCheck : PersonForm -> Maybe String
nationalIdToCheck form =
    (Form.getFieldAsString nationalIdNumber form).value
        |> Maybe.map String.trim
        |> Maybe.Extra.filter (\nationalId -> String.length nationalId > 13)


{-| True while the registration form's national ID has not yet been checked
against existing people, so Save waits for the duplicate warning.
-}
nationalIdCheckPending : PersonForm -> ModelIndexedDb -> Bool
nationalIdCheckPending form db =
    nationalIdToCheck form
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


{-| Among the national ID search results, a person whose ID is the given one.
The search also returns IDs that only start with it, e.g. "12345" for "123".
Case and surrounding spaces are ignored.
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
