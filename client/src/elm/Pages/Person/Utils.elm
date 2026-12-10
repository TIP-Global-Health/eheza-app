module Pages.Person.Utils exposing (nationalIdCheckPending, nationalIdToCheck)

import AssocList as Dict
import Backend.Model exposing (ModelIndexedDb)
import Backend.Person.Form exposing (PersonForm, nationalIdNumber)
import Form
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
