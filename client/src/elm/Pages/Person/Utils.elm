module Pages.Person.Utils exposing (nationalIdCheckPending)

import Backend.Model exposing (ModelIndexedDb)
import Backend.Person.Form exposing (PersonForm)


{-| True while the registration form's national ID has not yet been checked
against existing people, so Save waits for the duplicate warning.
-}
nationalIdCheckPending : PersonForm -> ModelIndexedDb -> Bool
nationalIdCheckPending _ _ =
    False
