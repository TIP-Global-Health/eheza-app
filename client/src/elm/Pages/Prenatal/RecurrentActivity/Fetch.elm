module Pages.Prenatal.RecurrentActivity.Fetch exposing (fetch, fetchForLabsHistory)

import Backend.Entities exposing (..)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..))
import Pages.Prenatal.Encounter.Fetch


fetch : PrenatalEncounterId -> ModelIndexedDb -> List MsgIndexedDb
fetch id db =
    Pages.Prenatal.Encounter.Fetch.fetch id db


{-| The lab-history page: today's visit, where the page was opened, and the
earlier visit whose result is entered.
-}
fetchForLabsHistory : PrenatalEncounterId -> PrenatalEncounterId -> ModelIndexedDb -> List MsgIndexedDb
fetchForLabsHistory originEncounterId labEncounterId db =
    -- A result entered here reports its diagnosis to today's visit, so that
    -- visit is kept loaded too.
    FetchPrenatalEncounter originEncounterId :: fetch labEncounterId db
