module Pages.Components.Utils exposing
    ( healthCentersByName
    , isSyncComplete
    , populationSelectionOptionFromString
    , populationSelectionOptionToString
    , reportTableDataToCSV
    , reportTablesDataToCSV
    , syncExplanation
    , syncStatusAndProgress
    , viewSyncingPlaceholder
    )

import App.Types exposing (Language)
import Backend.Components.Model exposing (HealthCenterData)
import Html exposing (Html, div, text)
import Html.Attributes exposing (class)
import Http
import Maybe.Extra exposing (isJust, isNothing)
import Pages.Components.Types exposing (PopulationSelectionOption(..))
import Pages.Model exposing (MetricsResultsTableData)
import Pages.Reports.Utils exposing (csvRow)
import Translate exposing (translate)
import Utils.WebData exposing (errorString)


{-| Health centers in the order every health center list shows them:
alphabetical, ignoring case, so "abaco" sorts before "ACHI".
-}
healthCentersByName : List HealthCenterData -> List HealthCenterData
healthCentersByName =
    List.sortBy (.name >> String.toLower)


populationSelectionOptionToString : PopulationSelectionOption -> String
populationSelectionOptionToString selectionOption =
    case selectionOption of
        SelectionOptionGlobal ->
            "all"

        SelectionOptionDemographics ->
            "demographics"

        SelectionOptionHealthCenter ->
            "hc"


populationSelectionOptionFromString : String -> Maybe PopulationSelectionOption
populationSelectionOptionFromString selectionOption =
    case selectionOption of
        "all" ->
            Just SelectionOptionGlobal

        "demographics" ->
            Just SelectionOptionDemographics

        "hc" ->
            Just SelectionOptionHealthCenter

        _ ->
            Nothing


{-| The (status, progress) pair on the download badge, from the records
downloaded so far, `remainingForDownload` and `downloadError`. A download
error shows FAILED.
-}
syncStatusAndProgress : Int -> Maybe Int -> Maybe Http.Error -> ( String, String )
syncStatusAndProgress downloaded maybeRemaining downloadError =
    let
        ( status, progress ) =
            maybeRemaining
                |> Maybe.map
                    (\remainingForDownload ->
                        ( if remainingForDownload == 0 then
                            "COMPLETED"

                          else
                            "IN PROCESS"
                        , String.fromInt downloaded ++ " / " ++ String.fromInt (downloaded + remainingForDownload)
                        )
                    )
                |> Maybe.withDefault ( "PENDING", "0 / 0" )
    in
    if isJust downloadError then
        ( "FAILED"
        , if isNothing maybeRemaining then
            -- No batch arrived, so the total is not known.
            String.fromInt downloaded

          else
            progress
        )

    else
        ( status, progress )


{-| True once every batch has arrived (`remainingForDownload` is `Just 0`).
Pages show their inputs only then. A failed batch stops the download with
`downloadError` set, so this stays False.
-}
isSyncComplete : Maybe Int -> Bool
isSyncComplete remaining =
    remaining == Just 0


{-| Shown in place of a page's inputs and content while the download runs,
or after it failed.
-}
viewSyncingPlaceholder : Language -> Int -> Maybe Int -> Maybe Http.Error -> Html msg
viewSyncingPlaceholder language downloaded maybeRemaining downloadError =
    let
        ( syncStatus, progress ) =
            syncStatusAndProgress downloaded maybeRemaining downloadError
    in
    div [ class "sync-placeholder" ]
        [ div [ class "sync-status" ] [ text syncStatus ]
        , div [ class "explanation" ] [ text <| syncExplanation language downloadError ]
        , div [ class "progress" ] [ text progress ]
        ]


reportTablesDataToCSV : List MetricsResultsTableData -> String
reportTablesDataToCSV =
    List.map reportTableDataToCSV
        >> String.join "\n\n"


reportTableDataToCSV : MetricsResultsTableData -> String
reportTableDataToCSV tableData =
    [ csvRow [ tableData.heading ]
    , csvRow tableData.captions
    , List.map csvRow tableData.rows
        |> String.join "\n"
    ]
        |> String.join "\n"


{-| The text under the download-status badge.
-}
syncExplanation : Language -> Maybe Http.Error -> String
syncExplanation language downloadError =
    case downloadError of
        Just error ->
            let
                reason =
                    errorString language error
                        |> String.trim

                -- The reason ends the sentence, so its own full stop goes.
                reasonWithoutStop =
                    if String.endsWith "." reason then
                        String.dropRight 1 reason

                    else
                        reason
            in
            translate language (Translate.DownloadFailedExplanation reasonWithoutStop)

        Nothing ->
            translate language Translate.DownloadingExplanation
