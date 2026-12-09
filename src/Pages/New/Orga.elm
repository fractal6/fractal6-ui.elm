{-
   Fractale - Self-organisation for humans.
   Copyright (C) 2026 Fractale Co

   This file is part of Fractale.

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU Affero General Public License as
   published by the Free Software Foundation, either version 3 of the
   License, or (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU Affero General Public License for more details.

   You should have received a copy of the GNU Affero General Public License
   along with Fractale.  If not, see <http://www.gnu.org/licenses/>.
-}


module Pages.New.Orga exposing (Flags, Model, Msg, page)

import Assets as A
import Auth exposing (ErrState(..), parseErr2)
import Browser.Navigation as Nav
import Components.AuthModal as AuthModal
import Dict exposing (Dict)
import File exposing (File)
import File.Select as Select
import Form exposing (isLoginSendable, isPostSendable)
import Form.Help as Help
import Fractale.Error exposing (viewHttpErrors)
import Fractale.Form exposing (OrgaForm)
import Fractale.Nameid exposing (nameidEncoder)
import Fractale.Routing exposing (FractalBaseRoute(..), toLink)
import Fractale.User exposing (UserState(..), uctxFromUser)
import Fractale.View exposing (helperButton, viewUrlForm, visibility2descr, visibility2extra, visibility2icon)
import Generated.Route as Route exposing (Route, toHref)
import Global exposing (Msg(..))
import Html exposing (Html, a, br, button, div, h1, h2, hr, i, input, label, li, nav, p, span, text, textarea, ul)
import Html.Attributes exposing (attribute, autocomplete, class, classList, disabled, href, id, name, placeholder, required, rows, target, type_, value)
import Html.Events exposing (onBlur, onClick, onInput, preventDefaultOn)
import Html.Lazy as Lazy
import Http
import Iso8601 exposing (fromTime)
import Json.Decode as JD
import Loading exposing (GqlData, HttpError(..), RequestResult(..), RestData, loadingDiv)
import Markdown exposing (renderMarkdown)
import Maybe exposing (withDefault)
import ModelSchema exposing (..)
import Page exposing (Document, Page)
import Ports
import Query.QueryNode exposing (getNodeId)
import RemoteData exposing (RemoteData)
import Requests exposing (createOrga, importOrgaSpreadsheet)
import Schema.Enum.NodeType as NodeType
import Schema.Enum.NodeVisibility as NodeVisibility
import Schema.Enum.TensionEvent as TensionEvent
import Schema.Enum.TensionStatus as TensionStatus
import Schema.Enum.TensionType as TensionType
import Session exposing (GlobalCmd(..), Session)
import String.Format as Format
import Task exposing (Task)
import Text as T
import Time
import Url exposing (Url)
import Utils.Bool exposing (ternary)
import Utils.Bulma exposing (dropdownLight)
import Utils.Cmd exposing (send, sendSleep)
import Utils.DomEvents exposing (onClickPD, onDragOverPD, onKeydown)
import Utils.Html exposing (textH)
import Utils.String exposing (upH)
import Utils.Update as Update
import Utils.Url exposing (queryBuilder, queryParser)


page : Page Flags Model Msg
page =
    Page.component
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }


mapGlobalOutcmds : List GlobalCmd -> ( List (Cmd Msg), List (Cmd Global.Msg) )
mapGlobalOutcmds gcmds =
    gcmds
        |> List.map
            (\m ->
                case m of
                    DoNavigate link ->
                        ( Cmd.none, send (NavigateRaw link) )

                    DoReplaceUrl url ->
                        ( Cmd.none, send (ReplaceUrl url) )

                    DoUpdateToken ->
                        ( Cmd.none, send UpdateUserToken )

                    DoUpdateUserSession uctx ->
                        ( Cmd.none, send (UpdateUserSession uctx) )

                    _ ->
                        ( Cmd.none, Cmd.none )
            )
        |> List.unzip



--
-- Model
--


type alias Model =
    { form : OrgaForm
    , step : OrgaStep
    , result : RestData NodeId
    , hasDuplicate : Bool
    , hasBeenDuplicate : Bool
    , isWriting : Maybe Bool
    , exist_result : GqlData IdPayload
    , isImportOpen : Bool
    , importFile : Maybe File
    , importResult : RestData NodeId
    , empty : {}

    -- common
    , help : Help.State
    , refresh_trial : Int
    , authModal : AuthModal.State
    }


type OrgaStep
    = OrgaVisibilityStep
    | OrgaValidateStep
    | OrgaImportStep


stepEncoder : OrgaStep -> String
stepEncoder menu =
    case menu of
        OrgaVisibilityStep ->
            "0"

        OrgaValidateStep ->
            "1"

        OrgaImportStep ->
            "2"


stepDecoder : String -> OrgaStep
stepDecoder menu =
    case menu of
        "1" ->
            OrgaValidateStep

        "2" ->
            OrgaImportStep

        _ ->
            OrgaVisibilityStep


orgaStepToString : OrgaForm -> OrgaStep -> String
orgaStepToString form step =
    case step of
        OrgaVisibilityStep ->
            T.visibility
                ++ (case Dict.get "visibility" form.post of
                        Just visibility ->
                            " (" ++ visibility ++ ")"

                        Nothing ->
                            ""
                   )

        OrgaValidateStep ->
            T.reviewAndValidate

        OrgaImportStep ->
            T.reviewAndValidate


initModel : Session -> Maybe OrgaForm -> Model
initModel session form_m =
    { form = withDefault { post = Dict.empty, uctx = uctxFromUser session.common.user } form_m
    , step = OrgaVisibilityStep
    , result = RemoteData.NotAsked
    , hasDuplicate = False
    , hasBeenDuplicate = False
    , isWriting = Nothing
    , exist_result = NotAsked
    , isImportOpen = False
    , importFile = Nothing
    , importResult = RemoteData.NotAsked
    , empty = {}
    , help = Help.init session.common
    , refresh_trial = 0
    , authModal = AuthModal.init Nothing session.common
    }



--
-- Init
--


type alias Flags =
    ()


init : Global.Model -> Flags -> ( Model, Cmd Msg, Cmd Global.Msg )
init global flags =
    let
        session =
            global.session
    in
    case session.common.user of
        LoggedOut ->
            ( initModel session Nothing
            , Cmd.none
            , send (NavigateRaw "/")
            )

        LoggedIn uctx ->
            ( initModel session session.data.newOrgaData
                |> (\m ->
                        { m
                            | step =
                                Dict.get "step" session.common.query |> withDefault [] |> List.head |> withDefault "" |> stepDecoder
                        }
                   )
            , Cmd.none
            , Cmd.none
            )



--
-- Update
--


type Msg
    = Submit (Time.Posix -> Msg) -- Get Current Time
    | SaveData
    | PushOrga OrgaForm
    | OnChangeStep OrgaStep
    | OnSelectVisibility NodeVisibility.NodeVisibility
    | ChangeNodePost String String -- {field value}
    | CheckExist
    | CheckExistAck (GqlData NodeId)
    | SubmitOrga OrgaForm Time.Posix -- Send form
    | OrgaAck (RestData NodeId)
      -- Import
    | OnToggleImportMenu
    | OnImportOtherFormat
    | OnImportPickFile
    | OnImportFileSelected File
    | OnImportFileDrop File
    | OnImportClearFile
    | SubmitImport Time.Posix
    | ImportOrgaAck (RestData NodeId)
      -- Common
    | NoMsg
      -- Help
    | HelpMsg Help.Msg
    | AuthModalMsg AuthModal.Msg


update : Global.Model -> Msg -> Model -> ( Model, Cmd Msg, Cmd Global.Msg )
update global message model =
    let
        apis =
            global.session.apis
    in
    case message of
        Submit nextMsg ->
            ( model, Task.perform nextMsg Time.now, Cmd.none )

        SaveData ->
            ( model, Cmd.none, send (UpdateSessionNewOrgaData (Just model.form)) )

        PushOrga form ->
            ( model, createOrga apis form.post OrgaAck, Cmd.none )

        SubmitOrga form time ->
            ( { model | form = model.form, result = RemoteData.Loading, isWriting = Nothing }
            , send (PushOrga form)
            , Cmd.none
            )

        OrgaAck result ->
            case parseErr2 result model.refresh_trial of
                Authenticate ->
                    ( { model | result = RemoteData.NotAsked }, Ports.raiseAuthModal model.form.uctx, Cmd.none )

                RefreshToken i ->
                    ( { model | refresh_trial = i }, sendSleep (PushOrga model.form) 500, send UpdateUserToken )

                OkAuth n ->
                    ( { model | result = result }
                    , Cmd.none
                    , Cmd.batch
                        [ send UpdateUserToken
                        , send (UpdateSessionOrgs Nothing)
                        , send (UpdateSessionNewOrgaData Nothing)
                        , sendSleep (NavigateRaw (toLink OverviewBaseUri n.nameid [])) 500
                        ]
                    )

                DuplicateErr ->
                    ( { model
                        | result = RemoteData.Failure (BadBody T.duplicateNameError)
                        , hasDuplicate = True
                        , hasBeenDuplicate = True
                      }
                    , Cmd.none
                    , Cmd.none
                    )

                NameTooLong ->
                    ( { model
                        | result = RemoteData.Failure (BadBody T.nameTooLongError)
                        , hasDuplicate = True
                        , hasBeenDuplicate = True
                      }
                    , Cmd.none
                    , Cmd.none
                    )

                _ ->
                    ( { model | result = result }, Cmd.none, Cmd.none )

        OnChangeStep step ->
            let
                url =
                    toHref Route.New_Orga ++ "?" ++ queryBuilder [ ( "step", stepEncoder step ) ]
            in
            ( { model | step = step }
            , send SaveData
            , sendSleep (NavigateRaw url) 333
            )

        OnSelectVisibility visibility ->
            ( model
            , Cmd.batch
                [ send (ChangeNodePost "visibility" (NodeVisibility.toString visibility))
                , send (OnChangeStep OrgaValidateStep)
                ]
            , Cmd.none
            )

        ChangeNodePost field value ->
            let
                f =
                    model.form

                newForm =
                    case field of
                        "name" ->
                            { f
                                | post =
                                    f.post
                                        |> Dict.insert field value
                                        |> Dict.insert "nameid" (nameidEncoder value)
                            }

                        "nameid" ->
                            { f | post = Dict.insert field (nameidEncoder value) f.post }

                        _ ->
                            { f | post = Dict.insert field value f.post }

                ( isWriting, cmd ) =
                    if List.member field [ "name", "nameid" ] then
                        if model.isWriting == Nothing then
                            ( Just False, sendSleep CheckExist 1000 )

                        else
                            ( Just True, Cmd.none )

                    else
                        ( model.isWriting, Cmd.none )
            in
            ( { model | form = newForm, isWriting = isWriting }, cmd, Cmd.none )

        CheckExist ->
            case model.isWriting of
                Just False ->
                    case Dict.get "nameid" model.form.post of
                        Just nameid ->
                            ( { model | isWriting = Nothing }, getNodeId apis nameid CheckExistAck, Cmd.none )

                        Nothing ->
                            ( { model | isWriting = Nothing }, Cmd.none, Cmd.none )

                Just True ->
                    ( { model | isWriting = Just False }, sendSleep CheckExist 1000, Cmd.none )

                Nothing ->
                    ( model, Cmd.none, Cmd.none )

        CheckExistAck result ->
            case result of
                Success _ ->
                    ( { model | hasDuplicate = True, hasBeenDuplicate = True }, Cmd.none, Cmd.none )

                _ ->
                    ( { model | hasDuplicate = False }, Cmd.none, Cmd.none )

        -- Import
        OnToggleImportMenu ->
            ( { model | isImportOpen = not model.isImportOpen }, Cmd.none, Cmd.none )

        OnImportOtherFormat ->
            ( { model | isImportOpen = False }
            , send (HelpMsg (Help.OnOpenPrefill "AskQuestion" T.importOrgaRequestTitle T.importOrgaRequestMessage))
            , Cmd.none
            )

        OnImportPickFile ->
            ( model
            , Select.file [ "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet", "application/vnd.ms-excel", "application/vnd.oasis.opendocument.spreadsheet", "text/csv", ".csv" ] OnImportFileSelected
            , Cmd.none
            )

        OnImportFileSelected file ->
            ( { model | importFile = Just file }, Cmd.none, Cmd.none )

        OnImportFileDrop file ->
            ( { model | importFile = Just file }, Cmd.none, Cmd.none )

        OnImportClearFile ->
            ( { model | importFile = Nothing }, Cmd.none, Cmd.none )

        SubmitImport _ ->
            case model.importFile of
                Just file ->
                    let
                        post =
                            model.form.post
                                |> Dict.insert "format" "holaspirit"
                    in
                    ( { model | importResult = RemoteData.Loading }
                    , importOrgaSpreadsheet apis file post ImportOrgaAck
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none, Cmd.none )

        ImportOrgaAck result ->
            case parseErr2 result model.refresh_trial of
                OkAuth n ->
                    ( { model | importResult = result }
                    , Cmd.none
                    , Cmd.batch
                        [ send UpdateUserToken
                        , send (UpdateSessionOrgs Nothing)
                        , send (UpdateSessionNewOrgaData Nothing)
                        , sendSleep (NavigateRaw (toLink OverviewBaseUri n.nameid [])) 500
                        ]
                    )

                DuplicateErr ->
                    ( { model
                        | importResult = RemoteData.Failure (BadBody T.duplicateNameError)
                        , hasDuplicate = True
                        , hasBeenDuplicate = True
                      }
                    , Cmd.none
                    , Cmd.none
                    )

                NameTooLong ->
                    ( { model
                        | importResult = RemoteData.Failure (BadBody T.nameTooLongError)
                        , hasDuplicate = True
                        , hasBeenDuplicate = True
                      }
                    , Cmd.none
                    , Cmd.none
                    )

                _ ->
                    ( { model | importResult = result }, Cmd.none, Cmd.none )

        -- Common
        NoMsg ->
            ( model, Cmd.none, Cmd.none )

        -- Help
        HelpMsg msg ->
            let
                ( help, out ) =
                    Help.update apis msg model.help

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | help = help }, out.cmds |> List.map (\m -> Cmd.map HelpMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        AuthModalMsg msg ->
            let
                ( data, out ) =
                    AuthModal.update apis msg model.authModal

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds

                -- reload silently the page if needed
                cmds_extra =
                    out.result
                        |> Maybe.map
                            (\o ->
                                if Tuple.first o then
                                    [ Nav.replaceUrl global.key (Url.toString global.url) ]

                                else
                                    []
                            )
                        |> withDefault []
            in
            ( { model | authModal = data }, out.cmds |> List.map (\m -> Cmd.map AuthModalMsg m) |> List.append (cmds ++ cmds_extra) |> Cmd.batch, Cmd.batch gcmds )


subscriptions : Global.Model -> Model -> Sub Msg
subscriptions global model =
    (Help.subscriptions |> List.map (\s -> Sub.map HelpMsg s))
        ++ (AuthModal.subscriptions |> List.map (\s -> Sub.map AuthModalMsg s))
        |> Sub.batch


view : Global.Model -> Model -> Document Msg
view global model =
    { title = "Create your organisation"
    , body =
        [ view_ global model
        , Lazy.lazy2 Help.view model.empty model.help |> Html.map HelpMsg
        , Lazy.lazy2 AuthModal.view model.empty model.authModal |> Html.map AuthModalMsg
        ]
    }


view_ : Global.Model -> Model -> Html Msg
view_ global model =
    div [ id "createOrga", class "columns is-centered top-section" ]
        [ div [ class "column is-4-fullhd is-5-desktop" ]
            [ h1 [ class "title has-text-centered" ] [ text T.createYourOrganisation ]
            , viewBreadcrumb model
            , if model.importResult == RemoteData.Loading then
                viewImportLoading

              else
                case model.step of
                    OrgaVisibilityStep ->
                        viewOrgaVisibility model

                    OrgaValidateStep ->
                        div []
                            [ viewImportOrga model
                            , viewOrgaValidate model
                            ]

                    OrgaImportStep ->
                        viewOrgaImport model
            ]
        ]


viewBreadcrumb : Model -> Html Msg
viewBreadcrumb model =
    let
        path =
            case model.step of
                OrgaImportStep ->
                    [ OrgaVisibilityStep, OrgaImportStep ]

                _ ->
                    [ OrgaVisibilityStep, OrgaValidateStep ]
    in
    nav [ class "breadcrumb has-succeeds-separator lifeline is-small", attribute "aria-labels" "breadcrumbs" ]
        [ ul [] <|
            List.map
                (\x ->
                    li [ classList [ ( "is-active", x == model.step ) ] ] [ a [ onClickPD NoMsg, target "_blank" ] [ text (orgaStepToString model.form x) ] ]
                )
                path
        ]


viewImportLoading : Html Msg
viewImportLoading =
    div [ class "has-text-centered mt-6" ]
        [ loadingDiv
        , p [ class "mt-4 is-size-5 has-text-grey" ] [ text T.importOrgaLoading ]
        ]


viewImportOrga : Model -> Html Msg
viewImportOrga model =
    div [ class "is-smaller mb-5" ]
        [ text (T.haveProjectElsewhere ++ " ")
        , dropdownLight
            { dropdown_id = "importOrgaMenu"
            , isOpen = model.isImportOpen
            , dropdown_cls = ""
            , button_cls = ""
            , button_html =
                span [ class "button-light is-link" ]
                    [ text T.importExistingOrga ]
            , menu_cls = ""
            , content_cls = "has-text-left"
            , content_html =
                div []
                    [ a [ class "dropdown-item", onClickPD (OnChangeStep OrgaImportStep), target "_blank" ]
                        [ text T.importFromHolaspirit ]
                    , a [ class "dropdown-item", onClickPD OnImportOtherFormat, target "_blank" ]
                        [ text T.importOtherFormat ]
                    ]
            , msg = OnToggleImportMenu
            }
        ]


viewOrgaImport : Model -> Html Msg
viewOrgaImport model =
    let
        post =
            model.form.post

        nameVal =
            Dict.get "name" post |> withDefault ""

        aboutVal =
            Dict.get "about" post |> withDefault ""

        hasFile =
            model.importFile /= Nothing

        isSendable =
            isPostSendable [ "name" ] post && hasFile

        isLoading =
            model.importResult == RemoteData.Loading

        submitImport =
            ternary isSendable [ onClick (Submit SubmitImport) ] []

        onFileDrop =
            preventDefaultOn "drop"
                (JD.at [ "dataTransfer", "files" ] (JD.oneOrMore (\f _ -> f) File.decoder)
                    |> JD.map (\f -> ( OnImportFileDrop f, True ))
                )
    in
    div []
        [ div [ class "field" ]
            [ div [ class "label" ] [ text T.name ]
            , div [ class "control" ]
                [ input
                    [ class "input autofocus followFocus"
                    , attribute "data-nextfocus" "aboutField"
                    , autocomplete False
                    , type_ "text"
                    , placeholder T.name
                    , value nameVal
                    , onInput <| ChangeNodePost "name"
                    , onBlur SaveData
                    , required True
                    ]
                    []
                , p [ class "help" ] [ text T.orgaNameHelp ]
                ]
            , if model.hasDuplicate || model.hasBeenDuplicate then
                div [ class "mt-3" ]
                    [ viewUrlForm (Dict.get "nameid" post) (ChangeNodePost "nameid") model.hasDuplicate ]

              else
                text ""
            , if model.hasDuplicate then
                let
                    nid =
                        Dict.get "nameid" post |> withDefault ""

                    username =
                        model.form.uctx.username
                in
                div [ class "message is-danger is-small mt-1" ]
                    [ p [ class "message-body" ]
                        (if String.length nid > 42 then
                            [ text T.nameTooLongError ]

                         else
                            [ text T.duplicateNameError
                            , p [ class "mt-2" ] [ renderMarkdown "" "f6-error" (T.duplicateOrgHint |> Format.value nid |> Format.value username) ]
                            ]
                        )
                    ]

              else
                text ""
            ]
        , div [ class "field" ]
            [ div [ class "label" ] [ text T.about ]
            , div [ class "control" ]
                [ input
                    [ id "aboutField"
                    , class "input"
                    , autocomplete False
                    , type_ "text"
                    , placeholder T.aboutOpt
                    , value aboutVal
                    , onInput <| ChangeNodePost "about"
                    , onBlur SaveData
                    ]
                    []
                ]
            , p [ class "help" ] [ text T.aboutHelp ]
            ]
        , div [ class "field my-5" ]
            [ div [ class "label" ] [ text T.spreadsheetFormats ]
            , case model.importFile of
                Just file ->
                    div
                        [ class "box has-text-centered is-success is-soft" ]
                        [ A.icon1 "icon-check icon-2x has-text-success" " "
                        , text (File.name file)
                        , span [ class "ml-3 button-light has-text-danger is-smaller", onClickPD OnImportClearFile, target "_blank" ] [ A.icon0 "icon-x" ]
                        ]

                Nothing ->
                    div
                        [ class "box has-text-centered is-clickable"
                        , onClick OnImportPickFile
                        , onDragOverPD NoMsg
                        , onFileDrop
                        ]
                        [ div [ class "has-text-grey" ]
                            [ p [] [ A.icon "icon-file icon-2x" ]
                            , p [] [ text T.clickOrDropFile ]
                            ]
                        ]
            ]
        , div [ class "field pt-3 level is-mobile" ]
            [ div [ class "level-left" ]
                [ button [ class "button", onClick <| OnChangeStep OrgaVisibilityStep ]
                    [ A.icon0 "icon-chevron-left", text T.back ]
                ]
            , div [ class "level-right" ]
                [ div [ class "buttons" ]
                    [ button
                        ([ class "button has-text-weight-semibold"
                         , classList [ ( "is-success", isSendable ), ( "is-loading", isLoading ) ]
                         , disabled (not isSendable)
                         ]
                            ++ submitImport
                        )
                        [ text T.import_ ]
                    ]
                ]
            ]
        , case model.importResult of
            RemoteData.Failure err ->
                viewHttpErrors err

            _ ->
                text ""
        ]


viewOrgaVisibility : Model -> Html Msg
viewOrgaVisibility model =
    let
        form =
            model.form
    in
    div [ class "content" ]
        [ div [ class "subtitle" ] [ text T.organisationVisibility ]

        -- Show the choices as card.
        , NodeVisibility.list
            |> List.filter (\x -> x /= NodeVisibility.Secret)
            |> List.map
                (\x ->
                    let
                        isActive =
                            Just x == NodeVisibility.fromString (Dict.get "visibility" form.post |> withDefault "")
                    in
                    div
                        [ class "card has-border column p-0 m-3 is-h is-clickable"
                        , classList [ ( "is-selected is-selectable", isActive ) ]

                        -- @debug: onCLick here do not work sometimes (for the 2nd element of the list ???
                        ]
                        [ div [ class "card-content p-4", onClick (OnSelectVisibility x) ]
                            [ h2 [ class "is-strong is-size-5 mb-5" ] [ A.icon1 (visibility2icon x ++ " icon-bg") (NodeVisibility.toString x) ]
                            , div [ class "content is-smaller" ] [ text (visibility2descr x), br [] [], br [] [], span [ class "help-label " ] [ text (visibility2extra x) ] ]
                            ]
                        ]
                )
            |> div [ class "columns" ]
        ]


viewOrgaValidate : Model -> Html Msg
viewOrgaValidate model =
    let
        post =
            model.form.post

        isLoading =
            model.result == RemoteData.Loading

        isSendable =
            isPostSendable [ "name", "purpose" ] post

        submitOrga =
            ternary isSendable [ onClick (Submit <| SubmitOrga model.form) ] []

        --
        name =
            Dict.get "name" post |> withDefault ""

        about =
            Dict.get "about" post |> withDefault ""

        purpose =
            Dict.get "purpose" post |> withDefault ""
    in
    div []
        [ div [ class "field" ]
            [ div [ class "label" ] [ text T.name ]
            , div [ class "control" ]
                [ input
                    [ class "input autofocus followFocus"
                    , attribute "data-nextfocus" "aboutField"
                    , autocomplete False
                    , type_ "text"
                    , placeholder T.name
                    , value name
                    , onInput <| ChangeNodePost "name"
                    , onBlur SaveData
                    , required True
                    ]
                    []
                , p [ class "help" ] [ text T.orgaNameHelp ]
                ]
            , if model.hasDuplicate || model.hasBeenDuplicate then
                div [ class "mt-3" ]
                    [ viewUrlForm (Dict.get "nameid" post) (ChangeNodePost "nameid") model.hasDuplicate ]

              else
                text ""
            , if model.hasDuplicate then
                let
                    nid =
                        Dict.get "nameid" post |> withDefault ""

                    username =
                        model.form.uctx.username
                in
                div [ class "message is-danger is-small mt-1" ]
                    [ p [ class "message-body" ]
                        (if String.length nid > 42 then
                            [ text T.nameTooLongError ]

                         else
                            [ text T.duplicateNameError
                            , p [ class "mt-2" ] [ renderMarkdown "" "f6-error" (T.duplicateOrgHint |> Format.value nid |> Format.value username) ]
                            ]
                        )
                    ]

              else
                text ""
            ]
        , div [ class "field" ]
            [ div [ class "label" ] [ text T.about ]
            , div [ class "control" ]
                [ input
                    [ id "aboutField"
                    , class "input followFocus"
                    , attribute "data-nextfocus" "textAreaModal"
                    , autocomplete False
                    , type_ "text"
                    , placeholder T.aboutOpt
                    , value about
                    , onInput <| ChangeNodePost "about"
                    , onBlur SaveData
                    ]
                    []
                ]
            , p [ class "help" ] [ text T.aboutHelp ]
            ]
        , div [ class "field" ]
            [ div [ class "label" ]
                [ text T.purpose, helperButton "ml-2" (T.purposeHelper |> Format.value T.orgaSubject) ]
            , div [ class "control" ]
                [ textarea
                    [ id "textAreaModal"
                    , class "textarea"
                    , rows 5
                    , placeholder T.purpose
                    , value purpose
                    , onInput <| ChangeNodePost "purpose"
                    , onBlur SaveData
                    , required True
                    ]
                    []
                ]
            , p [ class "help" ] [ text T.purposeHelpOrga ]
            ]
        , div [ class "field pt-3 level is-mobile" ]
            [ div [ class "level-left" ]
                [ button [ class "button", onClick <| OnChangeStep OrgaVisibilityStep ]
                    [ A.icon0 "icon-chevron-left", text T.back ]
                ]
            , div [ class "level-right" ]
                [ div [ class "buttons" ]
                    [ button
                        ([ class "button has-text-weight-semibold"
                         , classList [ ( "is-success", isSendable ), ( "is-loading", isLoading ) ]
                         , disabled (not isSendable)
                         ]
                            ++ submitOrga
                        )
                        [ text T.create ]
                    ]
                ]
            ]
        , case model.result of
            RemoteData.Failure err ->
                viewHttpErrors err

            _ ->
                text ""
        ]
