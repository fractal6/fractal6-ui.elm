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


module Org.Project exposing (Flags, Model, Msg, init, page, subscriptions, update, view)

import Assets as A
import Auth exposing (ErrState(..), getProjectRights)
import Browser.Navigation as Nav
import Components.ActionPanel as ActionPanel
import Components.AuthModal as AuthModal
import Components.Board as Board
import Components.CardPanel as CardPanel exposing (CardPanelResult(..))
import Components.HelperBar as HelperBar
import Components.JoinOrga as JoinOrga
import Components.LabelSearchPanel as LabelSearchPanel
import Components.LinkTensionPanel as LinkTensionPanel exposing (ColTarget)
import Components.OrgaMenu as OrgaMenu
import Components.ProjectColumnModal as ProjectColumnModal exposing (ModalType(..))
import Components.ProjectSettingsPanel as ProjectSettingsPanel
import Components.TreeMenu as TreeMenu
import Components.UserSearchPanel as UserSearchPanel
import Dict
import Fifo exposing (Fifo)
import Form.Help as Help
import Form.NewTension as NTF
import Fractale.Error exposing (viewGqlErrors, viewGqlErrorsLight)
import Fractale.Form exposing (..)
import Fractale.Graph exposing (..)
import Fractale.HotUpdate exposing (..)
import Fractale.Nameid exposing (contractIdCodec, nearestCircleid)
import Fractale.Routing exposing (Flags_, FractalBaseRoute(..), NodeFocus, focusFromNameid, focusFromPath, focusState, id3Changed, nameidFromFlags, toLink)
import Fractale.User exposing (..)
import Fractale.View exposing (viewCircleTarget, viewRole, viewUserFull)
import Generated.Route as Route exposing (toHref)
import Global exposing (Msg(..), viewNotif)
import Html exposing (Html, a, button, div, h2, hr, i, input, span, tbody, td, text, th, thead, tr)
import Html.Attributes exposing (attribute, autocomplete, autofocus, class, classList, href, id, placeholder, style, title, type_, value)
import Html.Events exposing (onClick, onInput, onMouseEnter, onMouseLeave)
import Html.Lazy as Lazy
import List.Extra as LE
import Loading exposing (GqlData, RequestResult(..), fromMaybeData, isFailure, isLoading, withDefaultData, withMapData, withMaybeData, withMaybeMapData)
import Maybe exposing (withDefault)
import ModelSchema exposing (..)
import Page exposing (Document, Page)
import Ports
import Query.QueryNode exposing (queryLocalGraph)
import Query.QueryProject exposing (getProject)
import Schema.Enum.NodeType as NodeType
import Schema.Enum.ProjectColumnType as ProjectColumnType
import Schema.Enum.ProjectStatus as ProjectStatus
import Schema.Enum.TensionEvent as TensionEvent
import Session exposing (CommonMsg, GlobalCmd(..), SessionCommon)
import Text as T
import Time
import Url
import Utils.Bool exposing (ternary)
import Utils.Cmd exposing (send, sendNow, sendSleep)
import Utils.DomEvents exposing (onKeydown, onMousedownPD)
import Utils.List exposing (insertAt)
import Utils.Maybe exposing (unwrap)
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
                    -- Global
                    DoFocus nameid ->
                        ( [], send (NavigateNode nameid) )

                    DoNavigate link ->
                        ( [], send (NavigateRaw link) )

                    DoReplaceUrl url ->
                        ( [], send (ReplaceUrl url) )

                    DoUpdateToken ->
                        ( [], send UpdateUserToken )

                    DoUpdateUserSession uctx ->
                        ( [], send (UpdateUserSession uctx) )

                    DoUpdatePath path ->
                        ( [], send (UpdateSessionPath path) )

                    DoUpdateTree tree ->
                        ( [], send (UpdateSessionTree tree) )

                    DoUpdateOrgs orgs ->
                        ( [], send (UpdateSessionOrgs orgs) )

                    DoToggleWatchOrga a ->
                        ( [], send (ToggleWatchOrga a) )

                    DoUpdateScreen a ->
                        ( [], send (UpdateSessionScreen a) )

                    DoPushSystemNotif a ->
                        ( [], send (OnPushSystemNotif a) )

                    -- Component
                    DoCreateTension a ntm d ->
                        case ntm of
                            Nothing ->
                                ( [ Cmd.map NewTensionMsg <| send (NTF.OnOpen (FromNameid a) d) ], Cmd.none )

                            Just NodeType.Circle ->
                                ( [ Cmd.map NewTensionMsg <| send (NTF.OnOpenCircle (FromNameid a)) ], Cmd.none )

                            Just NodeType.Role ->
                                ( [ Cmd.map NewTensionMsg <| send (NTF.OnOpenRole (FromNameid a)) ], Cmd.none )

                    DoJoinOrga a ->
                        ( [ Cmd.map JoinOrgaMsg <| send (JoinOrga.OnOpen a JoinOrga.JoinOne) ], Cmd.none )

                    DoOpenActionPanel a b c ->
                        ( [ send <| OpenActionPanel a b c ], Cmd.none )

                    DoOpenLinkTensionPanel a ->
                        ( [ send <| OpenTensionPane a ], Cmd.none )

                    DoOpenCardPanel a ->
                        ( [ send (OnOpenCardPanel a) ], Cmd.none )

                    DoToggleTreeMenu ->
                        ( [ Cmd.map TreeMenuMsg <| send TreeMenu.OnToggle ], Cmd.none )

                    DoFetchNode nameid ->
                        ( [ Cmd.map TreeMenuMsg <| sendSleep (TreeMenu.FetchNewNode nameid False) 333 ], Cmd.none )

                    DoAddNodes nodes ->
                        ( [ Cmd.map TreeMenuMsg <| send (TreeMenu.AddNodes nodes) ], Cmd.none )

                    DoUpdateNode nameid fun ->
                        ( [ Cmd.map TreeMenuMsg <| send (TreeMenu.UpdateNode nameid fun) ], Cmd.none )

                    DoDelNodes nameids ->
                        ( [ Cmd.map TreeMenuMsg <| send (TreeMenu.DelNodes nameids) ], Cmd.none )

                    DoMoveNode a b c ->
                        ( [ Cmd.map TreeMenuMsg <| send (TreeMenu.MoveNode a b c) ], Cmd.none )

                    DoUpdateDraft draftUpdate ->
                        ( [], send (Global.UpdateDraft draftUpdate) )

                    _ ->
                        ( [], Cmd.none )
            )
        |> List.unzip
        |> Tuple.mapFirst List.concat


{-| Recompute project admin rights once both `path_data` and `project_data`
are loaded. Emits a `Board.OnSetIsAdmin` only when the value actually changes.
Why: `path_data` and `project_data` are fetched in parallel, and
`getProjectRights` returns False whenever `path_data` is not yet `Success`.
-}
syncProjectAdmin : UserState -> GqlData LocalGraph -> GqlData ProjectData -> Bool -> ( Bool, Cmd Msg )
syncProjectAdmin user path_data project_data currentIsAdmin =
    case ( user, path_data, project_data ) of
        ( LoggedIn uctx, Success _, Success data ) ->
            let
                newIsAdmin =
                    getProjectRights uctx data path_data
            in
            if newIsAdmin == currentIsAdmin then
                ( currentIsAdmin, Cmd.none )

            else
                ( newIsAdmin, Cmd.map BoardMsg (send (Board.OnSetIsAdmin newIsAdmin)) )

        _ ->
            ( currentIsAdmin, Cmd.none )



--
-- Model
--


type alias Model =
    { -- Focus
      node_focus : NodeFocus
    , path_data : GqlData LocalGraph

    -- Page
    , projectid : String
    , project_data : GqlData ProjectData
    , linkTensionPanel : LinkTensionPanel.State
    , cardPanel : CardPanel.State
    , projectSettingsPanel : ProjectSettingsPanel.State
    , isProjectAdmin : Bool

    -- Common
    , session : SessionCommon
    , refresh_trial : Int
    , empty : {}

    -- Components
    , actionPanel : ActionPanel.State
    , helperBar : HelperBar.State
    , help : Help.State
    , joinOrga : JoinOrga.State
    , tensionForm : NTF.State
    , authModal : AuthModal.State
    , orgaMenu : OrgaMenu.State
    , treeMenu : TreeMenu.State
    , board : Board.State

    -- Filtering
    , pattern : String
    , filterLabels : List Label
    , filterAssignees : List User
    , labelsPanel : LabelSearchPanel.State
    , authorsPanel : UserSearchPanel.State
    }



--
-- INIT
--


type alias Flags =
    { param1 : String, param2 : String }


init : Global.Model -> Flags -> ( Model, Cmd Msg, Cmd Global.Msg )
init global flags =
    let
        session =
            global.session

        -- Focus
        rootnameid =
            flags.param1 |> Url.percentDecode |> withDefault ""

        projectid =
            "0x" ++ flags.param2

        newFocus_ =
            NodeFocus rootnameid rootnameid NodeType.Circle

        -- What has changed
        fs =
            focusState ProjectBaseUri session.referer global.url session.common.node_focus newFocus_

        -- Session snapshot shared by the page model and every component init.
        -- Lexicon is dropped on a real org switch so views fall back to defaults
        -- until GotOrgaInfo lands the new org's lexicon.
        sessionCommon =
            freshSessionOnOrgaSwitch fs session.common

        -- Keep the current focused circle (as for tensions), the project URL only encodes the org.
        newFocus =
            if fs.orgChange then
                newFocus_

            else
                session.common.path_data
                    |> Maybe.map focusFromPath
                    |> withDefault newFocus_

        path_data =
            ternary fs.orgChange Loading (fromMaybeData session.common.path_data Loading)

        model =
            { node_focus = newFocus
            , path_data = path_data
            , projectid = projectid
            , isProjectAdmin = False
            , project_data = ternary fs.orgChange Loading (fromMaybeData session.data.project_data Loading)
            , linkTensionPanel = LinkTensionPanel.init projectid sessionCommon
            , cardPanel = CardPanel.init path_data newFocus sessionCommon
            , projectSettingsPanel = ProjectSettingsPanel.init projectid rootnameid sessionCommon
            , board = Board.init projectid newFocus sessionCommon

            -- Common
            , session = sessionCommon
            , refresh_trial = 0
            , empty = {}
            , tensionForm = NTF.init sessionCommon
            , helperBar = HelperBar.init ProjectsBaseUri global.url.query newFocus sessionCommon
            , help = Help.init sessionCommon
            , joinOrga = JoinOrga.init newFocus.nameid sessionCommon
            , authModal = AuthModal.init Nothing sessionCommon
            , orgaMenu = OrgaMenu.init newFocus session.data.orga_menu session.data.orgs_data sessionCommon
            , treeMenu = TreeMenu.init ProjectsBaseUri global.url.query newFocus session.data.tree_menu session.data.tree_data sessionCommon
            , actionPanel = ActionPanel.init sessionCommon

            -- Filtering
            , pattern = ""
            , filterLabels = []
            , filterAssignees = []
            , labelsPanel = LabelSearchPanel.load session.data.labelsPanel sessionCommon.user
            , authorsPanel = UserSearchPanel.load session.data.authorsPanel sessionCommon
            }

        cmds =
            [ ternary (isLoading path_data) (queryLocalGraph session.apis newFocus.nameid True (GotPath True)) Cmd.none
            , send DoLoad
            , Ports.hide "footBar"
            , sendSleep PassedSlowLoadTreshold 500
            , Cmd.map OrgaMenuMsg (send OrgaMenu.OnLoad)
            , Cmd.map TreeMenuMsg (send TreeMenu.OnLoad)
            ]

        -- Always True until GotProject sends UpdateSessionProject (see Session.project_data).
        refresh =
            Maybe.map (\x -> id3Changed x.id global.url) session.data.project_data |> withDefault True
    in
    ( model
    , Cmd.batch cmds
    , if fs.menuChange || refresh then
        send (UpdateSessionFocus (Just newFocus))

      else
        Cmd.none
    )



--
-- Msg
--


type Msg
    = --Loading
      PassedSlowLoadTreshold -- timer
    | Submit (Time.Posix -> Msg) -- Get Current Time
    | GotPath Bool (GqlData LocalGraph) -- GraphQL
      -- Page
    | DoLoad
    | GotProject (GqlData ProjectData) -- Rest
    | OpenTensionPane (Maybe ColTarget)
    | OnClearBoardResult
    | OnOpenCardPanel ProjectCard
      -- Common
    | NoMsg
    | LogErr String
    | OnGoRoot
    | OpenActionPanel String String (Maybe ( Int, Int ))
      -- Components
    | HelperBarMsg HelperBar.Msg
    | HelpMsg Help.Msg
    | NewTensionMsg NTF.Msg
    | JoinOrgaMsg JoinOrga.Msg
    | AuthModalMsg AuthModal.Msg
    | OrgaMenuMsg OrgaMenu.Msg
    | TreeMenuMsg TreeMenu.Msg
    | ActionPanelMsg ActionPanel.Msg
    | BoardMsg Board.Msg
    | LinkTensionPanelMsg LinkTensionPanel.Msg
    | CardPanelMsg CardPanel.Msg
    | ProjectSettingsPanelMsg ProjectSettingsPanel.Msg
    | OpenProjectSettings
      -- Filtering
    | ChangePattern String
    | SearchKeyDown Int
    | LabelSearchPanelMsg LabelSearchPanel.Msg
    | UserSearchPanelMsg UserSearchPanel.Msg


update : Global.Model -> Msg -> Model -> ( Model, Cmd Msg, Cmd Global.Msg )
update global message model =
    let
        apis =
            global.session.apis
    in
    case message of
        PassedSlowLoadTreshold ->
            let
                project_data =
                    ternary (model.project_data == Loading) LoadingSlowly model.project_data
            in
            ( { model | project_data = project_data }, Cmd.none, Cmd.none )

        Submit nextMsg ->
            ( model, sendNow nextMsg, Cmd.none )

        GotPath isInit result ->
            case result of
                Success path ->
                    let
                        prevPath =
                            if isInit then
                                { path | path = [] }

                            else
                                withDefaultData path model.path_data
                    in
                    case path.root of
                        Just root ->
                            let
                                newPath =
                                    { prevPath | root = Just root, path = path.path ++ (List.tail prevPath.path |> withDefault []) }

                                ( newIsAdmin, adminCmd ) =
                                    syncProjectAdmin global.session.common.user (Success newPath) model.project_data model.isProjectAdmin
                            in
                            ( { model | path_data = Success newPath, isProjectAdmin = newIsAdmin }
                            , Cmd.batch
                                [ Cmd.map CardPanelMsg (send (CardPanel.OnSetPath (Success newPath)))
                                , adminCmd
                                ]
                            , send (UpdateSessionPath (Just newPath))
                            )

                        Nothing ->
                            let
                                newPath =
                                    { prevPath | path = path.path ++ (List.tail prevPath.path |> withDefault []) }

                                nameid =
                                    List.head path.path |> Maybe.map .nameid |> withDefault ""
                            in
                            ( { model | path_data = Success newPath }, queryLocalGraph apis nameid False (GotPath False), Cmd.none )

                _ ->
                    ( { model | path_data = result }, Cmd.none, Cmd.none )

        DoLoad ->
            ( model, Cmd.batch [ getProject apis model.projectid GotProject ], Cmd.none )

        GotProject result ->
            case result of
                Success data ->
                    let
                        -- save space
                        newProjectData =
                            Success { data | columns = [] }

                        ( newIsAdmin, adminCmd ) =
                            syncProjectAdmin global.session.common.user model.path_data newProjectData model.isProjectAdmin
                    in
                    ( { model | project_data = newProjectData, isProjectAdmin = newIsAdmin }
                    , Cmd.batch
                        [ Cmd.map BoardMsg (send (Board.OnLoad data))
                        , adminCmd
                        ]
                    , Cmd.none
                    )

                _ ->
                    ( { model | project_data = result }, Cmd.none, Cmd.none )

        OpenTensionPane colTarget ->
            ( model
            , Cmd.batch
                [ Cmd.map LinkTensionPanelMsg (send (LinkTensionPanel.OnOpen colTarget))
                , Cmd.map TreeMenuMsg (send TreeMenu.OnRequireData)
                ]
            , Cmd.none
            )

        OnClearBoardResult ->
            ( model, Cmd.map BoardMsg (send Board.OnClearBoardResult), Cmd.none )

        OnOpenCardPanel card ->
            let
                maybeDraft =
                    case card.card of
                        CardTension t ->
                            Dict.get t.id global.session.data.drafts.comments

                        _ ->
                            Nothing
            in
            ( model
            , Cmd.map CardPanelMsg (send (CardPanel.OnOpen card maybeDraft))
            , Cmd.none
            )

        -- Common
        NoMsg ->
            ( model, Cmd.none, Cmd.none )

        LogErr err ->
            ( model, Ports.logErr err, Cmd.none )

        OnGoRoot ->
            let
                query =
                    global.url.query |> Maybe.map (\uq -> "?" ++ uq) |> Maybe.withDefault ""
            in
            ( model, Cmd.none, send (NavigateRaw (toLink ProjectsBaseUri model.node_focus.rootnameid [] ++ query)) )

        OpenActionPanel domid nameid pos ->
            ( model, Cmd.map ActionPanelMsg (send <| ActionPanel.OnOpen domid nameid (TreeMenu.getOrgaData_ model.treeMenu) pos), Cmd.none )

        -- Components
        HelperBarMsg msg ->
            let
                ( data, out ) =
                    HelperBar.update apis msg model.helperBar

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | helperBar = data }, out.cmds |> List.map (\m -> Cmd.map HelperBarMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        NewTensionMsg msg ->
            let
                state =
                    case msg of
                        NTF.OnOpen _ _ ->
                            model.tensionForm
                                |> NTF.setCurrentDraft global.session.data.drafts.newTension
                                |> NTF.setSessionTemplates global.session.data.tension_templates

                        _ ->
                            model.tensionForm

                ( tf, out ) =
                    NTF.update apis msg state

                convert_draft_cmd =
                    case out.result of
                        Just (NTF.TensionAck t (Just draft)) ->
                            Cmd.map BoardMsg (send (Board.OnConvertDraftAck draft t))

                        Just (NTF.ProjectCardsAck cards) ->
                            -- Mirror tension-form-created project cards into the board.
                            Cmd.map BoardMsg (send (Board.OnAddCardAck (Success cards)))

                        _ ->
                            send NoMsg

                ( cmds_, gcmds ) =
                    mapGlobalOutcmds out.gcmds

                cmds =
                    convert_draft_cmd :: cmds_
            in
            ( { model | tensionForm = tf }, out.cmds |> List.map (\m -> Cmd.map NewTensionMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        HelpMsg msg ->
            let
                ( help, out ) =
                    Help.update apis msg model.help

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | help = help }, out.cmds |> List.map (\m -> Cmd.map HelpMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        JoinOrgaMsg msg ->
            let
                state =
                    case msg of
                        JoinOrga.OnOpen _ _ ->
                            JoinOrga.setCurrentDraft global.session.data.drafts.newInvite model.joinOrga

                        _ ->
                            model.joinOrga

                ( data, out ) =
                    JoinOrga.update apis msg state

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | joinOrga = data }, out.cmds |> List.map (\m -> Cmd.map JoinOrgaMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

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

        OrgaMenuMsg msg ->
            let
                ( data, out ) =
                    OrgaMenu.update apis msg model.orgaMenu

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | orgaMenu = data }, out.cmds |> List.map (\m -> Cmd.map OrgaMenuMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        TreeMenuMsg msg ->
            let
                ( data, out ) =
                    TreeMenu.update apis msg model.treeMenu

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds

                extra_cmd =
                    if
                        ((out.result == Just ( True, True ))
                            || (out.result == Just ( True, False ))
                        )
                            && not (LinkTensionPanel.hasTargets_ model.linkTensionPanel)
                    then
                        send (LinkTensionPanelMsg (LinkTensionPanel.SetTargets model.path_data <| TreeMenu.getList_ model.node_focus.nameid data))

                    else
                        Cmd.none
            in
            ( { model | treeMenu = data }, out.cmds |> List.map (\m -> Cmd.map TreeMenuMsg m) |> List.append (extra_cmd :: cmds) |> Cmd.batch, Cmd.batch gcmds )

        ActionPanelMsg msg ->
            let
                ( data, out ) =
                    ActionPanel.update apis msg model.actionPanel

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | actionPanel = data }
            , out.cmds
                |> List.map (\m -> Cmd.map ActionPanelMsg m)
                |> List.append cmds
                |> Cmd.batch
            , Cmd.batch gcmds
            )

        LinkTensionPanelMsg msg ->
            let
                ( data, out ) =
                    LinkTensionPanel.update apis msg model.linkTensionPanel

                cmd =
                    case out.result of
                        Just x ->
                            -- @TODO : [multiple view] link tension in other views. Data shallow copy accross views !?
                            Cmd.map BoardMsg (send <| Board.OnLinkTension x)

                        Nothing ->
                            send NoMsg

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | linkTensionPanel = data }
            , out.cmds |> List.map (\m -> Cmd.map LinkTensionPanelMsg m) |> List.append (cmd :: cmds) |> Cmd.batch
            , Cmd.batch gcmds
            )

        BoardMsg msg ->
            let
                ( data, out ) =
                    Board.update apis msg model.board

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | board = data }, out.cmds |> List.map (\m -> Cmd.map BoardMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        OpenProjectSettings ->
            case model.project_data of
                Success p ->
                    ( model
                    , Cmd.map ProjectSettingsPanelMsg (send (ProjectSettingsPanel.OnOpen p))
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none, Cmd.none )

        ProjectSettingsPanelMsg msg ->
            let
                ( data, out ) =
                    ProjectSettingsPanel.update apis msg model.projectSettingsPanel

                newProjectData =
                    case out.result of
                        Just updatedProject ->
                            Success updatedProject

                        Nothing ->
                            model.project_data

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | projectSettingsPanel = data, project_data = newProjectData }
            , out.cmds |> List.map (\m -> Cmd.map ProjectSettingsPanelMsg m) |> List.append cmds |> Cmd.batch
            , Cmd.batch gcmds
            )

        -- Filtering
        ChangePattern p ->
            ( { model | pattern = p }, Cmd.none, Cmd.none )

        SearchKeyDown key ->
            case key of
                27 ->
                    -- ESC
                    ( model, send (ChangePattern ""), Cmd.none )

                _ ->
                    ( model, Cmd.none, Cmd.none )

        LabelSearchPanelMsg msg ->
            let
                ( panel, out ) =
                    LabelSearchPanel.update apis msg model.labelsPanel

                filterLabels =
                    Maybe.map
                        (\r ->
                            if Tuple.first r then
                                model.filterLabels ++ [ Tuple.second r ]

                            else
                                List.filter (\x -> x.name /= (Tuple.second r).name) model.filterLabels
                        )
                        out.result
                        |> withDefault model.filterLabels

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | labelsPanel = panel, filterLabels = filterLabels }
            , out.cmds |> List.map (\m -> Cmd.map LabelSearchPanelMsg m) |> List.append cmds |> Cmd.batch
            , Cmd.batch (gcmds ++ [ panel |> LabelSearchPanel.getModel |> Just |> UpdateSessionLabelsPanel |> send ])
            )

        UserSearchPanelMsg msg ->
            let
                ( panel, out ) =
                    UserSearchPanel.update apis msg model.authorsPanel

                filterAssignees =
                    Maybe.map
                        (\r ->
                            if Tuple.first r then
                                model.filterAssignees ++ [ Tuple.second r ]

                            else
                                List.filter (\x -> x.username /= (Tuple.second r).username) model.filterAssignees
                        )
                        out.result
                        |> withDefault model.filterAssignees

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | authorsPanel = panel, filterAssignees = filterAssignees }
            , out.cmds |> List.map (\m -> Cmd.map UserSearchPanelMsg m) |> List.append cmds |> Cmd.batch
            , Cmd.batch (gcmds ++ [ panel |> UserSearchPanel.getModel |> Just |> UpdateSessionAuthorsPanel |> send ])
            )

        CardPanelMsg msg ->
            let
                ( data, out ) =
                    CardPanel.update apis msg model.cardPanel

                cmd =
                    case out.result of
                        Just (UpdateCard x) ->
                            Cmd.map BoardMsg (send <| Board.OnUpdateCard x)

                        Just (ConvertDraft cardid d) ->
                            Cmd.map BoardMsg (send <| Board.OnConvertDraft cardid d)

                        Just (DeleteDraft cardid) ->
                            Cmd.map BoardMsg (send <| Board.OnRemoveCards [ cardid ])

                        Nothing ->
                            send NoMsg

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | cardPanel = data }, out.cmds |> List.map (\m -> Cmd.map CardPanelMsg m) |> List.append (cmd :: cmds) |> Cmd.batch, Cmd.batch gcmds )


subscriptions : Global.Model -> Model -> Sub Msg
subscriptions _ model =
    (HelperBar.subscriptions model.helperBar |> List.map (\s -> Sub.map HelperBarMsg s))
        ++ (Help.subscriptions |> List.map (\s -> Sub.map HelpMsg s))
        ++ (NTF.subscriptions model.tensionForm |> List.map (\s -> Sub.map NewTensionMsg s))
        ++ (JoinOrga.subscriptions model.joinOrga |> List.map (\s -> Sub.map JoinOrgaMsg s))
        ++ (AuthModal.subscriptions |> List.map (\s -> Sub.map AuthModalMsg s))
        ++ (OrgaMenu.subscriptions |> List.map (\s -> Sub.map OrgaMenuMsg s))
        ++ (TreeMenu.subscriptions |> List.map (\s -> Sub.map TreeMenuMsg s))
        ++ (ActionPanel.subscriptions model.actionPanel |> List.map (\s -> Sub.map ActionPanelMsg s))
        ++ (LinkTensionPanel.subscriptions model.linkTensionPanel |> List.map (\s -> Sub.map LinkTensionPanelMsg s))
        ++ (Board.subscriptions model.board |> List.map (\s -> Sub.map BoardMsg s))
        ++ (CardPanel.subscriptions model.cardPanel |> List.map (\s -> Sub.map CardPanelMsg s))
        ++ (ProjectSettingsPanel.subscriptions model.projectSettingsPanel |> List.map (\s -> Sub.map ProjectSettingsPanelMsg s))
        ++ (LabelSearchPanel.subscriptions model.labelsPanel |> List.map (\s -> Sub.map LabelSearchPanelMsg s))
        ++ (UserSearchPanel.subscriptions model.authorsPanel |> List.map (\s -> Sub.map UserSearchPanelMsg s))
        |> Sub.batch



---- VIEW ----


view : Global.Model -> Model -> Document Msg
view global model =
    let
        helperData =
            { path_data = withMaybeData model.path_data
            , isPanelOpen = ActionPanel.isOpen_ "actionPanelHelper" model.actionPanel
            , orgaInfo = global.session.data.orgaInfo
            , isRootArchived = isRootArchivedOn model.node_focus.rootnameid model.path_data (TreeMenu.getOrgaData_ model.treeMenu)
            }

        panelData =
            { lifecycle = Active
            , isRight = True
            , domid = "actionPanelHelper"
            , tree_data = TreeMenu.getOrgaData_ model.treeMenu
            }

        tree_data =
            TreeMenu.getOrgaData_ model.treeMenu
    in
    { title =
        case model.project_data of
            Success p ->
                T.project ++ " · " ++ p.name

            _ ->
                "Loading..."
    , body =
        [ div [ class "orgPane" ]
            [ HelperBar.view helperData model.helperBar |> Html.map HelperBarMsg
            , div [ id "mainPane" ]
                [ view_ global model
                , case model.project_data of
                    Success data ->
                        Lazy.lazy4 Board.view model.pattern model.filterLabels model.filterAssignees model.board |> Html.map BoardMsg

                    Failure err ->
                        viewGqlErrors err

                    _ ->
                        div [ class "spinner" ] []
                ]
            ]
        , Lazy.lazy2 Help.view model.empty model.help |> Html.map HelpMsg
        , Lazy.lazy3 NTF.view (TreeMenu.getOrgaData_ model.treeMenu) model.path_data model.tensionForm |> Html.map NewTensionMsg
        , Lazy.lazy2 JoinOrga.view model.empty model.joinOrga |> Html.map JoinOrgaMsg
        , Lazy.lazy2 AuthModal.view model.empty model.authModal |> Html.map AuthModalMsg
        , Lazy.lazy2 OrgaMenu.view model.empty model.orgaMenu |> Html.map OrgaMenuMsg
        , Lazy.lazy3 TreeMenu.view model.empty helperData.isPanelOpen model.treeMenu |> Html.map TreeMenuMsg
        , Lazy.lazy3 LinkTensionPanel.view tree_data model.path_data model.linkTensionPanel |> Html.map LinkTensionPanelMsg
        , Lazy.lazy3 CardPanel.view tree_data model.path_data model.cardPanel |> Html.map CardPanelMsg
        , Lazy.lazy ProjectSettingsPanel.view model.projectSettingsPanel |> Html.map ProjectSettingsPanelMsg
        , ActionPanel.view panelData model.actionPanel |> Html.map ActionPanelMsg
        ]
    }


view_ : Global.Model -> Model -> Html Msg
view_ global model =
    div [ class "columns is-centered" ]
        [ div [ class "column is-12 is-11-desktop is-10-fullhd pb-0" ]
            [ div [ class "columns is-centered p-0 is-hidden-embed" ]
                [ div [ class "column is-narrow" ]
                    [ case model.project_data of
                        Success p ->
                            h2 [ class "subtitle is-strong is-size-4 is-flex is-align-items-center" ]
                                [ text p.name
                                , case p.status of
                                    ProjectStatus.Closed ->
                                        span [ class "tag is-danger is-light is-rounded ml-2 is-size-7" ] [ text T.closedProject ]

                                    ProjectStatus.Open ->
                                        text ""
                                ]

                        _ ->
                            text ""
                    ]
                , div [ class "column is-flex is-flex-wrap-wrap is-align-items-center is-justify-content-flex-end", style "row-gap" "0.25rem" ]
                    (case model.project_data of
                        Success p ->
                            List.map (\node -> viewCircleTarget ProjectsBaseUri (CommonMsg NoMsg LogErr) "is-small mr-2" node) p.nodes
                                ++ [ viewSearchBar p model ]
                                ++ (if model.isProjectAdmin then
                                        [ div [ class "button is-small", onClick (OpenTensionPane Nothing) ]
                                            [ A.icon1 "icon-plus" (T.addTensionToProject model.session.lexicon) ]
                                        , div [ class "button-light ml-4", onClick OpenProjectSettings ]
                                            [ A.icon "icon-menu" ]
                                        ]

                                    else
                                        []
                                   )

                        _ ->
                            []
                    )
                ]

            -- User notification
            , case Board.board_result model.board of
                Failure err ->
                    div [ class "f6-notification notification is-danger" ]
                        [ button [ class "delete", onClick OnClearBoardResult ] []
                        , viewGqlErrorsLight err
                        ]

                _ ->
                    text ""
            ]
        ]


viewSearchBar : ProjectData -> Model -> Html Msg
viewSearchBar project model =
    let
        targets =
            List.map .nameid project.nodes
    in
    div [ id "searchBarProject", class "field searchBar mb-0 mr-2", style "width" "280px" ]
        [ div [ class "control is-expanded" ]
            [ input
                [ id "searchBarProjectInput"
                , class "is-rounded input is-small"
                , style "padding-right" "6rem"
                , type_ "search"
                , autocomplete False
                , autofocus False
                , placeholder T.typeToFilter
                , value model.pattern
                , onInput ChangePattern
                , onKeydown SearchKeyDown
                ]
                []
            , span [ class "icon-input-flex-right", onMousedownPD (SearchKeyDown 0) ]
                [ span
                    [ class "button-light px-1"
                    , classList [ ( "has-text-link", model.filterLabels /= [] ) ]
                    , onClick (LabelSearchPanelMsg (LabelSearchPanel.OnOpen [ model.node_focus.rootnameid ] True))
                    , title T.labels
                    ]
                    [ A.icon "icon-tag" ]
                , span
                    [ class "button-light px-1"
                    , classList [ ( "has-text-link", model.filterAssignees /= [] ) ]
                    , onClick (UserSearchPanelMsg (UserSearchPanel.OnOpen targets))
                    , title T.assignees
                    ]
                    [ A.icon "icon-user" ]
                , if model.pattern /= "" then
                    span [ class "delete is-hidden-mobile", onClick (ChangePattern "") ] []

                  else
                    text ""
                , span [ class "vbar" ] []
                , span [ class "button-light px-1" ]
                    [ A.icon "icon-search" ]
                ]
            , LabelSearchPanel.view
                { selectedLabels = model.filterLabels, targets = targets, isRight = True }
                model.labelsPanel
                |> Html.map LabelSearchPanelMsg
            , UserSearchPanel.view
                { selectedAssignees = model.filterAssignees, targets = targets, isRight = True }
                model.authorsPanel
                |> Html.map UserSearchPanelMsg
            ]
        ]
