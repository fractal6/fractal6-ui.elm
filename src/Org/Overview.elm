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


port module Org.Overview exposing (Flags, Model, Msg, init, page, subscriptions, update, view, viewActionPanel)

import Array
import Assets as A
import Assets.Logo as Logo
import Assets.Shapes as Shapes
import Auth exposing (ErrState(..), getNodeRights, hasLazyAdminRole, parseErr)
import Browser.Events as Events
import Browser.Navigation as Nav
import Codecs exposing (RecentActivityTab(..), WindowPos, nodeDecoder)
import Components.ActionCard as ActionCard
import Components.ActionPanel as ActionPanel
import Components.AuthModal as AuthModal
import Components.HelperBar as HelperBar
import Components.JoinOrga as JoinOrga
import Components.NodeDoc as NodeDoc
import Components.OrgaMenu as OrgaMenu
import Components.SearchBar exposing (viewSearchBarLevel)
import Components.TreeMenu as TreeMenu
import Dict
import Form.Help as Help
import Form.NewTension as NTF
import Fractale.Error exposing (viewGqlErrors)
import Fractale.Event exposing (eventToIcon, eventToLink, eventTypeToText, viewEventMedia)
import Fractale.Form exposing (..)
import Fractale.Graph exposing (..)
import Fractale.HotUpdate exposing (..)
import Fractale.Nameid exposing (nid2rootid)
import Fractale.Routing exposing (Flags_, FractalBaseRoute(..), NodeFocus, focusFromNameid, focusState, nameidFromFlags, toLink)
import Fractale.User exposing (..)
import Fractale.View exposing (mediaTension, viewPinnedTensions)
import Generated.Route exposing (Route(..), toHref)
import Global exposing (Msg(..))
import Html exposing (Html, a, br, button, canvas, div, h6, hr, i, input, li, p, span, table, tbody, td, text, th, thead, tr, ul)
import Html.Attributes exposing (attribute, autocomplete, class, classList, href, id, placeholder, style, tabindex, target, title, type_, value)
import Html.Events exposing (onBlur, onClick, onInput)
import Html.Keyed as Keyed
import Html.Lazy as Lazy
import Json.Decode as JD
import List.Extra as LE
import Loading exposing (GqlData, RequestResult(..), errorIsNoDataFound, fromMaybeData, isFailure, loadingSpin, withDefaultData, withMapData, withMaybeData, withMaybeMapData)
import Markdown exposing (renderMarkdown)
import Maybe exposing (withDefault)
import ModelSchema exposing (..)
import Page exposing (Document, Page)
import Ports
import Query.QueryNode exposing (fetchNodeData, queryJournal, queryLocalGraph, queryOrgaTree, queryPinnedTensionsSub)
import Query.QueryTension exposing (queryAllTension)
import Schema.Enum.NodeType as NodeType
import Schema.Enum.RoleType as RoleType
import Schema.Enum.TensionStatus as TensionStatus
import Session exposing (CommonMsg, GlobalCmd(..), NodesQuickSearch, SessionCommon, isMobile)
import Set exposing (Set)
import String
import Text as T
import Time
import Url exposing (Url)
import Utils.Bool exposing (ternary)
import Utils.Cmd exposing (send, sendNow, sendSleep)
import Utils.DomEvents as Dom exposing (onClickPD, onKeydown)
import Utils.Html exposing (showIf)
import Utils.Maybe exposing (unwrap)



---- PROGRAM ----


type alias Flags =
    Flags_


page : Page Flags Model Msg
page =
    Page.component
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }


mapGlobalOutcmds : List GlobalCmd -> ( List (Cmd Msg), List (Cmd Global.Msg) )
mapGlobalOutcmds =
    mapGlobalOutcmdsWithRenames Dict.empty


mapGlobalOutcmdsWithRenames : Dict.Dict String String -> List GlobalCmd -> ( List (Cmd Msg), List (Cmd Global.Msg) )
mapGlobalOutcmdsWithRenames nodeRenames gcmds =
    gcmds
        |> List.map
            (\m ->
                case m of
                    -- Global
                    DoFocus nameid ->
                        ( Cmd.none, send (NavigateNode nameid) )

                    DoNavigate link ->
                        ( Cmd.none, send (NavigateRaw link) )

                    DoReplaceUrl url ->
                        ( Cmd.none, send (ReplaceUrl url) )

                    DoUpdateToken ->
                        ( Cmd.none, send UpdateUserToken )

                    DoUpdateUserSession uctx ->
                        ( Cmd.none, send (UpdateUserSession uctx) )

                    DoUpdatePath path ->
                        ( Cmd.none, send (UpdateSessionPath path) )

                    DoUpdateOrgs orgs ->
                        ( Cmd.none, send (UpdateSessionOrgs orgs) )

                    DoToggleWatchOrga a ->
                        ( Cmd.none, send (ToggleWatchOrga a) )

                    DoPushSystemNotif a ->
                        ( Cmd.none, send (OnPushSystemNotif a) )

                    -- Component
                    DoCreateTension a ntm d ->
                        case ntm of
                            Nothing ->
                                ( Cmd.map NewTensionMsg <| send (NTF.OnOpen (FromNameid a) d), Cmd.none )

                            Just NodeType.Circle ->
                                ( Cmd.map NewTensionMsg <| send (NTF.OnOpenCircle (FromNameid a)), Cmd.none )

                            Just NodeType.Role ->
                                ( Cmd.map NewTensionMsg <| send (NTF.OnOpenRole (FromNameid a)), Cmd.none )

                    DoJoinOrga a ->
                        ( Cmd.map JoinOrgaMsg <| send (JoinOrga.OnOpen a JoinOrga.JoinOne), Cmd.none )

                    DoOpenActionPanel a b c ->
                        ( send <| OpenActionPanel a b c, Cmd.none )

                    DoToggleTreeMenu ->
                        ( Cmd.map TreeMenuMsg <| send TreeMenu.OnToggle, Cmd.none )

                    DoFetchNode nameid ->
                        ( Cmd.map TreeMenuMsg <| sendSleep (TreeMenu.FetchNewNode nameid False) 333, Cmd.none )

                    DoAddNodes nodes ->
                        ( Cmd.map TreeMenuMsg <| send (TreeMenu.AddNodes nodes), Cmd.none )

                    DoUpdateNode nameid fun ->
                        ( Cmd.map TreeMenuMsg <| send (TreeMenu.UpdateNode nameid fun), Cmd.none )

                    DoDelNodes nameids ->
                        ( Cmd.map TreeMenuMsg <| send (TreeMenu.DelNodes nameids), Cmd.none )

                    DoMoveNode a b c ->
                        ( Cmd.map TreeMenuMsg <| send (TreeMenu.MoveNode a b c), Cmd.none )

                    -- App
                    DoPushTension tension ->
                        ( send (PushTension tension), Cmd.none )

                    DoUpdateTree tree ->
                        ( send (OnUpdateTree tree nodeRenames), Cmd.none )

                    DoUpdateDraft draftUpdate ->
                        ( Cmd.none, send (Global.UpdateDraft draftUpdate) )

                    _ ->
                        ( Cmd.none, Cmd.none )
            )
        |> List.unzip



---- MODEL----


type alias Model =
    { node_focus : NodeFocus
    , path_data : GqlData LocalGraph
    , tree_data : GqlData NodesDict
    , tensions_data : GqlData (List Tension)
    , journal_data : GqlData (List EventNotif)
    , node_data : GqlData NodeData
    , init_tensions : Bool
    , init_journal : Bool
    , init_data : Bool
    , node_quickSearch : NodesQuickSearch
    , window_pos : WindowPos
    , node_hovered : Maybe Node
    , next_focus : Maybe String
    , recent_activity_tab : RecentActivityTab
    , activity_pattern : String
    , activity_pattern_init : String
    , activity_searching : Bool
    , depth : Maybe Int
    , legend : Bool
    , welcomeOpen : Bool
    , children_expanded : Set String
    , children_data : Dict.Dict String (GqlData NodeData)
    , pinned_sub : GqlData (List NodeWithPins)

    -- common
    , session : SessionCommon
    , refresh_trial : Int
    , empty : {}
    , commonOp : CommonMsg Msg

    -- Components
    , helperBar : HelperBar.State
    , help : Help.State
    , tensionForm : NTF.State
    , actionPanel : ActionPanel.State
    , joinOrga : JoinOrga.State
    , authModal : AuthModal.State
    , orgaMenu : OrgaMenu.State
    , treeMenu : TreeMenu.State
    }


nfirstTensions : Int
nfirstTensions =
    10



---- INIT ----


init : Global.Model -> Flags -> ( Model, Cmd Msg, Cmd Global.Msg )
init global flags =
    let
        session =
            global.session

        apis =
            session.apis

        -- Focus
        newFocus =
            flags
                |> nameidFromFlags
                |> focusFromNameid

        -- What has changed
        fs_ =
            focusState OverviewBaseUri session.referer global.url session.common.node_focus newFocus

        isInit =
            session.data.tree_data == Nothing || session.common.path_data == Nothing

        fs =
            { fs_ | isInit = fs_.isInit || isInit }

        -- Session snapshot shared by the page model and every component init.
        -- Lexicon is dropped on a real org switch so views fall back to defaults
        -- until GotOrgaInfo lands the new org's lexicon.
        sessionCommon =
            freshSessionOnOrgaSwitch fs session.common

        activity_pattern_m =
            if fs.orgChange || fs.menuChange then
                Just ""

            else
                session.data.activity_pattern

        --d1 = Debug.log "isInit, orgChange, focuChange, menuChange" [ fs.isInit, fs.orgChange, fs.focusChange, fs.menuChange ]
        --d2 = Debug.log "newfocus" [ newFocus ]
        -- QuickSearch
        qs =
            session.data.node_quickSearch |> withDefault { pattern = "", lookup = Array.empty, idx = 0, visible = False }

        -- Model init
        model =
            { node_focus = newFocus
            , path_data = ternary fs.orgChange Loading (fromMaybeData session.common.path_data Loading) -- Loaded from GraphPack
            , tree_data = ternary fs.orgChange Loading (fromMaybeData session.data.tree_data Loading)
            , tensions_data = ternary fs.orgChange Loading (fromMaybeData session.data.tensions_data Loading)
            , journal_data = NotAsked
            , node_data = ternary fs.orgChange Loading (fromMaybeData session.data.node_data Loading)
            , init_tensions = True
            , init_journal = True
            , init_data = True
            , node_quickSearch = { qs | pattern = "", idx = 0 }
            , window_pos =
                session.data.window_pos
                    |> withDefault { topRight = "doc", bottomLeft = "activities" }
                    |> (\x ->
                            if isMobile session.common.screen then
                                { x | topRight = x.bottomLeft, bottomLeft = x.topRight }

                            else
                                x
                       )
            , node_hovered = Nothing
            , next_focus = Nothing
            , recent_activity_tab = session.data.recent_activity_tab |> withDefault TensionTab
            , activity_pattern = withDefault "" activity_pattern_m
            , activity_pattern_init = withDefault "" activity_pattern_m
            , activity_searching = False
            , depth = Nothing
            , legend = False
            , welcomeOpen = withDefault False session.data.welcome_cards
            , children_expanded = Set.empty
            , children_data = Dict.empty
            , pinned_sub = NotAsked

            -- Common
            , session = sessionCommon
            , refresh_trial = 0
            , empty = {}
            , commonOp = CommonMsg NoMsg LogErr

            -- Components
            , helperBar = HelperBar.init OverviewBaseUri global.url.query newFocus sessionCommon
            , help = Help.init sessionCommon
            , tensionForm = NTF.init sessionCommon
            , actionPanel = ActionPanel.init sessionCommon
            , joinOrga = JoinOrga.init newFocus.nameid sessionCommon
            , authModal = AuthModal.init Nothing sessionCommon
            , orgaMenu = OrgaMenu.init newFocus session.data.orga_menu session.data.orgs_data sessionCommon
            , treeMenu = TreeMenu.init OverviewBaseUri global.url.query newFocus session.data.tree_menu session.data.tree_data sessionCommon
            }

        cmds_ =
            if fs.orgChange || isInit then
                [ send LoadOrga
                , Ports.initGraphPack Dict.empty newFocus.nameid -- canvas loading effect

                --, queryCircleTension apis newFocus.nameid GotTensions
                , fetchNodeData apis newFocus.nameid GotData
                ]

            else if fs.focusChange then
                [ fetchNodeData apis newFocus.nameid GotData

                --queryCircleTension apis newFocus.nameid GotTensions
                ]
                    ++ (if fs.menuChange then
                            case session.data.tree_data of
                                Just _ ->
                                    [ send LoadOrga
                                    , Ports.initGraphPack Dict.empty newFocus.nameid -- canvas loading effect
                                    ]

                                Nothing ->
                                    []

                        else
                            [ Ports.focusGraphPack newFocus.nameid ]
                       )

            else if fs.menuChange then
                [ send LoadOrga
                , Ports.initGraphPack Dict.empty newFocus.nameid -- canvas loading effect

                --, queryCircleTension apis newFocus.nameid GotTensions
                , fetchNodeData apis newFocus.nameid GotData
                ]

            else
                []

        isIdle =
            cmds_ == []

        model2 =
            -- if nothing changed, assumes side data are already loaded,
            -- else they will be loaded in the NodeFocused message.
            ternary isIdle
                { model
                    | init_tensions = not (model.recent_activity_tab == TensionTab)
                    , init_journal = not (model.recent_activity_tab == JournalTab)
                    , init_data = False
                }
                model

        cmds =
            cmds_
                ++ [ sendSleep PassedSlowLoadTreshold 500
                   , Cmd.map OrgaMenuMsg (send OrgaMenu.OnLoad)
                   , Cmd.map TreeMenuMsg (send (TreeMenu.ScrollToElement newFocus.nameid))

                   -- Re-init on the same focus (e.g. clicking the current node in the path) drops
                   -- node_hovered: ask graphpack to resend the focused hover (tooltip menu).
                   , ternary isIdle (Ports.focusGraphPack newFocus.nameid) Cmd.none
                   ]
    in
    ( model2
    , Cmd.batch cmds
    , Cmd.batch
        [ if fs.refresh then
            send (UpdateSessionFocus (Just newFocus))

          else
            Cmd.none
        , if fs.orgChange || fs.menuChange then
            send (UpdateSessionActivityPattern activity_pattern_m)

          else
            Cmd.none
        ]
    )



---- MSG ----


type Msg
    = -- Loading
      PassedSlowLoadTreshold -- timer
    | Submit (Time.Posix -> Msg) -- Get the current time
    | OnUpdateTree (Maybe NodesDict) (Dict.Dict String String)
    | PushTension Tension
    | LoadOrga
    | GotOrga (GqlData NodesDict)
    | GotTensions (GqlData (List Tension))
    | GotData (GqlData NodeData)
    | GotPinnedSub (GqlData (List NodeWithPins))
    | GotPath (GqlData LocalGraph)
      -- Children Explorer
    | ToggleChildExpand String
    | GotChildData String (GqlData NodeData)
      -- Page
    | SwitchWindow
    | SetLegend Bool
    | ToggleWelcome
    | UpdatePath
      -- Quick search
    | LookupFocus String
    | ToggleLookup
    | LookupBlur
    | LookupBlur_
    | ChangePattern String
    | ChangeNodeLookup (List Node)
    | SearchKeyDown Int
    | ChangeActivityTab RecentActivityTab
    | ChangeActivityPattern String
    | SearchActivityKeyDown Int
    | OnClearActivitySearch
    | GotJournal (GqlData (List EventNotif))
      -- Node Action
    | OpenActionPanel String String (Maybe ( Int, Int ))
      -- GP JS Interop
    | FlushGraphpack
    | NodeClicked String
    | NodeDragged ( String, String )
    | NodeHovered String
    | NodeFocused ( String, Int )
    | OnClearTooltip
    | ToggleGraphReverse
      -- Common
    | NoMsg
    | LogErr String
      -- Components
    | HelperBarMsg HelperBar.Msg
    | HelpMsg Help.Msg
    | NewTensionMsg NTF.Msg
    | ActionPanelMsg ActionPanel.Msg
    | JoinOrgaMsg JoinOrga.Msg
    | AuthModalMsg AuthModal.Msg
    | OrgaMenuMsg OrgaMenu.Msg
    | TreeMenuMsg TreeMenu.Msg



---- UPDATE ----


update : Global.Model -> Msg -> Model -> ( Model, Cmd Msg, Cmd Global.Msg )
update global message model =
    let
        apis =
            global.session.apis
    in
    case message of
        LoadOrga ->
            ( model, queryOrgaTree apis model.node_focus.rootnameid GotOrga, Cmd.none )

        OnUpdateTree tree nodeRenames ->
            case tree of
                Just data ->
                    let
                        focus =
                            Dict.get model.node_focus.nameid nodeRenames
                                |> Maybe.map focusFromNameid
                                |> withDefault model.node_focus
                    in
                    ( { model | tree_data = Success data, node_focus = focus, node_hovered = Nothing }
                    , Ports.redrawGraphPack data nodeRenames
                    , if focus.nameid /= model.node_focus.nameid then
                        -- Update the session tree before the new URL reinitializes this page.
                        send (UpdateSessionTreeAndFocus data focus.nameid)

                      else
                        send (UpdateSessionTree tree)
                    )

                Nothing ->
                    ( model, Cmd.none, Cmd.none )

        PushTension tension ->
            let
                tensions =
                    hotTensionPush tension model.tensions_data
            in
            ( { model | tensions_data = Success tensions }, Cmd.none, send (UpdateSessionTensions (Just tensions)) )

        PassedSlowLoadTreshold ->
            let
                tree_data =
                    ternary (model.tree_data == Loading) LoadingSlowly model.tree_data

                tensions_data =
                    ternary (model.tensions_data == Loading) LoadingSlowly model.tensions_data

                node_data =
                    ternary (model.node_data == Loading) LoadingSlowly model.node_data
            in
            ( { model | tree_data = tree_data, tensions_data = tensions_data, node_data = node_data }, Cmd.none, Cmd.none )

        Submit nextMsg ->
            ( model, sendNow nextMsg, Cmd.none )

        --  Page
        SwitchWindow ->
            let
                win =
                    model.window_pos

                newWin =
                    { win | bottomLeft = win.topRight, topRight = win.bottomLeft }
            in
            ( { model | window_pos = newWin }, Cmd.none, send (UpdateSessionWindow (Just newWin)) )

        SetLegend val ->
            ( { model | legend = val }, Cmd.none, Cmd.none )

        ToggleWelcome ->
            let
                welcomeOpen =
                    not model.welcomeOpen
            in
            ( { model | welcomeOpen = welcomeOpen }, Cmd.none, send (UpdateSessionWelcomeCards welcomeOpen) )

        UpdatePath ->
            ( { model | path_data = fromMaybeData global.session.common.path_data Loading }, Cmd.none, Cmd.none )

        -- Data queries
        GotOrga result ->
            case parseErr result model.refresh_trial of
                Authenticate ->
                    ( model, Ports.raiseAuthModal (uctxFromUser global.session.common.user), Cmd.none )

                RefreshToken i ->
                    ( { model | refresh_trial = i }, sendSleep LoadOrga 500, send UpdateUserToken )

                OkAuth data ->
                    if Dict.size data > 0 then
                        ( { model | tree_data = Success data }
                        , Cmd.batch [ Ports.initGraphPack data model.node_focus.nameid, Cmd.map TreeMenuMsg (send (TreeMenu.OnSetTree data)) ]
                        , send (UpdateSessionTree (Just data))
                        )

                    else
                        ( { model | tree_data = Failure [ T.nodeNotExist ] }, Ports.redrawGraphPack Dict.empty Dict.empty, send (UpdateSessionTree Nothing) )

                _ ->
                    case result of
                        Failure err ->
                            if errorIsNoDataFound err then
                                ( { model | tree_data = result }, Ports.redrawGraphPack Dict.empty Dict.empty, send (UpdateSessionTree Nothing) )

                            else
                                ( { model | tree_data = result }, Cmd.none, Cmd.none )

                        _ ->
                            ( { model | tree_data = result }, Cmd.none, Cmd.none )

        GotTensions result ->
            case result of
                Success data ->
                    ( { model | tensions_data = result, init_tensions = False, activity_searching = False }, Cmd.none, send (UpdateSessionTensions (Just data)) )

                _ ->
                    ( { model | tensions_data = result, activity_searching = False }, Cmd.none, send (UpdateSessionTensions Nothing) )

        GotData result ->
            case result of
                Success data ->
                    ( { model | node_data = result, init_data = False }, Cmd.none, send (UpdateSessionData (Just data)) )

                _ ->
                    ( { model | node_data = result }, Cmd.none, Cmd.none )

        GotPinnedSub result ->
            ( { model | pinned_sub = result }, Cmd.none, Cmd.none )

        GotPath result ->
            -- localGraphFromOrga can't recover focus.pinned or root.isPinnedTensionfetchRecursively;
            -- queryLocalGraph is the only source for those, so we patch them into the local path_data here.
            case
                Maybe.map2 Tuple.pair (withMaybeData result) (withMaybeData model.path_data)
                    |> Maybe.andThen
                        (\( fresh, current ) ->
                            if current.focus.nameid /= fresh.focus.nameid then
                                Nothing

                            else
                                Maybe.map (\r -> ( fresh, current, r )) fresh.root
                        )
            of
                Just ( fresh, current, freshRoot ) ->
                    let
                        currentFocus =
                            current.focus

                        newPath =
                            { current
                                | root = Just freshRoot
                                , focus = { currentFocus | pinned = fresh.focus.pinned }
                            }

                        recursive =
                            freshRoot.isPinnedTensionfetchRecursively == Just True
                    in
                    ( { model
                        | path_data = Success newPath
                        , pinned_sub = ternary recursive Loading NotAsked
                      }
                    , ternary recursive (queryPinnedTensionsSub apis fresh.focus.nameid GotPinnedSub) Cmd.none
                    , send (UpdateSessionPath (Just newPath))
                    )

                Nothing ->
                    ( model, Cmd.none, Cmd.none )

        ToggleChildExpand nameid ->
            if Set.member nameid model.children_expanded then
                ( { model | children_expanded = Set.remove nameid model.children_expanded }, Cmd.none, Cmd.none )

            else
                let
                    cmd =
                        case Dict.get nameid model.children_data of
                            Nothing ->
                                fetchNodeData global.session.apis nameid (GotChildData nameid)

                            _ ->
                                Cmd.none
                in
                ( { model | children_expanded = Set.insert nameid model.children_expanded }, cmd, Cmd.none )

        GotChildData nameid result ->
            ( { model | children_data = Dict.insert nameid result model.children_data }, Cmd.none, Cmd.none )

        -- Search
        ToggleLookup ->
            if model.node_quickSearch.visible then
                ( model, send LookupBlur, Cmd.none )

            else
                ( model, send (LookupFocus model.node_quickSearch.pattern), Cmd.none )

        LookupFocus pattern ->
            let
                qs =
                    model.node_quickSearch
            in
            case pattern of
                "" ->
                    case model.path_data of
                        Success path ->
                            case model.tree_data of
                                Success data ->
                                    let
                                        newLookup =
                                            path.focus.children
                                                |> List.filterMap (\n -> Dict.get n.nameid data)
                                                |> Array.fromList
                                    in
                                    ( { model | node_quickSearch = { qs | lookup = newLookup, visible = True, idx = 0 } }, Cmd.none, Cmd.none )

                                _ ->
                                    ( model, Cmd.none, Cmd.none )

                        _ ->
                            ( model, Cmd.none, Cmd.none )

                _ ->
                    ( { model | node_quickSearch = { qs | visible = True } }, Cmd.none, Cmd.none )

        LookupBlur ->
            ( model, sendSleep LookupBlur_ 150, Cmd.none )

        LookupBlur_ ->
            let
                qs =
                    model.node_quickSearch
            in
            ( { model | node_quickSearch = { qs | visible = False } }, Cmd.none, Cmd.none )

        ChangePattern pattern ->
            let
                qs =
                    model.node_quickSearch

                cmd =
                    if pattern == "" then
                        LookupFocus pattern |> send

                    else
                        Ports.searchNode pattern
            in
            ( { model | node_quickSearch = { qs | pattern = pattern, visible = True } }
            , cmd
            , Cmd.none
            )

        ChangeNodeLookup nodes ->
            let
                qs =
                    model.node_quickSearch
            in
            ( { model | node_quickSearch = { qs | lookup = Array.fromList nodes } }, Cmd.none, Cmd.none )

        SearchKeyDown key ->
            let
                qs =
                    model.node_quickSearch

                len =
                    Array.length qs.lookup
            in
            case key of
                13 ->
                    --ENTER
                    case Array.get model.node_quickSearch.idx model.node_quickSearch.lookup of
                        Just n ->
                            ( model, send (NodeClicked n.nameid), Cmd.none )

                        Nothing ->
                            ( model, Cmd.none, Cmd.none )

                27 ->
                    --ESC
                    ( model, send LookupBlur, Cmd.none )

                40 ->
                    --DOWN
                    let
                        newIdx =
                            if len > 0 && qs.idx < len - 1 then
                                qs.idx + 1

                            else
                                0
                    in
                    ( { model | node_quickSearch = { qs | idx = newIdx } }, Cmd.none, Cmd.none )

                38 ->
                    --UP
                    let
                        newIdx =
                            if len > 0 && qs.idx > 0 then
                                qs.idx - 1

                            else if len > 0 && qs.idx == 0 then
                                len - 1

                            else
                                0
                    in
                    ( { model | node_quickSearch = { qs | idx = newIdx } }, Cmd.none, Cmd.none )

                _ ->
                    ( model, Cmd.none, Cmd.none )

        ChangeActivityTab tab ->
            let
                patternQuery =
                    if String.trim model.activity_pattern_init /= "" then
                        Just (String.trim model.activity_pattern_init)

                    else
                        Nothing

                ( tensions_data, journal_data, cmd ) =
                    case tab of
                        TensionTab ->
                            if withMaybeData model.tensions_data == Nothing || patternQuery /= Nothing then
                                let
                                    nameids =
                                        withMaybeMapData
                                            (\path ->
                                                path.focus.children |> List.map .nameid |> List.append [ path.focus.nameid ]
                                            )
                                            model.path_data
                                            |> withDefault []
                                in
                                ( LoadingSlowly
                                , model.journal_data
                                , queryAllTension apis nameids nfirstTensions 0 patternQuery (Just TensionStatus.Open) Nothing GotTensions
                                )

                            else
                                ( model.tensions_data
                                , model.journal_data
                                , Cmd.none
                                )

                        JournalTab ->
                            if withMaybeData model.journal_data == Nothing || patternQuery /= Nothing then
                                ( model.tensions_data
                                , LoadingSlowly
                                , queryJournal apis model.node_focus.nameid patternQuery GotJournal
                                )

                            else
                                ( model.tensions_data
                                , model.journal_data
                                , Cmd.none
                                )
            in
            ( { model | recent_activity_tab = tab, tensions_data = tensions_data, journal_data = journal_data }
            , cmd
            , send (UpdateSessionRecentActivityTab (Just tab))
            )

        ChangeActivityPattern val ->
            ( { model | activity_pattern = val }, Cmd.none, Cmd.none )

        SearchActivityKeyDown key ->
            case key of
                13 ->
                    let
                        trimmed =
                            String.trim model.activity_pattern

                        pattern =
                            if trimmed /= "" then
                                Just trimmed

                            else
                                Nothing
                    in
                    if trimmed /= model.activity_pattern_init then
                        let
                            cmd =
                                case model.recent_activity_tab of
                                    TensionTab ->
                                        let
                                            nameids =
                                                withMaybeMapData
                                                    (\path ->
                                                        path.focus.children |> List.map .nameid |> List.append [ path.focus.nameid ]
                                                    )
                                                    model.path_data
                                                    |> withDefault []
                                        in
                                        queryAllTension apis nameids nfirstTensions 0 pattern (Just TensionStatus.Open) Nothing GotTensions

                                    JournalTab ->
                                        queryJournal apis model.node_focus.nameid pattern GotJournal

                            data =
                                case model.recent_activity_tab of
                                    TensionTab ->
                                        { model | activity_searching = True, activity_pattern_init = trimmed, tensions_data = LoadingSlowly }

                                    JournalTab ->
                                        { model | activity_searching = True, activity_pattern_init = trimmed, journal_data = LoadingSlowly }
                        in
                        ( data
                        , cmd
                        , send (UpdateSessionActivityPattern pattern)
                        )

                    else
                        ( model, Cmd.none, Cmd.none )

                27 ->
                    ( { model | activity_pattern = "" }, Cmd.none, Cmd.none )

                _ ->
                    ( model, Cmd.none, Cmd.none )

        OnClearActivitySearch ->
            let
                ( data, cmd ) =
                    case model.recent_activity_tab of
                        TensionTab ->
                            let
                                nameids =
                                    withMaybeMapData
                                        (\path ->
                                            path.focus.children |> List.map .nameid |> List.append [ path.focus.nameid ]
                                        )
                                        model.path_data
                                        |> withDefault []
                            in
                            ( { model | activity_pattern = "", activity_pattern_init = "", activity_searching = True, tensions_data = LoadingSlowly }
                            , queryAllTension apis nameids nfirstTensions 0 Nothing (Just TensionStatus.Open) Nothing GotTensions
                            )

                        JournalTab ->
                            ( { model | activity_pattern = "", activity_pattern_init = "", activity_searching = True, journal_data = LoadingSlowly }
                            , queryJournal apis model.node_focus.nameid Nothing GotJournal
                            )
            in
            ( data
            , cmd
            , send (UpdateSessionActivityPattern Nothing)
            )

        GotJournal result ->
            ( { model | journal_data = result, init_journal = False, activity_searching = False }, Cmd.none, Cmd.none )

        -- Node Action
        OpenActionPanel domid nameid pos ->
            ( model, Cmd.map ActionPanelMsg (send <| ActionPanel.OnOpen domid nameid (TreeMenu.getOrgaData_ model.treeMenu) pos), Cmd.none )

        -- JS interop
        FlushGraphpack ->
            ( model, Ports.flushGraphPack, Cmd.none )

        NodeClicked nameid ->
            ( model, Cmd.none, send (NavigateNode nameid) )

        NodeDragged ( nameid, target_nameid ) ->
            -- Move a node by drag-and-drop, gated like the action panel Move entry.
            let
                uctx =
                    uctxFromUser global.session.common.user

                cmd =
                    Maybe.map2
                        (\node target ->
                            if nid2rootid nameid == nameid || List.isEmpty (getNodeRights uctx node model.tree_data) then
                                Cmd.none

                            else
                                unwrap Cmd.none
                                    (\_ -> Cmd.map ActionPanelMsg (send (ActionPanel.OnMoveTo "actionPanelHelper" node target)))
                                    node.source
                        )
                        (getNode nameid model.tree_data)
                        (getNode target_nameid model.tree_data)
                        |> withDefault Cmd.none
            in
            ( model, cmd, Cmd.none )

        NodeHovered nid ->
            let
                ( node, cmd ) =
                    case getNode nid model.tree_data of
                        Just n ->
                            ( Just n, Cmd.none )

                        Nothing ->
                            -- Will close the panel when the a the modal raise
                            ( Nothing, Cmd.map ActionPanelMsg (send ActionPanel.OnClose) )
            in
            ( { model | node_hovered = node }, cmd, Cmd.none )

        NodeFocused ( nameid, maxdepth ) ->
            -- May change the node_focus var
            case localGraphFromOrga nameid model.tree_data of
                Just path ->
                    let
                        nameids =
                            path.focus.children |> List.map .nameid |> List.append [ path.focus.nameid ]

                        isPathNew =
                            Just path.focus.nameid /= Maybe.map (.focus >> .nameid) global.session.common.path_data

                        -- root and focus.pinned only come from queryLocalGraph; localGraphFromOrga can't recover them.
                        hasServerPath =
                            withMaybeMapData (\p -> p.focus.nameid == path.focus.nameid && p.root /= Nothing) model.path_data
                                |> withDefault False

                        -- Refresh path/children but retain server-only root settings and pins.
                        path_data =
                            if hasServerPath then
                                withMapData
                                    (\current ->
                                        let
                                            focus =
                                                path.focus
                                        in
                                        { path | root = current.root, focus = { focus | pinned = current.focus.pinned } }
                                    )
                                    model.path_data

                            else
                                Success path

                        patternQuery =
                            if String.trim model.activity_pattern_init /= "" then
                                Just (String.trim model.activity_pattern_init)

                            else
                                Nothing

                        needsPinSubFetch =
                            hasServerPath
                                && model.pinned_sub
                                == NotAsked
                                && isPinnedRecursivelyOn model.path_data
                    in
                    ( { model
                        | path_data = path_data
                        , depth = Just maxdepth
                        , activity_searching = False
                        , children_expanded = Set.empty
                        , children_data = Dict.empty
                        , pinned_sub = ternary needsPinSubFetch Loading model.pinned_sub
                      }
                    , Cmd.batch
                        [ Ports.drawButtonsGraphPack
                        , if model.recent_activity_tab == TensionTab && (isPathNew || model.init_tensions) then
                            queryAllTension apis nameids nfirstTensions 0 patternQuery (Just TensionStatus.Open) Nothing GotTensions

                          else if model.recent_activity_tab == JournalTab && (isPathNew || model.init_journal) then
                            queryJournal apis model.node_focus.nameid patternQuery GotJournal

                          else
                            Cmd.none
                        , if not (isFailure model.node_data) && (getNode model.node_focus.nameid model.tree_data == Nothing) then
                            Cmd.map TreeMenuMsg <| send (TreeMenu.FetchNewNode nameid True)

                          else
                            Cmd.none
                        , if not hasServerPath then
                            queryLocalGraph apis path.focus.nameid True GotPath

                          else if needsPinSubFetch then
                            queryPinnedTensionsSub apis path.focus.nameid GotPinnedSub

                          else
                            Cmd.none
                        ]
                    , ternary (withMaybeData path_data /= global.session.common.path_data)
                        (send (UpdateSessionPath (withMaybeData path_data)))
                        Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none, Cmd.none )

        ToggleGraphReverse ->
            ( model, () |> sendToggleGraphReverse, Cmd.none )

        OnClearTooltip ->
            ( model, Cmd.none, Ports.clearTooltip )

        -- Common
        NoMsg ->
            ( model, Cmd.none, Cmd.none )

        LogErr err ->
            ( model, Ports.logErr err, Cmd.none )

        -- Components
        HelperBarMsg msg ->
            let
                ( data, out ) =
                    HelperBar.update apis msg model.helperBar

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | helperBar = data }, out.cmds |> List.map (\m -> Cmd.map HelperBarMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        HelpMsg msg ->
            let
                ( data, out ) =
                    Help.update apis msg model.help

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | help = data }, out.cmds |> List.map (\m -> Cmd.map HelpMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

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

                ( data, out ) =
                    NTF.update apis msg state

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | tensionForm = data }, out.cmds |> List.map (\m -> Cmd.map NewTensionMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

        ActionPanelMsg msg ->
            let
                ( data, out ) =
                    ActionPanel.update apis msg model.actionPanel

                ( cmds, gcmds ) =
                    mapGlobalOutcmds out.gcmds
            in
            ( { model | actionPanel = data }, out.cmds |> List.map (\m -> Cmd.map ActionPanelMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )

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
                    mapGlobalOutcmdsWithRenames out.nodeRenames out.gcmds
            in
            ( { model | treeMenu = data }, out.cmds |> List.map (\m -> Cmd.map TreeMenuMsg m) |> List.append cmds |> Cmd.batch, Cmd.batch gcmds )


subscriptions : Global.Model -> Model -> Sub Msg
subscriptions _ model =
    [ flushGraphPackFromJs (always FlushGraphpack)
    , nodeClickedFromJs NodeClicked
    , nodeDraggedFromJs NodeDragged

    -- @CODEFACTOR: since node_hovered is know, leftClick and rightClick could be replace by a JS .click() function on #doTension and #doAction...
    -- what would be the advantage of using .click instead of ports ?
    , nodeLeftClickedFromJs
        (\nameid ->
            case localGraphFromOrga nameid model.tree_data of
                Just path ->
                    NewTensionMsg <| NTF.OnOpen (FromPath path) Nothing

                Nothing ->
                    NewTensionMsg <| NTF.OnOpen (FromNameid nameid) Nothing
        )
    , case model.node_hovered of
        Just node ->
            nodeRightClickedFromJs (\_ -> OpenActionPanel "actionPanelContentTooltip" node.nameid Nothing)

        Nothing ->
            --nodeRightClickedFromJs (\_ -> ActionPanelMsg ActionPanel.OnClose)
            Sub.none
    , if model.legend then
        Events.onMouseUp (Dom.outsideClickClose "canvasLegend" (SetLegend False))

      else
        Sub.none
    , nodeHoveredFromJs NodeHovered
    , nodeFocusedFromJs NodeFocused
    , Ports.pd Ports.lookupNodeFromJs (JD.list nodeDecoder) LogErr ChangeNodeLookup
    , Ports.reloadPathFromJs (always UpdatePath)
    ]
        ++ (HelperBar.subscriptions |> List.map (\s -> Sub.map HelperBarMsg s))
        ++ (Help.subscriptions |> List.map (\s -> Sub.map HelpMsg s))
        ++ (NTF.subscriptions model.tensionForm |> List.map (\s -> Sub.map NewTensionMsg s))
        ++ (ActionPanel.subscriptions model.actionPanel |> List.map (\s -> Sub.map ActionPanelMsg s))
        ++ (JoinOrga.subscriptions model.joinOrga |> List.map (\s -> Sub.map JoinOrgaMsg s))
        ++ (AuthModal.subscriptions |> List.map (\s -> Sub.map AuthModalMsg s))
        ++ (OrgaMenu.subscriptions |> List.map (\s -> Sub.map OrgaMenuMsg s))
        ++ (TreeMenu.subscriptions |> List.map (\s -> Sub.map TreeMenuMsg s))
        |> Sub.batch



-- Receive from Javascript


port flushGraphPackFromJs : (() -> msg) -> Sub msg


port nodeClickedFromJs : (String -> msg) -> Sub msg


port nodeDraggedFromJs : (( String, String ) -> msg) -> Sub msg


port nodeLeftClickedFromJs : (String -> msg) -> Sub msg


port nodeRightClickedFromJs : (String -> msg) -> Sub msg


port nodeHoveredFromJs : (String -> msg) -> Sub msg


port nodeFocusedFromJs : (( String, Int ) -> msg) -> Sub msg



-- Send to Javascript


port sendToggleGraphReverse : () -> Cmd msg



---- VIEW ----


view : Global.Model -> Model -> Document Msg
view global model =
    let
        helperData =
            { path_data = withMaybeData model.path_data
            , isPanelOpen = ActionPanel.isOpen_ "actionPanelHelper" model.actionPanel
            , orgaInfo = global.session.data.orgaInfo
            , isRootArchived = isRootArchivedOn model.node_focus.rootnameid model.path_data model.tree_data
            }

        panelData =
            -- The tree query excludes archived nodes, so Overview only ever sees Active ones (Unarchive is offered from the tension page).
            { lifecycle = Active
            , isRight = True
            , domid = "actionPanelHelper"
            , tree_data = model.tree_data
            }

        org_id =
            String.join "/" <| LE.unique [ model.node_focus.rootnameid, model.node_focus.nameid |> String.split "#" |> LE.last |> withDefault "" ]
    in
    { title =
        case model.path_data of
            Success path ->
                unwrap org_id .name path.root ++ " · " ++ T.overview

            _ ->
                org_id ++ " · " ++ T.overview
    , body =
        [ div [ class "orgPane" ]
            [ HelperBar.view helperData model.helperBar |> Html.map HelperBarMsg
            , div [ id "mainPane" ] [ view_ global model ]
            ]
        , Lazy.lazy2 Help.view model.empty model.help |> Html.map HelpMsg
        , Lazy.lazy3 NTF.view model.tree_data model.path_data model.tensionForm |> Html.map NewTensionMsg
        , Lazy.lazy2 JoinOrga.view model.empty model.joinOrga |> Html.map JoinOrgaMsg
        , Lazy.lazy2 AuthModal.view model.empty model.authModal |> Html.map AuthModalMsg
        , Lazy.lazy2 OrgaMenu.view model.empty model.orgaMenu |> Html.map OrgaMenuMsg
        , Lazy.lazy3 TreeMenu.view model.empty helperData.isPanelOpen model.treeMenu |> Html.map TreeMenuMsg
        , ActionPanel.view panelData model.actionPanel |> Html.map ActionPanelMsg
        ]
    }


view_ : Global.Model -> Model -> Html Msg
view_ global model =
    let
        user =
            global.session.common.user

        -- The root circle of a fresh orga is the only empty circle graphpack zooms into (see
        -- setZoomed): it hosts the cards itself, deeper empty circles stay small in their parent.
        isFresh =
            (model.node_focus.nameid == model.node_focus.rootnameid)
                && (withMaybeData model.tree_data |> unwrap False (isFreshOrga model.node_focus.rootnameid))

        focus_m =
            getNode model.node_focus.nameid model.tree_data

        tid =
            focus_m |> Maybe.map (\nd -> nd.source |> Maybe.map (\b -> b.tension.id)) |> withDefault Nothing |> withDefault ""

        nodeData =
            { focus = model.node_focus
            , tid_r = withMapData (\_ -> tid) model.node_data
            , node = focus_m
            , node_data = withDefaultData initNodeData model.node_data
            , leads = getLeaders model.path_data model.tree_data
            , session = global.session.common
            , isLazy = model.init_data
            , source = OverviewBaseUri
            , hasBeenPushed = True
            , hasInnerToolbar = True
            , isAdmin = Maybe.map2 (\node uctx -> List.length (getNodeRights uctx node model.tree_data) > 0) focus_m (maybeUctx global.session.common.user) |> withDefault False
            }

        viewFromPos : String -> Html Msg
        viewFromPos pos =
            case pos of
                "doc" ->
                    div []
                        [ NodeDoc.view nodeData Nothing
                        , viewChildrenExplorer model
                        ]

                "activities" ->
                    let
                        merged =
                            mergePinnedTensions model.path_data model.pinned_sub
                    in
                    div []
                        [ if List.isEmpty merged then
                            text ""

                          else
                            div [ class "mb-4 pb-1" ]
                                [ viewPinnedTensions 2 model.session model.node_focus merged ]
                        , viewActivies model
                        ]

                _ ->
                    text "wrong position"
    in
    -- Keyed: the resizer sets inline widths on the columns, they must not be inherited by the next page
    Keyed.node "div"
        [ id "overview", class "columns is-centered" ]
        [ ( "canvas-column"
          , div [ class "column is-6 is-5-fullhd" ]
                [ --viewQuickSearchBar global.session.common.user model
                  -- A fresh orga hosts the cards in its circle, never both at once.
                  showIf (model.welcomeOpen && not isFresh) <|
                    viewWelcomeCards (isOrgaAdmin user model) model
                , viewCanvas user isFresh model
                , viewFromPos model.window_pos.bottomLeft
                ]
          )
        , ( "divider", div [ class "divider is-small is-vertical is-h is-hidden-mobile", onClick SwitchWindow ] [ text "⇋" ] )
        , ( "next-column"
          , div [ class "column is-6 is-5-fullhd" ]
                [ div [ id "nextToChart" ]
                    [ viewFromPos model.window_pos.topRight ]
                ]
          )
        ]


viewQuickSearchBar : UserState -> Model -> Html Msg
viewQuickSearchBar us model =
    div
        [ id "searchBarOverview" ]
        [ div
            [ class "field has-addons searchBar"

            --, onMouseEnter OnClearTooltip
            ]
            ([ div [ class "control has-icons-left is-expanded" ]
                [ input
                    [ class "input is-small"
                    , type_ "search"
                    , autocomplete False
                    , placeholder T.phQS
                    , value model.node_quickSearch.pattern
                    , onInput ChangePattern
                    , onClick ToggleLookup
                    , onBlur LookupBlur
                    , onKeydown SearchKeyDown

                    --, list "searchList" -- impossible interaction !
                    ]
                    []
                , span [ class "icon is-left" ] [ i [ class "icon-search" ] [] ]
                ]
             ]
                ++ (case model.path_data of
                        Success p ->
                            let
                                node =
                                    getNode p.focus.nameid model.tree_data |> withDefault initNode
                            in
                            [ div [ class "control controlButtons" ]
                                [ span
                                    [ class "button is-small is-wrapped"
                                    , attribute "data-modal" "actionModal"
                                    , onClick <| NewTensionMsg (NTF.OnOpen (FromPath p) Nothing)
                                    ]
                                    [ span [ class "has-text-weight-bold is-wrapped" ] [ text p.focus.name ]
                                    , i [ class "px-1" ] []
                                    ]
                                , viewActionPanel "actionPanelContentSearchBar" us node model.tree_data model.actionPanel
                                ]
                            ]

                        _ ->
                            []
                   )
            )
        , div [ class "control" ]
            [ viewSearchList us model ]
        ]


viewActionPanel : String -> UserState -> Node -> GqlData NodesDict -> ActionPanel.State -> Html Msg
viewActionPanel domid us node o actionPanel =
    case us of
        LoggedIn uctx ->
            let
                isAdmin =
                    List.length (getNodeRights uctx node o) > 0

                hasRole =
                    Just uctx.username == Maybe.map (\fs -> fs.username) node.first_link

                hasConfig =
                    isAdmin || hasRole
            in
            showIf hasConfig <|
                let
                    panelData =
                        -- The tree query excludes archived nodes, so Overview only ever sees Active ones.
                        { lifecycle = Active
                        , isRight = True
                        , domid = domid
                        , tree_data = o
                        }
                in
                -- The panel lives inside #domid: a mouseup on a menu item is not an outside click,
                -- so the graphpack tooltip stays locked on its node until the modal closes.
                span [ id domid ]
                    [ span
                        [ class "button is-small clickMe"
                        , onClick (OpenActionPanel domid node.nameid Nothing)
                        ]
                        [ i [ class "icon-more-vertical" ] [] ]
                    , ActionPanel.view panelData actionPanel |> Html.map ActionPanelMsg
                    ]

        LoggedOut ->
            text ""


viewSearchList : UserState -> Model -> Html Msg
viewSearchList _ model =
    let
        qs =
            model.node_quickSearch

        sortedLookup =
            qs.lookup
                |> Array.toList
                |> List.sortWith
                    (\n1 n2 ->
                        case ( n1.type_, n2.type_ ) of
                            ( NodeType.Circle, NodeType.Role ) ->
                                LT

                            ( NodeType.Role, NodeType.Circle ) ->
                                GT

                            _ ->
                                compare n1.name n2.name
                    )

        isHidden =
            not qs.visible || (qs.pattern == "" && sortedLookup == [])
    in
    div
        [ id "searchList", classList [ ( "is-hidden", isHidden ) ] ]
        [ table [ class "table is-fullwidth" ] <|
            if sortedLookup == [] then
                [ tbody [] [ td [] [ text T.noResultsFound ] ] ]

            else
                sortedLookup
                    |> List.indexedMap
                        (\i n ->
                            [ tr
                                [ class "button-light"
                                , classList [ ( "is-active", i == qs.idx ) ]
                                , onClickPD (NodeClicked n.nameid)
                                ]
                              <|
                                [ th [] [ text n.name ] ]
                                    ++ (case n.type_ of
                                            NodeType.Circle ->
                                                [ td [] [ n.parent |> Maybe.map (\p -> p.nameid |> String.split "#" |> LE.last |> withDefault "") |> withDefault "" |> text ]
                                                , td [] [ n.first_link |> Maybe.map (\p -> "@" ++ p.username) |> withDefault "--" |> text ]

                                                --, td [] [ n.first_link |> Maybe.map (\p -> viewUsernameLink p.username) |> withDefault (text "--") ]
                                                ]

                                            NodeType.Role ->
                                                [ td [] [ n.parent |> Maybe.map (\p -> p.nameid |> String.split "#" |> LE.last |> withDefault "") |> withDefault "" |> text ]
                                                , td [] [ n.first_link |> Maybe.map (\p -> "@" ++ p.username) |> withDefault "--" |> text ]
                                                ]
                                       )
                            ]
                                |> List.append
                                    (if i == 0 && n.type_ == NodeType.Circle then
                                        [ td [ class "is-aligned-center is-size-6" ] [ text T.circle ] ]

                                     else if i == 0 || n.type_ == NodeType.Role && (Array.get (i - 1) (Array.fromList sortedLookup) |> Maybe.map (\x -> x.type_ == NodeType.Circle) |> withDefault False) then
                                        [ td [ class "is-aligned-center is-size-6" ] [ text T.role ] ]

                                     else
                                        []
                                    )
                        )
                    |> List.concat
                    |> tbody []
                    |> List.singleton
                    |> List.append [ thead [] [ tr [] [ th [] [ text T.name ], th [] [ text T.parent ], th [] [ text T.firstLink ] ] ] ]
        ]


viewCanvas : UserState -> Bool -> Model -> Html Msg
viewCanvas us isFresh model =
    let
        isAdmin =
            isOrgaAdmin us model

        hasRole =
            case ( us, model.node_hovered ) of
                ( LoggedIn uctx, Just node ) ->
                    Just uctx.username == Maybe.map (\fs -> fs.username) node.first_link

                _ ->
                    False

        hasConfig =
            isAdmin || hasRole

        isComplex =
            --Maybe.map (\x -> x > 2) model.depth |> withDefault False
            False
    in
    div [ id "canvasParent", classList [ ( "spinner", model.tree_data == LoadingSlowly ) ] ]
        [ case model.tree_data of
            Failure err ->
                div []
                    [ viewGqlErrors err
                    , showIf (errorIsNoDataFound err) <|
                        a [ class "button is-rounded is-primary is-center", href (toHref Login) ] [ text T.signin ]
                    ]

            Success d ->
                showIf (isFailure model.node_data && Dict.get model.node_focus.nameid d == Nothing) <|
                    viewGqlErrors [ T.nodeNotFound ]

            _ ->
                text ""
        , showIf model.legend <|
            div [ id "canvasLegend", class "box has-background-evidence" ]
                [ span [ class "is-item-aligned" ] [ i [ attribute "style" "position:relative; bottom:2px; left: -4px;" ] [ Logo.circles ], span [] [ text T.circlesLegend ] ]
                , br [ class "mb-3" ] []
                , span [ class "is-item-aligned" ] [ i [ attribute "style" "position:relative; bottom:2px; left: -4px;" ] [ Logo.focusCircle ], span [] [ text T.focusLegend ] ]
                , br [ class "mb-5" ] []
                , A.icon1 "icon-git-branch icon-lg" T.circleLegend
                , br [ class "mb-2" ] []
                , A.icon1 "icon-leaf icon-lg" T.roleLegend
                , br [ class "mb-2" ] []
                , A.icon1 "icon-queen icon-lg" T.ownerLegend
                , br [ class "mb-2" ] []
                , A.icon1 "icon-king icon-lg" T.coordoLegend
                , br [ class "mb-5" ] []
                , A.icon1 "icon-globe icon-lg" T.visibilityPublicLegend
                , br [ class "mb-2" ] []
                , A.icon1 "icon-lock icon-lg" T.visibilityPrivateLegend
                , br [ class "mb-2" ] []
                , A.icon1 "icon-key icon-lg" T.visibilitySecretLegend
                , br [ class "mb-5" ] []
                , span
                    [ class "button-light is-info is-size-7 is-pulled-right"
                    , onClick (HelpMsg (Help.OnOpen ""))
                    ]
                    [ text T.help ]
                ]
        , canvas [ id "canvasOrga", class "has-border-light is-invisible", tabindex 0 ] []
        , div [ id "canvasResizer" ] []
        , div [ id "canvasResizerV", class "is-hidden-mobile" ] []
        , div [ id "canvasResizerC", class "is-hidden-mobile" ] []
        , showIf isFresh <| viewCanvasCards isAdmin model

        {- Hidden classes use in graphpack_d3.js -}
        --
        -- Graphpack size metric selector (open state and selection handled by graphpack_d3.js,
        -- the trigger shows the icon matching the data-metric set by JS, see _canvas.scss)
        --
        , let
            treeIcon =
                "icon-share"

            layouts =
                [ ( "pack", "icon-three-circles", T.circles )
                , ( "tree", treeIcon, T.layoutTree )
                ]

            metrics =
                [ ( "children", "icon-circle", T.metricChildren )
                , ( "tensions", "icon-trending-up", T.metricTensions model.session.lexicon )
                ]

            viewItem attr ( value, ic, label ) =
                button [ class "dropdown-item", type_ "button", attribute attr value ] [ A.icon1 ic label ]
          in
          div [ id "canvasMetric", class "dropdown is-invisible" ]
            [ button [ class "button is-small", type_ "button", title T.canvasDisplay, attribute "aria-label" T.canvasDisplay, attribute "aria-haspopup" "true" ]
                (A.icon treeIcon :: List.map (\( _, ic, _ ) -> A.icon ic) metrics)
            , div [ class "dropdown-menu" ]
                [ div [ class "dropdown-content" ]
                    (List.map (viewItem "data-layout") layouts
                        ++ [ div [ class "metrics" ]
                                (hr [ class "dropdown-divider" ] []
                                    :: div [ class "px-3 py-1 is-size-7 has-text-weight-semibold is-weak" ] [ text T.sizeBy ]
                                    :: List.map (viewItem "data-metric") metrics
                                )
                           ]
                    )
                ]
            ]

        --
        -- Graphpack Control buttons
        --
        , div [ id "canvasButtons", class "buttons are-small is-invisible" ]
            ((withMaybeMapData
                (\path ->
                    [ button
                        [ class "button"
                        , title (T.add ++ "...")
                        , onClick <| NewTensionMsg (NTF.OnOpen (FromPath path) Nothing)
                        ]
                        [ span [ style "padding" "2px" ] [ A.icon "icon-plus icon-xs is-strong" ] ]
                    ]
                )
                model.path_data
                |> withDefault []
             )
                ++ (if isAdmin then
                        [ button
                            [ class "button"
                            , title T.inviteMembers
                            , onClick (JoinOrgaMsg (JoinOrga.OnOpen model.node_focus.rootnameid JoinOrga.InviteOne))
                            ]
                            [ span [ style "padding" "2px" ] [ A.icon "icon-user-plus icon-xs" ] ]
                        ]

                    else
                        []
                   )
                ++ (if not isFresh then
                        [ button
                            [ class "button"
                            , type_ "button"
                            , classList [ ( "is-active", model.welcomeOpen ) ]
                            , title T.welcomeActions
                            , onClick ToggleWelcome
                            ]
                            [ span [ style "padding" "2px" ] [ A.icon "icon-grid icon-xs" ] ]
                        ]

                    else
                        []
                   )
                ++ [ showIf ((model.node_focus.nameid /= model.node_focus.rootnameid || isComplex) && isAdmin) <|
                        div [ class "hbar", style "margin-right" "8px" ] []
                   ]
                ++ (if model.node_focus.nameid == model.node_focus.rootnameid then
                        []

                    else
                        [ button
                            [ class "button"
                            , title T.goRoot
                            , onClick (NodeClicked model.node_focus.rootnameid)
                            ]
                            [ A.icon "icon-chevrons-up" ]
                        , button
                            [ class "button"
                            , title T.goParent
                            , case model.path_data of
                                Success g ->
                                    LE.getAt 1 (List.reverse g.path)
                                        |> Maybe.map .nameid
                                        |> withDefault g.focus.nameid
                                        |> NodeClicked
                                        |> onClick

                                _ ->
                                    onClick NoMsg
                            ]
                            [ A.icon "icon-chevron-up" ]
                        ]
                   )
                ++ (if isComplex then
                        [ button
                            [ class "button buttonToggle"
                            , title T.reverseTooltip
                            , onClick ToggleGraphReverse
                            ]
                            [ span [ style "padding" "2px" ] [ A.icon "icon-sort-amount-desc icon-xs" ] ]
                        ]

                    else
                        []
                   )
                ++ [ div
                        [ class "tag is-small is-w"

                        -- Pushed to bottom in flex/column parent.
                        , attribute "style" "margin-top:auto; user-select:none;"
                        , title "Show the legend"
                        , onClick (SetLegend (not model.legend))
                        ]
                        [ text "Legend" ]
                   ]
            )
        , div
            [ id "nodeTooltip"
            , class "is-invisible"

            -- @Warning: data used in graphpack.js
            , attribute "data-event-tension" "doTension"
            , attribute "data-event-action" "doAction"
            ]
            [ div [ class "is-flex" ]
                [ span [ id "doTension", classList [ ( "no-config", not hasConfig ) ] ]
                    [ span [] [ text "void" ] -- Node name from JS
                    , i [ class "icon-plus custom-style" ] []
                    ]
                , span [ id "doAction" ]
                    [ case model.node_hovered of
                        Just node ->
                            viewActionPanel "actionPanelContentTooltip" us node model.tree_data model.actionPanel

                        Nothing ->
                            text ""
                    ]
                ]
            ]
        ]


isOrgaAdmin : UserState -> Model -> Bool
isOrgaAdmin us model =
    case us of
        LoggedIn uctx ->
            hasLazyAdminRole uctx (withMaybeMapData (\g -> Maybe.map .mode g.root) model.path_data |> withDefault Nothing) model.node_focus.rootnameid

        LoggedOut ->
            False


{-| Onboarding actions, above the canvas. Advertise what can be done in an orga.
-}
viewWelcomeCards : Bool -> Model -> Html Msg
viewWelcomeCards isAdmin model =
    div [ id "welcomeCards", class "columns is-multiline" ]
        (welcomeCards isAdmin model |> List.map (\card -> div [ class "column is-half" ] [ ActionCard.view [] card ]))


{-| Same actions, as quarters of the empty focused circle. Each card draws its own surface
in a unit SVG scaled to its cell, so graphpack\_d3.js only sizes and centers the container.
-}
viewCanvasCards : Bool -> Model -> Html Msg
viewCanvasCards isAdmin model =
    div [ id "canvasCards", class "is-invisible" ]
        (welcomeCards isAdmin model
            -- Spacing (between cards and to the circle) and fillet radius, as fractions of a quarter.
            |> List.indexedMap
                (\i card ->
                    div [ class "canvas-card" ]
                        [ Shapes.quarterDisc 0.06 0.06 i, ActionCard.view [ class "is-stacked" ] card ]
                )
        )


welcomeCards : Bool -> Model -> List (ActionCard.Config Msg)
welcomeCards isAdmin model =
    let
        p =
            case model.path_data of
                Success path ->
                    FromPath path

                _ ->
                    FromNameid model.node_focus.rootnameid

        tensionCard =
            { icon = "icon-exchange"
            , title = T.createNewTension model.session.lexicon
            , description = T.welcomeTensionHint
            , featured = True
            , action = ActionCard.Click (NewTensionMsg <| NTF.OnOpen p Nothing)
            }

        projectCard =
            { icon = "icon-layout"
            , title = T.createNewProject
            , description = T.welcomeProjectHint
            , featured = True
            , action = ActionCard.Link (toLink ProjectsBaseUri model.node_focus.nameid [] ++ "?new=1")
            }

        circleCard =
            { icon = "icon-git-branch"
            , title = T.createNewCircle
            , description = T.welcomeCircleHint
            , featured = False
            , action = ActionCard.Click (NewTensionMsg <| NTF.OnOpenCircle p)
            }

        roleCard =
            { icon = "icon-leaf"
            , title = T.createNewRole
            , description = T.welcomeRoleHint
            , featured = False
            , action = ActionCard.Click (NewTensionMsg <| NTF.OnOpenRole p)
            }
    in
    tensionCard
        :: (if isAdmin then
                -- Roles have no children
                if model.node_focus.type_ == NodeType.Circle then
                    [ projectCard, circleCard, roleCard ]

                else
                    [ projectCard ]

            else
                []
           )


viewChildrenExplorer : Model -> Html Msg
viewChildrenExplorer model =
    case model.path_data of
        Success path ->
            let
                children =
                    path.focus.children
            in
            if List.isEmpty children then
                text ""

            else
                div [ class "box doc-container resources-tree" ]
                    [ div [ class "subtitle" ]
                        [ text T.resources ]
                    , viewChildrenList model 0 children
                    ]

        _ ->
            text ""


viewChildrenList : Model -> Int -> List EmitterOrReceiver -> Html Msg
viewChildrenList model depth children =
    let
        circles =
            List.filter (\c -> c.role_type == Nothing) children

        roles =
            List.filter (\c -> c.role_type /= Nothing) children
    in
    div []
        [ showIf (not (List.isEmpty circles)) <|
            div [] (List.map (viewChildRow model depth) circles)
        , showIf (not (List.isEmpty roles)) <|
            div [] (List.map (viewChildRow model depth) roles)
        ]


viewChildRow : Model -> Int -> EmitterOrReceiver -> Html Msg
viewChildRow model depth child =
    let
        isExpanded =
            Set.member child.nameid model.children_expanded

        isCircle =
            child.role_type == Nothing

        nodeIcon =
            ternary isCircle "icon-git-branch" "icon-leaf"

        chevronIcon =
            if not isCircle then
                ternary isExpanded "icon-minus icon-rotate-90" "icon-minus"

            else if isExpanded then
                "icon-chevron-down"

            else
                "icon-chevron-right"

        firstLink =
            getNode child.nameid model.tree_data
                |> Maybe.andThen .first_link
                |> Maybe.map (\u -> "@" ++ u.username)
                |> withDefault ""

        colorDot =
            case child.color of
                Just c ->
                    span [ class "color-dot", style "background-color" c ] []

                Nothing ->
                    text ""
    in
    div
        [ classList
            [ ( "resources-item", True )
            , ( "is-nested", depth > 0 )
            , ( "is-expanded", isExpanded )
            ]
        ]
        [ div
            [ class "resources-row button-light"
            , onClick (ToggleChildExpand child.nameid)
            ]
            [ span [ class "row-chevron" ] [ A.icon chevronIcon ]
            , span [ class "row-icon" ] [ A.icon nodeIcon ]
            , span [ class "row-name" ] [ text child.name ]
            , colorDot
            , span [ class "row-firstlink" ] [ text firstLink ]
            ]
        , showIf isExpanded <|
            viewChildExpandedContent model depth child
        ]


getChildrenFromTree : String -> GqlData NodesDict -> List EmitterOrReceiver
getChildrenFromTree nameid tree_data =
    case tree_data of
        Success orga ->
            orga
                |> Dict.values
                |> List.filter (\n -> Maybe.map .nameid n.parent == Just nameid)
                |> List.map (\n -> { name = n.name, nameid = n.nameid, role_type = n.role_type, color = n.color })

        _ ->
            []


viewChildExpandedContent : Model -> Int -> EmitterOrReceiver -> Html Msg
viewChildExpandedContent model depth child =
    let
        subChildren =
            getChildrenFromTree child.nameid model.tree_data
    in
    div [ class "resources-content" ]
        [ case Dict.get child.nameid model.children_data of
            Just (Success data) ->
                div []
                    [ case data.about of
                        Just about ->
                            renderMarkdown "" "" about

                        Nothing ->
                            text ""
                    , NodeDoc.viewMandateSection model.session child.role_type data.mandate Nothing
                    , showIf (not (List.isEmpty subChildren)) <|
                        div [ class "resources-subchildren" ]
                            [ viewChildrenList model (depth + 1) subChildren ]
                    ]

            Just (Failure err) ->
                viewGqlErrors err

            Just Loading ->
                loadingSpin True

            Just LoadingSlowly ->
                loadingSpin True

            _ ->
                loadingSpin True
        ]


viewActivies : Model -> Html Msg
viewActivies model =
    let
        searchOp =
            { onChangePattern = ChangeActivityPattern
            , onSearchKeyDown = SearchActivityKeyDown
            , onSubmitText = \_ -> OnClearActivitySearch
            , id_name = "searchBarActivities"
            , column_class = ""
            , field_class = "mb-0 mr-5 is-flex-grow"
            , placeholder_txt =
                case model.recent_activity_tab of
                    TensionTab ->
                        T.searchTensions model.session.lexicon

                    JournalTab ->
                        T.searchRecentActivities
            }

        tabsView =
            div [ class "tabs is-small" ]
                [ ul []
                    [ li [ classList [ ( "is-active", model.recent_activity_tab == TensionTab ) ] ]
                        [ a [ onClickPD (ChangeActivityTab TensionTab), target "_blank" ]
                            [ A.icon1 "icon-exchange icon-sm" (T.tensions model.session.lexicon) ]
                        ]
                    , li [ classList [ ( "is-active", model.recent_activity_tab == JournalTab ) ] ]
                        [ a [ onClickPD (ChangeActivityTab JournalTab), target "_blank" ]
                            [ A.icon1 "icon-history icon-sm" T.activity ]
                        ]
                    ]
                ]
    in
    div
        [ id "activities", class "box is-shrinked2 is-flex-grow" ]
        [ div [ class "title ml-4 pt-2 mb-3" ]
            [ viewSearchBarLevel searchOp model.activity_pattern_init model.activity_pattern [ tabsView ]
            ]
        , div [ class "content is-size-7", classList [ ( "spinner", isRecentTabLoading model ), ( "is-lazy", isRecentTabLazy model || model.activity_searching ) ] ]
            [ case model.recent_activity_tab of
                TensionTab ->
                    case model.tensions_data of
                        Success tensions ->
                            if List.length tensions > 0 then
                                List.map (\x -> mediaTension OverviewBaseUri model.commonOp model.session model.node_focus.nameid x False True) tensions
                                    ++ [ div [ class "is-aligned-center mt-1 mb-2" ]
                                            [ a [ class "mx-4 discrete-link", href (toLink TensionsBaseUri model.node_focus.nameid []) ] [ text T.seeFullList ]
                                            , text "|"
                                            , a [ class "mx-4 discrete-link", href (toLink TensionsBaseUri model.node_focus.nameid [] ++ "?v=circle") ] [ text T.seeByCircle ]
                                            ]
                                       ]
                                    |> div [ id "tensionsTab" ]

                            else if model.activity_pattern_init /= "" then
                                div [ class "m-4" ] [ text T.noResultsFor, text " \"", text model.activity_pattern_init, text "\"" ]

                            else
                                case model.node_focus.type_ of
                                    NodeType.Role ->
                                        div [ class "m-4" ] [ text (T.noOpenTensionRole model.session.lexicon) ]

                                    NodeType.Circle ->
                                        div [ class "m-4" ] [ text (T.noOpenTensionCircle model.session.lexicon) ]

                        Failure err ->
                            viewGqlErrors err

                        _ ->
                            text ""

                JournalTab ->
                    case model.journal_data of
                        Success events ->
                            if List.length events > 0 then
                                List.map (\x -> Lazy.lazy2 viewEventNotif model.session x) events
                                    |> div [ id "journalTab" ]

                            else if model.activity_pattern_init /= "" then
                                div [ class "m-4" ] [ text T.noResultsFor, text " \"", text model.activity_pattern_init, text "\"" ]

                            else
                                text ""

                        Failure err ->
                            viewGqlErrors err

                        LoadingSlowly ->
                            div [ class "spinner" ] []

                        _ ->
                            text ""
            ]
        ]


viewEventNotif : SessionCommon -> EventNotif -> Html Msg
viewEventNotif session e =
    let
        ue =
            UserEvent "" False []

        link =
            eventToLink ue e

        ev =
            Dict.fromList
                [ ( "id", ue.id )
                , ( "title", e.event_type |> eventTypeToText session.lexicon )
                , ( "title_", e.tension.title )
                , ( "target", e.tension.receiver.name )
                , ( "orga", nid2rootid e.tension.receiver.nameid )
                , ( "date", e.createdAt )
                , ( "author", e.createdBy.username )
                , ( "link", link )
                , ( "icon", eventToIcon e.event_type )
                ]

        node =
            e.tension.receiver
    in
    viewEventMedia session True [] ev



-- Utils


nodeFragmentFromOrga : Maybe Node -> GqlData NodeData -> List EmitterOrReceiver -> NodesDict -> NodeFragment
nodeFragmentFromOrga node_m nodeData children_eo ndata =
    node2NodeFragment node_m (withMaybeData nodeData)


getLeaders : GqlData LocalGraph -> GqlData NodesDict -> List User
getLeaders path_data tree_data =
    path_data
        |> withMaybeMapData (.focus >> .children)
        |> withDefault []
        |> List.map (\x -> getNode x.nameid tree_data)
        |> List.filter (\x -> unwrap Nothing .role_type x /= Just RoleType.Owner)
        |> List.filterMap (Maybe.map .first_link >> withDefault Nothing)
        |> LE.uniqueBy .username
        |> List.sortBy .username


isRecentTabLoading : Model -> Bool
isRecentTabLoading model =
    case model.recent_activity_tab of
        TensionTab ->
            model.tensions_data == LoadingSlowly

        JournalTab ->
            model.journal_data == LoadingSlowly


isRecentTabLazy : Model -> Bool
isRecentTabLazy model =
    case model.recent_activity_tab of
        TensionTab ->
            model.init_tensions

        JournalTab ->
            model.init_journal
