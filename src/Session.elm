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


module Session exposing (..)

import Array exposing (Array)
import Codecs exposing (DraftStore, DraftUpdate(..), RecentActivityTab(..), WindowPos, draftStoreDecoder, initDraftStore, userCtxDecoder, windowDecoder)
import Dict exposing (Dict)
import Fractale.Form exposing (AssigneeForm, LabelForm, OrgaForm, ProjectPanelForm)
import Fractale.Routing exposing (NodeFocus)
import Fractale.User exposing (UserState(..))
import Generated.Route as Route exposing (toHref)
import Html exposing (Html)
import Json.Decode as JD
import Loading exposing (GqlData, RequestResult(..), RestData)
import Maybe exposing (andThen, withDefault)
import ModelSchema exposing (..)
import Ports
import RemoteData
import Schema.Enum.Lang as Lang
import Schema.Enum.NodeType as NodeType
import Schemas.TreeMenu as TreeMenuSchema
import Time
import Url exposing (Url)
import Utils.Url exposing (queryParser)



--
-- Session / Global
--


{-|

        API endpoints

-}
type alias Apis =
    { auth : String
    , gql : String
    , rest : String
    , file : String
    , file_server_url : String
    , assets : String
    , client_version : String
    }


type alias Screen =
    { w : Int, h : Int }


{-| Theme preference. `SystemTheme` defers to the OS `prefers-color-scheme`.
-}
type Theme
    = SystemTheme
    | DarkTheme
    | LightTheme


themeToString : Theme -> String
themeToString theme =
    case theme of
        SystemTheme ->
            "system"

        DarkTheme ->
            "dark"

        LightTheme ->
            "light"


themeFromString : String -> Maybe Theme
themeFromString s =
    case s of
        "system" ->
            Just SystemTheme

        "dark" ->
            Just DarkTheme

        "light" ->
            Just LightTheme

        _ ->
            Nothing


type ViewMode
    = DesktopView
    | EmbedView


encodeViewMode : Dict String (List String) -> ViewMode
encodeViewMode query =
    Dict.get "view" query
        |> withDefault []
        |> (\x ->
                if List.member "embed" x then
                    EmbedView

                else
                    DesktopView
           )


isMobile : Screen -> Bool
isMobile screen =
    screen.w < 769


toReflink : Url -> String
toReflink url =
    Url.toString url |> String.split "?" |> List.head |> withDefault ""


toF6Referer : Route.Route -> Session -> Maybe Url
toF6Referer route session =
    Maybe.map
        (\referer ->
            if Just route == Route.fromUrl referer then
                withDefault referer session.can_referer

            else
                referer
        )
        session.referer


{-| Use to pass model to components in order to avoid losing time to deep caopy data
@deprecated: This structure might not be usesull, see this discussion for more context :
<https://discourse.elm-lang.org/t/deep-copy-or-shallow-copy/9241>
-}
type alias BigData x =
    { x
        | path_data : Maybe LocalGraph
        , tree_data : GqlData NodesDict
    }


{-|

    Persistent session data.
    They are stored and restored from the localstorage cache.
    (-> see public/index.js)

-}
type alias SessionFlags =
    { uctx : Maybe JD.Value
    , lang : Maybe JD.Value
    , window_pos : Maybe JD.Value
    , welcome_cards : Maybe Bool
    , recent_activity_tab : Maybe JD.Value
    , orga_menu : Maybe Bool
    , tree_menu : Maybe JD.Value
    , drafts : Maybe JD.Value
    , apis : Apis
    , screen : Screen
    , theme : Maybe JD.Value
    , lexicon : Maybe JD.Value
    , referer : Maybe String
    }


{-|

    Shared session data stored in global model

-}
type alias SessionCommon =
    { user : UserState
    , screen : Screen
    , theme : Theme
    , lang : Lang.Lang
    , now : Time.Posix
    , url : Url.Url
    , query : Dict String (List String)
    , viewMode : ViewMode
    , node_focus : Maybe NodeFocus
    , path_data : Maybe LocalGraph
    , lexicon : Dict String String
    , scrollPosition : Ports.ScrollPosition
    , file_server_url : String
    }


type alias SessionData =
    { notif : NotifCount
    , children : Maybe (List NodeId)
    , node_data : Maybe NodeData
    , tensions_data : Maybe (List Tension)
    , tensions_int : Maybe (List Tension)
    , tensions_ext : Maybe (List Tension)
    , tensions_all : Maybe TensionsDict
    , tensions_count : Maybe TensionsCount
    , tension_head : Maybe TensionHead
    , project_data : Maybe ProjectData -- Not populated yet (no UpdateSessionProject sent): reserved for multi-view projects, as tension_head
    , orgs_data : Maybe (List OrgaNode)
    , tree_data : Maybe NodesDict
    , node_quickSearch : Maybe NodesQuickSearch
    , window_pos : Maybe WindowPos
    , welcome_cards : Maybe Bool
    , recent_activity_tab : Maybe RecentActivityTab
    , activity_pattern : Maybe String
    , orga_menu : Maybe Bool
    , tree_menu : Maybe TreeMenuSchema.PersistentModel
    , drafts : DraftStore
    , authorsPanel : Maybe UserSearchPanelModel
    , labelsPanel : Maybe LabelSearchPanelModel
    , newOrgaData : Maybe OrgaForm
    , orgaInfo : Maybe OrgaInfo
    , serverBuild : Maybe ServerBuild
    , tension_templates : RestData (List TensionTemplateLite)
    , system_notification : List SystemNotification
    }


type alias Session =
    { -- Session: A general config usually set in main page's model.
      -- It is extracted from the global model and session
      isAdmin : Maybe Bool
    , apis : Apis
    , referer : Maybe Url
    , can_referer : Maybe Url
    , token_data : RestData UserCtx
    , common : SessionCommon
    , data : SessionData
    }


type
    GlobalCmd
    -- @FIX: Make this in Global to define the mapGlobalOutcmds only once ?!
    -- Or: use only Ports, and add Subscription in Global to trigger update from JS ! (bad for data copy)
    -- Or: use a type to return directly Global.Cmd (unsafe ! keep session update in top components...)
    -- Or: Return the result and handle it, per App in {component}Msg.
    = -- Global Msg
      DoFocus String
    | DoNavigate String
    | DoReplaceUrl String
    | DoUpdateToken
    | DoUpdateUserSession UserCtx
    | DoUpdatePath (Maybe LocalGraph)
    | DoUpdateTree (Maybe NodesDict)
    | DoUpdateOrgs (Maybe (List OrgaNode))
    | DoUpdateScreen Screen
    | DoToggleWatchOrga String
    | DoPushSystemNotif SystemNotification
      -- Components Msg
    | DoCreateTension String (Maybe NodeType.NodeType) (Maybe DraftConversion)
    | DoJoinOrga String
    | DoOpenActionPanel String String (Maybe ( Int, Int ))
    | DoOpenLinkTensionPanel (Maybe { id : String, cards_len : Int })
    | DoOpenCardPanel ProjectCard
    | DoToggleTreeMenu
    | DoFetchNode String -- A delay is applied in page global update to wait for backend potential processing (like user first-link)
    | DoAddNodes (List Node)
    | DoUpdateNode String (Node -> Node)
    | DoDelNodes (List String)
    | DoMoveNode String String String
      -- App Msg
    | DoPushTension Tension
    | DoModalAsk String String -- Safe close modal
      -- Draft persistence
    | DoUpdateDraft DraftUpdate


type alias CommonMsg msg =
    { noMsg : msg
    , logErr : String -> msg
    }


type alias NodesQuickSearch =
    { pattern : String
    , lookup : Array Node
    , idx : Int
    , visible : Bool
    }


type alias SystemNotification =
    { cls : String
    , content : Html Never
    }


resetSession : Session -> SessionFlags -> Session
resetSession session flags =
    { isAdmin = Nothing
    , apis = flags.apis
    , referer = Nothing
    , can_referer = Nothing
    , token_data = RemoteData.NotAsked
    , common =
        { user = LoggedOut
        , lang = session.common.lang
        , theme = session.common.theme
        , lexicon = session.common.lexicon
        , screen = session.common.screen
        , now = session.common.now
        , url = session.common.url
        , query = session.common.query
        , viewMode = session.common.viewMode
        , node_focus = Nothing -- hard to update session in components...put in data instead ?
        , path_data = Nothing --
        , scrollPosition = Ports.ScrollTop
        , file_server_url = flags.apis.file_server_url
        }
    , data =
        { notif = initNotifCount
        , children = Nothing
        , node_data = Nothing
        , tensions_data = Nothing
        , tensions_int = Nothing
        , tensions_ext = Nothing
        , tensions_all = Nothing
        , tensions_count = Nothing
        , tension_head = Nothing
        , project_data = Nothing
        , orgs_data = Nothing
        , tree_data = Nothing
        , node_quickSearch = Nothing
        , window_pos = Nothing
        , welcome_cards = Nothing
        , recent_activity_tab = Nothing
        , activity_pattern = Nothing
        , orga_menu = Nothing
        , tree_menu = session.data.tree_menu
        , drafts = session.data.drafts
        , authorsPanel = Nothing
        , labelsPanel = Nothing
        , newOrgaData = Nothing
        , orgaInfo = Nothing
        , serverBuild = Nothing
        , tension_templates = RemoteData.NotAsked
        , system_notification = []
        }
    }


fromLocalSession : Url -> SessionFlags -> ( Session, List (Cmd msg) )
fromLocalSession url flags =
    let
        ( user, cmd1 ) =
            case flags.uctx of
                Just raw ->
                    case JD.decodeValue userCtxDecoder raw of
                        Ok uctx ->
                            ( LoggedIn uctx, Cmd.none )

                        Err err ->
                            ( LoggedOut, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( LoggedOut, Cmd.none )

        ( window_pos, cmd2 ) =
            case flags.window_pos of
                Just raw ->
                    case JD.decodeValue windowDecoder raw of
                        Ok v ->
                            ( Just v, Cmd.none )

                        Err err ->
                            ( Nothing, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( Nothing, Cmd.none )

        ( recent_activity_tab, cmd3 ) =
            case flags.recent_activity_tab of
                Just raw ->
                    case JD.decodeValue JD.string raw of
                        Ok "TensionTab" ->
                            ( Just TensionTab, Cmd.none )

                        Ok "JournalTab" ->
                            ( Just JournalTab, Cmd.none )

                        Ok _ ->
                            ( Nothing, Ports.logErr "Unknown activity tab" )

                        Err err ->
                            ( Nothing, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( Nothing, Cmd.none )

        ( lang, cmd4 ) =
            case flags.lang of
                Just raw ->
                    case JD.decodeValue Lang.decoder raw of
                        Ok v ->
                            ( Just v, Cmd.none )

                        Err err ->
                            ( Nothing, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( Nothing, Cmd.none )

        ( theme, cmd5 ) =
            case flags.theme of
                Just raw ->
                    case JD.decodeValue JD.string raw of
                        Ok s ->
                            case themeFromString s of
                                Just t ->
                                    ( Just t, Cmd.none )

                                Nothing ->
                                    ( Nothing, Ports.logErr ("Unknown theme string: " ++ s) )

                        Err err ->
                            ( Nothing, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( Nothing, Cmd.none )

        ( lexicon, cmd6 ) =
            case flags.lexicon of
                Just raw ->
                    case JD.decodeValue (JD.dict JD.string) raw of
                        Ok dict ->
                            ( Just dict, Cmd.none )

                        Err err ->
                            ( Nothing, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( Nothing, Cmd.none )

        ( drafts, cmd7 ) =
            case flags.drafts of
                Just raw ->
                    case JD.decodeValue draftStoreDecoder raw of
                        Ok store ->
                            ( store, Cmd.none )

                        Err err ->
                            ( initDraftStore, Ports.logErr (JD.errorToString err) )

                Nothing ->
                    ( initDraftStore, Cmd.none )

        query =
            queryParser url

        viewMode =
            encodeViewMode query
    in
    ( { isAdmin = Nothing
      , apis = flags.apis
      , referer = flags.referer |> Maybe.andThen Url.fromString
      , can_referer = Nothing
      , token_data = RemoteData.NotAsked
      , common =
            { user = user
            , lang = withDefault Lang.En lang
            , theme = withDefault SystemTheme theme
            , lexicon = withDefault Dict.empty lexicon
            , screen = flags.screen
            , now = Time.millisToPosix 0
            , url = url
            , query = query
            , viewMode = viewMode
            , node_focus = Nothing
            , path_data = Nothing
            , scrollPosition = Ports.ScrollTop
            , file_server_url = flags.apis.file_server_url
            }
      , data =
            { notif = initNotifCount
            , children = Nothing
            , node_data = Nothing
            , tensions_data = Nothing
            , tensions_int = Nothing
            , tensions_ext = Nothing
            , tensions_all = Nothing
            , tensions_count = Nothing
            , tension_head = Nothing
            , project_data = Nothing
            , orgs_data = Nothing
            , tree_data = Nothing
            , node_quickSearch = Nothing
            , window_pos = window_pos
            , welcome_cards = flags.welcome_cards
            , recent_activity_tab = recent_activity_tab
            , activity_pattern = Nothing
            , orga_menu = flags.orga_menu
            , tree_menu =
                flags.tree_menu
                    |> andThen (Result.toMaybe << JD.decodeValue TreeMenuSchema.decode)
                    |> withDefault Nothing
            , drafts = drafts
            , authorsPanel = Nothing
            , labelsPanel = Nothing
            , newOrgaData = Nothing
            , orgaInfo = Nothing
            , serverBuild = Nothing
            , tension_templates = RemoteData.NotAsked
            , system_notification = []
            }
      }
    , [ cmd1, cmd2, cmd3, cmd4, cmd5, cmd6, cmd7 ]
    )



--
-- Shared Model
--
{-
   UserSearchPanel
-}


type alias UserSearchPanelModel =
    { isOpen : Bool
    , form : AssigneeForm
    , click_result : GqlData IdPayload
    , action : UserSearchPanelOnClickAction

    -- Lookup
    , lookup : List User
    , pattern : String -- search pattern
    , assignees_data : GqlData (List User)

    --, init_lookup : List User -> Cmd Msg
    --, search_lookup : String -> Cmd Msg
    -- Common
    , refresh_trial : Int
    , session : SessionCommon
    }


type UserSearchPanelOnClickAction
    = AssignUser
    | AssignProjectDraftUser
    | SelectUser



{-
   LabelSearchPanel
-}


type alias LabelSearchPanelModel =
    { isOpen : Bool
    , form : LabelForm
    , click_result : GqlData IdPayload
    , action : LabelSearchPanelOnClickAction

    -- Lookup
    , lookup : List Label
    , pattern : String -- search pattern
    , labels_data : GqlData (List Label)

    --, init_lookup : List Label -> Cmd Msg
    --, search_lookup : String -> Cmd Msg
    -- Common
    , refresh_trial : Int
    }


type LabelSearchPanelOnClickAction
    = AssignLabel
    | AssignProjectDraftLabel
    | SelectLabel



{-
   ProjectSearchPanel
-}


type alias ProjectSearchPanelModel =
    { isOpen : Bool
    , form : ProjectPanelForm
    , click_result : GqlData IdPayload
    , action : ProjectSearchPanelOnClickAction

    -- Lookup
    -- Unused in v1 (we filter `projects_data` in Elm); kept for parity with
    -- LabelSearchPanel, as the hook for a future JS fuzzy-search port.
    , lookup : List ProjectWithColumns
    , pattern : String
    , projects_data : GqlData (List ProjectWithColumns)

    -- Tension projects (only loaded when action == AssignProject)
    , tension_projects : GqlData (List TensionProject)
    , statusEditOpen : Maybe String
    , status_result : GqlData IdPayload

    -- Common
    -- Unused in v1; kept for parity with LabelSearchPanel's auth-refresh retry.
    , refresh_trial : Int
    }


type ProjectSearchPanelOnClickAction
    = AssignProject
    | SelectProject
