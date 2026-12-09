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


module Global exposing
    ( Flags
    , Model
    , Msg(..)
    , init
    , navigate
    , subscriptions
    , tickNow
    , update
    , view
    , viewNotif
    )

import Auth exposing (ErrState(..), parseErr, parseErr2)
import Browser exposing (Document)
import Browser.Navigation as Nav
import Codecs exposing (CommentDraft, DraftStore, DraftUpdate(..), RecentActivityTab, TensionDraft, WindowPos, maxCommentDrafts)
import Components.Navbar as Navbar
import Components.UserCard as UserCard
import Dict
import Footbar
import Fractale.Error exposing (viewGqlErrorsLight)
import Fractale.Form exposing (OrgaForm)
import Fractale.Graph exposing (countOpenTensions, getNode, treeMatchesFocus)
import Fractale.Routing exposing (FractalBaseRoute(..), NodeFocus, toLink, urlToFractalRoute)
import Fractale.User exposing (UserState(..), uctxFromUser)
import Generated.Route as Route exposing (Route)
import Html exposing (Html, a, button, div, p, text)
import Html.Attributes exposing (class, classList, id)
import Html.Events exposing (onClick)
import Html.Lazy as Lazy
import Iso8601 exposing (fromTime)
import Json.Decode as JD
import List.Extra as LE
import Loading exposing (GqlData, RequestResult(..), RestData, errorHttpToString, isFailure, withMapData)
import Maybe exposing (withDefault)
import ModelSchema exposing (..)
import Ports
import Query.PatchUser exposing (toggleOrgaWatch)
import Query.QueryNode exposing (getOrgaInfo, getServerVersion)
import Query.QueryNotifications exposing (queryNotifCount)
import Query.QueryTension exposing (queryPinnedTensions)
import RemoteData
import Requests exposing (fetchTensionTemplatesTop, tokenack)
import Schema.Enum.Lang as Lang
import Schemas.TreeMenu as TreeMenuSchema
import Scroll
import Session exposing (LabelSearchPanelModel, Screen, Session, SessionFlags, SystemNotification, Theme(..), UserSearchPanelModel, ViewMode(..), fromLocalSession, resetSession)
import Task
import Time
import Url exposing (Url)
import Utils.Bool exposing (ternary)
import Utils.Cmd exposing (send, sendSleep)
import Utils.Html exposing (showIf, showMaybe)
import Utils.Maybe exposing (morElse, unwrap2)



-- Model


type alias Flags =
    SessionFlags


type alias Model =
    { flags : Flags
    , url : Url
    , key : Nav.Key
    , session : Session

    -- Global Components
    , userCard : UserCard.State
    }



-- INIT


init : Flags -> Url -> Nav.Key -> ( Model, Cmd Msg )
init flags url key =
    let
        ( session, cmds ) =
            fromLocalSession url flags
    in
    ( Model flags url key session UserCard.init
    , Cmd.batch
        ([ Ports.log "Hello!"
         , Ports.bulma_driver ""
         , tickNow
         , send UpdateUserToken
         , getServerVersion session.apis GotServerVersion
         , sendSleep RefreshNotifCount 1000
         ]
            ++ cmds
        )
    )



-- UPDATE


type Msg
    = Navigate Route
    | NavigateRaw String
    | NavigateBack
    | ReplaceUrl String
    | SetTime Time.Posix
    | UpdateCanReferer (Maybe Url)
      -- Update Session Data
    | UpdateSessionFocus (Maybe NodeFocus)
    | UpdateSessionFocusOnly (Maybe NodeFocus)
    | UpdateSessionPath (Maybe LocalGraph)
    | UpdateSessionChildren (Maybe (List NodeId))
    | UpdateSessionTree (Maybe NodesDict)
    | UpdateSessionTreeAndFocus NodesDict String
    | UpdateSessionData (Maybe NodeData)
    | UpdateSessionOrgs (Maybe (List OrgaNode))
    | UpdateSessionTensions (Maybe (List Tension))
    | UpdateSessionTensionsInt (Maybe (List Tension))
    | UpdateSessionTensionsExt (Maybe (List Tension))
    | UpdateSessionTensionsAll (Maybe TensionsDict)
    | UpdateSessionTensionsCount (Maybe TensionsCount)
    | UpdateSessionTensionHead (Maybe TensionHead)
    | UpdateSessionProject (Maybe ProjectData)
    | UpdateSessionAdmin (Maybe Bool)
    | UpdateSessionWindow (Maybe WindowPos)
    | UpdateSessionWelcomeCards Bool
    | UpdateSessionRecentActivityTab (Maybe RecentActivityTab)
    | UpdateSessionActivityPattern (Maybe String)
    | UpdateSessionMenuOrga (Maybe Bool)
    | UpdateSessionMenuTree (Maybe TreeMenuSchema.PersistentModel)
    | UpdateSessionLexicon (Dict.Dict String String)
    | UpdateSessionScreen Screen
    | UpdateSessionLang String
    | UpdateSessionTheme String
    | UpdateSessionNotif NotifCount
    | UpdateSessionScrollPosition String
    | GotOrgaInfo (GqlData OrgaInfo)
    | CheckServerVersion
    | GotServerVersion (GqlData (Maybe ServerBuild))
    | GotTensionTemplates (RestData (List TensionTemplateLite))
    | ResetSessionTemplates
    | RefreshNotifCount
    | AckNotifCount (GqlData NotifCount)
    | ToggleWatchOrga String
    | GotIsWatching (GqlData Bool)
    | RefreshPinTension String
    | AckPinTension (GqlData (Maybe (List PinTension)))
      -- Global utils msg
    | NavigateNode String
    | UpdateUserSession UserCtx -- user is logged In !
    | UpdateUserTokenAck (RestData UserCtx)
    | UpdateUserToken
    | LoggedOutUser
    | LoggedOutUserOk
    | RedirectOnLoggedIn -- user is logged In !
    | OnCloseOutdatedVersion
    | OnForceReload
    | OnPushSystemNotif SystemNotification
    | OnClearSystemNotif
    | ScrollToTop
    | ScrollToBottom
      -- utils
    | VOID
    | LogErr String
      -- Components data update
    | UpdateSessionAuthorsPanel (Maybe UserSearchPanelModel)
    | UpdateSessionLabelsPanel (Maybe LabelSearchPanelModel)
    | UpdateSessionNewOrgaData (Maybe OrgaForm)
      -- Draft persistence
    | UpdateDraft DraftUpdate
    | UserCardMsg UserCard.Msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        apis =
            model.session.apis
    in
    case msg of
        Navigate route ->
            ( model, Nav.pushUrl model.key (Route.toHref route) )

        NavigateRaw route ->
            ( model, Nav.pushUrl model.key route )

        NavigateBack ->
            ( model, Nav.back model.key 1 )

        ReplaceUrl url ->
            ( model, Nav.replaceUrl model.key url )

        SetTime time ->
            let
                session =
                    model.session

                common =
                    session.common
            in
            ( { model | session = { session | common = { common | now = time } } }, Cmd.none )

        UpdateCanReferer referer ->
            let
                session =
                    model.session
            in
            ( { model | session = { session | can_referer = referer } }, Cmd.none )

        --
        -- Update Session Data
        --
        UpdateSessionFocus data ->
            -- @warning: this Msg has side effect. It reset some session data, in order
            -- to avoid glitch or bad UX (seeing incoherent tensions data) when navigating app.
            -- * reset Tensions and Tension page data.
            -- * reset Panel data.
            -- * preload tension templates in background for the new node focus.
            let
                session =
                    model.session

                common =
                    session.common

                sessionData =
                    session.data

                nodeChanged =
                    case data of
                        Just n ->
                            Just n.nameid /= Maybe.map .nameid session.common.node_focus

                        Nothing ->
                            False

                orgaInfoCmd =
                    case data of
                        Just n ->
                            -- If new orga context
                            if session.data.orgaInfo == Nothing || Just n.rootnameid /= Maybe.map .rootnameid session.common.node_focus then
                                getOrgaInfo apis (uctxFromUser session.common.user).username n.rootnameid GotOrgaInfo

                            else
                                Cmd.none

                        Nothing ->
                            Cmd.none

                templatesCmd =
                    case data of
                        Just n ->
                            if nodeChanged then
                                fetchTensionTemplatesTop apis n.nameid True GotTensionTemplates

                            else
                                Cmd.none

                        Nothing ->
                            Cmd.none
            in
            ( { model
                | session =
                    { session
                        | common = { common | node_focus = data }
                        , data =
                            { sessionData
                                | tension_head = Nothing
                                , project_data = Nothing
                                , tensions_data = Nothing
                                , tensions_int = Nothing
                                , tensions_ext = Nothing
                                , tensions_all = Nothing
                                , authorsPanel = Nothing
                                , labelsPanel = Nothing
                                , tension_templates =
                                    if nodeChanged then
                                        RemoteData.Loading

                                    else
                                        sessionData.tension_templates
                            }
                    }
              }
            , Cmd.batch [ orgaInfoCmd, templatesCmd ]
            )

        UpdateSessionFocusOnly data ->
            let
                session =
                    model.session

                common =
                    session.common
            in
            ( { model | session = { session | common = { common | node_focus = data } } }, Cmd.none )

        UpdateSessionPath data ->
            -- * Update also children. Children are used to manage tensions depth search option.
            -- * Fetch Pin tension if needed.
            let
                session =
                    model.session

                sessionData =
                    session.data

                common =
                    session.common
            in
            case data of
                Just path ->
                    if path.focus.pinned == NotAsked || isFailure path.focus.pinned then
                        ( { model | session = { session | common = { common | path_data = data }, data = { sessionData | children = Nothing } } }, Cmd.batch [ send (RefreshPinTension path.focus.nameid), Ports.propagatePath (List.map .nameid path.path) ] )

                    else
                        ( { model | session = { session | common = { common | path_data = data }, data = { sessionData | children = Nothing } } }, Ports.propagatePath (List.map .nameid path.path) )

                Nothing ->
                    ( { model | session = { session | common = { common | path_data = Nothing }, data = { sessionData | children = Nothing } } }, Cmd.none )

        UpdateSessionChildren data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | children = data } } }, Cmd.none )

        UpdateSessionTree data ->
            let
                session =
                    model.session

                -- Eventually update path_data
                pdata =
                    Maybe.map
                        (\path_data ->
                            -- @optimize: only of node_focus.nameid == path_data.focus.nameid
                            case getNode path_data.focus.nameid (Maybe.map (\d -> Success d) data |> withDefault NotAsked) of
                                Just n ->
                                    let
                                        f focus =
                                            { focus | visibility = n.visibility, mode = n.mode, name = n.name }
                                    in
                                    { path_data | focus = f path_data.focus }

                                Nothing ->
                                    path_data
                        )
                        model.session.common.path_data

                orgaInfo =
                    if treeMatchesFocus session.common.node_focus data then
                        Maybe.map2
                            (\oi nodes -> { oi | n_tensions = countOpenTensions nodes })
                            session.data.orgaInfo
                            data

                    else
                        session.data.orgaInfo

                sessionData =
                    session.data

                common =
                    session.common
            in
            ( { model | session = { session | data = { sessionData | tree_data = data, orgaInfo = orgaInfo }, common = { common | path_data = pdata } } }, Cmd.none )

        UpdateSessionTreeAndFocus data focusid ->
            let
                ( newModel, cmd ) =
                    update (UpdateSessionTree (Just data)) model
            in
            -- Install the moved tree before navigation reinitializes Overview from the session.
            ( newModel, Cmd.batch [ cmd, send (NavigateNode focusid) ] )

        UpdateSessionData data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | node_data = data } } }, Cmd.none )

        UpdateSessionTensionHead data ->
            let
                session =
                    model.session

                -- Eventually Update pinned tensions
                pdata =
                    Maybe.map2
                        (\path th ->
                            let
                                focus =
                                    path.focus

                                newPinned =
                                    withMapData
                                        (\maybePins ->
                                            let
                                                pins =
                                                    withDefault [] maybePins

                                                updated =
                                                    case LE.findIndex (\p -> p.id == th.id) pins of
                                                        Just i ->
                                                            if th.isPinned then
                                                                LE.updateAt i
                                                                    (\p ->
                                                                        { p
                                                                            | title = th.title
                                                                            , status = th.status
                                                                            , type_ = th.type_
                                                                        }
                                                                    )
                                                                    pins

                                                            else
                                                                LE.removeAt i pins

                                                        Nothing ->
                                                            if th.isPinned then
                                                                tensionHead2Pin th :: pins

                                                            else
                                                                pins
                                            in
                                            if List.isEmpty updated then
                                                Nothing

                                            else
                                                Just updated
                                        )
                                        focus.pinned
                            in
                            { path | focus = { focus | pinned = newPinned } }
                        )
                        session.common.path_data
                        data
                        |> morElse session.common.path_data

                -- history is deleted to save memory in page usong the Comments components
                tension_head =
                    case model.session.data.tension_head of
                        Just source ->
                            Maybe.map
                                (\th ->
                                    if th.history == Nothing then
                                        { th | history = source.history }

                                    else
                                        th
                                )
                                data

                        Nothing ->
                            data

                sessionData =
                    session.data

                common =
                    session.common
            in
            ( { model | session = { session | data = { sessionData | tension_head = tension_head }, common = { common | path_data = pdata } } }, Cmd.none )

        UpdateSessionProject data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | project_data = data } } }, Cmd.none )

        UpdateSessionOrgs data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | orgs_data = data } } }, Cmd.none )

        UpdateSessionTensions data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tensions_data = data } } }, Cmd.none )

        UpdateSessionTensionsInt data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tensions_int = data } } }, Cmd.none )

        UpdateSessionTensionsExt data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tensions_ext = data } } }, Cmd.none )

        UpdateSessionTensionsAll data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tensions_all = data } } }, Cmd.none )

        UpdateSessionTensionsCount data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tensions_count = data } } }, Cmd.none )

        UpdateSessionAdmin data ->
            let
                session =
                    model.session
            in
            ( { model | session = { session | isAdmin = data } }, Cmd.none )

        UpdateSessionWindow data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | window_pos = data } } }, Ports.saveWindowpos data )

        UpdateSessionWelcomeCards data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | welcome_cards = Just data } } }, Ports.saveWelcomeCards data )

        UpdateSessionRecentActivityTab data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | recent_activity_tab = data } } }, Ports.saveRecentActivityTab data )

        UpdateSessionActivityPattern data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | activity_pattern = data } } }, Cmd.none )

        UpdateSessionMenuOrga data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | orga_menu = data } } }, Cmd.none )

        UpdateSessionMenuTree data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tree_menu = data } } }, Cmd.none )

        UpdateSessionLexicon data ->
            let
                session =
                    model.session

                sessionCommon =
                    session.common
            in
            ( { model | session = { session | common = { sessionCommon | lexicon = data } } }, Cmd.none )

        UpdateSessionScreen data ->
            let
                session =
                    model.session

                common =
                    session.common
            in
            ( { model | session = { session | common = { common | screen = data } } }, Cmd.none )

        UpdateSessionLang data ->
            let
                session =
                    model.session
            in
            case Lang.fromString data of
                Just lang ->
                    let
                        common =
                            session.common
                    in
                    case session.common.user of
                        LoggedIn user ->
                            ( { model | session = { session | common = { common | lang = lang, user = LoggedIn { user | lang = lang } } } }, Cmd.none )

                        LoggedOut ->
                            ( { model | session = { session | common = { common | lang = lang } } }, Cmd.none )

                Nothing ->
                    ( model, Ports.logErr ("Error: Bad lang format: " ++ data) )

        UpdateSessionTheme data ->
            let
                session =
                    model.session

                common =
                    session.common
            in
            case Session.themeFromString data of
                Just theme ->
                    ( { model | session = { session | common = { common | theme = theme } } }, Cmd.none )

                Nothing ->
                    ( model, Ports.logErr ("Error: Bad theme format: " ++ data) )

        UpdateSessionNotif data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | notif = data } } }, Cmd.none )

        UpdateSessionScrollPosition posStr ->
            let
                pos =
                    Ports.decodeScrollPosition posStr

                session =
                    model.session

                common =
                    session.common
            in
            ( { model | session = { session | common = { common | scrollPosition = pos } } }, Cmd.none )

        RefreshNotifCount ->
            case model.session.common.user of
                LoggedIn uctx ->
                    ( model, queryNotifCount apis { uctx = uctx } AckNotifCount )

                LoggedOut ->
                    ( model, Cmd.none )

        AckNotifCount result ->
            case result of
                Success data ->
                    ( model, Cmd.batch [ send (UpdateSessionNotif data), Ports.updateNotif data ] )

                _ ->
                    ( model, Cmd.none )

        ToggleWatchOrga nameid ->
            case model.session.common.user of
                LoggedIn uctx ->
                    let
                        isWatching =
                            unwrap2 False .isWatching model.session.data.orgaInfo
                    in
                    ( model, toggleOrgaWatch apis uctx.username nameid (not isWatching) GotIsWatching )

                LoggedOut ->
                    ( model, Ports.raiseAuthNeeded )

        GotIsWatching result ->
            case parseErr result 2 of
                Authenticate ->
                    ( model, Ports.raiseAuthModal (uctxFromUser model.session.common.user) )

                OkAuth d ->
                    let
                        session =
                            model.session

                        orgaInfo =
                            Maybe.map
                                (\oi ->
                                    { oi | isWatching = Just d, n_watchers = ternary d (oi.n_watchers + 1) (max 0 (oi.n_watchers - 1)) }
                                )
                                session.data.orgaInfo

                        sessionData =
                            session.data
                    in
                    ( { model | session = { session | data = { sessionData | orgaInfo = orgaInfo } } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotOrgaInfo result ->
            case result of
                Success data ->
                    let
                        session =
                            model.session

                        oi =
                            if treeMatchesFocus session.common.node_focus session.data.tree_data then
                                Maybe.map
                                    (\nodes -> { data | n_tensions = countOpenTensions nodes })
                                    session.data.tree_data
                                    |> withDefault data

                            else
                                data

                        sessionData =
                            session.data

                        newLexicon =
                            data.lexicon
                                |> Maybe.andThen
                                    (\raw ->
                                        case JD.decodeString (JD.dict JD.string) raw of
                                            Ok dict ->
                                                Just dict

                                            Err _ ->
                                                Nothing
                                    )
                                |> withDefault Dict.empty

                        sessionCommon =
                            session.common
                    in
                    ( { model | session = { session | common = { sessionCommon | lexicon = newLexicon }, data = { sessionData | orgaInfo = Just oi } } }
                    , Ports.saveLexicon newLexicon
                    )

                _ ->
                    ( model, Cmd.none )

        CheckServerVersion ->
            ( model, getServerVersion apis GotServerVersion )

        GotServerVersion result ->
            case result of
                Success build ->
                    if build == model.session.data.serverBuild then
                        ( model, Cmd.none )

                    else
                        let
                            session =
                                model.session

                            sessionData =
                                session.data

                            reloadCmd =
                                case build of
                                    Just b ->
                                        if b.reloadMode == Hotfix && b.version /= apis.client_version then
                                            Ports.forceReload

                                        else
                                            Cmd.none

                                    Nothing ->
                                        Cmd.none
                        in
                        ( { model | session = { session | data = { sessionData | serverBuild = build } } }, reloadCmd )

                _ ->
                    ( model, Cmd.none )

        GotTensionTemplates result ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tension_templates = result } } }, Cmd.none )

        ResetSessionTemplates ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | tension_templates = RemoteData.NotAsked } } }, Cmd.none )

        RefreshPinTension nameid ->
            ( model, queryPinnedTensions apis nameid AckPinTension )

        AckPinTension result ->
            let
                session =
                    model.session

                new_path =
                    Maybe.map
                        (\p ->
                            let
                                focus =
                                    p.focus
                            in
                            { p | focus = { focus | pinned = result } }
                        )
                        session.common.path_data

                common =
                    session.common
            in
            ( { model | session = { session | common = { common | path_data = new_path } } }, Ports.pathChanged )

        --Global Utils Msg
        NavigateNode nameid ->
            case urlToFractalRoute model.url of
                Just OverviewBaseUri ->
                    ( model, Nav.replaceUrl model.key (toLink OverviewBaseUri nameid []) )

                _ ->
                    ( model, Cmd.none )

        UpdateUserSession uctx ->
            let
                session =
                    model.session

                common =
                    session.common
            in
            ( { model | session = { session | common = { common | user = LoggedIn uctx } } }
              -- Update Components when Uctx change !
            , [ Ports.saveUserCtx uctx
              , case session.common.node_focus of
                    Just n ->
                        getOrgaInfo apis uctx.username n.rootnameid GotOrgaInfo

                    Nothing ->
                        Cmd.none
              ]
                |> Cmd.batch
            )

        UpdateUserToken ->
            ( model
            , tokenack apis UpdateUserTokenAck
            )

        UpdateUserTokenAck result ->
            let
                session =
                    model.session

                newModel =
                    { model | session = { session | token_data = result } }
            in
            case result of
                RemoteData.Success uctx ->
                    ( newModel
                    , sendSleep (UpdateUserSession uctx) 300
                    )

                _ ->
                    if parseErr2 result 1 == Auth.Authenticate then
                        case model.session.common.user of
                            LoggedIn uctx ->
                                ( newModel, Ports.raiseAuthModal uctx )

                            LoggedOut ->
                                ( newModel, Cmd.none )

                    else
                        ( newModel, Cmd.none )

        RedirectOnLoggedIn ->
            let
                cmd =
                    case model.session.common.user of
                        LoggedIn uctx ->
                            let
                                home =
                                    toLink UsersBaseUri uctx.username []
                            in
                            case model.session.referer of
                                Just referer ->
                                    referer
                                        |> Url.toString
                                        |> NavigateRaw
                                        |> send

                                Nothing ->
                                    send (NavigateRaw home)

                        LoggedOut ->
                            sendSleep RedirectOnLoggedIn 333
            in
            ( model, cmd )

        LoggedOutUser ->
            case model.session.common.user of
                LoggedIn uctx ->
                    ( { model | session = resetSession model.session model.flags }, Ports.removeSession uctx )

                LoggedOut ->
                    ( model, Cmd.none )

        LoggedOutUserOk ->
            ( model, navigate Route.Top )

        OnCloseOutdatedVersion ->
            let
                session =
                    model.session

                sessionData =
                    session.data

                dismissed =
                    Just { version = session.apis.client_version, reloadMode = Banner }
            in
            ( { model | session = { session | data = { sessionData | serverBuild = dismissed } } }, Cmd.none )

        OnForceReload ->
            ( model, Ports.forceReload )

        OnPushSystemNotif result ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | system_notification = sessionData.system_notification ++ [ result ] } } }, sendSleep OnClearSystemNotif 5000 )

        OnClearSystemNotif ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | system_notification = withDefault [] (List.tail sessionData.system_notification) } } }, Cmd.none )

        ScrollToTop ->
            ( model, Scroll.scrollToTop VOID )

        ScrollToBottom ->
            ( model, Scroll.scrollToBottom VOID )

        -- Global Components
        UserCardMsg msg_ ->
            UserCard.update apis msg_ model.userCard
                |> Tuple.mapBoth (\c -> { model | userCard = c }) (Cmd.map UserCardMsg)

        -- Utils
        VOID ->
            ( model, Cmd.none )

        LogErr err ->
            ( model, Ports.logErr err )

        UpdateSessionAuthorsPanel data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | authorsPanel = data } } }, Cmd.none )

        UpdateSessionLabelsPanel data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | labelsPanel = data } } }, Cmd.none )

        UpdateSessionNewOrgaData data ->
            let
                session =
                    model.session

                sessionData =
                    session.data
            in
            ( { model | session = { session | data = { sessionData | newOrgaData = data } } }, Cmd.none )

        UpdateDraft draftUpdate ->
            let
                session =
                    model.session

                sessionData =
                    session.data

                currentDrafts =
                    sessionData.drafts

                now =
                    fromTime session.common.now

                ( newDrafts, saveCmd ) =
                    case draftUpdate of
                        SaveNewTension draft ->
                            let
                                updated =
                                    { currentDrafts | newTension = Just { draft | updatedAt = now } }
                            in
                            ( updated, Ports.saveDrafts updated )

                        ClearNewTension ->
                            let
                                updated =
                                    { currentDrafts | newTension = Nothing }
                            in
                            ( updated, Ports.saveDrafts updated )

                        SaveComment tensionId draft ->
                            let
                                updatedComments =
                                    Dict.insert tensionId { draft | updatedAt = now } currentDrafts.comments

                                -- Enforce max drafts limit
                                finalComments =
                                    if Dict.size updatedComments > maxCommentDrafts then
                                        -- Remove oldest draft
                                        let
                                            oldest =
                                                updatedComments
                                                    |> Dict.toList
                                                    |> List.sortBy (\( _, d ) -> d.updatedAt)
                                                    |> List.head
                                                    |> Maybe.map Tuple.first
                                        in
                                        case oldest of
                                            Just key ->
                                                Dict.remove key updatedComments

                                            Nothing ->
                                                updatedComments

                                    else
                                        updatedComments

                                updated =
                                    { currentDrafts | comments = finalComments }
                            in
                            ( updated, Ports.saveDrafts updated )

                        ClearComment tensionId ->
                            let
                                updated =
                                    { currentDrafts | comments = Dict.remove tensionId currentDrafts.comments }
                            in
                            ( updated, Ports.saveDrafts updated )

                        SaveNewInvite draft ->
                            let
                                updated =
                                    { currentDrafts | newInvite = Just { draft | updatedAt = now } }
                            in
                            ( updated, Ports.saveDrafts updated )

                        ClearNewInvite ->
                            let
                                updated =
                                    { currentDrafts | newInvite = Nothing }
                            in
                            ( updated, Ports.saveDrafts updated )
            in
            ( { model | session = { session | data = { sessionData | drafts = newDrafts } } }, saveCmd )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Ports.loggedOutOkFromJs (always LoggedOutUserOk)
        , Ports.updateMenuOrgaFromJs UpdateSessionMenuOrga
        , Ports.pd Ports.updateMenuTreeFromJs TreeMenuSchema.decode LogErr UpdateSessionMenuTree
        , Ports.updateLangFromJs UpdateSessionLang
        , Ports.updateThemeFromJs UpdateSessionTheme
        , Ports.reloadNotifFromJs (always RefreshNotifCount)
        , Ports.navigateFromJs NavigateRaw
        , Ports.scrollPositionFromJs UpdateSessionScrollPosition
        , Sub.map UserCardMsg UserCard.subscriptions
        , Time.every (15 * 60 * 1000) (\_ -> CheckServerVersion)
        ]



-- VIEW
--


view : { page : Document msg, global : Model, url : Url, navbarHandlers : Navbar.NavbarHandlers msg, onClearNotif : msg } -> Document msg
view { page, global, url, navbarHandlers, onClearNotif } =
    layout
        { page = page
        , url = url
        , session = global.session
        , navbarHandlers = navbarHandlers
        , onClearNotif = onClearNotif
        , userCard = global.userCard
        }


layout : { page : Document msg, url : Url, session : Session, navbarHandlers : Navbar.NavbarHandlers msg, onClearNotif : msg, userCard : UserCard.State } -> Document msg
layout { page, url, session, navbarHandlers, onClearNotif, userCard } =
    { title = page.title
    , body =
        [ div [ id "app", classList [ ( "embed", session.common.viewMode == EmbedView ) ] ]
            [ showIf (session.common.viewMode /= EmbedView) <| Navbar.view session.apis session.common session.data.notif session.data.serverBuild session.data.tension_head navbarHandlers
            , showIf (session.data.system_notification /= [])
                (viewNotif session.data.system_notification onClearNotif)
            , div [ id "body" ] page.body
            , Footbar.view session.common
            , UserCard.view session.common userCard
            ]
        ]
    }


viewNotif : List SystemNotification -> msg -> Html msg
viewNotif notifs closeMsg =
    notifs
        |> List.indexedMap
            (\i notif ->
                div
                    [ id ("notif" ++ String.fromInt i) -- do not work
                    , class ("f6-notification notification has-timer " ++ notif.cls)
                    ]
                    [ button [ class "delete", onClick closeMsg ] []
                    , div [ class "stealth-link" ]
                        -- https://github.com/surprisetalk/elm-bulma/issues/17
                        [ -- p [ class "title is-6 mb-2" ] [ text msg ]
                          --viewGqlErrorsLight [ data ]
                          Html.map never notif.content
                        ]
                    ]
            )
        |> div []



-- COMMANDS


tickNow : Cmd Msg
tickNow =
    Task.perform SetTime Time.now


navigate : Route -> Cmd Msg
navigate route =
    send (Navigate route)
