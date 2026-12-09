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


module Fractale.View exposing (..)

import Assets as A
import Components.LabelSearchPanel exposing (viewLabels)
import Dict exposing (Dict)
import Fractale.Error exposing (viewGqlErrors)
import Fractale.Graph exposing (getParentFragmentFromRole, getTensionNode, maxPinnedTensions)
import Fractale.Nameid exposing (nid2rootid, nid2type)
import Fractale.Routing exposing (FractalBaseRoute(..), NodeFocus, toLink)
import Fractale.User exposing (UserState(..), eor2ur, getOrgaRoles)
import Generated.Route as Route exposing (toHref)
import Html exposing (Html, a, br, button, div, hr, i, img, input, label, span, text)
import Html.Attributes exposing (accept, alt, attribute, class, classList, disabled, href, id, src, style, target, title, type_, value)
import Html.Events exposing (onClick, onInput)
import Identicon
import Svg
import Svg.Attributes as SA
import List.Extra as LE
import Loading exposing (GqlData, RequestResult(..))
import Markdown exposing (renderMarkdown)
import Maybe exposing (withDefault)
import ModelSchema exposing (EmitterOrReceiver, Label, Node, NodeExt, NodeLifecycle(..), PinTension, RoleExtCommon, TaggedPin, Tension, TensionLight, User, UserCommon, UserRoleCommon, UserView, Username)
import Schema.Enum.Lang as Lang
import Schema.Enum.NodeMode as NodeMode
import Schema.Enum.NodeType as NodeType
import Schema.Enum.NodeVisibility as NodeVisibility
import Schema.Enum.ProjectStatus as ProjectStatus
import Schema.Enum.RoleType as RoleType
import Schema.Enum.TensionStatus as TensionStatus
import Schema.Enum.TensionType as TensionType
import Session exposing (CommonMsg, SessionCommon)
import String.Extra as SE
import String.Format as Format
import Text as T
import Utils.Bool exposing (ternary)
import Utils.Color exposing (colorAttr)
import Utils.Date exposing (formatDate)
import Utils.DomEvents exposing (onClickPos, onClickSP)
import Utils.Html exposing (showIf)
import Utils.String exposing (upH)



{-
   @DEBUG: Factor this file to appropriate places in Component.{Tension, Node, User ,Color...}
-}
--
-- Tension
--


mediaTension : FractalBaseRoute -> CommonMsg msg -> SessionCommon -> String -> Tension -> Bool -> Bool -> Html msg
mediaTension baseUri commonOp session focusid tension showStatus showRecip =
    let
        n_comments =
            withDefault 0 tension.n_comments

        rootnameid =
            nid2rootid tension.receiver.nameid

        tensionNode =
            getTensionNode tension
    in
    div
        [ class "media mediaBox is-hoverable is-size-6" ]
        [ mediaTensionIcon tension.type_
        , div [ class "media-content" ]
            [ div [ class "content mb-1" ]
                [ a
                    [ class "has-text-weight-semibold discrete-link tension-title"
                    , href (Route.Tension_Dynamic_Dynamic { param1 = rootnameid, param2 = tension.id } |> toHref)
                    , onClickSP commonOp.noMsg
                    ]
                    [ text tension.title ]
                , case tension.labels of
                    Just labels ->
                        viewLabels (Just focusid) labels

                    Nothing ->
                        text ""
                ]
            , span [ class "level is-smaller2 is-mobile" ]
                [ div [ class "level-left" ]
                    [ -- Governance tensions with a node doc are auto-closed on creation; a "Closed" tag would be misleading since the object exists.
                      showIf (showStatus && not (tension.type_ == TensionType.Governance && tensionNode /= Nothing)) <|
                        i [ class ("icon-alert-circle icon-sm marginTensionStatus has-text-" ++ statusColor tension.status), title (tensionStatus2str tension.status) ] []
                    , if showRecip then
                        viewTensionDateAndUser session "is-weak" tension.createdAt tension.createdBy

                      else
                        span [ class "is-weak" ] [ text (T.authoredBy ++ " "), viewUsernameLink tension.createdBy.username ]
                    ]
                , div [ class "level-right" ] []
                ]
            ]
        , div [ class "media-right wrapped-container-33 has-text-right" ]
            [ showIf showRecip (viewCircleTarget baseUri commonOp "is-small" tension.receiver)
            , br [] []
            , span [ class "level is-mobile icons-list" ]
                [ case tensionNode of
                    Just node ->
                        a
                            [ class "level-item discrete-link"
                            , title ("1 " ++ nodeType2str node.type_ ++ " " ++ T.attached)
                            , href (Route.Tension_Dynamic_Dynamic_Action { param1 = rootnameid, param2 = tension.id } |> toHref)
                            ]
                            [ A.icon (nodeType2icon node.type_ ++ " icon-sm")
                            , showIf (node.lifecycle == Archived) <|
                                span [ title T.archived ] [ A.icon0 "ml-2 icon-archive icon-sm has-text-warning" ]
                            ]

                    Nothing ->
                        div [ class "level-item" ] []
                , showIf (n_comments > 1) <|
                    a
                        [ class "level-right is-pulled-right discrete-link"
                        , title (String.fromInt (n_comments - 1) ++ " comments")
                        , href (Route.Tension_Dynamic_Dynamic { param1 = rootnameid, param2 = tension.id } |> toHref)
                        ]
                        [ A.icon0 "icon-message-square icon-sm", text (String.fromInt (n_comments - 1)) ]
                ]
            ]
        ]


viewTensionLight : TensionLight -> Html msg
viewTensionLight t =
    span [ class "is-flex is-align-items-center", style "width" "100%" ]
        [ span [ class "mr-2" ] [ tensionIcon t.type_ ]
        , a
            [ class "discrete-link mr-2"
            , href (Route.Tension_Dynamic_Dynamic { param1 = "", param2 = t.id } |> toHref)
            , target "_blank"
            ]
            [ text t.title ]
        , case t.labels of
            Just labels ->
                viewLabels Nothing labels

            Nothing ->
                text ""
        , span [ class "is-pushed-right" ] [ viewCircleSimple t.receiver.name ]
        ]


viewCircleTarget : FractalBaseRoute -> CommonMsg msg -> String -> EmitterOrReceiver -> Html msg
viewCircleTarget baseUri commonOp cls er =
    case nid2type er.nameid of
        NodeType.Circle ->
            viewNodeRef False ("tag tag-circle is-rounded " ++ cls) baseUri er

        NodeType.Role ->
            viewRole ("is-tiny is-wrapped " ++ cls) False False Nothing (Just <| toLink baseUri er.nameid []) (\_ _ _ -> commonOp.noMsg) (eor2ur er)


viewCircleSimple : String -> Html msg
viewCircleSimple name_or_nameid =
    span [ class "tag is-rounded is-wrapped" ] [ String.split "#" name_or_nameid |> LE.last |> withDefault "" |> text ]


viewTensionArrow : Bool -> String -> EmitterOrReceiver -> EmitterOrReceiver -> Html msg
viewTensionArrow t_blank cls emitter receiver =
    span [ class cls ]
        [ span [ class "is-small is-inverted is-static is-weak" ]
            [ viewNodeRef t_blank "" OverviewBaseUri emitter ]
        , span [ class "arrow-right" ] []
        , span [ class "is-small is-inverted is-static" ]
            [ viewNodeRef t_blank "" OverviewBaseUri receiver ]
        ]


viewPinnedTensions : Int -> SessionCommon -> NodeFocus -> List TaggedPin -> Html msg
viewPinnedTensions size session focus pins =
    let
        hasMore =
            List.length pins >= maxPinnedTensions

        visible =
            List.take (maxPinnedTensions - 1) pins

        cells =
            List.map (\( origin, pin ) -> div [ class "cell is-size-6" ] [ viewPin session focus origin pin ]) visible
                ++ (if hasMore then
                        [ div [ class "cell is-italic has-text-grey is-size-7", title T.morePinnedNotShown ] [ text "…" ] ]

                    else
                        []
                   )
    in
    div [ class "fixed-grid", classList [ ( "has-" ++ String.fromInt size ++ "-cols", True ) ] ]
        [ div [ class "grid" ] cells ]


viewPin : SessionCommon -> NodeFocus -> Maybe EmitterOrReceiver -> PinTension -> Html msg
viewPin session focus origin tension =
    div [ class "box p-4 is-h", style "width" "100%" ]
        [ div [ class "media mediaBox" ]
            [ mediaTensionIcon tension.type_
            , div [ class "media-content" ]
                [ div [ class "content mb-1" ]
                    [ a
                        [ class "has-text-weight-semibold discrete-link "
                        , href (Route.Tension_Dynamic_Dynamic { param1 = focus.rootnameid, param2 = tension.id } |> toHref)
                        ]
                        [ text tension.title ]
                    , case tension.labels of
                        Just labels ->
                            viewLabels (Just focus.nameid) labels

                        Nothing ->
                            text ""
                    ]
                , div [ class "is-smaller2 mt-2 is-flex is-align-items-center" ]
                    [ i [ class ("icon-alert-circle icon-sm marginTensionStatus has-text-" ++ statusColor tension.status), title (tensionStatus2str tension.status) ] []
                    , span [] [ viewTensionDateAndUser session "is-weak" tension.createdAt tension.createdBy ]
                    ]
                ]
            , case origin of
                Just c ->
                    viewNodeRef False "tag tag-circle is-rounded is-small ml-2 media-right" OverviewBaseUri c

                Nothing ->
                    A.icon "icon-pin is-weak"
            ]
        ]



--
-- Tension Utils
--


tensionStatus2str : TensionStatus.TensionStatus -> String
tensionStatus2str s =
    case s of
        TensionStatus.Open ->
            T.openTension

        TensionStatus.Closed ->
            T.closedTension


tensionType2str : TensionType.TensionType -> String
tensionType2str s =
    case s of
        TensionType.Operational ->
            T.operational

        TensionType.Governance ->
            T.governance

        TensionType.Help ->
            T.help

        TensionType.Alert ->
            T.alert

        TensionType.Announcement ->
            T.announcement


tensionType2descr : Dict String String -> TensionType.TensionType -> String
tensionType2descr lexicon s =
    case s of
        TensionType.Operational ->
            T.operationalHint

        TensionType.Governance ->
            T.governanceHint lexicon

        TensionType.Help ->
            T.helpHint

        TensionType.Alert ->
            T.alertHint

        TensionType.Announcement ->
            T.announcementHint


tensionType2notif : TensionType.TensionType -> String
tensionType2notif s =
    case s of
        TensionType.Operational ->
            T.operationalNotif

        TensionType.Governance ->
            T.governanceNotif

        TensionType.Help ->
            T.helpNotif

        TensionType.Alert ->
            T.alertNotif

        TensionType.Announcement ->
            T.announcementNotif


statusColor : TensionStatus.TensionStatus -> String
statusColor s =
    case s of
        TensionStatus.Open ->
            "success"

        TensionStatus.Closed ->
            "danger"


statusColorReverse : TensionStatus.TensionStatus -> String
statusColorReverse s =
    case s of
        TensionStatus.Open ->
            "danger"

        TensionStatus.Closed ->
            "success"


tensionTypeColor : String -> TensionType.TensionType -> String
tensionTypeColor elt tt =
    case tt of
        TensionType.Operational ->
            "has-" ++ elt ++ "-success"

        TensionType.Governance ->
            "has-" ++ elt ++ "-info"

        TensionType.Help ->
            "has-" ++ elt ++ "-warning"

        TensionType.Alert ->
            "has-" ++ elt ++ "-danger"

        TensionType.Announcement ->
            "has-" ++ elt ++ "-announce"


tensionTypeIcon : TensionType.TensionType -> String
tensionTypeIcon tt =
    case tt of
        TensionType.Operational ->
            "icon-circle1 icon-xs"

        TensionType.Governance ->
            "icon-circle1 icon-xs"

        TensionType.Help ->
            "icon-question"

        TensionType.Alert ->
            "icon-radio"

        TensionType.Announcement ->
            "icon-announce"


tensionIcon : TensionType.TensionType -> Html msg
tensionIcon type_ =
    span [ class <| String.join " " <| [ "is-inline-flex", tensionTypeColor "text" type_ ] ] [ A.icon (tensionTypeIcon type_) ]


{-| Tension type icon in a fixed media-left slot, centered on the title's first line.
-}
mediaTensionIcon : TensionType.TensionType -> Html msg
mediaTensionIcon type_ =
    div
        [ class "media-left mr-2 is-flex is-align-items-center is-justify-content-center"
        , style "width" "1rem"
        , style "height" "1.5em"
        , title (tensionType2str type_)
        ]
        [ tensionIcon type_ ]


tensionIcon2 : TensionType.TensionType -> Html msg
tensionIcon2 type_ =
    span [ class <| String.join " " <| [ "is-inline-flex", tensionTypeColor "text" type_ ] ] [ A.icon1 (tensionTypeIcon type_) (tensionType2str type_) ]


tensionIcon3 : TensionType.TensionType -> Html msg
tensionIcon3 type_ =
    span [ class "is-inline-flex" ] [ A.icon1_wrap (tensionTypeIcon type_ ++ " " ++ tensionTypeColor "text" type_) (tensionType2str type_) ]


viewTensionTypePicker : String -> TensionType.TensionType -> (TensionType.TensionType -> msg) -> Html msg
viewTensionTypePicker menuId selected toMsg =
    div [ class "control dropdown" ]
        [ div [ class "button is-small dropdown-trigger", attribute "aria-controls" menuId ]
            [ tensionIcon3 selected
            , A.icon "ml-2 icon-chevron-down1 icon-tiny"
            ]
        , div [ id menuId, class "dropdown-menu", attribute "role" "menu" ]
            [ div [ class "dropdown-content" ]
                (TensionType.list
                    |> List.map
                        (\t ->
                            div [ class "dropdown-item button-light", onClick (toMsg t) ]
                                [ tensionIcon3 t ]
                        )
                )
            ]
        ]



--
-- Users
--


viewUsernameLink : String -> Html msg
viewUsernameLink username =
    a [ href (toLink UsersBaseUri username []) ] [ text username ]


viewUser0 : SessionCommon -> AvatarUser a -> Html msg
viewUser0 session user =
    span [ class "mr-2" ]
        [ a [ href (toLink UsersBaseUri user.username []) ]
            [ getAvatar0 session user ]
        ]


viewUser2 : SessionCommon -> AvatarUser a -> Html msg
viewUser2 session user =
    span [ class "mr-2" ]
        [ a [ href (toLink UsersBaseUri user.username []) ]
            [ getAvatar2 session user ]
        ]


viewUserFull : SessionCommon -> Int -> Bool -> Bool -> UserView a -> Html msg
viewUserFull session size isLinked_ isBoxed user =
    let
        isLinked =
            if String.contains "@" user.username then
                False

            else
                isLinked_

        ( pad, avatar ) =
            case size of
                0 ->
                    ( "p-1", getAvatar0 )

                1 ->
                    ( "p-2", getAvatar1 )

                2 ->
                    ( "", getAvatar2 )

                3 ->
                    ( "", getAvatar3 )

                _ ->
                    ( "p-1", getAvatar1 )

        ( ob, lk ) =
            if isLinked then
                ( a, [ href (toLink UsersBaseUri user.username []) ] )

            else
                ( span, [] )
    in
    ob
        (ternary isBoxed
            ([ class ("box field " ++ pad), attribute "style" "display:inline;" ] ++ lk)
            ([] ++ lk)
        )
        [ span [ class "mr-2", attribute "style" (ternary isBoxed "position:relative;top:6px;" "") ]
            [ avatar session user ]
        , span [ attribute "style" (ternary isBoxed "" "position:relative;top:-4px;") ] <|
            case user.name of
                Just name ->
                    [ span [ class "is-name" ] [ text name ]
                    , span [ class "is-username ml-2" ] [ text user.username ]
                    ]

                Nothing ->
                    [ span [ class "is-username" ] [ text user.username ] ]
        ]


viewOrga0 : Bool -> String -> Maybe String -> String -> Html msg
viewOrga0 isLinked url avatar nameid =
    let
        rid =
            nid2rootid nameid
    in
    if isLinked then
        a
            [ class "image circleBase circle1 is-orga"
            , href (toLink OverviewBaseUri rid [])
            ]
            [ getAvatarOrga "" url avatar (viewOrgaInitials rid) ]

    else
        span
            [ class "image circleBase circle1 is-orga" ]
            [ getAvatarOrga "" url avatar (viewOrgaInitials rid) ]


viewOrga : Bool -> String -> Maybe String -> String -> Html msg
viewOrga isLinked url avatar nameid =
    let
        rid =
            nid2rootid nameid
    in
    if isLinked then
        a
            [ class "image circleBase circle2 is-orga"
            , href (toLink OverviewBaseUri rid [])
            ]
            [ getAvatarOrga "" url avatar (viewOrgaInitials rid) ]

    else
        span
            [ class "image circleBase circle2 is-orga" ]
            [ getAvatarOrga "" url avatar (viewOrgaInitials rid) ]


viewRoleExt : CommonMsg msg -> String -> Maybe String -> RoleExtCommon a -> Html msg
viewRoleExt commonOp cls link_m r =
    viewRole cls False False Nothing link_m (\_ _ _ -> commonOp.noMsg) { nameid = "", name = r.name, color = r.color, role_type = r.role_type }


viewRole : String -> Bool -> Bool -> Maybe ( SessionCommon, String ) -> Maybe String -> (String -> String -> Maybe ( Int, Int ) -> msg) -> UserRoleCommon a -> Html msg
viewRole cls_ hasTooltip isSelf now_m link_m msg r =
    -- link and msg are mutually exclusive
    let
        cls =
            String.split " " cls_

        since =
            case now_m of
                Just ( session, uri ) ->
                    T.sinceThe ++ " " ++ formatDate session.lang session.now uri

                Nothing ->
                    ""

        color =
            case r.color of
                Just c ->
                    [ colorAttr c ]

                Nothing ->
                    [ colorAttr (RoleType.toString r.role_type |> String.toLower) ]

        a_or_span =
            case link_m of
                Just _ ->
                    a

                Nothing ->
                    span

        link =
            withDefault "#" link_m
    in
    a_or_span
        ([ class "button buttonRole is-small"
         , classList (List.map (\x -> ( x, True )) cls)
         , if hasTooltip then
            title
                (ternary isSelf T.youPlay T.theyPlay
                    |> Format.namedValue "role" (upH r.name)
                    |> Format.namedValue "circle" (getParentFragmentFromRole r)
                    |> Format.namedValue "since" since
                )

           else
            attribute "data-void" ""
         , onClickPos (msg "actionPanelHelper" r.nameid)
         , href link
         ]
            ++ color
        )
        [ A.icon1 (role2icon r) (upH r.name) ]


viewProfileC : SessionCommon -> UserCommon a -> Html msg
viewProfileC session user =
    div [ attribute "style" "max-width:333px;" ]
        [ div [ class "content" ] [ getAvatar3 session user ]
        , div [ class "content" ]
            [ case user.name of
                Just name ->
                    div [ class "is-strong is-size-4" ] [ text name ]

                Nothing ->
                    text ""
            , div [ class "is-discrete is-size-6" ] [ text ("@" ++ user.username) ]
            ]
        , case user.bio of
            Nothing ->
                text ""

            Just "" ->
                text ""

            Just bio ->
                div [ class "content" ] [ text bio ]
        , case user.location of
            Nothing ->
                text ""

            Just "" ->
                text ""

            Just location ->
                div [ class "content" ] [ A.icon1 "icon-map-pin" location ]
        ]



--
-- Date and authors
--


viewOpenedDate : SessionCommon -> String -> Html msg
viewOpenedDate session date =
    span [] <|
        List.intersperse (text " ") <|
            [ text T.authored
            , text (formatDate session.lang session.now date)
            ]


viewUpdated : SessionCommon -> String -> Html msg
viewUpdated session date =
    span [ class "is-discrete" ] <|
        List.intersperse (text " ") <|
            [ text " ·"
            , text T.edited
            , text (formatDate session.lang session.now date)
            ]


viewCommentedDate : SessionCommon -> String -> Html msg
viewCommentedDate session date =
    span [ class "is-discrete" ] <|
        List.intersperse (text " ") <|
            [ text T.commented
            , text (formatDate session.lang session.now date)
            ]


viewTensionDateAndUser : SessionCommon -> String -> String -> Username -> Html msg
viewTensionDateAndUser session cls createdAt createdBy =
    span [ class cls ] <|
        List.intersperse (text " ") <|
            [ viewOpenedDate session createdAt
            , text T.by
            , viewUsernameLink createdBy.username
            ]


viewTensionDateAndUserC : SessionCommon -> String -> { a | username : String } -> Html msg
viewTensionDateAndUserC session createdAt createdBy =
    span [] <|
        List.intersperse (text " ") <|
            [ viewUsernameLink createdBy.username
            , viewCommentedDate session createdAt
            ]


byAt : SessionCommon -> Username -> String -> Html msg
byAt session createdBy createdAt =
    span [] <|
        List.intersperse (text " ") <|
            [ text T.by
            , viewUsernameLink createdBy.username
            , text (formatDate session.lang session.now createdAt)
            ]


counter : Int -> Html msg
counter c =
    span
        [ class "tag is-normal is-rounded has-background-counter ml-2"
        , attribute "style" "height: 1.25rem;"
        ]
        [ text (String.fromInt c) ]



--
-- Node
--


viewNodeDescr : Node -> Html msg
viewNodeDescr node =
    div [ class "tags mb-3" ] <|
        [ span [ class "tag tagHint" ] [ A.icon1 (nodeType2icon node.type_) (SE.humanize (nodeType2str node.type_)) ]
        , span [ class "tag tagHint" ] [ A.icon1 (auth2icon node.type_) (auth2val node) ]
        ]
            ++ (case node.type_ of
                    NodeType.Circle ->
                        [ span [ class "tag tagHint" ] [ A.icon1 (visibility2icon node.visibility) (NodeVisibility.toString node.visibility) ] ]

                    NodeType.Role ->
                        []
               )


viewNodeRef : Bool -> String -> FractalBaseRoute -> EmitterOrReceiver -> Html msg
viewNodeRef t_blank cls baseUri n =
    let
        ref =
            if n.role_type == Just RoleType.Member then
                "#"

            else
                toLink baseUri n.nameid []

        more =
            if t_blank then
                [ target "_blank" ]

            else
                []
    in
    a ([ href ref, class ("is-wrapped " ++ cls) ] ++ more) [ text n.name ]


viewNodeRefShort : FractalBaseRoute -> String -> Html msg
viewNodeRefShort baseUri nid =
    let
        ref =
            toLink baseUri nid []

        name =
            nid |> String.split "#" |> LE.last |> withDefault nid
    in
    a [ href ref ] [ text name ]


mediaOrga : String -> CommonMsg msg -> Maybe (UserCommon a) -> NodeExt -> Html msg
mediaOrga url commonOp user_m root =
    div [ class "box pb-3" ]
        [ div [ class "media mediaBox" ]
            [ div [ class "media-left" ] [ viewOrga True url root.avatar root.nameid ]
            , div [ class "media-content" ]
                ([ div [ class "columns" ]
                    [ div [ class "column is-8" ]
                        [ a [ class "is-strong", href (toLink OverviewBaseUri root.nameid []) ] [ text root.name ]
                        , case root.about of
                            Just ab ->
                                renderMarkdown "" "pt-1" ab

                            Nothing ->
                                text ""
                        ]
                    , span [ class "column is-4" ]
                        [ div [ class "field is-grouped is-grouped-multiline is-pulled-right" ]
                            [ div [ class "control" ]
                                [ div [ class "tags has-addons" ]
                                    [ span [ class "tag" ] [ A.icon1 "icon-users" (String.fromInt root.n_members) ]
                                    , span [ class "tag" ] [ A.icon1 "icon-eye" (String.fromInt root.n_watchers) ]
                                    ]
                                ]
                            ]
                        ]
                    ]
                 , div [ id "icons", class "level is-mobile" ]
                    [ div [ class "level-left" ]
                        [ showIf (root.visibility == NodeVisibility.Private) <|
                            span [ class "level-item" ] [ A.icon "icon-lock" ]
                        ]
                    ]
                 ]
                    ++ (case user_m of
                            Just user ->
                                let
                                    roles =
                                        getOrgaRoles [ root.nameid ] user.roles |> List.filter (\r -> r.role_type /= RoleType.Member)
                                in
                                [ showIf (List.length roles > 0) (hr [ class "mb-3" ] [])
                                , div [ class "buttons" ] <|
                                    (roles
                                        |> List.map
                                            (\r ->
                                                if r.role_type == RoleType.Guest then
                                                    viewRole "" True False Nothing (Just <| toLink MembersBaseUri r.nameid []) (\_ _ _ -> commonOp.noMsg) r

                                                else
                                                    viewRole "" True False Nothing (Just <| toLink OverviewBaseUri r.nameid []) (\_ _ _ -> commonOp.noMsg) r
                                            )
                                    )
                                ]

                            Nothing ->
                                []
                       )
                )
            ]
        ]


role2icon : { r | role_type : RoleType.RoleType } -> String
role2icon r =
    case r.role_type of
        RoleType.Coordinator ->
            "icon-king"

        RoleType.Owner ->
            "icon-queen"

        _ ->
            "ml--1"


nodeType2str : NodeType.NodeType -> String
nodeType2str x =
    case x of
        NodeType.Circle ->
            T.circle

        NodeType.Role ->
            T.role



-- Localized node label, root node being an organisation.


node2str : Node -> String
node2str node =
    if nid2rootid node.nameid == node.nameid then
        T.organisation

    else
        nodeType2str node.type_


projectStatus2str : ProjectStatus.ProjectStatus -> String
projectStatus2str s =
    case s of
        ProjectStatus.Open ->
            T.openProject

        ProjectStatus.Closed ->
            T.closedProject


lang2str : Lang.Lang -> String
lang2str x =
    case x of
        Lang.En ->
            "English"

        Lang.Fr ->
            "Français"

        Lang.It ->
            "Italiano"

        Lang.Es ->
            "Español"



--
-- Avatar
--


type alias AvatarUser a =
    { a | username : String, avatar : Maybe String }


{-| User avatar image (`{url}/file/<id>`) or the generated identicon. `data-user-card` feeds the hover card.
-}
getAvatar : Bool -> String -> String -> SessionCommon -> AvatarUser a -> Html msg
getAvatar hasCard cls size session user =
    span (class ("image circleBaseInline " ++ cls) :: ternary hasCard [ attribute "data-user-card" user.username ] [])
        (case user.avatar of
            Just fid ->
                -- An empty svg sized like the identicon keeps the same flow/baseline (and the same CSS rules)
                [ Svg.svg [ SA.width size, SA.height size ] []

                -- loading must come before src (Firefox)
                , img [ attribute "loading" "lazy", src (session.file_server_url ++ "/file/" ++ fid), alt "" ] []
                ]

            Nothing ->
                [ Identicon.identicon size user.username ]
        )


getAvatar0 : SessionCommon -> AvatarUser a -> Html msg
getAvatar0 =
    getAvatar True "circle00" "14px"


getAvatar1 : SessionCommon -> AvatarUser a -> Html msg
getAvatar1 =
    getAvatar True "circle0" "18px"


getAvatar2 : SessionCommon -> AvatarUser a -> Html msg
getAvatar2 =
    getAvatar True "circle1" "22px"


{-| Large profile picture (profile and settings pages): no hover card on itself.
-}
getAvatar3 : SessionCommon -> AvatarUser a -> Html msg
getAvatar3 =
    getAvatar False "circle3" "108px"


{-| Org avatar image (`{url}/file/<id>`), or the fallback. Without `cls`, it fills its `.image.circleBase` wrapper.
-}
getAvatarOrga : String -> String -> Maybe String -> Html msg -> Html msg
getAvatarOrga cls url avatar fallback =
    case avatar of
        Just fid ->
            -- loading must come before src (Firefox)
            img [ class cls, attribute "loading" "lazy", src (url ++ "/file/" ++ fid), alt "" ] []

        Nothing ->
            fallback


{-| Avatar settings row: preview, file input (handled by `assets/js/avatars.js`), Remove, errors.
-}
viewAvatarEdit : Html msg -> Maybe String -> (String -> msg) -> GqlData () -> Html msg
viewAvatarEdit preview avatar onRemove result =
    let
        isLoading =
            Loading.isLoading result
    in
    div [ class "field" ]
        [ label [ class "label" ] [ text "Avatar" ]
        , div [ class "buttons" ]
            [ span [ class "mr-3" ] [ preview ]
            , label [ class "button is-small", classList [ ( "is-loading", isLoading ), ( "is-disabled", isLoading ) ] ]
                [ input [ type_ "file", accept "image/*", class "is-hidden", attribute "data-avatar-input" "", disabled isLoading ] []
                , A.icon1 "icon-image" T.changeAvatar
                ]
            , case avatar of
                Just fid ->
                    button [ class "button is-small", disabled isLoading, onClick (onRemove fid) ] [ text T.remove ]

                Nothing ->
                    text ""
            ]
        , case result of
            Failure err ->
                viewGqlErrors err

            _ ->
                text ""
        ]


viewOrgaInitials : String -> Html msg
viewOrgaInitials name =
    let
        initial =
            name
                |> String.slice 0 1
                |> String.toUpper
    in
    span []
        [ text initial
        , name
            |> String.slice 1 3
            |> String.toLower
            |> text
        ]



--
-- Action
--


visibility2icon : NodeVisibility.NodeVisibility -> String
visibility2icon visibility =
    case visibility of
        NodeVisibility.Public ->
            "icon-globe"

        NodeVisibility.Private ->
            "icon-lock"

        NodeVisibility.Secret ->
            "icon-key"


visibility2descr : NodeVisibility.NodeVisibility -> String
visibility2descr visibility =
    case visibility of
        NodeVisibility.Public ->
            T.visibilityPublic

        NodeVisibility.Private ->
            T.visibilityPrivate

        NodeVisibility.Secret ->
            T.visibilitySeccret


visibility2extra : NodeVisibility.NodeVisibility -> String
visibility2extra visibility =
    case visibility of
        NodeVisibility.Public ->
            T.visibilityPublicExtra

        NodeVisibility.Private ->
            T.visibilityPrivateExtra

        NodeVisibility.Secret ->
            T.notImplemented


auth2str : NodeType.NodeType -> String
auth2str nodeType =
    case nodeType of
        NodeType.Circle ->
            T.governance

        NodeType.Role ->
            T.authority


auth2val : Node -> String
auth2val node =
    case node.type_ of
        NodeType.Circle ->
            NodeMode.toString node.mode

        NodeType.Role ->
            Maybe.map RoleType.toString node.role_type |> withDefault T.unknown


auth2icon : NodeType.NodeType -> String
auth2icon nodeType =
    case nodeType of
        NodeType.Circle ->
            "icon-shield"

        NodeType.Role ->
            "icon-key"


nodeType2icon : NodeType.NodeType -> String
nodeType2icon nodeType =
    case nodeType of
        NodeType.Circle ->
            "icon-git-branch"

        NodeType.Role ->
            "icon-leaf"


{-| Node type icon with a visibility badge (non-public nodes only)
-}
viewNodeIcon : String -> NodeType.NodeType -> NodeVisibility.NodeVisibility -> Html msg
viewNodeIcon cls nodeType visibility =
    span [ class ("node-icon " ++ cls) ]
        [ A.icon (nodeType2icon nodeType ++ " icon-sm")
        , showIf (visibility /= NodeVisibility.Public) <| span [ class "node-icon-badge", title (NodeVisibility.toString visibility) ] [ A.icon (visibility2icon visibility) ]
        ]



--
-- Utils
--


helperButton : String -> String -> Html msg
helperButton cls content =
    span [ class ("is-helper dropdown " ++ cls) ]
        [ div [ class "dropdown-trigger" ] [ A.icon "icon-help-circle is-sm button-light" ]
        , div [ class "dropdown-menu", attribute "style" "menu" ]
            [ div [ class "dropdown-content" ]
                [ div [ class "dropdown-item" ]
                    [ renderMarkdown "" "" content ]
                ]
            ]
        ]


viewGoRoot : String -> msg -> Html msg
viewGoRoot cls cmd =
    span [ class ("help-label button-light is-goroot " ++ cls), onClick cmd ]
        [ A.icon "icon-arrow-up-thick", text T.goRoot ]


viewGoBack : msg -> Html msg
viewGoBack cmd =
    div [ class "level mb-2" ]
        [ div
            [ class "is-strong arrow-left is-w is-h p-1 level-left"
            , title T.goBack
            , onClick cmd
            ]
            []
        ]


viewUrlForm : Maybe String -> (String -> msg) -> Bool -> Html msg
viewUrlForm nameid_m onChangePost hasBorderDanger =
    div [ class "urlForm" ]
        [ div [ class "field is-horizontal" ]
            [ div [ class "field-body control has-icons-right" ]
                [ div [] [ text "URL" ]
                , input
                    [ class "input px-0"
                    , disabled True
                    , value "  fractale.co/o/"
                    , attribute "style" "width: 8em"
                    ]
                    []
                , input
                    [ class "input pl-1"
                    , classList [ ( "has-border-danger", hasBorderDanger ) ]
                    , type_ "text"
                    , value (withDefault "" nameid_m)
                    , onInput <| onChangePost
                    ]
                    []
                , showIf (not hasBorderDanger) <|
                    span [ class "icon is-small is-right", attribute "style" "height:1.75em; width:2em;" ] [ A.icon "icon-check has-text-success" ]
                ]
            ]
        ]
