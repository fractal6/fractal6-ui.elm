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


module Fractale.Routing exposing
    ( Flags_
    , FocusState
    , FractalBaseRoute(..)
    , NodeFocus
    , basePathChanged
    , focusFromNameid
    , focusFromPath
    , focusState
    , id3Changed
    , isOrgUrl
    , isProjectBaseUri
    , isTensionBaseUri
    , isTensionUrl
    , nameidFromFlags
    , shortId
    , toLink
    , url2id3
    , urlToFractalRoute
    )

import Array
import Fractale.Nameid exposing (nid2rootid)
import Generated.Route as Route exposing (Route(..), fromUrl, toHref)
import List.Extra as LE
import Maybe exposing (withDefault)
import ModelSchema exposing (LocalGraph)
import Schema.Enum.NodeType as NodeType
import Url exposing (Url)
import Utils.Bool exposing (ternary)



--
-- Routing types
--


type alias Flags_ =
    { param1 : String, param2 : Maybe String, param3 : Maybe String }


type FractalBaseRoute
    = OverviewBaseUri
    | TensionsBaseUri
    | ProjectsBaseUri
    | MembersBaseUri
    | SettingsBaseUri
    | UsersBaseUri
    | TensionBaseUri
    | MandateBaseUri
    | ContractsBaseUri
    | ProjectBaseUri


isTensionBaseUri : FractalBaseRoute -> Bool
isTensionBaseUri r =
    List.member r [ TensionBaseUri, MandateBaseUri, ContractsBaseUri ]


isProjectBaseUri : FractalBaseRoute -> Bool
isProjectBaseUri r =
    List.member r [ ProjectBaseUri ]


isTensionUrl : Url -> Bool
isTensionUrl url =
    urlToFractalRoute url
        |> Maybe.map isTensionBaseUri
        |> withDefault False


isOrgUrl : Url -> Bool
isOrgUrl url =
    urlToFractalRoute url
        |> Maybe.map
            (\u ->
                List.member u [ OverviewBaseUri, TensionsBaseUri, ProjectsBaseUri, MembersBaseUri, SettingsBaseUri ]
                    || isTensionBaseUri u
                    || isProjectBaseUri u
            )
        |> withDefault False



--
-- Focus
--


type alias NodeFocus =
    { rootnameid : String
    , nameid : String
    , type_ : NodeType.NodeType -- @obsololete: known from nameid
    }


type alias FocusState =
    { isInit : Bool
    , orgChange : Bool
    , focusChange : Bool
    , paramsChange : Bool
    , menuChange : Bool
    , refresh : Bool
    }


toLink : FractalBaseRoute -> String -> List String -> String
toLink route param params =
    case route of
        -- User  url
        UsersBaseUri ->
            -- Reserved name (URI) are protected in the backend.
            --"/user/" ++ param
            "/" ++ param

        -- Org Url
        OverviewBaseUri ->
            [ "/o" ] ++ String.split "#" param |> String.join "/"

        TensionsBaseUri ->
            [ "/t" ] ++ String.split "#" param |> String.join "/"

        ProjectsBaseUri ->
            [ "/p" ] ++ String.split "#" param |> String.join "/"

        MembersBaseUri ->
            [ "/m" ] ++ String.split "#" param |> String.join "/"

        SettingsBaseUri ->
            [ "/s" ] ++ String.split "#" param |> String.join "/"

        TensionBaseUri ->
            toHref (Route.Tension_Dynamic_Dynamic { param1 = nid2rootid param, param2 = LE.getAt 0 params |> withDefault "" })

        MandateBaseUri ->
            toHref (Route.Tension_Dynamic_Dynamic_Action { param1 = nid2rootid param, param2 = LE.getAt 0 params |> withDefault "" })

        ContractsBaseUri ->
            toHref (Route.Tension_Dynamic_Dynamic_Contract { param1 = nid2rootid param, param2 = LE.getAt 0 params |> withDefault "" })

        ProjectBaseUri ->
            toHref (Route.Project_Dynamic_Dynamic { param1 = nid2rootid param, param2 = LE.getAt 0 params |> withDefault "" |> shortId })


{-| Just use to check if you are in organisation tab...
-}
urlToFractalRoute : Url -> Maybe FractalBaseRoute
urlToFractalRoute url =
    fromUrl url
        |> Maybe.map
            (\u ->
                case u of
                    O_Dynamic _ ->
                        Just OverviewBaseUri

                    O_Dynamic_Dynamic _ ->
                        Just OverviewBaseUri

                    O_Dynamic_Dynamic_Dynamic _ ->
                        Just OverviewBaseUri

                    T_Dynamic a ->
                        Just TensionsBaseUri

                    T_Dynamic_Dynamic a ->
                        Just TensionsBaseUri

                    T_Dynamic_Dynamic_Dynamic a ->
                        Just TensionsBaseUri

                    P_Dynamic a ->
                        Just ProjectsBaseUri

                    P_Dynamic_Dynamic a ->
                        Just ProjectsBaseUri

                    P_Dynamic_Dynamic_Dynamic a ->
                        Just ProjectsBaseUri

                    M_Dynamic _ ->
                        Just MembersBaseUri

                    M_Dynamic_Dynamic _ ->
                        Just MembersBaseUri

                    M_Dynamic_Dynamic_Dynamic _ ->
                        Just MembersBaseUri

                    S_Dynamic _ ->
                        Just SettingsBaseUri

                    S_Dynamic_Dynamic _ ->
                        Just SettingsBaseUri

                    S_Dynamic_Dynamic_Dynamic _ ->
                        Just SettingsBaseUri

                    Tension_Dynamic_Dynamic _ ->
                        Just TensionBaseUri

                    Tension_Dynamic_Dynamic_Action _ ->
                        Just MandateBaseUri

                    Tension_Dynamic_Dynamic_Contract _ ->
                        Just ContractsBaseUri

                    Tension_Dynamic_Dynamic_Contract_Dynamic _ ->
                        Just ContractsBaseUri

                    Project_Dynamic_Dynamic _ ->
                        Just ProjectBaseUri

                    Dynamic _ ->
                        Just UsersBaseUri

                    Dynamic_Settings _ ->
                        Just UsersBaseUri

                    _ ->
                        Nothing
            )
        |> withDefault Nothing


focusState : FractalBaseRoute -> Maybe Url -> Url -> Maybe NodeFocus -> NodeFocus -> FocusState
focusState baseUri referer url maybeFocus newFocus =
    let
        oldFocus =
            maybeFocus |> withDefault newFocus

        isInit =
            maybeFocus == Nothing

        orgChange =
            newFocus.rootnameid /= oldFocus.rootnameid || isInit

        focusChange =
            newFocus.nameid /= oldFocus.nameid || isInit

        paramsChange =
            (referer |> Maybe.map (\r -> r.query /= url.query) |> withDefault False) || orgChange

        menuChange =
            basePathChanged baseUri referer || orgChange
    in
    { isInit = isInit
    , orgChange = orgChange
    , focusChange = focusChange
    , paramsChange = paramsChange
    , menuChange = menuChange
    , refresh = focusChange || menuChange
    }


basePathChanged : FractalBaseRoute -> Maybe Url -> Bool
basePathChanged loc url =
    let
        baseRef =
            toLink loc "" [] |> String.dropLeft 1 |> String.split "/" |> List.head |> withDefault ""

        base =
            url |> Maybe.map (\u -> u.path) |> withDefault "/" |> String.dropLeft 1 |> String.split "/" |> List.head |> withDefault ""
    in
    base /= baseRef


id3Changed : String -> Url -> Bool
id3Changed id_ to =
    let
        tid1 =
            id_

        tid2 =
            url2id3 to
    in
    tid1 /= tid2


url2id3 : Url -> String
url2id3 url =
    url.path |> String.split "/" |> LE.getAt 3 |> withDefault url.path


shortId : String -> String
shortId id_ =
    String.dropLeft 2 id_


nameidFromFlags : Flags_ -> String
nameidFromFlags flags =
    let
        rootnameid =
            flags.param1

        focusFragment =
            String.join "#"
                [ flags.param2 |> withDefault ""
                , flags.param3 |> withDefault ""
                ]
    in
    String.join "#" [ rootnameid, focusFragment ]
        |> Url.percentDecode
        |> withDefault ""


focusFromPath : LocalGraph -> NodeFocus
focusFromPath path =
    { rootnameid = nid2rootid path.focus.nameid
    , nameid = path.focus.nameid
    , type_ = path.focus.type_
    }


focusFromNameid : String -> NodeFocus
focusFromNameid nameid_ =
    let
        path =
            String.split "#" nameid_ |> Array.fromList

        -- get key nav path node
        rootid =
            Array.get 0 path |> withDefault ""

        lastNode =
            Array.get 1 path |> withDefault ""

        role =
            Array.get 2 path |> withDefault ""

        nodeType =
            ternary (role == "") NodeType.Circle NodeType.Role

        isRoot =
            lastNode == "" && role == ""

        -- build the node name ID
        nameid =
            if isRoot then
                rootid

            else if nodeType == NodeType.Circle then
                String.join "#" [ rootid, lastNode ]

            else
                String.join "#" [ rootid, lastNode, role ]
    in
    NodeFocus rootid nameid nodeType
