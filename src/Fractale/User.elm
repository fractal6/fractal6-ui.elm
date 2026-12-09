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


module Fractale.User exposing
    ( UserState(..)
    , activeMembershipRoleTypes
    , eor2ur
    , freshSessionOnOrgaSwitch
    , getCircleRoles
    , getCoordoRoles
    , getOrgaRoles
    , getRoles
    , getRootids
    , hasRole
    , isMember
    , isMembershipNode
    , isOwner
    , isPending
    , maybeUctx
    , membershipRoleTypes
    , orgaToUsers
    , orgaToUsersData
    , playsRole
    , uctxFromUser
    , ur2eor
    )

import Dict
import Fractale.Nameid exposing (nearestCircleid, nid2rootid)
import List.Extra as LE
import Maybe exposing (withDefault)
import ModelSchema exposing (..)
import Schema.Enum.RoleType as RoleType
import Utils.List exposing (toMapOfList)


type UserState
    = LoggedOut
    | LoggedIn UserCtx


uctxFromUser : UserState -> UserCtx
uctxFromUser user =
    case user of
        LoggedIn uctx ->
            uctx

        LoggedOut ->
            initUserctx


maybeUctx : UserState -> Maybe UserCtx
maybeUctx user =
    case user of
        LoggedIn uctx ->
            Just uctx

        LoggedOut ->
            Nothing


freshSessionOnOrgaSwitch : { a | orgChange : Bool, isInit : Bool } -> { b | lexicon : Dict.Dict String String } -> { b | lexicon : Dict.Dict String String }
freshSessionOnOrgaSwitch fs common =
    -- On a real org switch (we knew the previous org and it differs), drop the
    -- lexicon so the page snapshots empty and views fall back to defaults until
    -- GotOrgaInfo lands the new org's lexicon.
    if fs.orgChange && not fs.isInit then
        { common | lexicon = Dict.empty }

    else
        common


{-| @obsolete
-}
orgaToUsersData : NodesDict -> UsersDict
orgaToUsersData nd =
    nd
        |> Dict.toList
        |> List.filterMap (\( k, n ) -> Maybe.map (\fs -> ( nearestCircleid k, fs )) n.first_link)
        |> toMapOfList


{-| @obsolete
-}
orgaToUsers : NodesDict -> List User
orgaToUsers nd =
    nd
        |> Dict.toList
        |> List.filterMap (\( k, n ) -> n.first_link)
        |> LE.uniqueBy .username



--
-- Roles
--


eor2ur er =
    --eor2ur : NodeCommon a -> UserRole
    { name = er.name
    , nameid = er.nameid
    , role_type = withDefault RoleType.Member er.role_type
    , color = er.color
    }


ur2eor : UserRoleCommon a -> EmitterOrReceiver
ur2eor ur =
    { name = ur.name
    , nameid = ur.nameid
    , role_type = Just ur.role_type
    , color = ur.color
    }


getRootids : List UserRole -> List String
getRootids roles =
    -- Return all rootnameid a user belongs to
    roles
        |> List.filter (\r -> r.role_type /= RoleType.Retired)
        |> List.filter (\r -> r.role_type /= RoleType.Pending)
        |> List.map (\r -> nid2rootid r.nameid)
        |> LE.unique


getOrgaRoles : List String -> List UserRole -> List UserRole
getOrgaRoles nameids roles =
    -- Return all roles of an user inside organisations given the nameids in those organisations
    let
        rootnameids =
            List.map (\nid -> nid2rootid nid) nameids
    in
    roles
        |> List.filter (\r -> r.role_type /= RoleType.Retired)
        |> List.filter (\r -> r.role_type /= RoleType.Pending)
        |> List.filter (\r -> List.member (nid2rootid r.nameid) rootnameids)


getRoles : UserCommon a -> List UserRole
getRoles user =
    user.roles
        |> List.filter (\r -> r.role_type /= RoleType.Retired)
        |> List.filter (\r -> r.role_type /= RoleType.Pending)


getCircleRoles : List String -> List UserRole -> List UserRole
getCircleRoles nameids roles =
    -- Return all roles of an user inside circles given the nameids of thoses circles (or the nearest circles if a role is given).
    let
        circleids =
            List.map (\nid -> nearestCircleid nid) nameids
    in
    List.filter (\r -> List.member (nearestCircleid r.nameid) circleids) roles


getCoordoRoles : List UserRole -> List UserRole
getCoordoRoles roles =
    List.filter (\r -> r.role_type == RoleType.Coordinator) roles


isOwner : UserCtx -> String -> Bool
isOwner uctx nameid =
    uctx.roles
        |> List.filter (\r -> nid2rootid r.nameid == nid2rootid nameid)
        |> List.any (\r -> r.role_type == RoleType.Owner)


isMembershipNode : { a | role_type : Maybe RoleType.RoleType } -> Bool
isMembershipNode n =
    -- related to Fractale.Nameid.isBaseMember
    List.member n.role_type (List.map Just membershipRoleTypes)


membershipRoleTypes : List RoleType.RoleType
membershipRoleTypes =
    [ RoleType.Owner
    , RoleType.Member
    , RoleType.Guest
    , RoleType.Pending
    , RoleType.Retired
    ]


activeMembershipRoleTypes : List RoleType.RoleType
activeMembershipRoleTypes =
    [ RoleType.Owner
    , RoleType.Member
    , RoleType.Guest
    ]


isPending : UserCtx -> String -> Bool
isPending uctx nameid =
    uctx.roles
        |> List.filter (\r -> nid2rootid r.nameid == nid2rootid nameid)
        |> List.any (\r -> r.role_type == RoleType.Pending)


isMember : UserCtx -> String -> Bool
isMember uctx nameid =
    (List.length <|
        getOrgaRoles [ nameid ] uctx.roles
    )
        > 0


hasRole : UserCtx -> String -> Bool
hasRole uctx nameid =
    uctx.roles
        |> List.filter (\r -> r.role_type /= RoleType.Guest)
        |> List.map (\r -> nearestCircleid r.nameid)
        |> List.member nameid


playsRole : UserCtx -> String -> Bool
playsRole uctx nameid =
    uctx.roles
        |> List.map .nameid
        |> List.member nameid
