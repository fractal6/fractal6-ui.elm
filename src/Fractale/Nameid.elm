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


module Fractale.Nameid exposing
    ( contractIdCodec
    , isBaseMember
    , isCircle
    , isRole
    , memberIdCodec
    , memberIdDecodec
    , nameidEncoder
    , nearestCircleid
    , nid2eid
    , nid2eor
    , nid2rootid
    , nid2type
    , nodeIdCodec
    , userFromBaseMember
    , voteIdCodec
    )

import Array
import List.Extra as LE
import Maybe exposing (withDefault)
import ModelSchema exposing (EmitterOrReceiver)
import Schema.Enum.NodeType as NodeType
import Utils.String exposing (cleanDup)


nid2type : String -> NodeType.NodeType
nid2type nameid =
    let
        path =
            String.split "#" nameid
    in
    if List.length path == 3 then
        NodeType.Role

    else
        NodeType.Circle


isRole : String -> Bool
isRole nid =
    nid2type nid == NodeType.Role


isCircle : String -> Bool
isCircle nid =
    nid2type nid == NodeType.Circle


isBaseMember : String -> Bool
isBaseMember nameid =
    case String.split "#" nameid of
        [ a, b, c ] ->
            if String.left 1 c == "@" then
                True

            else
                False

        _ ->
            False


userFromBaseMember : String -> Maybe String
userFromBaseMember nameid =
    case String.split "#" nameid of
        [ a, b, c ] ->
            String.dropLeft 1 c |> Just

        _ ->
            Nothing


nid2eor : String -> EmitterOrReceiver
nid2eor nid =
    let
        name =
            nid
                |> String.split "#"
                |> (\l ->
                        if List.length l == 1 then
                            Just [ nid ]

                        else
                            List.tail l
                   )
                |> withDefault [ nid ]
                |> String.join "/"
    in
    { nameid = nid
    , name = name
    , role_type = Nothing
    , color = Nothing
    }


memberIdCodec : String -> String -> String
memberIdCodec rootnameid username =
    -- Returns the namid of a new Role given an username and a rootnameid
    String.join "#" [ rootnameid, "", "@" ++ username ]


memberIdDecodec : String -> String
memberIdDecodec nameid =
    -- Returns the username of member given the Member node nameid
    String.split "@" nameid |> LE.last |> withDefault ""


nodeIdCodec : String -> String -> NodeType.NodeType -> String
nodeIdCodec parentid targetid type_ =
    -- Returns the nameid of a new Circle/Role given the parentid and the nameid fragment.
    let
        rootnameid =
            nid2rootid parentid
    in
    case type_ of
        NodeType.Circle ->
            if targetid == "" then
                -- root node has empty nameid in its blob source !
                rootnameid

            else
                String.join "#" [ rootnameid, targetid ]

        NodeType.Role ->
            if isBaseMember targetid then
                targetid

            else if rootnameid == parentid then
                String.join "#" [ rootnameid, "", targetid ]

            else
                String.join "#" [ parentid, targetid ]


nid2eid : String -> String
nid2eid nameid =
    -- Inverse of nodeIdCodec: returns the nameid fragment of a Circle/Role.
    -- Note: the root has an empty fragment in its blob source, this returns its rootnameid.
    String.split "#" nameid |> LE.last |> withDefault ""


nameidEncoder : String -> String
nameidEncoder nameid =
    nameid
        |> String.trim
        |> String.toLower
        |> String.trim
        |> String.map
            (\c ->
                if List.member c [ ' ', '/', '=', '?', '#', '&', '?', '|', '%', '$', '\\' ] then
                    '-'

                else if List.member c [ '@', '(', ')', '<', '>', '[', ']', '{', '}', '"', '`', '\'' ] then
                    '_'

                else
                    c
            )
        |> cleanDup "-"
        |> cleanDup "_"


contractIdCodec : String -> String -> String -> String -> String
contractIdCodec tid event_type old new =
    String.join "#" [ tid, event_type, old, new ]


voteIdCodec : String -> String -> String -> String
voteIdCodec contractid rootnameid username =
    String.join "#" [ contractid, memberIdCodec rootnameid username ]


nid2rootid : String -> String
nid2rootid nameid =
    nameid |> String.split "#" |> List.head |> withDefault ""


nearestCircleid : String -> String
nearestCircleid nameid =
    let
        path =
            String.split "#" nameid |> Array.fromList
    in
    case Array.length path of
        3 ->
            -- Role
            Array.slice 0 2 path |> Array.toList |> List.filter (\x -> x /= "") |> String.join "#"

        _ ->
            nameid
