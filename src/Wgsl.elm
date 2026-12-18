module Wgsl exposing (Kind(..), tokens)

import Regex
import Set


type Kind
    = Plain
    | Comment
    | Number
    | Keyword
    | Type
    | Attribute
    | Call


tokens : String -> List ( Kind, String )
tokens code =
    let
        ( last, found ) =
            List.foldl
                (\match ( end, list ) ->
                    ( match.index + String.length match.match
                    , ( kind match, match.match ) :: ( Plain, String.slice end match.index code ) :: list
                    )
                )
                ( 0, [] )
                (Regex.find pattern code)
    in
    List.foldl merge [] (( Plain, String.dropLeft last code ) :: found)


merge : ( Kind, String ) -> List ( Kind, String ) -> List ( Kind, String )
merge token list =
    case ( token, list ) of
        ( ( _, "" ), _ ) ->
            list

        ( ( Plain, before ), ( Plain, after ) :: rest ) ->
            ( Plain, before ++ after ) :: rest

        _ ->
            token :: list


kind : Regex.Match -> Kind
kind match =
    if String.startsWith "/" match.match then
        Comment

    else if String.startsWith "@" match.match then
        Attribute

    else if String.any Char.isDigit (String.left 1 match.match) then
        Number

    else if Set.member match.match keywords then
        Keyword

    else if Regex.contains types match.match then
        Type

    else if match.submatches == [ Nothing ] then
        Plain

    else
        Call


pattern : Regex.Regex
pattern =
    Regex.fromString "//.*|/\\*[\\s\\S]*?(?:\\*/|$)|@[A-Za-z_]\\w*|\\d[\\w.]*|([A-Za-z_]\\w*)(?=\\s*\\()|[A-Za-z_]\\w*"
        |> Maybe.withDefault Regex.never


types : Regex.Regex
types =
    Regex.fromString "^(bool|f16|f32|i32|u32|array|atomic|ptr|sampler|sampler_comparison|vec[234][fiuh]?|mat[234]x[234][fh]?|texture_\\w+)$"
        |> Maybe.withDefault Regex.never


keywords : Set.Set String
keywords =
    Set.fromList
        [ "alias"
        , "break"
        , "case"
        , "const"
        , "const_assert"
        , "continue"
        , "continuing"
        , "default"
        , "diagnostic"
        , "discard"
        , "else"
        , "enable"
        , "false"
        , "fn"
        , "for"
        , "if"
        , "let"
        , "loop"
        , "override"
        , "requires"
        , "return"
        , "struct"
        , "switch"
        , "true"
        , "var"
        , "while"
        ]
