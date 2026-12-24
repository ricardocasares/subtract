module Codex exposing
    ( Request, Code, Grant, Session, Model, Speed(..), Vision(..)
    , askCode, poll, exchange, models
    , verification, encode, decode, expect
    )

{-| Signing in to ChatGPT the way the Codex CLI does on a device without a
browser: OpenAI gives a code, the user enters it at `verification`, and the
app polls until they have. Requests go through the dev server's proxy
(`/openai/auth` and `/openai/chatgpt`, in `vite.config.ts`).

@docs Request, Code, Grant, Session, Model, Speed, Vision
@docs askCode, poll, exchange, models
@docs verification, encode, decode, expect

-}

import Base64
import Bytes
import Bytes.Decode
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Time
import Url


{-| A request to OpenAI and what its response means.
-}
type alias Request a =
    { method : String
    , url : String
    , headers : List ( String, String )
    , mime : String
    , body : String
    , expect : Http.Response String -> Result String a
    }


{-| The code the user enters, and how often to ask whether they did, in
seconds. `id` is OpenAI's, for polling.
-}
type alias Code =
    { id : String, user : String, interval : Float }


{-| What OpenAI hands over once the user entered the code, to trade for tokens.
-}
type alias Grant =
    { code : String, verifier : String }


{-| What the model's requests go with. `account` and `expires` come from the
access token.
-}
type alias Session =
    { access : String
    , refresh : String
    , account : String
    , expires : Time.Posix
    }


{-| One the user can pick. `efforts` is how hard it can think, with `effort`
the one it thinks at when not told. `fastest` is `Fast` when it has the fast tier.
-}
type alias Model =
    { slug : String
    , name : String
    , efforts : List String
    , effort : Maybe String
    , fastest : Speed
    , vision : Vision
    }


{-| `Fast` asks for the fast tier, on a model that has it.
-}
type Speed
    = Standard
    | Fast


{-| Whether a model takes images.
-}
type Vision
    = Sighted
    | Blind


{-| The Codex CLI's.
-}
client : String
client =
    "app_EMoamEEZ73f0CkXaXp7hrann"


issuer : String
issuer =
    "https://auth.openai.com"


{-| Where the user enters the code.
-}
verification : String
verification =
    issuer ++ "/codex/device"


askCode : Request Code
askCode =
    { method = "POST"
    , url = "/openai/auth/api/accounts/deviceauth/usercode"
    , headers = []
    , mime = "application/json"
    , body = Encode.encode 0 (Encode.object [ ( "client_id", Encode.string client ) ])
    , expect =
        expectJson
            (Decode.map3 Code
                (Decode.field "device_auth_id" Decode.string)
                (Decode.field "user_code" Decode.string)
                (Decode.field "interval" (Decode.string |> Decode.andThen (String.toFloat >> Maybe.map Decode.succeed >> Maybe.withDefault (Decode.fail "not a number"))))
            )
    }


{-| `Nothing` while the user has yet to enter the code.
-}
poll : Code -> Request (Maybe Grant)
poll code =
    { method = "POST"
    , url = "/openai/auth/api/accounts/deviceauth/token"
    , headers = []
    , mime = "application/json"
    , body = Encode.encode 0 (Encode.object [ ( "device_auth_id", Encode.string code.id ), ( "user_code", Encode.string code.user ) ])
    , expect =
        \response ->
            case response of
                Http.BadStatus_ { statusCode } _ ->
                    if statusCode == 403 || statusCode == 404 then
                        Ok Nothing

                    else
                        expectJson grant response |> Result.map Just

                Http.BadUrl_ _ ->
                    expectJson grant response |> Result.map Just

                Http.Timeout_ ->
                    expectJson grant response |> Result.map Just

                Http.NetworkError_ ->
                    expectJson grant response |> Result.map Just

                Http.GoodStatus_ _ _ ->
                    expectJson grant response |> Result.map Just
    }


grant : Decode.Decoder Grant
grant =
    Decode.map2 Grant
        (Decode.field "authorization_code" Decode.string)
        (Decode.field "code_verifier" Decode.string)


exchange : Grant -> Request Session
exchange { code, verifier } =
    { method = "POST"
    , url = "/openai/auth/oauth/token"
    , headers = []
    , mime = "application/x-www-form-urlencoded"
    , body =
        [ ( "grant_type", "authorization_code" )
        , ( "code", code )
        , ( "redirect_uri", issuer ++ "/deviceauth/callback" )
        , ( "client_id", client )
        , ( "code_verifier", verifier )
        ]
            |> List.map (\( key, value ) -> key ++ "=" ++ Url.percentEncode value)
            |> String.join "&"
    , expect = expectJson tokens
    }


{-| The models the account can pick in Codex, the one Codex prefers first.
`client_version` is a Codex CLI's: OpenAI lists what that version can use.
-}
models : Session -> Request (List Model)
models { access, account } =
    { method = "GET"
    , url = "/openai/chatgpt/codex/models?client_version=0.179.0"
    , headers = [ ( "authorization", "Bearer " ++ access ), ( "chatgpt-account-id", account ) ]
    , mime = "application/json"
    , body = ""
    , expect =
        expectJson
            (Decode.field "models" (Decode.list listed)
                |> Decode.map (List.sortBy Tuple.first >> List.filterMap Tuple.second)
            )
    }


{-| A model with its place in the list, `Nothing` when it isn't for picking.
-}
listed : Decode.Decoder ( Int, Maybe Model )
listed =
    Decode.map3
        (\priority visibility model ->
            ( priority
            , if visibility == "list" then
                Just model

              else
                Nothing
            )
        )
        (Decode.field "priority" Decode.int)
        (Decode.field "visibility" Decode.string)
        (Decode.map7
            (\slug name efforts effort tiers speeds modalities ->
                Model slug
                    name
                    efforts
                    effort
                    (if List.member "priority" tiers || List.member "fast" speeds then
                        Fast

                     else
                        Standard
                    )
                    (if List.member "image" modalities then
                        Sighted

                     else
                        Blind
                    )
            )
            (Decode.field "slug" Decode.string)
            (Decode.field "display_name" Decode.string)
            (Decode.field "supported_reasoning_levels" (Decode.list (Decode.field "effort" Decode.string)))
            (Decode.maybe (Decode.field "default_reasoning_level" Decode.string))
            (Decode.oneOf [ Decode.field "service_tiers" (Decode.list (Decode.field "id" Decode.string)), Decode.succeed [] ])
            (Decode.oneOf [ Decode.field "additional_speed_tiers" (Decode.list Decode.string), Decode.succeed [] ])
            (Decode.oneOf [ Decode.field "input_modalities" (Decode.list Decode.string), Decode.succeed [ "image" ] ])
        )


tokens : Decode.Decoder Session
tokens =
    Decode.map2 Tuple.pair
        (Decode.field "access_token" Decode.string)
        (Decode.field "refresh_token" Decode.string)
        |> Decode.andThen (\( access, token ) -> session access token)


{-| The access token is a JWT: its payload says whose it is and until when.
-}
session : String -> String -> Decode.Decoder Session
session access token =
    case String.split "." access of
        [ _, payload, _ ] ->
            case
                Base64.toBytes (String.replace "-" "+" (String.replace "_" "/" payload))
                    |> Maybe.andThen (\bytes -> Bytes.Decode.decode (Bytes.Decode.string (Bytes.width bytes)) bytes)
            of
                Just json ->
                    let
                        claims =
                            Decode.map2 (Session access token)
                                (Decode.at [ "https://api.openai.com/auth", "chatgpt_account_id" ] Decode.string)
                                (Decode.field "exp" (Decode.map (\seconds -> Time.millisToPosix (seconds * 1000)) Decode.int))
                    in
                    case Decode.decodeString claims json of
                        Ok decoded ->
                            Decode.succeed decoded

                        Err error ->
                            Decode.fail ("the access token's claims: " ++ Decode.errorToString error)

                Nothing ->
                    Decode.fail "the access token's payload isn't base64"

        _ ->
            Decode.fail "the access token isn't a JWT"


{-| For local storage: the tokens, as the rest comes from them.
-}
encode : Session -> String
encode stored =
    Encode.encode 0 (Encode.object [ ( "access", Encode.string stored.access ), ( "refresh", Encode.string stored.refresh ) ])


decode : Time.Posix -> String -> Result String Session
decode now stored =
    Decode.decodeString
        (Decode.map2 Tuple.pair (Decode.field "access" Decode.string) (Decode.field "refresh" Decode.string)
            |> Decode.andThen (\( access, token ) -> session access token)
        )
        stored
        |> Result.mapError Decode.errorToString
        |> Result.andThen
            (\restored ->
                if Time.posixToMillis restored.expires > Time.posixToMillis now then
                    Ok restored

                else
                    Err "the session expired"
            )


{-| The body of a 2xx, else what OpenAI said went wrong.
-}
expectJson : Decode.Decoder a -> Http.Response String -> Result String a
expectJson decoder =
    expect (Decode.decodeString decoder >> Result.mapError (\error -> "unexpected answer: " ++ Decode.errorToString error))


{-| What `read` makes of the body of a 2xx, else what OpenAI said went wrong.
-}
expect : (String -> Result String a) -> Http.Response String -> Result String a
expect read response =
    case response of
        Http.GoodStatus_ _ body ->
            read body

        Http.BadStatus_ { statusCode } body ->
            Err
                (case Decode.decodeString (Decode.oneOf [ Decode.at [ "error", "message" ] Decode.string, Decode.field "error_description" Decode.string, Decode.field "detail" Decode.string ]) body of
                    Ok said ->
                        "HTTP " ++ String.fromInt statusCode ++ ": " ++ said

                    Err _ ->
                        "HTTP " ++ String.fromInt statusCode
                )

        Http.BadUrl_ url ->
            Err ("bad URL " ++ url)

        Http.Timeout_ ->
            Err "timed out"

        Http.NetworkError_ ->
            Err "network error"
