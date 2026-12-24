module CodexTest exposing (suite)

import Codex
import Dict
import Expect
import Http
import Json.Encode
import Test
import Time
import Token


suite : Test.Test
suite =
    Test.describe "Codex"
        [ Test.test "the code comes with how often to poll" <|
            \() ->
                ok """{"device_auth_id":"deviceauth_1","user_code":"ABCD-EFGH","interval":"5","expires_at":"2025-12-14T09:15:00+00:00"}"""
                    |> Codex.askCode.expect
                    |> Expect.equal (Ok { id = "deviceauth_1", user = "ABCD-EFGH", interval = 5 })
        , Test.test "the code goes to OpenAI with the Codex client" <|
            \() ->
                Codex.askCode.body
                    |> Expect.equal """{"client_id":"app_EMoamEEZ73f0CkXaXp7hrann"}"""
        , Test.test "polling waits while OpenAI answers 403 or 404" <|
            \() ->
                [ status 403 "", status 404 "" ]
                    |> List.map (Codex.poll code).expect
                    |> Expect.equal [ Ok Nothing, Ok Nothing ]
        , Test.test "polling ends with what to trade for tokens" <|
            \() ->
                ok """{"status":"success","authorization_code":"auth-code","code_challenge":"challenge","code_verifier":"verifier"}"""
                    |> (Codex.poll code).expect
                    |> Expect.equal (Ok (Just { code = "auth-code", verifier = "verifier" }))
        , Test.test "polling fails on any other status, with what OpenAI said" <|
            \() ->
                status 400 """{"error":{"message":"The code expired."}}"""
                    |> (Codex.poll code).expect
                    |> Expect.equal (Err "HTTP 400: The code expired.")
        , Test.test "the trade is a form, with the device callback" <|
            \() ->
                (Codex.exchange { code = "auth-code", verifier = "a/b" }).body
                    |> Expect.equal "grant_type=authorization_code&code=auth-code&redirect_uri=https%3A%2F%2Fauth.openai.com%2Fdeviceauth%2Fcallback&client_id=app_EMoamEEZ73f0CkXaXp7hrann&code_verifier=a%2Fb"
        , Test.test "tokens become a session, whose account and end come from the access token" <|
            \() ->
                ok (tokens 1893456000)
                    |> (Codex.exchange { code = "auth-code", verifier = "verifier" }).expect
                    |> Result.map (\{ refresh, account, expires } -> ( refresh, account, Time.posixToMillis expires ))
                    |> Expect.equal (Ok ( "refresh-token", "account", 1893456000000 ))
        , Test.test "an access token that isn't a JWT is an error" <|
            \() ->
                ok """{"access_token":"opaque","refresh_token":"refresh-token"}"""
                    |> (Codex.exchange { code = "auth-code", verifier = "verifier" }).expect
                    |> Result.mapError (String.contains "isn't a JWT")
                    |> Expect.equal (Err True)
        , Test.test "a stored session reads back" <|
            \() ->
                Codex.decode (Time.millisToPosix 0) (Token.session 1893456000)
                    |> Result.andThen (Codex.encode >> Codex.decode (Time.millisToPosix 0))
                    |> Result.map (\{ access, account } -> ( access, account ))
                    |> Expect.equal (Ok ( Token.access 1893456000, "account" ))
        , Test.test "a stored session past its end is an error" <|
            \() ->
                Codex.decode (Time.millisToPosix 1893456000000) (Token.session 1893456000)
                    |> Result.map .account
                    |> Expect.equal (Err "the session expired")
        , Test.test "models are asked for with the session" <|
            \() ->
                (Codex.models session).headers
                    |> Expect.equal [ ( "authorization", "Bearer access-token" ), ( "chatgpt-account-id", "account" ) ]
        , Test.test "models for picking come by priority, with their efforts and whether they are fast and see images" <|
            \() ->
                ok """{"models":[
                    {"slug":"b","display_name":"B","priority":2,"visibility":"list","supported_reasoning_levels":[],"additional_speed_tiers":["fast"],"input_modalities":["text"]},
                    {"slug":"hidden","display_name":"Hidden","priority":0,"visibility":"hide","supported_reasoning_levels":[]},
                    {"slug":"a","display_name":"A","priority":1,"visibility":"list","default_reasoning_level":"medium","supported_reasoning_levels":[{"effort":"low","description":"Quick"},{"effort":"medium","description":"Balanced"}],"service_tiers":[{"id":"priority","name":"Fast","description":"Faster"}],"input_modalities":["text","image"]},
                    {"slug":"c","display_name":"C","priority":3,"visibility":"list","supported_reasoning_levels":[{"effort":"high","description":"Deep"}],"service_tiers":[{"id":"flex","name":"Flex","description":"Cheaper"}]}
                ]}"""
                    |> (Codex.models session).expect
                    |> Expect.equal
                        (Ok
                            [ { slug = "a", name = "A", efforts = [ "low", "medium" ], effort = Just "medium", fastest = Codex.Fast, vision = Codex.Sighted }
                            , { slug = "b", name = "B", efforts = [], effort = Nothing, fastest = Codex.Fast, vision = Codex.Blind }
                            , { slug = "c", name = "C", efforts = [ "high" ], effort = Nothing, fastest = Codex.Standard, vision = Codex.Sighted }
                            ]
                        )
        ]


session : Codex.Session
session =
    { access = "access-token", refresh = "refresh-token", account = "account", expires = Time.millisToPosix 0 }


code : Codex.Code
code =
    { id = "deviceauth_1", user = "ABCD-EFGH", interval = 5 }


tokens : Int -> String
tokens exp =
    Json.Encode.encode 0
        (Json.Encode.object
            [ ( "access_token", Json.Encode.string (Token.access exp) )
            , ( "refresh_token", Json.Encode.string "refresh-token" )
            , ( "id_token", Json.Encode.string "id-token" )
            , ( "expires_in", Json.Encode.int 864000 )
            ]
        )


ok : String -> Http.Response String
ok =
    Http.GoodStatus_ (metadata 200)


status : Int -> String -> Http.Response String
status statusCode =
    Http.BadStatus_ (metadata statusCode)


metadata : Int -> Http.Metadata
metadata statusCode =
    { url = "https://auth.openai.com", statusCode = statusCode, statusText = "", headers = Dict.empty }
