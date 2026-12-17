module TestServerRequestTests exposing (all)

import Dict
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Server.Request as Request
import Test exposing (Test, describe, test)
import Test.Server.Request as TestRequest
import Time


all : Test
all =
    describe "Test.Server.Request"
        [ test "init defaults" <|
            \() ->
                TestRequest.init
                    |> Expect.all
                        [ Request.method >> Expect.equal Request.Get
                        , Request.rawUrl >> Expect.equal "http://localhost:1234/"
                        , Request.requestTime >> Expect.equal (Time.millisToPosix 0)
                        , Request.headers >> Expect.equal Dict.empty
                        , Request.cookies >> Expect.equal Dict.empty
                        , Request.body >> Expect.equal Nothing
                        ]
        , test "method, URL, and time" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withMethod Request.Patch
                    |> TestRequest.withUrl "https://example.com/checkout?step=2&step=3"
                    |> TestRequest.withTime (Time.millisToPosix 1700000000000)
                    |> Expect.all
                        [ Request.method >> Expect.equal Request.Patch
                        , Request.rawUrl >> Expect.equal "https://example.com/checkout?step=2&step=3"
                        , Request.queryParam "step" >> Expect.equal (Just "2")
                        , Request.requestTime >> Expect.equal (Time.millisToPosix 1700000000000)
                        ]
        , test "header names are case-insensitive" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withHeader "X-Forwarded-For" "203.0.113.7"
                    |> Expect.all
                        [ Request.header "x-forwarded-for" >> Expect.equal (Just "203.0.113.7")
                        , Request.header "X-FORWARDED-FOR" >> Expect.equal (Just "203.0.113.7")
                        , Request.headers >> Dict.keys >> Expect.equal [ "x-forwarded-for" ]
                        ]
        , test "setting a header again replaces its value" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withHeader "user-agent" "first"
                    |> TestRequest.withHeader "User-Agent" "second"
                    |> Request.header "user-agent"
                    |> Expect.equal (Just "second")
        , test "cookies with special characters" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withCookie "session" "a b;c=d"
                    |> TestRequest.withCookie "theme" "dark"
                    |> Expect.all
                        [ Request.cookie "session" >> Expect.equal (Just "a b;c=d")
                        , Request.cookie "theme" >> Expect.equal (Just "dark")
                        , Request.header "cookie" >> Expect.equal (Just "session=a%20b%3Bc%3Dd; theme=dark")
                        ]
        , test "setting the cookie header replaces cookies" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withCookie "session" "old"
                    |> TestRequest.withHeader "Cookie" "other=1"
                    |> Request.cookies
                    |> Expect.equal (Dict.fromList [ ( "other", "1" ) ])
        , test "form body" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withMethod Request.Post
                    |> TestRequest.withFormBody [ ( "name", "Ada Lovelace" ), ( "note", "a&b=c+d" ) ]
                    |> Expect.all
                        [ Request.rawFormData
                            >> Expect.equal (Just [ ( "name", "Ada Lovelace" ), ( "note", "a&b=c+d" ) ])
                        , Request.matchesContentType "application/x-www-form-urlencoded" >> Expect.equal True
                        ]
        , test "JSON body" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withMethod Request.Post
                    |> TestRequest.withJsonBody (Encode.object [ ( "count", Encode.int 3 ) ])
                    |> Request.jsonBody (Decode.field "count" Decode.int)
                    |> Expect.equal (Just (Ok 3))
        , test "raw body without a Content-Type" <|
            \() ->
                TestRequest.init
                    |> TestRequest.withBody "plain"
                    |> Expect.all
                        [ Request.body >> Expect.equal (Just "plain")
                        , Request.jsonBody Decode.string >> Expect.equal Nothing
                        ]
        ]
