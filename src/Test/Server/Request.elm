module Test.Server.Request exposing
    ( init
    , withMethod, withUrl, withTime
    , withHeader, withCookie
    , withBody, withFormBody, withJsonBody
    )

{-| Build a [`Server.Request.Request`](Server-Request#Request) for your tests.

Server-rendered Route modules, and the `BackendTask`s they call, often take a `Request` argument. This module
lets you build one so you can test those functions directly with [`Test.BackendTask`](Test-BackendTask), without
driving a full page with [`Test.PagesProgram`](Test-PagesProgram).

    import Server.Request as Request
    import Test.Server.Request as TestRequest

    signUpRequest : Request.Request
    signUpRequest =
        TestRequest.init
            |> TestRequest.withMethod Request.Post
            |> TestRequest.withUrl "https://example.com/sign-up?plan=pro"
            |> TestRequest.withHeader "X-Forwarded-For" "203.0.113.7"
            |> TestRequest.withCookie "theme" "dark"
            |> TestRequest.withFormBody [ ( "email", "user@example.com" ) ]

The `Request` behaves the same way as one built from an incoming HTTP request. Header names are case-insensitive,
and cookies are parsed from the `cookie` header.

@docs init


## Method, URL, and Time

@docs withMethod, withUrl, withTime


## Headers and Cookies

@docs withHeader, withCookie


## Request Body

@docs withBody, withFormBody, withJsonBody

-}

import CookieParser
import Dict
import Internal.Request
import Json.Encode as Encode
import Server.Request exposing (Method, Request)
import Time
import Url


{-| A `GET` request for `http://localhost:1234/` with no headers, cookies, or body. Its
[`requestTime`](Server-Request#requestTime) is `Time.millisToPosix 0`.

Start with `init` and then override the defaults using the `with...` helpers.

-}
init : Request
init =
    Internal.Request.Request
        { time = Time.millisToPosix 0
        , method = "GET"
        , body = Nothing
        , rawUrl = "http://localhost:1234/"
        , rawHeaders = Dict.empty
        , cookies = Dict.empty
        }


{-| Set the [HTTP request method](https://developer.mozilla.org/en-US/docs/Web/HTTP/Methods).

    import Server.Request as Request

    TestRequest.init
        |> TestRequest.withMethod Request.Post

-}
withMethod : Method -> Request -> Request
withMethod method =
    mapRecord (\request -> { request | method = Server.Request.methodToString method })


{-| Set the full URL of the request, including the query params. This is the value that
[`rawUrl`](Server-Request#rawUrl) returns.

Incoming requests always have an absolute URL, so be sure to include the protocol and host. Otherwise
[`queryParam`](Server-Request#queryParam) and [`queryParams`](Server-Request#queryParams) won't find any query params.

    TestRequest.init
        |> TestRequest.withUrl "https://example.com/search?q=elm"

-}
withUrl : String -> Request -> Request
withUrl rawUrl =
    mapRecord (\request -> { request | rawUrl = rawUrl })


{-| Set the time when the request was received. This is the value that [`requestTime`](Server-Request#requestTime) returns.

    import Time

    TestRequest.init
        |> TestRequest.withTime (Time.millisToPosix 1700000000000)

-}
withTime : Time.Posix -> Request -> Request
withTime time =
    mapRecord (\request -> { request | time = time })


{-| Set a request header. If the header is already set, the new value replaces it.

Header names are lowercased, just like they are for incoming requests, so [`header`](Server-Request#header) will find
the value using any casing.

    TestRequest.init
        |> TestRequest.withHeader "Accept-Language" "en-US,en;q=0.5"

Note that setting the `cookie` header replaces any cookies set with [`withCookie`](#withCookie).

-}
withHeader : String -> String -> Request -> Request
withHeader name value =
    mapRecord
        (\request ->
            { request | rawHeaders = Dict.insert (String.toLower name) value request.rawHeaders }
                |> syncCookies
        )


{-| Add a cookie to the request's `cookie` header. The value is percent-encoded in the header, so
[`cookie`](Server-Request#cookie) gives you back the same value you passed in.

    TestRequest.init
        |> TestRequest.withCookie "theme" "dark"
        |> TestRequest.withCookie "lang" "en"

-}
withCookie : String -> String -> Request -> Request
withCookie name value =
    let
        pair : String
        pair =
            name ++ "=" ++ Url.percentEncode value
    in
    mapRecord
        (\request ->
            { request
                | rawHeaders =
                    Dict.update "cookie"
                        (\existing ->
                            case existing of
                                Just cookieHeader ->
                                    Just (cookieHeader ++ "; " ++ pair)

                                Nothing ->
                                    Just pair
                        )
                        request.rawHeaders
            }
                |> syncCookies
        )


{-| Set the raw request body. This doesn't set a `Content-Type` header, so you'll need to set one with
[`withHeader`](#withHeader) if the code you're testing checks it.

    TestRequest.init
        |> TestRequest.withMethod Request.Post
        |> TestRequest.withHeader "Content-Type" "text/plain"
        |> TestRequest.withBody "Hello!"

-}
withBody : String -> Request -> Request
withBody body =
    mapRecord (\request -> { request | body = Just body })


{-| Set a URL-encoded form body, and set the `Content-Type` header to `application/x-www-form-urlencoded`.

[`formData`](Server-Request#formData) only parses the body of a `POST` request, so you'll usually want to use
this together with `withMethod Request.Post`.

    TestRequest.init
        |> TestRequest.withMethod Request.Post
        |> TestRequest.withFormBody
            [ ( "email", "user@example.com" )
            , ( "password", "hunter2" )
            ]

-}
withFormBody : List ( String, String ) -> Request -> Request
withFormBody fields =
    withBody
        (fields
            |> List.map (\( key, value ) -> Url.percentEncode key ++ "=" ++ Url.percentEncode value)
            |> String.join "&"
        )
        >> withHeader "content-type" "application/x-www-form-urlencoded"


{-| Set a JSON body, and set the `Content-Type` header to `application/json` so that
[`jsonBody`](Server-Request#jsonBody) will decode it.

    import Json.Encode as Encode

    TestRequest.init
        |> TestRequest.withMethod Request.Post
        |> TestRequest.withJsonBody (Encode.object [ ( "count", Encode.int 3 ) ])

-}
withJsonBody : Encode.Value -> Request -> Request
withJsonBody value =
    withBody (Encode.encode 0 value)
        >> withHeader "content-type" "application/json"


mapRecord : (Internal.Request.RequestRecord -> Internal.Request.RequestRecord) -> Request -> Request
mapRecord f (Internal.Request.Request request) =
    Internal.Request.Request (f request)


syncCookies : Internal.Request.RequestRecord -> Internal.Request.RequestRecord
syncCookies request =
    { request
        | cookies =
            request.rawHeaders
                |> Dict.get "cookie"
                |> Maybe.map CookieParser.parse
                |> Maybe.withDefault Dict.empty
    }
