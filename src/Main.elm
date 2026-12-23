module Main exposing (main)

import Browser
import Browser.Events
import Browser.Navigation as Nav
import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Events as Ev
import Element.Font as Font
import Json.Decode as Decode
import Task
import Time exposing (Month(..))
import Url
import Validate exposing (daysSinceStart, getSecretWord, isParola)
import Word exposing (MatchedChar(..), rematch)


main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        , onUrlChange = \_ -> NoOp
        , onUrlRequest = \_ -> NoOp
        }



--- MODEL


type alias Viewport =
    { width : Int, height : Int }


type alias Model =
    { guesses : List (List MatchedChar)
    , current : List Char
    , solution : List Char
    , timestamp : Time.Posix
    , viewport : Viewport
    , notice : String
    }


-- The viewport is injected as init flags by static/index.html (the canonical
-- elm-ui way to get the window size); later changes arrive via onResize.
init : Viewport -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init viewport _ _ =
    ( { guesses = []
      , current = []
      , solution = [ 'A', 'M', 'I', 'C', 'Y' ]
      , timestamp = Time.millisToPosix 0
      , viewport = viewport
      , notice = ""
      }
    , Task.perform QueryTime Time.now
    )


type Msg
    = KeyPressed Char
    | Backspace
    | Confirm
    | QueryTime Time.Posix
    | ViewportResized Int Int
    | NoOp



--- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        currentGuess =
            String.fromList model.current

        currentGuessLen =
            List.length model.current
    in
    ( case msg of
        KeyPressed c ->
            -- Add to the current guess as long as the game is running and the
            -- guess is shorter than 5, then just ignore letters
            if isGameEnded model || currentGuessLen >= 5 then
                model

            else
                { model | current = model.current ++ [ Char.toUpper c ], notice = "" }

        Confirm ->
            -- Confirmation can happen only while the game runs and the guess
            -- has length 5. Bad guesses get a notice instead of being silently
            -- dropped.
            if isGameEnded model then
                model

            else if currentGuessLen < 5 then
                { model | notice = "Servono 5 lettere!" }

            else if not (isParola currentGuess) then
                { model | notice = "«" ++ currentGuess ++ "» non è nel vocabolario!" }

            else
                confirmGuess model

        Backspace ->
            -- Remove last character from current, as long as the game runs
            if isGameEnded model then
                model

            else
                { model | current = List.take (currentGuessLen - 1) model.current, notice = "" }

        QueryTime t ->
            { model
                | timestamp = t
                , solution = String.toList (getSecretWord t)
            }

        ViewportResized width height ->
            { model | viewport = Viewport width height }

        NoOp ->
            model
    , Cmd.none
    )


confirmGuess : Model -> Model
confirmGuess model =
    let
        matched =
            rematch model.current model.solution
    in
    { model | current = [], guesses = model.guesses ++ [ matched ], notice = "" }



--- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    -- Let's decode the `key` field as a string, then try to decode
    -- the string and see if it is a valid character: if the character is invalid,
    -- the decoding should fail and no message shall be send: only Enter,
    -- Backspace and letters are valid.
    -- onResize keeps the layout in sync with mobile browsers that shrink the
    -- viewport when the URL bar shows or hides.
    Sub.batch
        [ Browser.Events.onKeyDown (Decode.andThen decodeKey (Decode.field "key" Decode.string))
        , Browser.Events.onResize ViewportResized
        ]



-- Take a string and returns a decoder: it will succeed for Enter, Backpace and
-- ASCII alphas, but fail for anything else


decodeKey : String -> Decode.Decoder Msg
decodeKey str =
    case str of
        "Enter" ->
            Decode.succeed Confirm

        "Backspace" ->
            Decode.succeed Backspace

        _ ->
            case String.uncons str of
                Just ( ch, "" ) ->
                    if Char.isAlpha ch then
                        Decode.succeed (KeyPressed ch)

                    else
                        Decode.fail "Not alpha"

                _ ->
                    Decode.fail "Another control"



--- GAME STATE


isGameEnded : Model -> Bool
isGameEnded model =
    -- All guesses or a guess is all green
    isGameWon model || (List.length model.guesses >= 6)


isGuessCorrect : List MatchedChar -> Bool
isGuessCorrect guess =
    let
        isMatchExact m =
            case m of
                Exact _ ->
                    True

                _ ->
                    False
    in
    List.all isMatchExact guess


isGameWon : Model -> Bool
isGameWon model =
    -- One guess is all green
    List.any isGuessCorrect model.guesses



--- LAYOUT METRICS
-- The layout is computed from the viewport so that the board and the keyboard
-- always fit on a phone screen without scrolling. All sizes are in px.


type alias Metrics =
    { pad : Int
    , tile : Int
    , tileGap : Int
    , tileFont : Int
    , headerH : Int
    , headerFont : Int
    , noticeH : Int
    , noticeFont : Int
    , keyW : Int
    , keyH : Int
    , keyGap : Int
    , keyFont : Int
    , wideW : Int
    , keyboardHeight : Int
    }


clampInt : Int -> Int -> Int -> Int
clampInt lo hi v =
    max lo (min hi v)


metrics : Viewport -> Metrics
metrics vp =
    let
        pad =
            if vp.width < 360 then
                6

            else
                10

        tileGap =
            if vp.width < 360 then
                4

            else
                6

        keyGap =
            if vp.width < 360 then
                3

            else
                5

        -- Ten normal keys per row must fit horizontally
        keyW =
            clampInt 24 46 ((min vp.width 560 - 2 * pad - 9 * keyGap) // 10)

        -- The keyboard must also fit vertically: on short (landscape)
        -- viewports shrink the keys by height
        keyH =
            clampInt 30 58 (min (keyW + 12) (vp.height // 11))

        keyboardH =
            3 * keyH + 2 * keyGap + 2 * pad

        headerH =
            clampInt 20 28 (vp.height // 25)

        noticeH =
            clampInt 26 44 (vp.height // 16)

        -- Whatever is left of the viewport height goes to the board, which
        -- must host 6 rows of square tiles
        boardAvailH =
            vp.height - headerH - noticeH - keyboardH - 2 * pad

        tileFromH =
            (boardAvailH - 5 * tileGap) // 6

        tileFromW =
            (min vp.width 480 - 2 * pad - 4 * tileGap) // 5

        tile =
            clampInt 20 68 (min tileFromH tileFromW)
    in
    { pad = pad
    , tile = tile
    , tileGap = tileGap
    , tileFont = clampInt 12 40 (tile * 5 // 9)
    , headerH = headerH
    , headerFont = clampInt 11 16 (headerH * 3 // 5)
    , noticeH = noticeH
    , noticeFont = clampInt 14 22 (noticeH * 3 // 5)
    , keyW = keyW
    , keyH = keyH
    , keyGap = keyGap
    , keyFont = clampInt 12 20 (keyH * 2 // 5)
    , wideW = keyW * 3 // 2
    , keyboardHeight = keyboardH
    }



--- VIEW


view : Model -> Browser.Document Msg
view model =
    { title = "Parolelm"
    , body =
        [ layoutWith { options = [] }
            [ width fill, height fill, bgDarkGray ]
            (viewApp model)
        ]
    }


viewApp : Model -> Element Msg
viewApp model =
    let
        m =
            metrics model.viewport
    in
    column [ width fill, height fill ]
        [ viewHeader model m
        , viewGridArea model m
        , viewNoticeArea model m
        , viewKeyboardArea model m
        ]


viewHeader : Model -> Metrics -> Element Msg
viewHeader model m =
    row
        [ width fill
        , height (px m.headerH)
        , bgDarkGray
        , Font.color colorWhite
        , Font.size m.headerFont
        ]
        [ el [ width (fillPortion 1) ]
            (text ("N. " ++ String.fromInt (daysSinceStart model.timestamp)))
        , el [ width (fillPortion 1) ] (el [ centerX ] (text (toUtcDate model.timestamp)))
        , el [ width (fillPortion 1) ] (el [ alignRight ] (text (toUtcTime model.timestamp)))
        ]


toUtcTime : Time.Posix -> String
toUtcTime time =
    String.fromInt (Time.toHour Time.utc time)
        ++ ":"
        ++ pad2 (Time.toMinute Time.utc time)
        ++ ":"
        ++ pad2 (Time.toSecond Time.utc time)
        ++ " (UTC)"


toUtcDate : Time.Posix -> String
toUtcDate time =
    String.fromInt (Time.toYear Time.utc time)
        ++ "-"
        ++ toMonthNumber (Time.toMonth Time.utc time)
        ++ "-"
        ++ pad2 (Time.toDay Time.utc time)


pad2 : Int -> String
pad2 n =
    if n < 10 then
        "0" ++ String.fromInt n

    else
        String.fromInt n


toMonthNumber : Time.Month -> String
toMonthNumber month =
    case month of
        Jan ->
            "01"

        Feb ->
            "02"

        Mar ->
            "03"

        Apr ->
            "04"

        May ->
            "05"

        Jun ->
            "06"

        Jul ->
            "07"

        Aug ->
            "08"

        Sep ->
            "09"

        Oct ->
            "10"

        Nov ->
            "11"

        Dec ->
            "12"



--- NOTICE BAND (end-game message or bad-guess notice)


viewNoticeArea : Model -> Metrics -> Element Msg
viewNoticeArea model m =
    let
        txt =
            noticeText model

        -- Shrink the font for long sentences so the message still fits on
        -- one line on a narrow phone; wrapping is the fallback.
        availW =
            model.viewport.width - 2 * m.pad

        fitFont =
            (availW * 100) // (62 * max 1 (String.length txt))

        size =
            clampInt 12 m.noticeFont (min m.noticeFont fitFont)
    in
    el
        [ width fill
        , height (px m.noticeH)
        , bgDarkGray
        ]
        (el
            [ width fill
            , centerX
            , centerY
            , paddingXY m.pad 0
            , Font.center
            , Font.color colorWhite
            , Font.size size
            , Font.bold
            ]
            (text txt)
        )


noticeText : Model -> String
noticeText model =
    if isGameWon model then
        "YAY 🎉"

    else if isGameEnded model then
        -- Reveal the word of the day on a loss: it is public anyway tomorrow
        "Oh noes 🥺 — la parola era " ++ String.fromList model.solution

    else
        model.notice



--- BOARD


type Tile
    = EmptyTile
    | FilledTile MatchedChar
    | UncheckedTile Char


emptyWord : List Tile
emptyWord =
    List.repeat 5 EmptyTile



-- Given a list, it will take the first n element from it; if there are less,
-- they are filled with padFill.


padRightTake : Int -> f -> List f -> List f
padRightTake n padFill aList =
    List.take n (aList ++ List.repeat n padFill)



-- Convert a list matched chars into a list of (filled) tiles


tiledGuess : List MatchedChar -> List Tile
tiledGuess x =
    List.map FilledTile x


getWords : Model -> List (List Tile)
getWords model =
    let
        -- Convert previous guesses into tiles
        tiledGuesses =
            List.map tiledGuess model.guesses

        -- Convert current guess into tiles
        tiledCurrent =
            List.map (\c -> UncheckedTile c) model.current

        -- Pad current guess
        paddedCurrent =
            padRightTake 5 EmptyTile tiledCurrent
    in
    padRightTake
        6
        emptyWord
        (tiledGuesses ++ [ paddedCurrent ])


viewGridArea : Model -> Metrics -> Element Msg
viewGridArea model m =
    el [ bgDarkGray, width fill, height fill ]
        (column [ centerX, centerY, spacing m.tileGap ]
            (List.map (viewTileRow m) (getWords model))
        )


viewTileRow : Metrics -> List Tile -> Element Msg
viewTileRow m word =
    row [ spacing m.tileGap ]
        (List.map (viewTile m)
            (padRightTake 5 EmptyTile word)
        )


tileBgColor : Tile -> Attribute msg
tileBgColor tile =
    case tile of
        EmptyTile ->
            bgWhite

        FilledTile match ->
            case match of
                Missing _ ->
                    bgDarkGray

                Exact _ ->
                    bgExact

                Present _ ->
                    bgPresent

                Unknown _ ->
                    bgGray

        UncheckedTile _ ->
            bgWhite


tileBorderColor : Tile -> Color
tileBorderColor tile =
    case tile of
        EmptyTile ->
            colorGray

        FilledTile match ->
            case match of
                Missing _ ->
                    colorWhite

                Exact _ ->
                    colorAkiPurple

                Present _ ->
                    colorAkiBlue

                Unknown _ ->
                    colorGray

        UncheckedTile _ ->
            colorDarkGray


tileFontColor : MatchedChar -> Color
tileFontColor match =
    case match of
        Missing _ ->
            colorWhite

        Exact _ ->
            colorWhite

        Present _ ->
            colorWhite

        Unknown _ ->
            colorBlack


tileChar : MatchedChar -> Char
tileChar match =
    case match of
        Missing c ->
            c

        Exact c ->
            c

        Present c ->
            c

        Unknown c ->
            c


viewTile : Metrics -> Tile -> Element Msg
viewTile m tile =
    el
        [ width (px m.tile)
        , height (px m.tile)
        , Border.color (tileBorderColor tile)
        , Border.width 2
        , tileBgColor tile
        ]
        (viewTileChar m tile)


viewTileChar : Metrics -> Tile -> Element Msg
viewTileChar m tile =
    case tile of
        EmptyTile ->
            el [] none

        FilledTile match ->
            el
                [ centerX
                , centerY
                , Font.color (tileFontColor match)
                , Font.size m.tileFont
                , Font.bold
                ]
                (text (String.fromChar (tileChar match)))

        UncheckedTile ch ->
            el
                [ centerX
                , centerY
                , Font.color colorBlack
                , Font.size m.tileFont
                , Font.bold
                ]
                (text (String.fromChar ch))



-- KEYBOARD


type Keyboard
    = Key Char
    | KeyBackspace
    | KeyEnter


viewKeyboardArea : Model -> Metrics -> Element Msg
viewKeyboardArea model m =
    el [ bgDarkGray, width fill, height (px m.keyboardHeight) ] (viewKeyboard model m)


viewKeyboard : Model -> Metrics -> Element Msg
viewKeyboard model m =
    column [ centerX, centerY, spacing m.keyGap ]
        [ viewKeyboardRow model m (List.map Key (String.toList "QWERTYUIOP"))
        , viewKeyboardRow model m (List.map Key (String.toList "ASDFGHJKL"))
        , viewKeyboardRow model m ((KeyEnter :: List.map Key (String.toList "ZXCVBNM")) ++ [ KeyBackspace ])
        ]


viewKeyWidth : Metrics -> Keyboard -> Int
viewKeyWidth m k =
    case k of
        Key _ ->
            m.keyW

        _ ->
            m.wideW


viewKeyString : Keyboard -> String
viewKeyString k =
    case k of
        Key c ->
            String.fromChar c

        KeyEnter ->
            "INVIO"

        KeyBackspace ->
            "⌫"


viewKeyEvent : Keyboard -> Msg
viewKeyEvent k =
    case k of
        Key c ->
            KeyPressed c

        KeyBackspace ->
            Backspace

        KeyEnter ->
            Confirm


bestLetterColor : Model -> Char -> MatchedChar
bestLetterColor model char =
    let
        -- Given a matched character and a previous status, improves the status
        -- with the new information acquired
        improve : MatchedChar -> MatchedChar -> MatchedChar
        improve ch st =
            case ch of
                Exact c ->
                    if c == char then
                        -- If we find an exact guess, that's the best possible
                        Exact char

                    else
                        -- The character is different, leave state as is
                        st

                Present c ->
                    if c == char then
                        -- The character is present somewhere, if the presence
                        -- status was unknown, we can improve on it
                        case st of
                            Unknown _ ->
                                Present char

                            _ ->
                                -- Cannot improve if it's missing or exact
                                st

                    else
                        st

                Missing c ->
                    if c == char then
                        -- The character is missing somewhere, if the presence
                        -- status was unknown, we can improve on it
                        case st of
                            Unknown _ ->
                                Missing char

                            _ ->
                                st

                    else
                        st

                Unknown c ->
                    -- Cannot improve with no information
                    st
    in
    List.foldl improve (Unknown char) (List.concat model.guesses)



-- Returns the color of a keyboard button depending on matching of past guesses


buttonColor : Model -> Keyboard -> Attribute msg
buttonColor model k =
    case k of
        Key ch ->
            tileBgColor (FilledTile (bestLetterColor model ch))

        KeyBackspace ->
            bgSpecialKey

        KeyEnter ->
            bgSpecialKey


buttonFontColor : Model -> Keyboard -> Color
buttonFontColor model k =
    case k of
        Key ch ->
            tileFontColor (bestLetterColor model ch)

        KeyBackspace ->
            colorWhite

        KeyEnter ->
            colorWhite



-- Creates the element for a keyboard button. It will highlight the element
-- depending on the current guesses.


viewMakeButton : Model -> Metrics -> Keyboard -> Element Msg
viewMakeButton model m k =
    el
        [ buttonColor model k
        , Font.color (buttonFontColor model k)
        , width (px (viewKeyWidth m k))
        , height (px m.keyH)
        , Font.size m.keyFont
        , Ev.onClick (viewKeyEvent k)
        ]
        (el [ centerX, centerY ] (text (viewKeyString k)))


viewKeyboardRow : Model -> Metrics -> List Keyboard -> Element Msg
viewKeyboardRow model m keys =
    row [ spacing m.keyGap, centerX ]
        (List.map (viewMakeButton model m) keys)



--- COLORS


colorGray =
    rgb255 212 212 212


colorDarkGray =
    rgb255 51 51 51


colorWhite =
    rgb255 238 238 238


colorBlack =
    rgb255 0 0 0


colorAkiPurple =
    rgb255 136 0 136


colorAkiBlue =
    rgb255 0 51 102


bgGray =
    Background.color colorGray


bgDarkGray =
    Background.color colorDarkGray


bgWhite =
    Background.color colorWhite


bgExact =
    Background.color colorAkiBlue


bgPresent =
    Background.color colorAkiPurple


bgSpecialKey =
    Background.color colorAkiBlue



--- EOF
