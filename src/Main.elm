port module Main exposing (main)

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
import Url exposing (Url)
import Validate exposing (daysSinceStart, getSecretWord, isParola)
import Word exposing (MatchedChar(..), rematch)


{-| Out: the text to share (emoji grid + header). In: the outcome reported by
static/index.html, which runs `navigator.share` with a clipboard fallback.
-}
port share : String -> Cmd msg


port shared : (String -> msg) -> Sub msg


main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        , onUrlChange = UrlChanged
        , onUrlRequest = \_ -> NoOp
        }



--- MODEL


type alias Viewport =
    { width : Int, height : Int }


type alias Model =
    { guesses : List (List MatchedChar)
    , current : List Char
    , solution : List Char
    , now : Time.Posix
    , timestamp : Time.Posix
    , dayOffset : Int
    , deepLink : Maybe Int
    , viewport : Viewport
    , notice : Maybe String
    , rulesOpen : Bool
    , key : Nav.Key
    }


init : Viewport -> Url -> Nav.Key -> ( Model, Cmd Msg )
init viewport url key =
    ( { guesses = []
      , current = []
      , solution = [ 'A', 'M', 'I', 'C', 'Y' ]
      , now = Time.millisToPosix 0
      , timestamp = dayPosix 0
      , dayOffset = 0
      , deepLink = daysFromPath url.path
      , viewport = viewport
      , notice = Nothing
      , rulesOpen = False
      , key = key
      }
      -- The deep-linked day can only be resolved once the clock arrives,
      -- since the day number of the path is relative to today.
    , Task.perform QueryTime Time.now
    )


type Msg
    = KeyPressed Char
    | Backspace
    | Confirm
    | QueryTime Time.Posix
    | ViewportResized Int Int
    | UrlChanged Url
    | DayShift Int
    | OpenRules
    | CloseRules
    | Share
    | Shared String
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    -- While the rules modal is open the game is frozen: only the modal
    -- itself and infrastructure messages are handled.
    if model.rulesOpen then
        case msg of
            CloseRules ->
                ( { model | rulesOpen = False }, Cmd.none )

            ViewportResized width height ->
                ( { model | viewport = Viewport width height }, Cmd.none )

            QueryTime t ->
                ( updateTime t model, Cmd.none )

            _ ->
                ( model, Cmd.none )

    else
        case msg of
            KeyPressed c ->
                -- Add to the current guess as long as the game is running and
                -- the guess is shorter than 5, then just ignore letters
                if isGameEnded model || List.length model.current >= 5 then
                    ( model, Cmd.none )

                else
                    ( { model | current = model.current ++ [ Char.toUpper c ], notice = Nothing }, Cmd.none )

            Confirm ->
                -- Confirmation can happen only while the game runs and the
                -- guess has length 5. Bad guesses get a notice instead of
                -- being silently dropped.
                if isGameEnded model then
                    ( model, Cmd.none )

                else if List.length model.current < 5 then
                    ( { model | notice = Just "Servono 5 lettere!" }, Cmd.none )

                else if not (isParola (String.fromList model.current)) then
                    ( { model | notice = Just ("«" ++ String.fromList model.current ++ "» non è nel vocabolario!") }, Cmd.none )

                else
                    ( confirmGuess model, Cmd.none )

            Backspace ->
                -- Remove last character from current, as long as the game runs
                if isGameEnded model then
                    ( model, Cmd.none )

                else
                    ( { model | current = List.take (List.length model.current - 1) model.current, notice = Nothing }, Cmd.none )

            QueryTime t ->
                ( updateTime t model, Cmd.none )

            ViewportResized width height ->
                ( { model | viewport = Viewport width height }, Cmd.none )

            UrlChanged url ->
                -- Fires on back/forward: keep the day in sync with the URL.
                case offsetFromPath url.path (daysSinceStart model.now) of
                    Just offset ->
                        if offset == model.dayOffset then
                            ( model, Cmd.none )

                        else
                            ( shiftTo offset model |> (\mm -> { mm | deepLink = Nothing }), Cmd.none )

                    Nothing ->
                        ( model, Cmd.none )

            DayShift delta ->
                let
                    currentDays =
                        max 0 (daysSinceStart model.now)

                    newOffset =
                        clampInt (negate currentDays) 0 (model.dayOffset + delta)
                in
                if newOffset == model.dayOffset then
                    ( model, Cmd.none )

                else
                    ( shiftTo newOffset model |> (\mm -> { mm | deepLink = Nothing })
                    , Nav.pushUrl model.key (pathForOffset newOffset model.now)
                    )

            OpenRules ->
                ( { model | rulesOpen = True }, Cmd.none )

            CloseRules ->
                ( { model | rulesOpen = False }, Cmd.none )

            Share ->
                if not (isGameEnded model) then
                    ( model, Cmd.none )

                else
                    ( { model | notice = Nothing }, share (shareText model) )

            Shared status ->
                case status of
                    "copiato" ->
                        ( { model | notice = Just "Risultato copiato negli appunti ✓" }, Cmd.none )

                    "errore" ->
                        ( { model | notice = Just "Condivisione non riuscita 😕" }, Cmd.none )

                    _ ->
                        -- "condiviso" or "annullato": nothing to report
                        ( { model | notice = Nothing }, Cmd.none )

            NoOp ->
                ( model, Cmd.none )


confirmGuess : Model -> Model
confirmGuess model =
    let
        matched =
            rematch model.current model.solution
    in
    { model | current = [], guesses = model.guesses ++ [ matched ], notice = Nothing }


{-| The day counter and the secret word depend on `now`, so every time the
clock arrives recompute them, consuming a deep link if one is pending and
keeping `dayOffset` inside the valid range `[-currentDays, 0]`.
-}
updateTime : Time.Posix -> Model -> Model
updateTime t model =
    let
        currentDays =
            max 0 (daysSinceStart t)

        offset =
            case model.deepLink of
                Just days ->
                    clampInt (negate currentDays) 0 (days - currentDays)

                Nothing ->
                    clampInt (negate currentDays) 0 model.dayOffset

        stamp =
            dayPosix (currentDays + offset)
    in
    { model
        | now = t
        , dayOffset = offset
        , deepLink = Nothing
        , timestamp = stamp
        , solution = String.toList (getSecretWord stamp)
    }


{-| Switch to another day (practice mode): reset the game and recompute the
secret word for that day.
-}
shiftTo : Int -> Model -> Model
shiftTo offset model =
    let
        stamp =
            dayPosix (max 0 (daysSinceStart model.now) + offset)
    in
    { model
        | dayOffset = offset
        , timestamp = stamp
        , solution = String.toList (getSecretWord stamp)
        , guesses = []
        , current = []
        , notice = Nothing
    }



--- DATES
-- Days are counted since the start of the game (inizio, 2022-01-03);
-- `dayPosix` maps such a day index back to a timestamp at UTC noon, so
-- calendar conversions never sit on a day boundary.


dayPosix : Int -> Time.Posix
dayPosix days =
    Time.millisToPosix ((epochDayStart + days) * 86400000 + 43200000)


{-| Days since 1970-01-01 for a civil date (Howard Hinnant's algorithm).
Valid for years >= 0 with these (non-negative) integer divisions.
-}
civilDays : Int -> Int -> Int -> Int
civilDays y m d =
    let
        yy =
            if m <= 2 then
                y - 1

            else
                y

        era =
            (if yy >= 0 then yy else yy - 399) // 400

        yoe =
            yy - era * 400

        doy =
            (153 * (m + (if m > 2 then -3 else 9)) + 2) // 5 + d - 1

        doe =
            yoe * 365 + yoe // 4 - yoe // 100 + doy
    in
    era * 146097 + doe - 719468


epochDayStart : Int
epochDayStart =
    civilDays 2022 1 3


{-| Parse "/YYYY-MM-DD" into days since inizio, without needing the clock;
used at init. The root path yields Nothing (today, no deep link); invalid
paths as well.
-}
daysFromPath : String -> Maybe Int
daysFromPath path =
    case String.split "/" path |> List.filter (\s -> s /= "") of
        [ segment ] ->
            case String.split "-" segment of
                [ a, b, c ] ->
                    case List.filterMap String.toInt [ a, b, c ] of
                        [ y, mo, d ] ->
                            if 2000 <= y && y <= 2100 && 1 <= mo && mo <= 12 && 1 <= d && d <= 31 then
                                Just (max 0 (civilDays y mo d - epochDayStart))

                            else
                                Nothing

                        _ ->
                            Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


{-| Like daysFromPath but relative to today's day number, yielding a
`dayOffset` in `[-currentDays, 0]`.
-}
offsetFromPath : String -> Int -> Maybe Int
offsetFromPath path currentDays =
    case String.split "/" path |> List.filter (\s -> s /= "") of
        [] ->
            Just 0

        _ ->
            daysFromPath path
                |> Maybe.andThen
                    (\days ->
                        if days <= max 0 currentDays then
                            Just (days - max 0 currentDays)

                        else
                            Nothing
                    )


pathForOffset : Int -> Time.Posix -> String
pathForOffset offset now =
    if offset == 0 then
        "/"

    else
        "/" ++ toUtcDate (dayPosix (max 0 (daysSinceStart now) + offset))



--- RESULT SHARING


shareText : Model -> String
shareText model =
    let
        outcome =
            if isGameWon model then
                String.fromInt (List.length model.guesses) ++ "/6"

            else
                "✗"

        head =
            "Parolelm N. "
                ++ String.fromInt (daysSinceStart model.timestamp)
                ++ (if model.dayOffset < 0 then
                        " (" ++ toUtcDate model.timestamp ++ ", pratica)"

                    else
                        "")
                ++ " "
                ++ outcome

        grid =
            model.guesses
                |> List.map (List.map emojiFor >> String.concat)
                |> String.join "\n"
    in
    head ++ "\n\n" ++ grid


emojiFor : MatchedChar -> String
emojiFor m =
    case m of
        Exact _ ->
            "🟦"

        Present _ ->
            "🟪"

        Missing _ ->
            "⬛"

        Unknown _ ->
            "⬜"



--- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    -- Let's decode the `key` field as a string, then try to decode
    -- the string and see if it is a valid character: if the character is invalid,
    -- the decoding should fail and no message shall be send: only Enter,
    -- Backspace, Escape and letters are valid.
    -- onResize keeps the layout in sync with mobile browsers that shrink the
    -- viewport when the URL bar shows or hides.
    Sub.batch
        [ Browser.Events.onKeyDown (Decode.andThen decodeKey (Decode.field "key" Decode.string))
        , Browser.Events.onResize ViewportResized
        , shared Shared
        ]



-- Take a string and returns a decoder: it will succeed for Enter, Backspace,
-- Escape and ASCII alphas, but fail for anything else


decodeKey : String -> Decode.Decoder Msg
decodeKey str =
    case str of
        "Enter" ->
            Decode.succeed Confirm

        "Backspace" ->
            Decode.succeed Backspace

        "Escape" ->
            Decode.succeed CloseRules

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
    , subH : Int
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
            clampInt 26 32 (vp.height // 23)

        subH =
            16

        noticeH =
            clampInt 32 48 (vp.height // 15)

        -- Whatever is left of the viewport height goes to the board, which
        -- must host 6 rows of square tiles
        boardAvailH =
            vp.height - headerH - subH - noticeH - keyboardH - 2 * pad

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
    , headerFont = clampInt 12 17 (headerH * 3 // 5)
    , subH = subH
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
            (el [ width fill, height fill, inFront (viewModal model) ] (viewApp model))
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
        , viewDateLine model m
        , viewGridArea model m
        , viewNoticeArea model m
        , viewKeyboardArea model m
        ]



--- HEADER


viewHeader : Model -> Metrics -> Element Msg
viewHeader model m =
    row
        [ width fill
        , height (px m.headerH)
        , bgDarkGray
        , Font.color colorWhite
        , Font.size m.headerFont
        , Font.bold
        , paddingXY m.pad 0
        ]
        [ el [ width (fillPortion 1) ]
            (row [ spacing 5 ]
                [ viewDayButton model "◀" -1
                , viewDayButton model "▶" 1
                ]
            )
        , el [ width (fillPortion 1) ] (el [ centerX ] (text "PAROLELM"))
        , el [ width (fillPortion 1) ]
            (el [ alignRight, Border.color colorDim, Border.width 1, Border.rounded 5, paddingXY 10 1, Ev.onClick OpenRules ]
                (text "?")
            )
        ]


viewDayButton : Model -> String -> Int -> Element Msg
viewDayButton model label delta =
    let
        currentDays =
            max 0 (daysSinceStart model.now)

        enabled =
            if delta > 0 then
                model.dayOffset < 0

            else
                model.dayOffset > negate currentDays

        color =
            if enabled then
                colorWhite

            else
                colorDim
    in
    el
        [ Border.color colorDim
        , Border.width 1
        , Border.rounded 5
        , paddingXY 8 1
        , Font.color color
        , if enabled then
            Ev.onClick (DayShift delta)

          else
            Border.color colorDim
        ]
        (text label)


viewDateLine : Model -> Metrics -> Element Msg
viewDateLine model m =
    let
        base =
            "N. "
                ++ String.fromInt (daysSinceStart model.timestamp)
                ++ " · "
                ++ toUtcDate model.timestamp

        full =
            if model.dayOffset < 0 then
                base ++ " · pratica (UTC)"

            else
                base ++ " (UTC)"
    in
    el
        [ width fill
        , height (px m.subH)
        , bgDarkGray
        , Font.color colorGray
        , Font.size 12
        ]
        (el [ centerX ] (text full))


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



--- NOTICE BAND (feedback, end-game message, share button)


viewNoticeArea : Model -> Metrics -> Element Msg
viewNoticeArea model m =
    let
        txt =
            bandText model

        -- Shrink the font for long sentences so the message still fits on
        -- one line on a narrow phone; wrapping is the fallback.
        shareReserve =
            if isGameEnded model then
                110

            else
                0

        availW =
            model.viewport.width - 2 * m.pad - shareReserve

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
        (el [ centerX, centerY ]
            (row [ spacing 10 ]
                [ el
                    [ centerY
                    , Font.center
                    , Font.color colorWhite
                    , Font.size size
                    , Font.bold
                    ]
                    (text txt)
                , (if isGameEnded model then
                    el
                        [ centerY
                        , bgSpecialKey
                        , Font.color colorWhite
                        , Font.size (clampInt 12 18 (size - 2))
                        , Border.rounded 6
                        , paddingXY 9 4
                        , Ev.onClick Share
                        ]
                        (text "Condividi")

                  else
                    text ""
                  )
                ]
            )
        )


bandText : Model -> String
bandText model =
    case model.notice of
        Just n ->
            n

        Nothing ->
            if isGameWon model then
                "YAY 🎉"

            else if isGameEnded model then
                -- Reveal the word on a loss: it is public anyway tomorrow
                "Oh noes 🥺 — la parola era " ++ String.fromList model.solution

            else if model.dayOffset < 0 then
                "Modo pratica — rigioca una parola del passato"

            else
                ""



--- RULES MODAL


viewModal : Model -> Element Msg
viewModal model =
    if not model.rulesOpen then
        Element.none

    else
        -- The dark strips above and below the panel tap away the modal; the
        -- panel itself carries no close handler, so clicks inside it cannot
        -- bubble to a close target (elm-ui 1.1.8 events have no
        -- stopPropagation option). Esc and the button close it as well.
        el
            [ width fill
            , height fill
            , Background.color (Element.rgba 0 0 0 0.72)
            ]
            (column [ width fill, height fill ]
                [ el [ width fill, height (fillPortion 2), Ev.onClick CloseRules ] Element.none
                , el
                    [ centerX
                    , width (fill |> maximum 380)
                    , padding 16
                    , Background.color colorPanel
                    , Border.rounded 12
                    , Border.color colorDim
                    , Border.width 1
                    , Font.color colorWhite
                    ]
                    (column [ width fill, spacing 10 ] rulesContent)
                , el [ width fill, height (fillPortion 3), Ev.onClick CloseRules ] Element.none
                ]
            )


rulesContent : List (Element Msg)
rulesContent =
    let
        mini =
            24

        example =
            rematch [ 'A', 'M', 'A', 'C', 'A' ] [ 'C', 'A', 'D', 'D', 'E' ]

        legend bg ch label =
            row [ spacing 8, width fill ]
                [ el [ centerY ] (exampleTile mini bg ch)
                , el [ centerY, width fill, Font.size 14 ] (text label)
                ]
    in
    [ el [ Font.size 20, Font.bold ] (text "Come si gioca")
    , flow "Indovina la parola del giorno in 6 tentativi. Ogni tentativo deve essere una parola italiana di 5 lettere presente nel vocabolario."
    , paragraph [ width fill, Font.size 15, Font.bold ] [ text "Esempio: tentativo AMACA con parola CADDE" ]
    , row [ spacing 5 ] (List.map (\match -> exampleTile mini (tileBgOf match) (tileChar match)) example)
    , legend bgPresent 'A' "c'è nella parola, ma in un'altra posizione"
    , legend bgExact 'D' "c'è ed è al posto giusto"
    , legend bgMissing 'M' "non c'è nella parola"
    , flow "Una parola nuova ogni giorno, a mezzanotte UTC. Con ◀ ▶ puoi rigiocare le parole dei giorni passati (modalità pratica), e con Condividi puoi pubblicare il risultato."
    , el [ centerX, Font.bold, Font.size 16, bgSpecialKey, Font.color colorWhite, Border.rounded 6, paddingXY 14 6, Ev.onClick CloseRules ]
        (text "Ho capito!")
    ]


{-| Wrapping body copy: elm-ui only wraps text inside a paragraph container.
-}
flow : String -> Element Msg
flow s =
    paragraph [ width fill, Font.size 15 ] [ text s ]


tileBgOf : MatchedChar -> Attribute Msg
tileBgOf m =
    tileBgColor (FilledTile m)


exampleTile : Int -> Attribute Msg -> Char -> Element Msg
exampleTile size bg ch =
    el
        [ width (px size)
        , height (px size)
        , Border.color colorDim
        , Border.width 2
        , Border.rounded 4
        , bg
        ]
        (el [ centerX, centerY, Font.color colorWhite, Font.size (size * 2 // 3), Font.bold ]
            (text (String.fromChar ch))
        )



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
        , Border.rounded 6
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
        , Border.rounded 6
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


colorDim =
    rgb255 110 110 110


colorPanel =
    rgb255 40 40 40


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


bgMissing =
    Background.color colorDarkGray


bgSpecialKey =
    Background.color colorAkiBlue



--- EOF
