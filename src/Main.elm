port module Main exposing (main)

import Browser
import Browser.Events
import Browser.Navigation as Nav
import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Events as Ev
import Element.Font as Font
import Element.Keyed as Keyed
import Html.Attributes
import Json.Decode as Decode
import Json.Encode as Encode
import Process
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


{-| Persistence: the saved JSON blob arrives once at boot through `loadState`
and every change goes back out through `saveState`; index.html maps it to
localStorage.
-}
port saveState : String -> Cmd msg


port loadState : (String -> msg) -> Sub msg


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
    , clock : Time.Posix
    , timestamp : Time.Posix
    , dayOffset : Int
    , deepLink : Maybe Int
    , viewport : Viewport
    , notice : Maybe String
    , modal : Modal
    , stats : Stats
    , flip : Bool
    , slide : Int
    , key : Nav.Key
    , url : Url
    }


type Modal
    = NoModal
    | Rules
    | Results
    | Closing Modal


{-| Lifetime stats, persisted in localStorage (see tools notes in the
README). `lastDay`/`lastWin` drive the streak chain.
-}
type alias Stats =
    { played : Int
    , wins : Int
    , streak : Int
    , maxStreak : Int
    , dist : List Int
    , lastDay : Int
    , lastWin : Bool
    }


statsZero : Stats
statsZero =
    { played = 0, wins = 0, streak = 0, maxStreak = 0, dist = [ 0, 0, 0, 0, 0, 0 ], lastDay = -1, lastWin = False }


init : Viewport -> Url -> Nav.Key -> ( Model, Cmd Msg )
init viewport url key =
    ( { guesses = []
      , current = []
      , solution = [ 'A', 'M', 'I', 'C', 'Y' ]
      , now = Time.millisToPosix 0
      , clock = Time.millisToPosix 0
      , timestamp = dayPosix 0
      , dayOffset = 0
      , deepLink = daysFromPath url.path
      , viewport = viewport
      , notice = Nothing
      , modal = NoModal
      , stats = statsZero
      , flip = False
      , slide = 0
      , key = key
      , url = url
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
    | Tick Time.Posix
    | ViewportResized Int Int
    | UrlChanged Url
    | DayShift Int
    | GoToday
    | OpenRules
    | OpenResults
    | ShowSheet
    | CloseModal
    | ModalGone
    | ToggleFlip
    | Share
    | Shared String
    | StateLoaded String
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    -- While a modal is open the game is frozen: only the modal itself and
    -- infrastructure messages are handled.
    if model.modal /= NoModal then
        case msg of
            CloseModal ->
                startClosing model

            OpenRules ->
                ( { model | modal = Rules }, Cmd.none )

            OpenResults ->
                ( { model | modal = Results }, Cmd.none )

            ModalGone ->
                ( finishClosing model, Cmd.none )

            Share ->
                -- Allowed while the results sheet is open: its Condividi
                -- button is the main share path on phones.
                ( { model | notice = Nothing }, share (sharePayload model) )

            ViewportResized width height ->
                ( { model | viewport = Viewport width height }, Cmd.none )

            QueryTime t ->
                ( updateTime t model, Cmd.none )

            Tick t ->
                ( { model | clock = t }, Cmd.none )

            Shared status ->
                ( sharedResult status model, Cmd.none )

            StateLoaded json ->
                let
                    restored =
                        applySaved json model
                in
                ( restored, saveState (encodeState restored) )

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
                    let
                        played =
                            confirmGuess model

                        -- Today's finished game counts in the lifetime
                        -- stats and pops the results sheet once the reveal
                        -- wave has played (Wordle lets the flip finish
                        -- before the sheet covers the board); practice
                        -- days stay local to the day.
                        ( final, cmd ) =
                            if isGameEnded played && model.dayOffset == 0 then
                                let
                                    newStats =
                                        scoreGame played

                                    newModel =
                                        { played | stats = newStats }
                                in
                                ( newModel
                                , Cmd.batch
                                    [ saveState (encodeState newModel)
                                    , Task.perform (always ShowSheet) (Process.sleep 1100)
                                    ]
                                )

                            else
                                ( played, Cmd.none )
                    in
                    ( final, cmd )

            Backspace ->
                -- Remove last character from current, as long as the game runs
                if isGameEnded model then
                    ( model, Cmd.none )

                else
                    ( { model | current = List.take (List.length model.current - 1) model.current, notice = Nothing }, Cmd.none )

            QueryTime t ->
                ( updateTime t model, Cmd.none )

            Tick t ->
                ( { model | clock = t }, Cmd.none )

            ViewportResized width height ->
                ( { model | viewport = Viewport width height }, Cmd.none )

            UrlChanged url ->
                -- Fires on back/forward and on our own pushUrl: keep the day
                -- and the stored url in sync (shareText builds links from it).
                let
                    withUrl =
                        { model | url = url }
                in
                case offsetFromPath url.path (daysSinceStart model.now) of
                    Just offset ->
                        if offset == model.dayOffset then
                            ( withUrl, Cmd.none )

                        else
                            ( shiftTo offset withUrl |> (\mm -> { mm | deepLink = Nothing, slide = 0 }), Cmd.none )

                    Nothing ->
                        ( withUrl, Cmd.none )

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
                    ( shiftTo newOffset model
                        |> (\mm -> { mm | deepLink = Nothing, slide = newOffset - model.dayOffset })
                    , Nav.pushUrl model.key (pathForOffset newOffset model.now)
                    )

            GoToday ->
                ( shiftTo 0 model |> (\mm -> { mm | deepLink = Nothing, slide = -model.dayOffset })
                , Nav.pushUrl model.key "/"
                )

            OpenRules ->
                ( { model | modal = Rules }, Cmd.none )

            OpenResults ->
                ( { model | modal = Results }, Cmd.none )

            ShowSheet ->
                -- Scheduled when today's game ends; skipped if the player
                -- meanwhile opened some modal or moved to another day.
                if isGameEnded model && model.modal == NoModal then
                    ( { model | modal = Results }, Cmd.none )

                else
                    ( model, Cmd.none )

            CloseModal ->
                startClosing model

            ModalGone ->
                ( finishClosing model, Cmd.none )

            ToggleFlip ->
                ( { model | flip = not model.flip }, saveState (encodeState model) )

            Share ->
                if not (isGameEnded model) then
                    ( model, Cmd.none )

                else
                    ( { model | notice = Nothing }, share (sharePayload model) )

            Shared status ->
                ( sharedResult status model, Cmd.none )

            StateLoaded json ->
                ( applySaved json model, Cmd.none )

            NoOp ->
                ( model, Cmd.none )


{-| Begin the close animation: the modal stays mounted one more beat
(CSS .fade-out/.sink) and ModalGone removes it after 200ms.
-}
startClosing : Model -> ( Model, Cmd Msg )
startClosing model =
    case model.modal of
        NoModal ->
            ( model, Cmd.none )

        Closing _ ->
            ( model, Cmd.none )

        m ->
            ( { model | modal = Closing m }, Task.perform (always ModalGone) (Process.sleep 200) )


{-| Remove a closing modal; a stray ModalGone (e.g. the timer fired while a
new modal was opened) must not close anything else.
-}
finishClosing : Model -> Model
finishClosing model =
    case model.modal of
        Closing _ ->
            { model | modal = NoModal }

        _ ->
            model


sharedResult : String -> Model -> Model
sharedResult status model =
    case status of
        "copiato" ->
            { model | notice = Just "Risultato copiato negli appunti ✓" }

        "copiato-immagine" ->
            { model | notice = Just "Immagine copiata negli appunti ✓" }

        "immagine-scaricata" ->
            { model | notice = Just "Immagine salvata sul dispositivo ✓" }

        "errore" ->
            { model | notice = Just "Condivisione non riuscita 😕" }

        _ ->
            -- "condiviso" or "annullato": nothing to report
            { model | notice = Nothing }


confirmGuess : Model -> Model
confirmGuess model =
    let
        matched =
            rematch model.current model.solution
    in
    { model | current = [], guesses = model.guesses ++ [ matched ], notice = Nothing }


{-| Fold the finished game of the day into the lifetime stats. A day counts
once (`lastDay` guard); a win keeps the streak alive when the previous win
was yesterday, otherwise it restarts at 1.
-}
scoreGame : Model -> Stats
scoreGame model =
    let
        s =
            model.stats

        day =
            daysSinceStart model.timestamp

        won =
            isGameWon model

        streak =
            if won then
                if s.lastDay == day - 1 && s.lastWin then
                    s.streak + 1

                else
                    1

            else
                0

        n =
            List.length model.guesses - 1

        dist =
            if won && n >= 0 && n < 6 then
                setNth n ((+) 1) s.dist

            else
                s.dist
    in
    if s.lastDay == day then
        s

    else
        { s
            | played = s.played + 1
            , wins = s.wins + (if won then 1 else 0)
            , streak = streak
            , maxStreak = max s.maxStreak streak
            , dist = dist
            , lastDay = day
            , lastWin = won
        }


setNth : Int -> (Int -> Int) -> List Int -> List Int
setNth i f xs =
    List.indexedMap (\j v -> if j == i then f v else v) xs



--- PERSISTENCE


encodeState : Model -> String
encodeState model =
    Encode.encode 0 <|
        Encode.object
            [ ( "played", Encode.int model.stats.played )
            , ( "wins", Encode.int model.stats.wins )
            , ( "streak", Encode.int model.stats.streak )
            , ( "max", Encode.int model.stats.maxStreak )
            , ( "dist", Encode.list Encode.int model.stats.dist )
            , ( "lastDay", Encode.int model.stats.lastDay )
            , ( "lastWin", Encode.bool model.stats.lastWin )
            , ( "flip", Encode.bool model.flip )
            ]


decodeState : Decode.Decoder ( Stats, Bool )
decodeState =
    Decode.map2 Tuple.pair
        (Decode.map7 Stats
            (Decode.field "played" Decode.int)
            (Decode.field "wins" Decode.int)
            (Decode.field "streak" Decode.int)
            (Decode.field "max" Decode.int)
            (Decode.field "dist" (Decode.list Decode.int))
            (Decode.field "lastDay" Decode.int)
            (Decode.field "lastWin" Decode.bool)
        )
        (Decode.field "flip" Decode.bool)


applySaved : String -> Model -> Model
applySaved json model =
    case Decode.decodeString decodeState json of
        Ok ( stats, flip ) ->
            { model | stats = stats, flip = flip }

        Err _ ->
            model



--- CLOCK


{-| Seconds until the next UTC midnight, when the word of the day changes.
-}
secondsToMidnight : Time.Posix -> Int
secondsToMidnight t =
    let
        millis =
            Time.posixToMillis t

        dayMillis =
            86400000
    in
    -- integer division, safe for our range
    (dayMillis - remainderBy dayMillis millis) // 1000


nextWordText : Time.Posix -> String
nextWordText clock =
    let
        s =
            secondsToMidnight clock

        h =
            s // 3600

        m =
            remainderBy 60 (s // 60)

        sec =
            remainderBy 60 s
    in
    "Nuova parola tra " ++ String.fromInt h ++ "h " ++ pad2 m ++ "m " ++ pad2 sec ++ "s"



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
        , clock = t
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



--- RESULT SHARING


{-| Absolute link to the puzzle being played: today's is the site root,
past days keep their permanent `/YYYY-MM-DD` address. `UrlChanged` keeps
`model.url` in sync, so this reflects where the app is really served from
(uordel.it, the mesh host, or a dev loopback).
-}
dayLink : Model -> String
dayLink model =
    let
        -- 0.19.1 cannot parse a multiline record update whose base is a
        -- dotted expression (model.url), so bind it first.
        base =
            model.url
    in
    Url.toString
        { base
            | path = pathForOffset model.dayOffset model.now
            , query = Nothing
            , fragment = Nothing
        }


shareText : Model -> String
shareText model =
    let
        outcome =
            if isGameWon model then
                String.fromInt (List.length model.guesses) ++ "/6"

            else
                "✗"

        head =
            "Parlelm N. "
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
    head ++ "\n\n" ++ grid ++ "\n\n" ++ dayLink model


{-| JSON for the share port: the text payload, plus the material the JS
side needs to draw a share image on desktop (see the share handler in
index.html). Verdict codes: 2 exact, 1 present, 0 missing.
-}
sharePayload : Model -> String
sharePayload model =
    Encode.encode 0 <|
        Encode.object
            [ ( "text", Encode.string (shareText model) )
            , ( "url", Encode.string (dayLink model) )
            , ( "subtitle"
              , Encode.string <|
                    "N. "
                        ++ String.fromInt (daysSinceStart model.timestamp)
                        ++ (if model.dayOffset < 0 then
                                " · pratica"

                            else
                                "")
                        ++ " · "
                        ++ (if isGameWon model then
                                String.fromInt (List.length model.guesses) ++ "/6"

                            else
                                "✗ " ++ String.fromList model.solution
                           )
              )
            , ( "rows"
              , Encode.list
                    (\row ->
                        Encode.object
                            [ ( "word"
                              , Encode.string (String.fromList (List.map tileChar row))
                              )
                            , ( "v", Encode.list Encode.int (List.map verdictCode row) )
                            ]
                    )
                    model.guesses
              )
            ]


verdictCode : MatchedChar -> Int
verdictCode m =
    case m of
        Exact _ ->
            2

        Present _ ->
            1

        Missing _ ->
            0

        Unknown _ ->
            0


emojiFor : MatchedChar -> String
emojiFor m =
    case m of
        Exact _ ->
            "🟦"

        Present _ ->
            "🟧"

        Missing _ ->
            "⬛"

        Unknown _ ->
            "⬜"



--- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    -- Key decoding: only Enter, Backspace, Escape and letters pass, anything
    -- else fails the decoder and sends nothing. onResize keeps the layout in
    -- sync with mobile URL bars; Tick drives the next-word countdown.
    Sub.batch
        [ Browser.Events.onKeyDown (Decode.andThen decodeKey (Decode.field "key" Decode.string))
        , Browser.Events.onResize ViewportResized
        , shared Shared
        , loadState StateLoaded
        , Time.every 1000 Tick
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
            Decode.succeed CloseModal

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
    , btn : Int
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
            clampInt 38 46 (vp.height // 18)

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
    , headerFont = clampInt 13 18 (headerH - 22)
    , btn = headerH - 8
    , subH = subH
    , noticeH = noticeH
    , noticeFont = clampInt 12 22 (noticeH * 3 // 5)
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
    { title = "Parlelm"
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

        head =
            [ viewHeader model m
            , viewDateLine model m
            ]

        board =
            viewGridArea model m

        band =
            viewNoticeArea model m

        keyboard =
            viewKeyboardArea model m

        -- In flip mode the keyboard moves to the top for one-handed use,
        -- mirroring the board/band stack (Wordle's "flip").
        rest =
            if model.flip then
                [ keyboard, band, board ]

            else
                [ board, band, keyboard ]
    in
    column [ width fill, height fill ] (head ++ rest)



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
        , Border.widthEach { top = 0, right = 0, bottom = 1, left = 0 }
        , Border.color headerEdge
        ]
        [ el [ width (fillPortion 1) ]
            (row [ spacing 6 ]
                ([ dayStepper model m ]
                    ++ (if model.dayOffset < 0 then
                            [ todayChip m ]

                        else
                            []
                       )
                )
            )
        , el [ width (fillPortion 1) ]
            (el [ centerX ]
                -- in practice mode the "oggi" chip takes the space, so the
                -- wordmark steps back and only the tile mark stays
                (viewLogo (vpWide model && model.dayOffset == 0))
            )
        , el [ width (fillPortion 1) ]
            (row [ alignRight, spacing 6 ]
                [ headerButton m False viewChartIcon OpenResults
                , headerButton m model.flip (text "⇅") ToggleFlip
                , headerButton m False (text "?") OpenRules
                ]
            )
        ]


vpWide : Model -> Bool
vpWide model =
    model.viewport.width >= 380


{-| The four corner tiles of a five-square board: the wordmark's buddy.
The word itself only shows when there is room for it.
-}
viewLogo : Bool -> Element Msg
viewLogo showWord =
    row [ spacing 6 ]
        ([ row [ spacing 2, centerY ]
            [ logoSq bgPresent
            , logoSq bgExact
            , logoSq bgWhite
            , logoSq bgSpecialKey
            ]
         ]
            ++ (if showWord then
                    [ text "PARLELM" ]

                else
                    []
               )
        )


logoSq : Attribute Msg -> Element Msg
logoSq bg =
    el [ width (px 7), height (px 7), Border.rounded 2, bg ] Element.none


viewChartIcon : Element Msg
viewChartIcon =
    row [ spacing 2 ]
        [ iconBar 5
        , iconBar 9
        , iconBar 13
        ]


iconBar : Int -> Element Msg
iconBar h =
    el [ width (px 3), height (px h), Background.color colorWhite, Border.rounded 1 ] Element.none


uiBtn : Attribute msg
uiBtn =
    htmlAttribute (Html.Attributes.class "ptr")


{-| Square header control: every header button (stats, flip, rules) has
the exact same size and style; `active` renders the "on" state of a
toggle in a neutral bright fill, so verdict colors stay exclusive.
-}
headerButton : Metrics -> Bool -> Element Msg -> Msg -> Element Msg
headerButton m active content msg =
    el
        [ width (px m.btn)
        , height (px m.btn)
        , centerY
        , Background.color (if active then controlOn else controlBg)
        , Border.width 1
        , Border.color headerEdge
        , Border.rounded 9
        , uiBtn
        , Ev.onClick msg
        ]
        (el [ centerX, centerY ] content)


{-| ◀ ▶ as a single segmented control: the two halves share one rounded
frame, so they read as one day stepper rather than loose chips.
-}
dayStepper : Model -> Metrics -> Element Msg
dayStepper model m =
    row
        [ height (px m.btn)
        , Background.color controlBg
        , Border.width 1
        , Border.color headerEdge
        , Border.rounded 9
        ]
        [ stepButton model m "◀" -1
        , el [ width (px 1), height (px (m.btn - 14)), centerY, Background.color headerEdge ] Element.none
        , stepButton model m "▶" 1
        ]


stepButton : Model -> Metrics -> String -> Int -> Element Msg
stepButton model m glyph delta =
    let
        currentDays =
            max 0 (daysSinceStart model.now)

        enabled =
            if delta > 0 then
                model.dayOffset < 0

            else
                model.dayOffset > negate currentDays

        base =
            [ width (px m.btn)
            , height fill
            , Font.color (if enabled then colorWhite else colorDim)
            , Font.size (clampInt 12 16 (m.btn - 16))
            ]
    in
    if enabled then
        el (base ++ [ uiBtn, Ev.onClick (DayShift delta) ])
            (el [ centerX, centerY ] (text glyph))

    else
        el base
            (el [ centerX, centerY ] (text glyph))


{-| "oggi" chip shown in practice mode: same height as the stepper so the
toolbar row stays visually aligned.
-}
todayChip : Metrics -> Element Msg
todayChip m =
    el
        [ height (px m.btn)
        , centerY
        , paddingXY 10 0
        , Background.color controlBg
        , Border.width 1
        , Border.color headerEdge
        , Border.rounded 9
        , Font.size 13
        , Font.color colorWhite
        , uiBtn
        , Ev.onClick GoToday
        ]
        (el [ centerY ] (text "oggi"))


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
    el
        [ width fill
        , height (px m.noticeH)
        , bgDarkGray
        ]
        (el [ centerX, centerY ] (viewToast model m))


viewToast : Model -> Metrics -> Element Msg
viewToast model m =
    let
        txt =
            bandText model

        -- Shrink the font for long sentences so the toast still fits on one
        -- line on a narrow phone; wrapping is the fallback.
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
    if String.isEmpty txt then
        row [ spacing 10 ]
            [ if isGameEnded model then
                viewShareButton size

              else
                text ""
            ]

    else
        row [ spacing 10 ]
            [ -- keyed by its text: a new message replaces the node, so the
              -- .toastin pop-in plays again for every notice
              Keyed.el
                [ centerY
                , htmlAttribute (Html.Attributes.class "toastin")
                ]
                ( "toast-" ++ txt
                , el
                    [ Font.center
                    , Font.color colorWhite
                    , Font.size size
                    , Font.bold
                    , Background.color colorPanel
                    , Border.rounded 8
                    , Border.color colorDim
                    , Border.width 1
                    , paddingXY 10 4
                    ]
                    (text txt)
                )
            , if isGameEnded model then
                viewShareButton size

              else
                text ""
            ]


viewShareButton : Int -> Element Msg
viewShareButton size =
    el
        [ centerY
        , bgAccent
        , Font.color colorBlack
        , Font.size (clampInt 12 18 (size - 2))
        , Border.rounded 8
        , paddingXY 12 6
        , uiBtn
        , Ev.onClick Share
        ]
        (text "Condividi")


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



--- MODALS


viewModal : Model -> Element Msg
viewModal model =
    case model.modal of
        NoModal ->
            Element.none

        Closing NoModal ->
            Element.none

        Closing (Closing _) ->
            Element.none

        Closing inner ->
            modalShell True (modalBody inner model)

        Rules ->
            modalShell False (modalBody Rules model)

        Results ->
            modalShell False (modalBody Results model)


{-| The panel content of each modal, shared by the open and closing states.
-}
modalBody : Modal -> Model -> List (Element Msg)
modalBody modal model =
    case modal of
        Rules ->
            rulesContent

        Results ->
            resultsContent model

        _ ->
            []


modalShell : Bool -> List (Element Msg) -> Element Msg
modalShell closing content =
    -- The dark strips above and below the panel tap away the modal; the
    -- panel itself carries no close handler, so clicks inside it cannot
    -- bubble to a close target (elm-ui 1.1.8 events have no
    -- stopPropagation option). Esc and the ✕ close it as well.
    el
        [ width fill
        , height fill
        , Background.color (Element.rgba 0 0 0 0.72)
        , htmlAttribute (Html.Attributes.class (if closing then "fade-out" else "fade"))
        ]
        (column [ width fill, height fill ]
            [ el [ width fill, height (fillPortion 2), Ev.onClick CloseModal ] Element.none
            , el
                [ centerX
                , width (fill |> maximum 380)
                , padding 16
                , Background.color colorPanel
                , Border.rounded 12
                , Border.color colorDim
                , Border.width 1
                , Font.color colorWhite
                , htmlAttribute (Html.Attributes.class (if closing then "sink" else "rise"))
                ]
                (column [ width fill, spacing 10 ] content)
            , el [ width fill, height (fillPortion 3), Ev.onClick CloseModal ] Element.none
            ]
        )


modalTitle : String -> Element Msg
modalTitle t =
    row [ width fill ]
        [ el
            [ Font.size 24
            , Font.bold
            , htmlAttribute (Html.Attributes.style "letter-spacing" "0.05em")
            ]
            (text t)
        , el
            [ alignRight
            , width (px 32)
            , height (px 32)
            , centerY
            , Background.color controlBg
            , Border.width 1
            , Border.color headerEdge
            , Border.rounded 9
            , Font.color colorWhite
            , Font.size 14
            , uiBtn
            , Ev.onClick CloseModal
            ]
            (el [ centerX, centerY ] (text "✕"))
        ]


rulesContent : List (Element Msg)
rulesContent =
    let
        mini =
            24

        example =
            rematch [ 'A', 'M', 'A', 'C', 'A' ] [ 'C', 'A', 'D', 'D', 'E' ]

        legend bg ink ch label =
            row [ spacing 8, width fill ]
                [ el [ centerY ] (exampleTile mini bg ink ch)
                , paragraph [ centerY, width fill, Font.size 14 ] [ text label ]
                ]
    in
    [ modalTitle "Come si gioca"
    , flow "Indovina la parola del giorno in 6 tentativi. Ogni tentativo deve essere una parola italiana di 5 lettere presente nel vocabolario."
    , paragraph [ width fill, Font.size 15, Font.bold ] [ text "Esempio: tentativo AMACA con parola CADDE" ]
    , row [ spacing 5 ] (List.map (\match -> exampleTile mini (tileBgOf match) (tileFontColor match) (tileChar match)) example)
    , legend bgPresent colorBlack 'A' "c'è nella parola, ma in un'altra posizione"
    , legend bgExact colorWhite 'D' "c'è ed è al posto giusto"
    , legend bgMissing colorWhite 'M' "non c'è nella parola"
    , flow "Una parola nuova ogni giorno, a mezzanotte UTC. Con ◀ ▶ rigiochi le parole passate (modalità pratica), ⇅ sposta la griglia sotto la tastiera per giocare con una mano, e con Condividi pubblica il risultato."
    , flow "Le statistiche restano su questo dispositivo, non lasciano mai il telefono."
    , el [ centerX, Font.bold, Font.size 16, bgAccent, Font.color colorBlack, Border.rounded 8, paddingXY 16 8, uiBtn, Ev.onClick CloseModal ]
        (text "Gioca!")
    ]


flow : String -> Element Msg
flow s =
    paragraph [ width fill, Font.size 15 ] [ text s ]


resultsContent : Model -> List (Element Msg)
resultsContent model =
    let
        ended =
            isGameEnded model

        today =
            model.dayOffset == 0

        -- hero line: the outcome dominates, with the attempts shown as a
        -- cyan pill (win) or the revealed word (loss)
        outcome =
            if not ended then
                flow ("La partita è in corso — " ++ String.fromInt (List.length model.guesses) ++ "/6 tentativi usati.")

            else if isGameWon model then
                row [ width fill, spacing 10, htmlAttribute (Html.Attributes.class "bigin") ]
                    [ el [ Font.size 28, Font.bold, centerY ] (text "YAY 🎉")
                    , el
                        [ centerY
                        , Background.color colorCyan
                        , Font.color colorBlack
                        , Font.bold
                        , Font.size 15
                        , Border.rounded 6
                        , paddingXY 8 3
                        ]
                        (text (String.fromInt (List.length model.guesses) ++ "/6"))
                    ]

            else
                row [ width fill, spacing 10, htmlAttribute (Html.Attributes.class "bigin") ]
                    [ el [ Font.size 28, Font.bold, centerY ] (text "Oh noes 🥺")
                    , el [ centerY, Font.size 14, Font.color colorGray ]
                        (text ("la parola: " ++ String.toUpper (String.fromList model.solution)))
                    ]

        statsBlock =
            if not today then
                Element.none

            else if model.stats.played == 0 then
                flow "Nessuna partita giocata su questo dispositivo: i risultati della partita di oggi apriranno le tue statistiche."

            else
                viewStats model.stats

        statsShown =
            today && model.stats.played > 0

        distribution =
            if not statsShown then
                Element.none

            else
                viewDistribution model

        -- hairline between the lifetime stats and their distribution
        statsDivider =
            if statsShown then
                el [ width fill, height (px 1), Background.color headerEdge ] Element.none

            else
                Element.none

        practiceNote =
            if today then
                Element.none

            else
                paragraph [ width fill, Font.size 13, Font.color colorGray ]
                    [ text ("Modalità pratica — " ++ toUtcDate model.timestamp ++ ". Questa partita non conta nelle statistiche.") ]

        shareRow =
            row [ width fill, spacing 10 ]
                [ if ended then
                    viewShareButton 16

                  else
                    text ""
                , el [ centerY, Font.size 12, Font.color colorGray ]
                    (text (if today then nextWordText model.clock else ""))
                ]

        -- The share status (copiato/errore) arrives while the sheet covers
        -- the notice band, so show it here as well.
        shareNote =
            case model.notice of
                Just n ->
                    el [ width fill, Font.size 13, Font.color colorGray ] (text n)

                Nothing ->
                    Element.none
    in
    [ modalTitle (if today then "Risultati" else "Pratica")
    , practiceNote
    , outcome
    , statsBlock
    , statsDivider
    , distribution
    , shareRow
    , shareNote
    ]


viewStats : Stats -> Element Msg
viewStats s =
    column [ width fill, spacing 8, htmlAttribute (Html.Attributes.class "stag1") ]
        [ row [ width fill ]
            [ statCell s.played "Partite"
            , statCell (percentWon s) "Vittorie %"
            , statCell s.streak "Serie"
            , statCell s.maxStreak "Record"
            ]
        ]


statCell : Int -> String -> Element Msg
statCell value label =
    el [ width (fillPortion 1) ]
        (column [ centerX, spacing 4 ]
            [ el [ Font.size 26, Font.bold ] (text (String.fromInt value))
            , el [ Font.size 12, Font.color colorGray ] (text label)
            ]
        )


percentWon : Stats -> Int
percentWon s =
    if s.played == 0 then
        0

    else
        s.wins * 100 // s.played


viewDistribution : Model -> Element Msg
viewDistribution model =
    let
        maxd =
            List.maximum model.stats.dist |> Maybe.withDefault 1

        highlight =
            if isGameEnded model && isGameWon model then
                Just (List.length model.guesses)

            else
                Nothing

        bar i count =
            let
                isHi =
                    highlight == Just (i + 1)

                barW =
                    24 + (110 * count) // max 1 maxd

                -- the row's index drives the stagger: bars grow one under
                -- the other, then their counts fade in (CSS .dN/.bvN)
                idx =
                    String.fromInt i
            in
            row [ spacing 6, width fill ]
                [ el [ Font.size 12, Font.color colorGray ] (text (String.fromInt (i + 1)))
                , el
                    [ width (px barW)
                    , height (px 20)
                    , Background.color (if isHi then colorCyan else colorDim)
                    , Border.rounded 4
                    , htmlAttribute (Html.Attributes.classList [ ( "bar", True ), ( "d" ++ idx, True ) ])
                    ]
                    (el
                        [ alignRight, centerY, Font.size 12, Font.color (if isHi then colorBlack else colorWhite), paddingXY 4 0
                        , htmlAttribute (Html.Attributes.class ("barval bv" ++ idx))
                        ]
                        (text (String.fromInt count))
                    )
                ]
    in
    column [ width fill, spacing 4, htmlAttribute (Html.Attributes.class "stag2") ]
        [ el [ Font.size 14, Font.bold ] (text "Distribuzione dei tentativi")
        , column [ spacing 3 ] (List.indexedMap bar model.stats.dist)
        ]


exampleTile : Int -> Attribute Msg -> Color -> Char -> Element Msg
exampleTile size bg ink ch =
    el
        [ width (px size)
        , height (px size)
        , Border.color colorDim
        , Border.width 2
        , Border.rounded 4
        , bg
        ]
        (el [ centerX, centerY, Font.color ink, Font.size (size * 2 // 3), Font.bold ]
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
    -- Keyed by the day: switching days rebuilds this node, and the
    -- directional .slideL/.slideR class makes the board glide in from the
    -- side one moved through.
    Keyed.el
        ([ bgDarkGray, width fill, height fill ] ++ daySlide model.slide)
        ( "day-" ++ toUtcDate model.timestamp
        , el ([ width fill, height fill ] ++ badGuessShake model)
            (column [ centerX, centerY, spacing m.tileGap ]
                (List.map (viewTileRow m) (getWords model))
            )
        )


daySlide : Int -> List (Attribute Msg)
daySlide slide =
    if slide < 0 then
        [ htmlAttribute (Html.Attributes.class "slideL") ]

    else if slide > 0 then
        [ htmlAttribute (Html.Attributes.class "slideR") ]

    else
        []


{-| When a guess is refused the whole board shakes, Wordle-style: the CSS
animation runs when the class appears on the container.
-}
badGuessShake : Model -> List (Attribute Msg)
badGuessShake model =
    case model.notice of
        Just n ->
            if String.startsWith "«" n || String.startsWith "Servono" n then
                [ htmlAttribute (Html.Attributes.class "shake") ]

            else
                []

        Nothing ->
            []


viewTileRow : Metrics -> List Tile -> Element Msg
viewTileRow m word =
    row [ spacing m.tileGap ]
        (word
            |> padRightTake 5 EmptyTile
            |> List.indexedMap (viewTile m)
        )


tileBgColor : Tile -> Attribute msg
tileBgColor tile =
    case tile of
        EmptyTile ->
            bgWhite

        FilledTile match ->
            case match of
                Missing _ ->
                    bgSlate

                Exact _ ->
                    bgExact

                Present _ ->
                    bgPresent

                Unknown _ ->
                    bgGray

        UncheckedTile _ ->
            bgWhite


{-| Borders follow their own fill (or a neutral tone): they must never
suggest a different verdict than the tile's background does.
-}
tileBorderColor : Tile -> Color
tileBorderColor tile =
    case tile of
        EmptyTile ->
            colorGray

        FilledTile match ->
            case match of
                Missing _ ->
                    colorDim

                Exact _ ->
                    colorCyan

                Present _ ->
                    colorAmber

                Unknown _ ->
                    colorGray

        UncheckedTile _ ->
            colorDim


tileFontColor : MatchedChar -> Color
tileFontColor match =
    case match of
        Missing _ ->
            colorWhite

        Exact _ ->
            colorWhite

        Present _ ->
            -- dark ink on amber: the light fill cannot carry white text
            colorBlack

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


tileBgOf : MatchedChar -> Attribute Msg
tileBgOf m =
    tileBgColor (FilledTile m)


viewTile : Metrics -> Int -> Tile -> Element Msg
viewTile m col tile =
    el
        ([ width (px m.tile)
        , height (px m.tile)
        , Border.color (tileBorderColor tile)
        , Border.width 2
        , Border.rounded 6
        , tileBgColor tile
        ]
            ++ tileAnim m tile col
        )
        (viewTileChar m tile)


{-| CSS animation hooks (see static/index.html):
- a letter that has just been typed pops (`.typed`); the older letters of
  the guess keep the class, so only the freshly mounted node animates
- a tile whose verdict landed flips in (`.reveal`) with a per-column wave
  delay (`.dN`); a white scrim (`.scrim`, faded out by its own animation)
  covers the verdict color until the wave reaches that column, so the
  colors seem to spread across the row
-}
tileAnim : Metrics -> Tile -> Int -> List (Attribute Msg)
tileAnim m tile col =
    case tile of
        FilledTile _ ->
            [ htmlAttribute (Html.Attributes.classList [ ( "reveal", True ), ( "d" ++ String.fromInt col, True ) ])
            , inFront (tileScrim m col)
            ]

        UncheckedTile _ ->
            [ htmlAttribute (Html.Attributes.class "typed") ]

        EmptyTile ->
            []


{-| Opaque cover matching the empty-tile look, animated to transparency.
It is drawn a couple of pixels larger than the tile so it also hides the
verdict border until the wave reaches this column.
-}
tileScrim : Metrics -> Int -> Element Msg
tileScrim m col =
    el
        [ width (px (m.tile + 6))
        , height (px (m.tile + 6))
        , Background.color colorWhite
        , Border.color colorGray
        , Border.width 2
        , Border.rounded 8
        -- the inFront wrapper sits inside the tile's 2px border and is a
        -- plain flex box: without these the oversized scrim would be
        -- shrunk to fit and still leave the tile border peeking out
        , htmlAttribute (Html.Attributes.style "flex-shrink" "0")
        , htmlAttribute (Html.Attributes.style "margin" "-3px")
        , htmlAttribute (Html.Attributes.classList [ ( "scrim", True ), ( "d" ++ String.fromInt col, True ) ])
        ]
        Element.none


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
        , htmlAttribute (Html.Attributes.classList [ ( "ptr", True ), ( "ktrans", True ) ])
        , Ev.onClick (viewKeyEvent k)
        ]
        (el [ centerX, centerY ] (text (viewKeyString k)))


viewKeyboardRow : Model -> Metrics -> List Keyboard -> Element Msg
viewKeyboardRow model m keys =
    row [ spacing m.keyGap, centerX ]
        (List.map (viewMakeButton model m) keys)



--- COLORS
-- Semantics over vibes: cyan marks an exact hit, amber a letter in the
-- wrong position (strongly separated in hue AND lightness so the two are
-- never confused), graphite for neutral controls, and tones slightly
-- above the background for "checked but absent".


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


colorCyan =
    rgb255 8 145 178


colorAmber =
    rgb255 232 137 12


colorGraphite =
    rgb255 75 85 99


colorSlate =
    rgb255 63 63 70


{-| Controls chrome: translucent white washes and hairlines on the dark
background, so header buttons read as one family without competing with
the verdict colors.
-}
controlBg =
    Element.rgba 255 255 255 0.07


controlOn =
    Element.rgba 255 255 255 0.22


headerEdge =
    Element.rgba 255 255 255 0.16


bgGray =
    Background.color colorGray


bgDarkGray =
    Background.color colorDarkGray


bgWhite =
    Background.color colorWhite


bgSlate =
    Background.color colorSlate


bgExact =
    Background.color colorCyan


bgPresent =
    Background.color colorAmber


bgMissing =
    Background.color colorSlate


bgSpecialKey =
    Background.color colorGraphite


bgAccent =
    Background.color colorCyan



--- EOF
