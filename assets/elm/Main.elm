port module Main exposing (main)

{-| The Minesweeper frontend.

Phoenix renders the page layout, and this program renders everything else: the
difficulty chooser, the list of previous games, the board and the game status.
It talks to the backend's JSON API, and asks JavaScript to save the ongoing game
in local storage through a port.

Loading a saved game, the previous games or the first move of a game shows a
progress bar for a minimum duration (see the `Loader` module). The following
moves are shown as soon as the backend answers.

-}

import Api exposing (GameId, Params)
import Board exposing (Board, Cell(..), Position)
import Browser
import Clock exposing (Clock)
import Html exposing (Html, button, div, img, p, span, table, tbody, td, text, tr)
import Html.Attributes exposing (alt, attribute, class, id, src, type_)
import Html.Events exposing (onClick, preventDefaultOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Loader exposing (Loader)
import PreviousGame
import Set exposing (Set)
import Task
import Time



-- PORTS


{-| Saves the ongoing game in local storage, or clears it when given `null`.
-}
port saveGame : E.Value -> Cmd msg



-- MODEL


{-| Each state only holds the data that makes sense in it.
-}
type Model
    = Choosing PreviousGames
      -- A saved game is being fetched again. The previous games are kept in
      -- case it is over, or cannot be fetched.
    | Resuming ResumingGame
    | Ready ReadyGame
    | Playing PlayingGame
    | Finished FinishedGame
    | Expired ExpiredGame


type alias PreviousGames =
    Loader (Result Api.Error PreviousGame.PreviousGames)


type alias ResumingGame =
    { stored : StoredGame
    , loader : Loader (Result Api.Error Api.LoadedGame)
    , previousGames : PreviousGames
    }


{-| A board the player has chosen. The backend only creates the game with the
first move.
-}
type alias ReadyGame =
    { params : Params
    , board : Board
    , start : Start
    }


{-| The first move, which creates the game. Clicks are ignored while it is
being sent. When it failed, the player sees why and can click again.
-}
type Start
    = NotStarted
    | Starting (Loader (Result Api.Error Api.StartedGame))
    | StartFailed String


type alias PlayingGame =
    { id : GameId
    , params : Params
    , board : Board
    , clock : Clock

    -- The number of seconds after which the game expires.
    , maxDuration : Int

    -- The last move.
    , request : Request
    }


{-| The state of the move sent when the player last clicked a cell. Clicks are
ignored while it is pending. When it failed, the player sees why and can click
again.
-}
type Request
    = Idle
    | Pending
    | Failed String


type alias FinishedGame =
    { params : Params
    , board : Board
    , bombs : Set Position
    , outcome : Outcome
    }


type Outcome
    = Win
    | Loss


{-| A game that lasted longer than its maximum duration in seconds. Its board is
unknown if it expired while the player was away.
-}
type alias ExpiredGame =
    { board : Maybe ( Params, Board )
    , maxDuration : Int
    }


{-| What is saved in local storage while a game is ongoing.
-}
type alias StoredGame =
    { gameId : GameId
    , flagged : List Position
    }


init : D.Value -> ( Model, Cmd Msg )
init flags =
    let
        ( previousGames, loadingPreviousGames ) =
            loadPreviousGames
    in
    case D.decodeValue flagsDecoder flags |> Result.withDefault Nothing of
        Just stored ->
            let
                ( loader, loadingGame ) =
                    Loader.start GameDelayElapsed
            in
            ( Resuming { stored = stored, loader = loader, previousGames = previousGames }
            , Cmd.batch
                [ Api.loadGame stored.gameId GameLoaded
                , loadingGame
                , loadingPreviousGames
                ]
            )

        Nothing ->
            ( Choosing previousGames, loadingPreviousGames )


loadPreviousGames : ( PreviousGames, Cmd Msg )
loadPreviousGames =
    let
        ( loader, loading ) =
            Loader.start PreviousGamesDelayElapsed
    in
    ( loader, Cmd.batch [ PreviousGame.load PreviousGamesLoaded, loading ] )



-- UPDATE


type Msg
    = Configure Params
    | Uncover Position
    | ToggleFlag Position
    | PreviousGamesLoaded (Result Api.Error PreviousGame.PreviousGames)
    | PreviousGamesDelayElapsed
    | GameLoaded (Result Api.Error Api.LoadedGame)
    | GameStarted (Result Api.Error Api.StartedGame)
      -- The minimum duration of the game's progress bar has elapsed, whether it
      -- is loading a saved game or the first move.
    | GameDelayElapsed
      -- The game was created and the clock can start.
    | StartedAt Api.StartedGame Time.Posix
    | MovePlayed (Result Api.Error Api.PlayedMove)
    | Tick Time.Posix
    | PlayAgain


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( msg, model ) of
        ( PreviousGamesLoaded previousGames, _ ) ->
            ( updatePreviousGames (Loader.receive previousGames) model, Cmd.none )

        ( PreviousGamesDelayElapsed, _ ) ->
            ( updatePreviousGames Loader.elapse model, Cmd.none )

        ( Configure params, Choosing _ ) ->
            ( Ready { params = params, board = Board.empty, start = NotStarted }, Cmd.none )

        ( GameLoaded loaded, Resuming game ) ->
            resume { game | loader = Loader.receive loaded game.loader }

        ( GameDelayElapsed, Resuming game ) ->
            resume { game | loader = Loader.elapse game.loader }

        ( Uncover position, Ready game ) ->
            case game.start of
                Starting _ ->
                    ( model, Cmd.none )

                _ ->
                    let
                        ( loader, loading ) =
                            Loader.start GameDelayElapsed
                    in
                    ( Ready { game | start = Starting loader }
                    , Cmd.batch [ Api.startGame game.params position GameStarted, loading ]
                    )

        ( GameStarted started, Ready game ) ->
            start (Loader.receive started) game

        ( GameDelayElapsed, Ready game ) ->
            start Loader.elapse game

        ( Uncover position, Playing game ) ->
            if game.request == Pending || isRevealed position game.board then
                -- The server refuses to uncover a cell twice.
                ( model, Cmd.none )

            else
                ( Playing { game | request = Pending }, Api.playMove game.id position MovePlayed )

        ( ToggleFlag position, Ready game ) ->
            ( Ready { game | board = Board.toggleFlag position game.board }, Cmd.none )

        ( ToggleFlag position, Playing game ) ->
            let
                newGame =
                    { game | board = Board.toggleFlag position game.board }
            in
            ( Playing newGame, persist newGame )

        ( StartedAt started time, Ready game ) ->
            let
                newGame =
                    { id = started.id
                    , params = game.params
                    , board = Board.reveal started.uncovered game.board
                    , clock = Clock.start time
                    , maxDuration = started.maxDuration
                    , request = Idle
                    }
            in
            ( Playing newGame, persist newGame )

        ( MovePlayed (Ok move), Playing game ) ->
            let
                board =
                    Board.reveal move.uncovered game.board
            in
            case move.status of
                Api.Ongoing ->
                    ( Playing { game | board = board, request = Idle }, Cmd.none )

                Api.Won ->
                    ( finish Win game.params board move.bombs, saveGame E.null )

                Api.Lost ->
                    ( finish Loss game.params board move.bombs, saveGame E.null )

        ( MovePlayed (Err (Api.GameExpired maxDuration)), Playing game ) ->
            expire { game | maxDuration = maxDuration }

        ( MovePlayed (Err Api.GameNotFound), Playing game ) ->
            -- Expired games are deleted when a new game is started.
            expire game

        ( MovePlayed (Err error), Playing game ) ->
            ( Playing { game | request = Failed (errorMessage error) }, Cmd.none )

        ( Tick time, Playing game ) ->
            let
                newGame =
                    { game | clock = Clock.tick time game.clock }
            in
            if Clock.isPast game.maxDuration newGame.clock then
                expire newGame

            else
                ( Playing newGame, Cmd.none )

        ( PlayAgain, Finished _ ) ->
            -- The previous games are fetched again, to list the game that just
            -- ended.
            Tuple.mapFirst Choosing loadPreviousGames

        ( PlayAgain, Expired _ ) ->
            Tuple.mapFirst Choosing loadPreviousGames

        _ ->
            -- The message belongs to another state, such as a tick that arrives
            -- after the game is over, or previous games that arrive after the
            -- player has chosen a board.
            ( model, Cmd.none )


updatePreviousGames : (PreviousGames -> PreviousGames) -> Model -> Model
updatePreviousGames change model =
    case model of
        Choosing previousGames ->
            Choosing (change previousGames)

        Resuming game ->
            Resuming { game | previousGames = change game.previousGames }

        _ ->
            model


{-| Resumes the saved game once it is loaded, unless it is over or cannot be
fetched, in which case the player chooses a new board.
-}
resume : ResumingGame -> ( Model, Cmd Msg )
resume game =
    case Loader.result game.loader of
        Nothing ->
            ( Resuming game, Cmd.none )

        Just (Ok loaded) ->
            case loaded.status of
                Api.Ongoing ->
                    ( Playing
                        { id = game.stored.gameId
                        , params = loaded.params
                        , board =
                            Board.empty
                                |> Board.reveal loaded.uncovered
                                |> Board.withFlags game.stored.flagged
                        , clock = Clock.start loaded.createdAt
                        , maxDuration = loaded.maxDuration
                        , request = Idle
                        }
                    , Task.perform Tick Time.now
                    )

                _ ->
                    ( Choosing game.previousGames, saveGame E.null )

        Just (Err (Api.GameExpired maxDuration)) ->
            ( Expired { board = Nothing, maxDuration = maxDuration }, saveGame E.null )

        Just (Err Api.GameNotFound) ->
            -- The saved game was deleted after it expired.
            ( Choosing game.previousGames, saveGame E.null )

        Just (Err _) ->
            ( Choosing game.previousGames, Cmd.none )


{-| Updates the first move's progress, and plays it once it is loaded.
-}
start : (Loader (Result Api.Error Api.StartedGame) -> Loader (Result Api.Error Api.StartedGame)) -> ReadyGame -> ( Model, Cmd Msg )
start change game =
    case game.start of
        Starting loader ->
            let
                newLoader =
                    change loader

                newGame =
                    { game | start = Starting newLoader }
            in
            case Loader.result newLoader of
                Nothing ->
                    ( Ready newGame, Cmd.none )

                Just (Ok started) ->
                    let
                        board =
                            Board.reveal started.uncovered game.board
                    in
                    case started.status of
                        Api.Ongoing ->
                            -- Clicks are still ignored until the clock starts.
                            ( Ready newGame, Task.perform (StartedAt started) Time.now )

                        Api.Won ->
                            ( finish Win game.params board [], Cmd.none )

                        Api.Lost ->
                            ( finish Loss game.params board [], Cmd.none )

                Just (Err error) ->
                    ( Ready { game | start = StartFailed (errorMessage error) }, Cmd.none )

        _ ->
            ( Ready game, Cmd.none )


{-| Ends a game that lasted longer than its maximum duration. It is no longer
saved, since it can no longer be played.
-}
expire : PlayingGame -> ( Model, Cmd Msg )
expire game =
    ( Expired { board = Just ( game.params, game.board ), maxDuration = game.maxDuration }
    , saveGame E.null
    )


isRevealed : Position -> Board -> Bool
isRevealed position board =
    case Board.get position board of
        Revealed _ ->
            True

        _ ->
            False


errorMessage : Api.Error -> String
errorMessage error =
    case error of
        Api.TooManyOngoingGames max ->
            "Too many games are being played right now (at most "
                ++ String.fromInt max
                ++ "). Please try again in a few minutes."

        Api.InvalidData errors ->
            let
                boardErrors =
                    List.filterMap
                        (\( path, message ) ->
                            case path of
                                "/width" ->
                                    Just ("its width " ++ message)

                                "/height" ->
                                    Just ("its height " ++ message)

                                _ ->
                                    Nothing
                        )
                        errors
            in
            if List.isEmpty boardErrors then
                "The server refused this game as invalid."

            else
                "This board cannot be created: " ++ String.join " and " boardErrors ++ "."

        Api.GameExpired maxDuration ->
            "This game has expired. Games can last at most " ++ Clock.formatDuration maxDuration ++ "."

        Api.GameNotFound ->
            "This game no longer exists."

        Api.HttpError httpError ->
            httpErrorMessage httpError


httpErrorMessage : Http.Error -> String
httpErrorMessage error =
    case error of
        Http.NetworkError ->
            "The server could not be reached. Check your connection and try again."

        Http.Timeout ->
            "The server took too long to answer. Please try again."

        Http.BadStatus status ->
            "The server could not play this move (error " ++ String.fromInt status ++ "). Please try again."

        Http.BadUrl _ ->
            "The move could not be sent. Please try again."

        Http.BadBody _ ->
            "The server's answer could not be understood. Please try again."


finish : Outcome -> Params -> Board -> List Position -> Model
finish outcome params board bombs =
    Finished { params = params, board = board, bombs = Set.fromList bombs, outcome = outcome }


{-| Saves the game and its flags.
-}
persist : PlayingGame -> Cmd msg
persist game =
    saveGame <|
        E.object
            [ ( "gameId", Api.encodeGameId game.id )
            , ( "flagged", E.list Api.encodePosition (Board.flaggedPositions game.board) )
            ]



-- FLAGS


{-| The game saved in local storage, if any. Local storage may hold anything,
such as a game saved by an older version or edited by hand, so it is decoded
leniently: without a valid game id there is no game to resume, and invalid
flags are dropped.
-}
flagsDecoder : D.Decoder (Maybe StoredGame)
flagsDecoder =
    D.maybe
        (D.field "stored"
            (D.map2 StoredGame
                (D.field "gameId" Api.gameIdDecoder)
                (D.oneOf [ D.field "flagged" (D.list Api.positionDecoder), D.succeed [] ])
            )
        )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Playing _ ->
            Time.every 1000 Tick

        _ ->
            Sub.none



-- VIEW


view : Model -> Html Msg
view model =
    case model of
        Choosing previousGames ->
            div [ class "screen" ]
                [ viewDifficultyChooser
                , viewPreviousGames previousGames
                ]

        Resuming _ ->
            div [ class "screen" ] [ Loader.view "Loading game" ]

        Ready game ->
            let
                starting =
                    case game.start of
                        Starting _ ->
                            True

                        _ ->
                            False
            in
            viewGame
                (if starting then
                    "board-busy"

                 else
                    ""
                )
                (viewBoard game.params (viewCell game.board))
                (viewError
                    (case game.start of
                        StartFailed message ->
                            Just message

                        _ ->
                            Nothing
                    )
                    ++ [ viewHud "Ready" Nothing (bombsLeft game.params game.board)
                       , if starting then
                            Loader.view "Starting game"

                         else
                            p [ class "hint" ] [ text "Click on a cell to start the game." ]
                       ]
                )

        Playing game ->
            viewGame ""
                (viewBoard game.params (viewCell game.board))
                (viewError
                    (case game.request of
                        Failed message ->
                            Just message

                        _ ->
                            Nothing
                    )
                    ++ [ viewHud (Clock.elapsed game.clock)
                            (Just (Clock.remaining game.maxDuration game.clock ++ " left"))
                            (bombsLeft game.params game.board)
                       , p [ class "hint" ]
                            [ text "Revealed cells shows the number of adjacent bombs. Reveal all cells without bombs to win. Right-click a cell to flag it as a potential bomb." ]
                       ]
                )

        Finished game ->
            let
                viewFinishedCell position =
                    if Set.member position game.bombs then
                        viewBomb game.outcome

                    else
                        viewCell game.board position
            in
            viewGame ""
                (viewBoard game.params viewFinishedCell)
                [ case game.outcome of
                    Win ->
                        p [ class "outcome outcome-win" ] [ text "You win!" ]

                    Loss ->
                        p [ class "outcome outcome-loss" ] [ text "You lose." ]
                , button [ type_ "button", class "button button-cyan", onClick PlayAgain ] [ text "Play again" ]
                ]

        Expired game ->
            let
                status =
                    [ p [ class "outcome outcome-expired" ] [ text "Game expired" ]
                    , p [ class "hint" ]
                        [ text
                            ("Games can last at most "
                                ++ Clock.formatDuration game.maxDuration
                                ++ ". This one can no longer be played."
                            )
                        ]
                    , button [ type_ "button", class "button button-cyan", onClick PlayAgain ] [ text "Play again" ]
                    ]
            in
            case game.board of
                Just ( params, board ) ->
                    viewGame "board-expired" (viewBoard params (viewCell board)) status

                Nothing ->
                    div [ class "screen" ] [ div [ class "status" ] status ]


{-| The board, with an additional class such as "board-busy", then the game's
status.
-}
viewGame : String -> Html Msg -> List (Html Msg) -> Html Msg
viewGame boardClass board status =
    div [ class "screen" ]
        [ div [ class ("board " ++ boardClass) ] [ board ]
        , div [ class "status" ] status
        ]


viewError : Maybe String -> List (Html msg)
viewError error =
    case error of
        Just message ->
            [ div [ class "error", attribute "role" "alert" ] [ text message ] ]

        Nothing ->
            []


{-| The time, or "Ready" before the game starts, the time left before the game
expires once it has started, and the number of bombs left.
-}
viewHud : String -> Maybe String -> String -> Html msg
viewHud time timeLeft bombs =
    div [ class "hud" ]
        (List.filterMap identity
            [ Just (span [ class "hud-time" ] [ text time ])
            , Maybe.map (\left -> span [ class "hud-left" ] [ text left ]) timeLeft
            , Just (span [ class "hud-bombs" ] [ text bombs ])
            ]
        )


viewDifficultyChooser : Html Msg
viewDifficultyChooser =
    let
        difficulty color label params =
            button [ type_ "button", class ("button button-large " ++ color), onClick (Configure params) ]
                [ text label ]
    in
    div [ class "difficulties" ]
        [ difficulty "button-cyan" "Piece of cake" { width = 5, height = 5, numberOfBombs = 3 }
        , difficulty "button-green" "Beginner" { width = 9, height = 9, numberOfBombs = 10 }
        , difficulty "button-yellow" "Intermediate" { width = 16, height = 16, numberOfBombs = 40 }
        , difficulty "button-pink" "GOAT" { width = 30, height = 16, numberOfBombs = 99 }
        ]


viewPreviousGames : PreviousGames -> Html msg
viewPreviousGames previousGames =
    case Loader.result previousGames of
        Nothing ->
            Loader.view "Loading previous games"

        Just (Ok loaded) ->
            if List.isEmpty loaded.games then
                text ""

            else
                PreviousGame.view loaded

        Just (Err _) ->
            div [ class "error", attribute "role" "alert" ] [ text "The previous games could not be loaded." ]


{-| Renders every cell of the board with the given function. Clicking a cell
uncovers it, and right-clicking it toggles its flag. The stylesheet sizes the
cells for the board to fit the screen, according to its number of columns and
rows.
-}
viewBoard : Params -> (Position -> Html Msg) -> Html Msg
viewBoard params viewContent =
    table
        [ id "game"

        -- Custom properties can only be set through the attribute: the `style`
        -- function silently ignores them.
        , attribute "style" ("--columns: " ++ String.fromInt params.width ++ "; --rows: " ++ String.fromInt params.height)
        ]
        [ tbody []
            (List.range 1 params.height
                |> List.map
                    (\row ->
                        tr []
                            (List.range 1 params.width
                                |> List.map
                                    (\col ->
                                        td
                                            [ onClick (Uncover ( col, row ))
                                            , preventDefaultOn "contextmenu" (D.succeed ( ToggleFlag ( col, row ), True ))
                                            ]
                                            [ viewContent ( col, row ) ]
                                    )
                            )
                    )
            )
        ]


viewCell : Board -> Position -> Html msg
viewCell board position =
    case Board.get position board of
        Flagged ->
            div [ class "flagged" ] []

        Hidden ->
            div [ class "unknown" ] []

        Revealed bombs ->
            -- The number's color depends on it.
            div [ class "uncovered", attribute "data-bombs" (String.fromInt bombs) ] [ text (String.fromInt bombs) ]


viewBomb : Outcome -> Html msg
viewBomb outcome =
    div
        [ class
            (case outcome of
                Win ->
                    "defused"

                Loss ->
                    "bomb"
            )
        ]
        [ img [ src "/images/bomb.svg", alt "Bomb" ] [] ]


{-| The number of bombs minus the number of flags. It is negative when there are
more flags than bombs.
-}
bombsLeft : Params -> Board -> String
bombsLeft params board =
    let
        count =
            params.numberOfBombs - List.length (Board.flaggedPositions board)
    in
    if count == 1 || count == -1 then
        String.fromInt count ++ " bomb left"

    else
        String.fromInt count ++ " bombs left"



-- MAIN


main : Program D.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }
