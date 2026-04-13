{-# LANGUAGE LambdaCase #-}

module CLI
  ( runCLI,
  )
where

import Control.Monad (unless, void, when)
import DB
import Data.Maybe (fromMaybe, isJust)
import Database.SQLite.Simple (Connection, close)
import Game
import System.Directory (doesFileExist)
import Text.Read (readMaybe)

runCLI :: IO ()
runCLI = do
  putStrLn "Welcome to Gomoku!"
  dbExists <- doesFileExist "gomoku.db"
  conn <- initDB "gomoku.db"
  if not dbExists
    then putStrLn "Database initialized."
    else return ()
  mainMenu conn
  close conn

mainMenu :: Connection -> IO ()
mainMenu conn = do
  putStrLn "\n=== Main Menu ==="
  putStrLn "1. New Game"
  putStrLn "2. Continue Last Game"
  putStrLn "3. View Game History"
  putStrLn "4. Exit"
  putStr "Choose: "
  getLine >>= \case
    "1" -> newGame conn
    "2" -> continueGame conn
    "3" -> viewHistory conn
    "4" -> putStrLn "Goodbye!"
    _ -> do putStrLn "Invalid option."; mainMenu conn

newGame :: Connection -> IO ()
newGame conn = do
  gid <- saveNewGame conn
  putStrLn $ "New game started (ID: " ++ show gid ++ ")"
  gameLoop conn gid initGameState 1

continueGame :: Connection -> IO ()
continueGame conn = do
  mData <- getLatestActiveGame conn
  case mData of
    Nothing -> do
      putStrLn "No active game found."
      mainMenu conn
    Just (g, moves) -> do
      putStrLn $ "Resuming game #" ++ show (gameId g)
      let gs = replayMoves initGameState moves
      let moveNum = length moves + 1
      gameLoop conn (gameId g) gs moveNum

replayMoves :: GameState -> [MoveRecord] -> GameState
replayMoves gs [] = gs
replayMoves gs (m : ms) =
  case placeStone (moveX m, moveY m) gs of
    Valid gs' -> replayMoves gs' ms
    Win gs' _ -> gs'
    Draw gs' -> gs'
    Invalid -> error "Invalid move in database"

gameLoop :: Connection -> Int -> GameState -> Int -> IO ()
gameLoop conn gid gs moveNum
  | gameOver gs = do
      let winMsg = case winner gs of
            Just p -> show p ++ " wins!"
            Nothing -> "It's a draw!"
      putStrLn winMsg
      finishGame conn gid (winner gs)
      mainMenu conn
  | otherwise = do
      putStrLn $ "\n" ++ showBoard (board gs)
      putStrLn $ show (currentPlayer gs) ++ "'s turn (Enter coordinates like '7 7' or 'quit'):"
      input <- getLine
      case input of
        "quit" -> do
          putStrLn "Game saved. Goodbye!"
          mainMenu conn
        _ -> case parseCoord input of
          Just (x, y) ->
            case placeStone (x, y) gs of
              Valid gs' -> do
                saveMove conn gid moveNum (currentPlayer gs) (x, y)
                gameLoop conn gid gs' (moveNum + 1)
              Win gs' p -> do
                saveMove conn gid moveNum (currentPlayer gs) (x, y)
                putStrLn $ "\n" ++ showBoard (board gs')
                putStrLn $ show p ++ " wins!"
                finishGame conn gid (Just p)
                mainMenu conn
              Draw gs' -> do
                saveMove conn gid moveNum (currentPlayer gs) (x, y)
                putStrLn $ "\n" ++ showBoard (board gs')
                putStrLn "It's a draw!"
                finishGame conn gid Nothing
                mainMenu conn
              Invalid -> do
                putStrLn "Invalid move. Try again."
                gameLoop conn gid gs moveNum
          Nothing -> do
            putStrLn "Invalid input. Use format 'x y'."
            gameLoop conn gid gs moveNum

parseCoord :: String -> Maybe (Int, Int)
parseCoord s = case words s of
  [xs, ys] -> (,) <$> readMaybe xs <*> readMaybe ys
  _ -> Nothing

viewHistory :: Connection -> IO ()
viewHistory conn = do
  games <- getFinishedGames conn
  if null games
    then do
      putStrLn "No finished games yet."
      mainMenu conn
    else do
      putStrLn "\n=== Finished Games ==="
      mapM_ printGameRecord games
      putStr "Enter game ID to replay (or 0 to return): "
      input <- getLine
      case readMaybe input of
        Just 0 -> mainMenu conn
        Just gid -> do
          mgame <- getGameById conn gid
          case mgame of
            Just _ -> replayGame conn gid
            Nothing -> do
              putStrLn "Invalid ID."
              viewHistory conn
        Nothing -> do
          putStrLn "Invalid input."
          viewHistory conn

printGameRecord :: GameRecord -> IO ()
printGameRecord g = do
  let winnerStr = maybe "Draw" show (winner g)
  putStrLn $ show (gameId g) ++ ". " ++ show (startTime g) ++ " - Winner: " ++ winnerStr

replayGame :: Connection -> Int -> IO ()
replayGame conn gid = do
  moves <- getGameMoves conn gid
  putStrLn "\nReplaying game #" ++ show gid ++ " (press Enter for each move, 'q' to quit)"
  replayLoop initGameState moves
  mainMenu conn

replayLoop :: GameState -> [MoveRecord] -> IO ()
replayLoop gs [] = putStrLn "End of game."
replayLoop gs (m : ms) = do
  let coord = (moveX m, moveY m)
      player = movePlayer m
  putStrLn $ "\nMove " ++ show (moveNumber m) ++ ": " ++ show player ++ " at " ++ show coord
  let newGs = case placeStone coord gs of
        Valid gs' -> gs'
        Win gs' _ -> gs'
        Draw gs' -> gs'
        Invalid -> error "Invalid move in replay"
  putStrLn $ showBoard (board newGs)
  putStr "> "
  input <- getLine
  if input == "q"
    then return ()
    else replayLoop newGs ms