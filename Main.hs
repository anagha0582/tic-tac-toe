import Data.Char (isSpace)
board :: [String]
board = ["-", "-", "-", "-", "-", "-", "-", "-", "-"]

-- board
printBoard :: [String] -> IO ()
printBoard board = do
    putStrLn "Let's play tictactoe"
    putStr(" | " ++ board !! 0 ++ " | ")
    putStr(board !! 1 ++ " | ")
    putStrLn(board !! 2 ++ " | ")
    putStr(" | " ++ board !! 3 ++ " | ")
    putStr(board !! 4 ++ " | ")
    putStrLn(board !! 5 ++ " | ")
    putStr(" | " ++ board !! 6 ++ " | ")
    putStr(board !! 7 ++ " | ")
    putStrLn(board !! 8 ++ " | ")

-- players turns
takeTurn :: String -> [String] -> IO [String]
takeTurn player b = do
    putStrLn (player ++ "'s turn")
    putStrLn "Choose position (1-9):"

    input <- getLine

    case reads input :: [(Int, String)] of
        [(pos, rest)] | all isSpace rest && pos >= 1 && pos <= 9 ->
            if b !! (pos - 1) == "-"
            then do
                let newBoard = take (pos - 1) b ++ [player] ++ drop pos b
                return newBoard
            else do
                putStrLn "Position already occupied! Try again."
                takeTurn player b

        _ -> do
            putStrLn "Invalid input! Enter a number between 1 and 9."
            takeTurn player b

-- who is the winner
checkWinner :: [String] -> Bool
checkWinner b =
    any (\(a, c, d) -> b !! a == b !! c && b !! c == b !! d && b !! a /= "-")
    [(0,1,2), (3,4,5), (6,7,8),
     (0,3,6), (1,4,7), (2,5,8),
     (0,4,8), (2,4,6)]

-- draw?
checkDraw :: [String] -> Bool
checkDraw b = all (/= "-") b

-- main game loop
gameLoop :: [String] -> String -> IO ()
gameLoop b player = do
    newBoard <- takeTurn player b

    printBoard newBoard

    if checkWinner newBoard
    then putStrLn (player ++ " wins! Congratulations!")
    else if checkDraw newBoard
         then putStrLn "It's a draw!"
         else
             if player == "X"
             then gameLoop newBoard "O"
             else gameLoop newBoard "X"

-- main function
main :: IO ()
main = do
    printBoard board
    gameLoop board "X"
