module Planner
    ( Task(..)
    , Status(..)
    , plannerLoop
    ) where

        
data Status = ToDo | Completed
    deriving (Show, Eq)

data Task = Task {
    taskId :: Int
    , taskTitle :: String
    , taskDescription :: String
    , taskStatus :: Status
} deriving (Show, Eq)

plannerLoop :: [Task] -> IO()
plannerLoop tasks = do

    putStrLn "\n[add | remove | view | edit | quit]"
    putStr "> "
    cmd <- getLine

    case cmd of
        "add" -> do
            putStr "Title: "
            title <- getLine
            putStr "Description: "
            desc <- getLine
            let nextId = if null tasks then 1 else maximum (map taskId tasks) + 1 -- get the next id
            plannerLoop ((Task nextId title desc ToDo) : tasks) -- add to the start of tasks and re run loop

        "remove" -> do
            putStrLn "Removing Task"
        "view" -> do
            putStrLn "Displaying Tasks"
        "edit" -> do
            putStrLn "Editing Task"
        "quit" -> do
            putStrLn "Exiting and saving"

        _ -> do
            putStrLn "Invalid command try again"
            plannerLoop tasks