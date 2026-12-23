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


formatTask :: Task -> String
formatTask t = 
    "[" ++ show (taskId t) ++ "] "
    ++ taskTitle t
    ++ " (" ++ show (taskStatus t) ++ ") \n"
    ++ taskDescription t

removeTask :: Int -> [Task] -> [Task]
removeTask _ [] = []
removeTask targetId (t:ts)
    | taskId t == targetId = ts
    | otherwise = t : removeTask targetId ts


displayTasks :: [Task] -> IO()
displayTasks [] = putStrLn "No tasks added yet."
displayTasks [t] = putStrLn (formatTask t) -- one task left so no need to recall
displayTasks (t:ts) = do
    putStrLn (formatTask t) -- pritns the formated task
    displayTasks ts  -- recursively prints the rest of the list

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
            putStr "Enter Id of task to remove: "
            input <- getLine
            let targetId = read input :: Int
            plannerLoop (removeTask targetId tasks)

        "view" -> do
            displayTasks tasks
            plannerLoop tasks

        "edit" -> do
            putStrLn "Editing Task"
            
        "quit" -> do
            putStrLn "Exiting and saving"

        _ -> do   -- For any other input / invalid commands
            putStrLn "Invalid command try again"
            plannerLoop tasks