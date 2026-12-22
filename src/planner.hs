module Planner
    ( Task(..)
    , Status(..)
    , addTask
    ) where

        
data Status = ToDo | Completed
    deriving (Show, Eq)

data Task = Task {
    taskId :: Int
    , taskDescription :: String
    , taskStatus :: Status
} deriving (Show, Eq)

addTask :: Int -> String -> Status -> [Task] -> [Task]
addTask id desc status tasks = tasks ++ [Task id desc status]
