module Main where

import Planner

main :: IO ()
main = do

    let myTasks :: [Task]
        myTasks = addTask 1 "Test" ToDo []

    print myTasks