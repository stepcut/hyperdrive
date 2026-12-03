module Main (main) where

import PriorityTests (priorityTests)
import ScheduleTests (scheduleTests)
import Test.Tasty

main :: IO ()
main = defaultMain $ testGroup "hyperdrive-schedule" [ priorityTests, scheduleTests ]
