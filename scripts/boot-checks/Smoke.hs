module Smoke where

numbers :: [Int]
numbers = [1 .. 10]

main :: IO ()
main = putStrLn ("leander smoke: " ++ show (sum (map (* 2) numbers)))
