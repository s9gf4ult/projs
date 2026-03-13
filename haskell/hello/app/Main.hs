{-# LANGUAGE BlockArguments #-}

module Main where
import Data.List
import Data.Functor
import Data.Foldable

weights :: [Double]
weights = [2.6, 1.7, 1.5, 1]

sublists :: [a] -> [[a]]
sublists [] = []
sublists (a:as) =
  let s = sublists as
  in [[a]] ++ s ++ (fmap (a :) s)

dumbbell :: [[Double]] -> [(Double, String)]
dumbbell ws = sortOn fst $ ws <&> \w ->
  let
    dbw = 1.5 + sum w * 2
    wlist = intercalate " + " $ show <$> (sortBy (flip compare) w)
    str = show dbw ++ " = (" ++ wlist ++ ")*2 + 1.5"
  in (dbw, str)



main :: IO ()
main = do
  let s = sublists weights
  print $ length s
  for_ (dumbbell s) $ \ (_, str) ->
    putStrLn str
