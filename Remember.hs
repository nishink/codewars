-- https://www.codewars.com/kata/55a243393fb3e87021000198
-- Remember

module Remember (remember) where

remember :: String -> String
remember = f "" ""
  where
    f _   rep ""     = rep
    f app rep (x:xs) = if elem x app then if elem x rep then f app rep xs else f app (rep ++ [x]) xs else f (app ++ [x]) rep xs
    
{-
渡された文字列のうち、２回以上登場したものを返す。
解き方としては、渡された文字を一文字ずつ読み込んでいき、
すでに読んだリストと、２回以上登場したリストに追加していく。
渡された文字を最後まで読んだ時に２回以上登場したリストに残ったものが答え。
-}