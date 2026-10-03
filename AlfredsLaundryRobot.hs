-- https://www.codewars.com/kata/583d704a70407fcb43000443
-- Alfred's Laundry Robot

{-# LANGUAGE BangPatterns #-}

module AlfredsLaundryRobot (pathFinding) where

import Data.List (foldl')

pathFinding :: String -> Bool
pathFinding path = case displacement path of
    (3, 2)  -> True
    (-4, 3) -> True
    _       -> False

displacement :: String -> (Int, Int)
displacement = foldl' move (0, 0)
    where
        move (!x, !y) d = case d of
            'e' -> (x + 1, y)
            'w' -> (x - 1, y)
            'n' -> (x, y + 1)
            's' -> (x, y - 1)
            _   -> (x, y) -- Ignore invalid directions

{-
指定した方向の文字列による最終位置が、洗濯場のいずれかと一致するかを判定します。
始点を (0, 0) とし、各方向を一度ずつ読みながら変位を更新します。
'e' と 'w'、'n' と 's' は座標への加算・減算で相殺されるため、経路全体を保存する必要はありません。
`!x` と `!y` はバンパターンで、各移動時に座標を評価し、長い経路で未評価の計算が蓄積するのを防ぎます。
洗濯場の座標は (3, 2) と (-4, 3) です。
-}