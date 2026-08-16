-- https://www.codewars.com/kata/586538146b56991861000293
-- If you can read this...

module Codewars.Kata.IfYouCanReadThis (toNato) where

-- import Codewars.Kata.IfYouCanReadThis.Preload (nato)

import Data.Map.Strict (Map, fromList)
import qualified Data.Map.Strict as M
import Data.Char (toUpper)

nato :: Map Char String
nato = fromList [
    ('A',"Alfa"),('B',"Bravo"),('C',"Charlie"),('D',"Delta"),('E',"Echo"),('F',"Foxtrot"),('G',"Golf"),
    ('H',"Hotel"),('I',"India"),('J',"Juliett"),('K',"Kilo"),('L',"Lima"),('M',"Mike"),('N',"November"),
    ('O',"Oscar"),('P',"Papa"),('Q',"Quebec"),('R',"Romeo"),('S',"Sierra"),('T',"Tango"),('U',"Uniform"),
    ('V',"Victor"),('W',"Whiskey"),('X',"Xray"),('Y',"Yankee"),('Z',"Zulu")]

toNato :: String -> String
toNato = unwords . map (\c -> M.findWithDefault [c] c nato) . filter (/= ' ') . map toUpper

input = "If, you can read?"
output = "India Foxtrot , Yankee Oscar Uniform Charlie Alfa November Romeo Echo Alfa Delta ?"

{-
元の文字列からスペースを取り除き、英字を大文字にして、NATO暗号に変換する。
その後、変換された文字列をスペースで結合して返す。
-}