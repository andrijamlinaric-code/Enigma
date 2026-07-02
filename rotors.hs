module Rotors where

import Data.List
base = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

data Rotor = NONE
	| I
	| II
	| III
	| IV
	| V
	| VI
	| VII
	| VIII
	| BETA
	| GAMMA
	| UKW_B
	| UKW_C
	deriving (Show, Read, Eq)

-- instance Read Rotor where
-- 	readsPrec d r = 
-- 		(\r -> [((toEnum m)::Rotor,t) |
-- 			(m,t) <- readsPrec 11 r
-- 		]) r

-- instance Show Rotor where
-- 	showsPrec d a = case a of
-- 		NONE  -> showString "NONE"
-- 		I     -> showString "I"
-- 		II    -> showString "II"
-- 		III   -> showString "III"
-- 		IV    -> showString "IV"
-- 		V     -> showString "V"
-- 		VI    -> showString "VI"
-- 		VII   -> showString "VII"
-- 		VIII  -> showString "VIII"
-- 		BETA  -> showString "ϐ"
-- 		GAMMA -> showString "γ"
-- 		UKW_B -> showString "b"
-- 		UKW_C -> showString "c"

all_rotors = [NONE,I,II,III,IV,V,VI,VII,VIII,BETA,GAMMA,UKW_B,UKW_C]

applyListToList fs xs = zipWith ($) fs xs

compositeList fs = foldr (.) id fs

mapping b x c = case c `elemIndex` b of
	Just z -> (!!) x z
	Nothing -> c

rotorMapping x c = mapping base x c

shift n c = case c `elemIndex` base of
	Just z -> (!!) base ((z+n) `mod` length base)
	Nothing -> c

rotate n f = (shift (-n)).f.(shift n)

shiftList list = lb ++ la
	where (la, lb) = splitAt 1 list

rev f = mapping (map f base) base

num c = case c `elemIndex` base of
	Just z -> z + 1
	Nothing -> 1

chr i = (!!) base ((i-1) `mod` 26)

rotor r = case r of
	NONE  -> id
	I     -> rotorMapping "EKMFLGDQVZNTOWYHXUSPAIBRCJ"
	II    -> rotorMapping "AJDKSIRUXBLHWTMCQGZNPYFVOE"
	III   -> rotorMapping "BDFHJLCPRTXVZNYEIWGAKMUSQO"
	IV    -> rotorMapping "ESOVPZJAYQUIRHXLNFTGKDCMWB"
	V     -> rotorMapping "VZBRGITYUPSDNHLXAWMJQOFECK"
	VI    -> rotorMapping "JPGVOUMFYQBENHZRDKASXLICTW"
	VII   -> rotorMapping "NZJHGRCXMYSWBOUFAIVLPEKQDT"
	VIII  -> rotorMapping "FKQHTLXOCBJSPDZRAMEWNIUYGV"
	BETA  -> rotorMapping "LEYJVCNIXWPBQMDRTAKZGFUHOS"
	GAMMA -> rotorMapping "FSOKANUERHMBTIYCWLQPZXVGJD"
	UKW_B -> rotorMapping "ENKQAUYWJICOPBLMDXZVFTHRGS"
	UKW_C -> rotorMapping "RDOBJNTKVEHMLFCWZAXGYIPSUQ"

[none, i, ii, iii, iv, v, vi, vii, viii, beta, gamma, ukw_b, ukw_c] = map rotor all_rotors

turnover r c = elem c $ turnoverMapping r

turnoverMapping r = case r of 
	NONE  -> []
	I     -> ['Q']
	II    -> ['E']
	III   -> ['V']
	IV    -> ['J']
	V     -> ['Z']
	VI    -> ['Z','M']
	VII   -> ['Z','M']
	VIII  -> ['Z','M']
	BETA  -> []
	GAMMA -> []
	UKW_B -> []
	UKW_C -> []

-- rotorsTurnover = [noneTurnover, iTurnover, iiTurnover, iiiTurnover, ivTurnover, vTurnover, viTurnover, viiTurnover, viiiTurnover, betaTurnover, gammaTurnover, ukw_bTurnover, ukw_cTurnover]
