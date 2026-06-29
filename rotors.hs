module Rotors where

import Data.List
base = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

applyListToList fs xs = zipWith ($) fs xs

compositeList fs = foldr (.) id $ reverse fs

mapping b x c = case c `elemIndex` b of
	Just z -> (!!) x z
	Nothing -> c

rotor x c = mapping base x c

shift n c = case c `elemIndex` base of
	Just z -> (!!) base ((z+n) `mod` length base)
	Nothing -> c

rotate n f = (shift (-n)).f.(shift n)

rev f = mapping (map f base) base

num c = case c `elemIndex` base of
	Just z -> z
	Nothing -> 0

none = rotor base
i     = rotor "EKMFLGDQVZNTOWYHXUSPAIBRCJ"
ii    = rotor "AJDKSIRUXBLHWTMCQGZNPYFVOE"
iii   = rotor "BDFHJLCPRTXVZNYEIWGAKMUSQO"
iv    = rotor "ESOVPZJAYQUIRHXLNFTGKDCMWB"
v     = rotor "VZBRGITYUPSDNHLXAWMJQOFECK"
vi    = rotor "JPGVOUMFYQBENHZRDKASXLICTW"
vii   = rotor "NZJHGRCXMYSWBOUFAIVLPEKQDT"
viii  = rotor "FKQHTLXOCBJSPDZRAMEWNIUYGV"
beta  = rotor "LEYJVCNIXWPBQMDRTAKZGFUHOS"
gamma = rotor "FSOKANUERHMBTIYCWLQPZXVGJD"
ukw_b = rotor "ENKQAUYWJICOPBLMDXZVFTHRGS"
ukw_c = rotor "RDOBJNTKVEHMLFCWZAXGYIPSUQ"

rotorsFuncs = [none, i, ii, iii, iv, v, vi, vii, viii, beta, gamma, ukw_b, ukw_c]

noneTurnover  = []
iTurnover     = ['Q']
iiTurnover    = ['E']
iiiTurnover   = ['V']
ivTurnover    = ['J']
vTurnover     = ['Z']
viTurnover    = ['Z','M']
viiTurnover   = ['Z','M']
viiiTurnover  = ['Z','M']
betaTurnover  = []
gammaTurnover = []
ukw_bTurnover = []
ukw_cTurnover = []

rotorsTurnover = [noneTurnover, iTurnover, iiTurnover, iiiTurnover, ivTurnover, vTurnover, viTurnover, viiTurnover, viiiTurnover, betaTurnover, gammaTurnover, ukw_bTurnover, ukw_cTurnover]
