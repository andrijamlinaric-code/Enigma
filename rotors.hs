import Data.List
base = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

mapping b x c = case c `elemIndex` b of
	Just z -> (!!) x z
	Nothing -> c

rotor x c = mapping base x c

shift n c = case c `elemIndex` base of
	Just z -> (!!) base ((z+n) `mod` length base)
	Nothing -> c

rotate n f = (shift (-n)).f.(shift n)

rev f = mapping (map f base) base


i =     rotor "EKMFLGDQVZNTOWYHXUSPAIBRCJ"
ii =    rotor "AJDKSIRUXBLHWTMCQGZNPYFVOE"
iii =   rotor "BDFHJLCPRTXVZNYEIWGAKMUSQO"
iv =    rotor "ESOVPZJAYQUIRHXLNFTGKDCMWB"
v =     rotor "VZBRGITYUPSDNHLXAWMJQOFECK"
vi =    rotor "JPGVOUMFYQBENHZRDKASXLICTW"
vii =   rotor "NZJHGRCXMYSWBOUFAIVLPEKQDT"
viii =  rotor "FKQHTLXOCBJSPDZRAMEWNIUYGV"
beta =  rotor "LEYJVCNIXWPBQMDRTAKZGFUHOS"
gamma = rotor "FSOKANUERHMBTIYCWLQPZXVGJD"
ukw_b = rotor "ENKQAUYWJICOPBLMDXZVFTHRGS"
ukw_c = rotor "RDOBJNTKVEHMLFCWZAXGYIPSUQ"
