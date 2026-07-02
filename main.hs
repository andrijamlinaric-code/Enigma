import Options.Applicative

import Rotors

-- ringS = [5,16,5,12]
ringS = [1,1,1,1]
[ringSG, ringS1, ringS2, ringS3] = ringS

-- rotorP = [3,4,19,26]
rotorP = [1,16,16,16]
[rotorPG, rotorP1, rotorP2, rotorP3] = rotorP

-- rotorC = [BETA,V,VI,VIII]
rotorC = [BETA,I,I,I]
[rotorCG, rotorC1, rotorC2, rotorC3] = rotorC

-- rotorS = applyListToList [rotate (1-x) | x <- ringS] rotorC
-- [rotorS1, rotorS2, rotorS3, rotorSG] = rotorS

-- reflector = UKW_C
reflector = UKW_B

-- plugWiring = [('A','E'),('B','F'),('C','M'),('D','Q'),('H','U'),('J','N'),('L','X'),('P','R'),('S','Z'),('V','W')]
plugWiring = []
plugboard [] c = c
plugboard (w:ws) c
	| fst w == c = snd w
	| snd w == c = fst w
	| null ws    = c
	| otherwise  = plugboard ws c
	

turn (b1:b2:bs) (r1:r2:rs) (c1:c2:cs) = (( or (zipWith (&&) [b1,b2] (zipWith turnover [r1,r2] [c1,c2])) ): next)
	where next = turn (b2:bs) (r2:rs) (c2:cs)
turn (b:[]) (r:[]) (c:[]) = [b]
-- ((b1 && turnover r1 c1) || (b2 && turnover r2 c2))

increment rc rp =
	let rp_c = map chr rp in
	let toTurnover = turn [False, False, True, True] rc rp_c in
	let rp' = zipWith (+) (fromEnum `map` toTurnover) rp in rp'
	-- let toTurnover = applyListToList (map turnover rc) rp_c in
	-- let rp' = zipWith (+) rp (fromEnum `map` (zipWith (&&) (zipWith (||) (zipWith (&&) toTurnover [False,False,True,True]) (tail toTurnover ++ [True])) [False,True,True,True])) in rp'

setting rc rs rp ref plg = 
	let rotors = [rot $ rotor r | (s,p,r) <- zip3 rs rp rc, let rot = rotate (p-s)] in 
	let rotors' = [rot (rev $ rotor r) | (s,p,r) <- zip3 rs rp rc, let rot = rotate (p-s)] in 
	let wirepath = compositeList (rotors ++ [plugboard plg]) in
	let wirepath_rev = compositeList (reverse (rotors' ++ [plugboard plg])) in
	let curr = wirepath_rev.(rotor ref).wirepath in curr

enigma rc rs rp ref plg =
	[ setting rc rs rp' ref plg | rp' <- iterate (increment rc) (increment rc rp) ]

-- wirepath = compositeList rotors

-- enigma = [ (rev wirepath).reflector.wirepath | x <- iterate (+1) 0]

msg = "LANOTCTOUARBBFPMHPHGCZXTDYGAHGUFXGEWKBLKGJWLQXXTGPJJAVTOCKZFSLPPQIHZFXOEBWIIEKFZLCLOAQJULJOYHSSMBBGWHZANVOIIPYRBRTDJQDJJOQKCXWDNBBTYVXLYTAPGVEATXSONPNYNQFUDBBHHVWEPYEYDOHNLXKZDNWRHDUWUJUMWWVIIWZXIVIUQDRHYMNCYEFUAPNHOTKHKGDNPSAKNUAGHJZSMJBMHVTREQEDGXHLZWIFUSKDQVELNMIMITHBHDBWVHDFYHJOQIHORTDJDBWXEMEAYXGYQXOHFDMYUXXNOJAZRSGHPLWMLRECWWUTLRTTVLBHYOORGLGOWUXNXHMHYFAACQEKTHSJW"



main :: IO()
main = do{
	-- print(applyListToList enigma "AAAAAAAAAAAAAAAA");
	print(applyListToList (enigma rotorC ringS rotorP reflector plugWiring) (replicate 8 'A'));
	print(applyListToList (enigma rotorC ringS rotorP reflector plugWiring) msg);
	print(setting rotorC [1,1,1,1] [1,1,1,1] reflector plugWiring 'A');
	-- print([rp' | rp' <- iterate(increment rotorC) [1,1,1,1]]);
    print ("Hello, World!");
}
