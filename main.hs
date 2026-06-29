import Options.Applicative

import Rotors

ringS = [1,1,1,1]
[ringSG, ringS1, ringS2, ringS3] = ringS

rotorP = [1,1,1,1]
[rotorPG, rotorP1, rotorP2, rotorP3] = rotorP

rotorC = [BETA,I,I,I]
[rotorCG, rotorC1, rotorC2, rotorC3] = rotorC

-- rotorS = applyListToList [rotate (1-x) | x <- ringS] rotorC
-- [rotorS1, rotorS2, rotorS3, rotorSG] = rotorS

reflector = UKW_B

plugboard a = a

increment rc rp =
	let rp_c = map chr rp in
	let toTurnover = applyListToList (map turnover rc) rp_c in
	let rp' = zipWith (+) rp (tail(fromEnum `map` toTurnover) ++ [1]) in rp'

setting rc rs rp ref plg = 
	let rotors = [rot $ rotor r | (s,p,r) <- zip3 rs rp rc, let rot = rotate (p-s)] in 
	let rotors' = [rot (rev $ rotor r) | (s,p,r) <- zip3 rs rp rc, let rot = rotate (p-s)] in 
	let wirepath = compositeList rotors in
	let wirepath_rev = compositeList (reverse rotors') in
	let curr = wirepath_rev.(rotor ref).wirepath in curr

enigma rc rs rp ref =
	[ setting rc rs rp' ref | rp' <- iterate (increment rc) rp ]

-- wirepath = compositeList rotors

-- enigma = [ (rev wirepath).reflector.wirepath | x <- iterate (+1) 0]

main :: IO()
main = do{
	-- print(applyListToList enigma "AAAAAAAAAAAAAAAA");
	print(applyListToList (enigma rotorC ringS rotorP reflector) "AAAAAAAA");
	print(setting rotorC [1,1,1,1] [1,1,1,1] reflector 'A');
	-- print([rp' | rp' <- iterate(increment rotorC) [1,1,1,1]]);
    print ("Hello, World!");
}
