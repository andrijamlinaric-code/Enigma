import Options.Applicative

import Rotors

ringS = [1,1,1,1]
[ringS1, ringS2, ringS3, ringSG] = ringS

rotorP = [1,1,1,1]
[rotorP1, rotorP2, rotorP3, rotorPG] = rotorP

rotorC = [i,i,i,beta]
[rotorC1, rotorC2, rotorC3, rotorCG] = rotorC

-- rotorS = applyListToList [rotate (1-x) | x <- ringS] rotorC
-- [rotorS1, rotorS2, rotorS3, rotorSG] = rotorS

reflector = ukw_b

enigma rc rs rp ref = 
	let rotors = applyListToList [rotate (y-x) | (x,y) <- zip rs rp] rc in 
	let wirepath = compositeList rotors in
	let curr = (rev wirepath).ref.wirepath in [curr]

-- wirepath = compositeList rotors

-- enigma = [ (rev wirepath).reflector.wirepath | x <- iterate (+1) 0]

main :: IO()
main = do{
	-- print(applyListToList enigma "AAAAAAAAAAAAAAAA");
	print(head (enigma rotorC ringS rotorP reflector) 'A');
    print ("Hello, World!");
}
