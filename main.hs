import Options.Applicative

import Rotors

ringS = [5,16,5,12]
-- ringS = [1,1,1,1]
[ringSG, ringS1, ringS2, ringS3] = ringS

rotorP = [3,4,19,26]
-- rotorP = [1,16,16,16]
[rotorPG, rotorP1, rotorP2, rotorP3] = rotorP

rotorC = [BETA,V,VI,VIII]
-- rotorC = [BETA,I,I,I]
[rotorCG, rotorC1, rotorC2, rotorC3] = rotorC

-- rotorS = applyListToList [rotate (1-x) | x <- ringS] rotorC
-- [rotorS1, rotorS2, rotorS3, rotorSG] = rotorS

reflect = UKW_C
-- reflect = UKW_B

plugWiring = [('A','E'),('B','F'),('C','M'),('D','Q'),('H','U'),('J','N'),('L','X'),('P','R'),('S','Z'),('V','W')]
-- plugWiring = []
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

-- enigma = [ (rev wirepath).reflect.wirepath | x <- iterate (+1) 0]

msg = "LANOTCTOUARBBFPMHPHGCZXTDYGAHGUFXGEWKBLKGJWLQXXTGPJJAVTOCKZFSLPPQIHZFXOEBWIIEKFZLCLOAQJULJOYHSSMBBGWHZANVOIIPYRBRTDJQDJJOQKCXWDNBBTYVXLYTAPGVEATXSONPNYNQFUDBBHHVWEPYEYDOHNLXKZDNWRHDUWUJUMWWVIIWZXIVIUQDRHYMNCYEFUAPNHOTKHKGDNPSAKNUAGHJZSMJBMHVTREQEDGXHLZWIFUSKDQVELNMIMITHBHDBWVHDFYHJOQIHORTDJDBWXEMEAYXGYQXOHFDMYUXXNOJAZRSGHPLWMLRECWWUTLRTTVLBHYOORGLGOWUXNXHMHYFAACQEKTHSJW"

-- data Setting :: (* -> *)

-- instance Show Setting where
-- 	showsPrec d a = (showsPrec 10 (rotors a)) . (showsPrec 10 (ringSettings a))

-- instance Read Setting where
-- 	readsPrec d r = readParen True 
-- 		(\r -> [(Setting r rS rP rf pl, rest) | 
-- 			("Leaf", s1) <- lex r,
-- 			(r, s2) <- readList s1,
-- 			(rS, s3) <- readList s2,
-- 			(rP, s4) <- readList s3,
-- 			(rf, s5) <- readsPrec 1 s4,
-- 			(pl, rest) <- readList s5
-- 		]) r

data Setting = Setting {
	rotors :: [Rotor],
	ringSettings :: [Int],
	rotorPosition :: [Char],
	reflector :: Rotor,
	plugboardWiring :: [(Char,Char)]
} deriving (Show, Read)

abcde = Setting {rotors=rotorC,ringSettings=ringS,rotorPosition=(map chr rotorP),reflector=reflect,plugboardWiring=plugWiring}

parser :: Parser Setting
parser = option auto
		(  long "config"
		<> metavar "STRING"
		<> showDefault
		<> value abcde
		<> help "String is of form 'Setting {rotors=[<4*Rotor>],ringSettings=[<4*Int>],rotorPosition=[<4*Char>],reflector=<Rotor>,plugboardWiring=[(<Char>,<Char>)...]}' Rotor is from I->VIII or BETA and GAMMA, Reflector is UKW_B or UKW_C" )

main :: IO()
main = encrypt =<< execParser opts
	where 
		opts = info (parser <**> helper)
			(
				fullDesc
				<> progDesc "Decipher enigma encrypted messages of the enemy"
				<> header "Enigma emulator"
			)
-- main = do{
	-- print(applyListToList enigma "AAAAAAAAAAAAAAAA");
	-- let rrr = (read::String -> Rotor) "V" in
	--    print (rrr);
	-- let abc = (Setting {rotors=rotorC,ringSettings=ringS,rotorPosition=rotorP,reflector=reflect,plugboardWiring=plugWiring}) in
	--    print (abc::Setting);
	-- print(applyListToList (enigma rotorC ringS rotorP reflect plugWiring) (replicate 8 'A'));
	-- print(applyListToList (enigma rotorC ringS rotorP reflect plugWiring) msg);
	-- print(setting rotorC [1,1,1,1] [1,1,1,1] reflect plugWiring 'A');
	-- print([rp' | rp' <- iterate(increment rotorC) [1,1,1,1]]);
    -- print ("Hello, World!");
-- }

encrypt :: Setting -> IO()
encrypt setting = do
	interact (applyListToList (enigma rc rs rp ref plg))
	-- interact (id)
	print (setting)
	where 
		rc = rotors setting
		rs = ringSettings setting
		rp = map (num) (rotorPosition setting)
		ref = reflector setting
		plg = plugboardWiring setting
	
encrypt _ = return ()

