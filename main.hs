func :: [Integer] -> Integer
func [] = 0
func (x:xs) = 1 + func xs

main :: IO()
main = do
    print ("Hello, World!")
    print (func [1,2,3])
