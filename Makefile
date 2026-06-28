
all: main
	echo "OK"

main: clean
	ghc -dynamic --make -outputdir build -o enigma main.hs

test:
	ghci main.hs

clean:
	rm -r build 2> /dev/null || :
	rm enigma 2> /dev/null || :

.PHONY=clean
.PHONY=all
