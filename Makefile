
all: main
	echo "OK"

main: clean
	ghc -dynamic --make -outputdir build -i ./rotors.hs -o enigma main.hs

test: all
	./enigma

clean:
	rm -r build 2> /dev/null || :
	rm enigma 2> /dev/null || :

.PHONY=clean
.PHONY=all
