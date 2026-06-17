
all: main
	cp build/main main.exe

main: clean
	mkdir build
	cp main.hs build/main.hs
	ghc -dynamic --make build/main.hs

test:
	ghci main.hs

clean:
	rm -r build 2> /dev/null || :
	rm main.exe 2> /dev/null || :

.PHONY=clean
.PHONY=all
