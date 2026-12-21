.PHONY: build test format

build:
	elm make src/Main.elm --optimize --output=elm.js
	esbuild elm.js --minify --allow-overwrite --outfile=elm.js

test:
	elm-format --validate src tests
	elm-test

format:
	elm-format --yes src tests
