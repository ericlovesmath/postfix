.PHONY: build test format serve

build:
	elm make src/Main.elm --optimize --output=elm.js
	esbuild elm.js --minify --allow-overwrite --outfile=elm.js

test:
	elm-format --validate src tests
	elm-test

format:
	elm-format --yes src tests

serve: build
	python3 -m http.server 8765 --bind 127.0.0.1
