# Postfix

A small RPN calculator with named variables as a PWA in Elm

<img src="docs/screenshot.png" alt="Splitting an itemized bill" width="300">

Example: Splitting an itemized bill three ways, with a shared appetizer `s`,
tax `t` and tip `p`.

## Building

```sh
nix develop

make test
make format
make build
make serve   # build, then serve on http://localhost:8765
```
