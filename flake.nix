{
  description = "postfix: minimal RPN calculator PWA in Elm";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { nixpkgs, ... }:
    {
      devShells = nixpkgs.lib.genAttrs [ "x86_64-darwin" "aarch64-darwin" "x86_64-linux" "aarch64-linux" ] (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = pkgs.mkShell {
            packages = with pkgs; [
              elmPackages.elm
              elmPackages.elm-format
              elmPackages.elm-test
              esbuild
              gnumake
            ];
          };
        }
      );
    };
}
