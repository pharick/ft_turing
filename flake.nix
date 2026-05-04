{
  description = "OCaml development environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, utils }:
    utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };
        # Use the latest OCaml compiler available in nixpkgs
        ocamlPkgs = pkgs.ocamlPackages_latest;
      in
      {
        devShells.default = pkgs.mkShell {
          nativeBuildInputs = with pkgs; [
            # The Build System
            dune_3
            # The Compiler and core tools
            ocamlPkgs.ocaml
            ocamlPkgs.utop
            ocamlPkgs.findlib
            # Editor Support (The Brains)
            ocamlPkgs.ocaml-lsp
            ocamlPkgs.ocamlformat
          ];

          shellHook = ''
            echo "OCaml ${ocamlPkgs.ocaml.version} development environment loaded"
          '';
        };
      });
}
