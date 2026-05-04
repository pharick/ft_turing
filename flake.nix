{
  description = "OCaml development environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/master";
    utils.url = "github:numtide/flake-utils";
    dune-src = {
      url = "github:ocaml/dune/3.22.1"; # Or "github:ocaml/dune/main" for bleeding edge
      flake = false;
    };
  };

  outputs = { self, nixpkgs, utils, dune-src }:
    utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };
        # Use the latest OCaml compiler available in nixpkgs
        ocamlPkgs = pkgs.ocamlPackages;
        dune_3 = pkgs.ocamlPackages.dune_3.overrideAttrs (oldAttrs: {
          version = "3.22.1";
          src = dune-src;
          doCheck = false;
        });
      in
      {
        devShells.default = pkgs.mkShell {
          nativeBuildInputs = with pkgs; [
            pkgs.opam
            # The Build System
            dune_3
            # The Compiler and core tools
            ocamlPkgs.ocaml
            ocamlPkgs.utop
            ocamlPkgs.findlib
            # Editor Support (The Brains)
            ocamlPkgs.ocaml-lsp
            ocamlPkgs.ocamlformat
            # for lsp-hover proper formating
            ocamlPkgs.ocamlformat-rpc-lib
            # library for reading, writing, and manipulating JSON in the OCaml ecosystem
            ocamlPkgs.yojson
            ocamlPkgs.alcotest
          ];

          shellHook = ''
            echo "OCaml ${ocamlPkgs.ocaml.version} development environment loaded"
          '';
        };
      });
}
