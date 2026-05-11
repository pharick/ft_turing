{
  description = "OCaml development environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/master";
    utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, utils }:
    utils.lib.eachDefaultSystem (system:
    let
        pkgs = import nixpkgs { inherit system; };
      in
      {
        devShells.default = pkgs.mkShell {
        buildInputs = [ 
            pkgs.gnumake 
            pkgs.libev 
            pkgs.openssl
            pkgs.unzip
          ];
        shellHook = ''
            # 1. Run make init
            if [ -f Makefile ]; then
              echo "Running make init..."
              make init
            else
              echo "No Makefile found, skipping make init."
            fi

            # 2. Source the shell environment script
            if [ -f ./shell.sh ]; then
              echo "Sourcing shell.sh..."
              source ./shell.sh
            else
              echo "No shell.sh found, skipping."
            fi
          '';
        };
      });
}
