{
  description = "MaPLe (MPL): a compiler for parallel functional programming in Standard ML";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      lib = nixpkgs.lib;

      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
      forAllSystems = f: lib.genAttrs systems
        (system: f nixpkgs.legacyPackages.${system});

      rev = self.shortRev or self.dirtyShortRev or "unknown";
      date = self.lastModifiedDate or "19700101";
      version = "unstable-${builtins.substring 0 4 date}-${builtins.substring 4 2 date}-${builtins.substring 6 2 date}";

      # MPL is bootstrapped with MLton. The C compiler and GMP paths used at
      # build time are recorded in the installed 'mpl' driver, so MPL can
      # compile programs without them being in the environment, but it means
      # that MPL will use whatever C compiler it was compiled with.
      mkMpl = { stdenv, gmp, mlton, which }:
        stdenv.mkDerivation {
          pname = "mpl";
          inherit version;
          src = self;

          nativeBuildInputs = [ mlton which ];
          buildInputs = [ gmp ];
          strictDeps = true;

          # Same as for MLton in nixpkgs.
          enableParallelBuilding = false;

          preBuild = ''
            # The build runs scripts with '#!/usr/bin/env bash', but there is no
            # /usr/bin/env in the build sandbox.
            patchShebangs .

            makeFlagsArray=(
              MLTON_VERSION="${version} ${rev}"
              CC="$(type -p cc)"
              PREFIX="$out"
              WITH_GMP_INC_DIR="${lib.getDev gmp}/include"
              WITH_GMP_LIB_DIR="${lib.getLib gmp}/lib"
            )
          '';

          meta = {
            description = "Compiler for parallel functional programming in Standard ML, based on MLton";
            homepage = "https://github.com/MPLLang/mpl";
            license = lib.licenses.hpnd;
            platforms = mlton.meta.platforms;
            mainProgram = "mpl";
          };
        };
    in {
      packages = forAllSystems (pkgs: rec {
        mpl = pkgs.callPackage mkMpl { };
        default = mpl;
      });

      overlays.default = final: prev: {
        mpl = final.callPackage mkMpl { };
      };

      # For working on MPL itself: everything needed to run 'make'.
      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs; [ mlton gmp which ];
        };
      });
    };
}
