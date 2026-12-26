{
  description = "fficxx";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };
  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        haskellOverlay = final: hself: hsuper: rec {
          stdcxxSrc = import ./stdcxx-gen/gen.nix {
            inherit (final) lib stdenv;
            haskellPackages = hself;
          };
          tmfTestSrc = import ./fficxx-multipkg-test/template-member/gen.nix {
            inherit (final) stdenv;
            haskellPackages = hself;
          };
          tmplDepTestSrc = import ./fficxx-multipkg-test/template-dep/gen.nix {
            inherit (final) stdenv;
            haskellPackages = hself;
          };
          tmplTopLevelTestSrc =
            import ./fficxx-multipkg-test/template-toplevel/gen.nix {
              inherit (final) stdenv;
              haskellPackages = hself;
            };
          enumTestSrc = import ./fficxx-multipkg-test/enum/gen.nix {
            inherit (final) stdenv;
            haskellPackages = hself;
          };

          "template" = final.haskell.lib.doJailbreak (hsuper.template);

          # nixpkgs has 1.14.1.0, which does not compile with GHC 9.14.2.
          "ghc-exactprint" =
            if final.lib.versionAtLeast hsuper.ghc.version "9.14"
            && final.lib.versionOlder hsuper.ghc-exactprint.version "1.14.4"
            then
              hself.callHackageDirect {
                pkg = "ghc-exactprint";
                ver = "1.14.4.0";
                sha256 = "sha256-b1/MoUY2SJuPLeyxBQ3OKOOnBI8ZsRHOAv/A+bNWaOM=";
              } { }
            else
              hsuper.ghc-exactprint;

          "fficxx-runtime" =
            hself.callCabal2nix "fficxx-runtime" ./fficxx-runtime { };
          "fficxx" = hself.callCabal2nix "fficxx" ./fficxx { };
          "stdcxx" = hself.callCabal2nix "stdcxx" stdcxxSrc { };
          "fficxx-test" = hself.callCabal2nix "fficxx-test" ./fficxx-test { };
          "fficxx-multipkg-test" =
            hself.callCabal2nix "fficxx-multipkg-test" ./fficxx-multipkg-test
            { };
          "enum-test" = hself.callCabal2nix "enum-test" enumTestSrc { };
          "tmf-test" = hself.callCabal2nix "tmf-test" tmfTestSrc { };
          "tmpl-dep-test" =
            hself.callCabal2nix "tmpl-dep-test" tmplDepTestSrc { };
          "tmpl-dup-inst" = hself.callCabal2nix "tmpl-dup-inst"
            ./fficxx-multipkg-test/tmpl-dup-inst { };
          "tmpl-toplevel-test" =
            hself.callCabal2nix "tmpl-toplevel-test" tmplTopLevelTestSrc { };

        };

        pkgs = import nixpkgs { inherit system; };

        localPackages = [
          "fficxx"
          "fficxx-runtime"
          "stdcxx"
          "enum-test"
          "fficxx-test"
          "fficxx-multipkg-test"
          "tmf-test"
          "tmpl-dep-test"
          "tmpl-dup-inst"
          "tmpl-toplevel-test"
        ];

        # Most dependencies are not in the binary cache for non-default GHCs.
        # Skip their tests, docs and profiling libs to keep the build short.
        # The packages in this repository are not affected.
        fastDepsOverlay = hself: hsuper: {
          mkDerivation = args:
            hsuper.mkDerivation (args
              // pkgs.lib.optionalAttrs
              (!(builtins.elem args.pname localPackages)) {
                doCheck = false;
                doBenchmark = false;
                doHaddock = false;
                enableLibraryProfiling = false;
              });
        };

        # Profiling libs of dependencies are not available.
        noProfilingOverlay = hself: hsuper:
          pkgs.lib.genAttrs localPackages (name:
            pkgs.haskell.lib.disableLibraryProfiling hsuper.${name});

        hpkgsFor = compiler:
          ((pkgs.haskell.packages.${compiler}.extend fastDepsOverlay).extend
            (haskellOverlay pkgs)).extend noProfilingOverlay;

        mkShellFor = compiler:
          let
            pyenv = pkgs.python3.withPackages
              (p: [ p.sphinx p.sphinx_rtd_theme p.myst-parser ]);
          in (hpkgsFor compiler).shellFor {
            packages = ps: [ ps.fficxx ps.fficxx-runtime ];
            extraDependencies = ps: {
              libraryHaskellDepends = [ ps.hspec-discover ];
            };

            buildInputs = [ pkgs.cabal-install pkgs.ormolu pkgs.nixfmt pyenv ];
            withHoogle = false;
            shellHook = ''
              export PS1="\n[fficxx:\w]$ \0"  
            '';
          };

        supportedCompilers = [ "ghc9103" "ghc9142" ];
      in {
        packages =
          pkgs.lib.genAttrs supportedCompilers (compiler: hpkgsFor compiler);

        inherit haskellOverlay;

        devShells =
          pkgs.lib.genAttrs supportedCompilers (compiler: mkShellFor compiler);
      });
}
