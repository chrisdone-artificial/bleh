{
  description = "bleh: metadata-only Haskell definitions, implemented on demand by an LLM";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hpkgs = pkgs.haskellPackages;

        # The GHC that bleh shells out to when compiling / type checking /
        # property checking generated code. QuickCheck must be available.
        runtimeGhc = hpkgs.ghcWithPackages (p: [
          p.QuickCheck p.containers p.text
          # for programs bleh builds: web servers and reading bleh.db
          p.aeson p.http-types p.sqlite-simple p.wai p.warp
        ]);

        # The deno that bleh uses for TypeScript definitions: type checking,
        # running, fast-check properties and bundling React apps. npm
        # packages (react, fast-check) are fetched into deno's cache on
        # first use and pinned in output/deno.lock.
        runtimeDeno = pkgs.deno;

        bleh-unwrapped = hpkgs.callCabal2nix "bleh" ./. { };

        bleh = pkgs.runCommand "bleh" { nativeBuildInputs = [ pkgs.makeWrapper ]; } ''
          mkdir -p $out/bin
          makeWrapper ${bleh-unwrapped}/bin/bleh $out/bin/bleh \
            --set-default BLEH_GHC ${runtimeGhc}/bin/ghc \
            --set-default BLEH_DENO ${runtimeDeno}/bin/deno
        '';
      in {
        packages.default = bleh;
        packages.bleh = bleh;
        packages.bleh-unwrapped = bleh-unwrapped;

        apps.default = flake-utils.lib.mkApp { drv = bleh; };

        devShells.default = hpkgs.shellFor {
          packages = _: [ bleh-unwrapped ];
          withHoogle = false;
          nativeBuildInputs = [
            hpkgs.cabal-install
            hpkgs.haskell-language-server
            pkgs.sqlite
            runtimeDeno
          ];
          shellHook = ''
            export BLEH_GHC=${runtimeGhc}/bin/ghc
            export BLEH_DENO=${runtimeDeno}/bin/deno
          '';
        };
      });
}
