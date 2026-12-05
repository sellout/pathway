### This is a complicated flake. Here’s the rundown:
###
### overlays.default – includes all of the packages from cabal.project
### packages = {
###   default = points to `packages.${defaultGhcVersion}`
###   <ghcVersion>-<cabal-package> = an individual package compiled for one
###                                  GHC version
###   <ghcVersion>-all = all of the packages in cabal.project compiled for one
###                      GHC version
### };
### devShells = {
###   default = points to `devShells.${defaultGhcVersion}`
###   <ghcVersion> = a shell providing all of the dependencies for all
###                  packages in cabal.project compiled for one GHC version
### };
### checks.format = verify that code matches Ormolu expectations
{
  flake-utils,
  flaky,
  flaky-haskell,
  nixpkgs,
  self,
  systems,
}: let
  pname = "pathway";

  supportedSystems = import systems;

  ## This duplicates various bits of cabal.project. See flaky-haskell#44.
  cabalPackages = pkgs: hpkgs: let
    allPackages =
      flaky-haskell.lib.cabalProject2nix
      ../../cabal.project
      pkgs
      hpkgs
      (old: {
        ## These should match `program-options` in ../../cabal.project.
        configureFlags =
          old.configureFlags
          ++ [
            "--ghc-options=-Werror"
            "--ghc-options=-Wall-missed-specialisations"
            "--ghc-options=-Wmissed-specialisations"
            "--ghc-options=-Wwarn=all-missed-specialisations"
            "--ghc-options=-Wwarn=missed-specialisations"
          ];
      });
  in {
    inherit
      (allPackages)
      pathway
      pathway-compat-base
      pathway-compat-directory
      pathway-compat-filepath
      pathway-compat-temporary
      pathway-internal
      pathway-path
      pathway-quickcheck
      pathway-system
      ;
    pathway-compat-file-io =
      if pkgs.lib.versionAtLeast hpkgs.ghc.version "9.6.1"
      then allPackages.pathway-compat-file-io
      ## TODO: This shouldn’t be the _wrong_ derivation, but rather _no_
      ##       derivation. However, my attempts have all run into infinite
      ##       recursion.
      else hpkgs.ghc-compat-plugin;
  };
in
  {
    schemas = {
      inherit
        (flaky.schemas)
        overlays
        homeConfigurations
        packages
        devShells
        projectConfigurations
        checks
        formatter
        ;
    };

    # see these issues and discussions:
    # - NixOS/nixpkgs#16394
    # - NixOS/nixpkgs#25887
    # - NixOS/nixpkgs#26561
    # - https://discourse.nixos.org/t/nix-haskell-development-2020/6170
    overlays = {
      default = final:
        nixpkgs.lib.composeManyExtensions [
          flaky.overlays.default
          (flaky-haskell.lib.overlayHaskellPackages
            (map self.lib.nixifyGhcVersion
              (self.lib.supportedGhcVersions final.stdenv.hostPlatform.system))
            (final: prev:
              nixpkgs.lib.composeManyExtensions [
                (flaky.overlays.haskellDependencies final prev)
                (self.overlays.haskell final prev)
                (self.overlays.haskellDependencies final prev)
              ]))
        ]
        final;

      haskell = flaky-haskell.lib.haskellOverlay cabalPackages;

      ## NB: Dependencies that are overridden because they are broken in
      ##     Nixpkgs should be pushed upstream to Flaky. This is for
      ##     dependencies that we override for reasons local to the project.
      haskellDependencies = final: prev: hfinal: hprev:
        (
          if
            final.stdenv.hostPlatform.system
            == "i686-linux"
            && final.lib.versionAtLeast hprev.ghc.version "9.6"
            && final.lib.versionOlder hprev.ghc.version "9.8"
          then {
            retrie = final.haskell.lib.dontCheck hprev.retrie;
          }
          else {}
        )
        // (
          ## These versions haven’t yet made it into Stackage.
          if final.lib.versionAtLeast hprev.ghc.version "9.12"
          then {
            yaya = hfinal.callHackageDirect {
              pkg = "yaya";
              ver = "0.7.0.0";
              sha256 = "i5YBaKC/30AIj/cSbkEfvYTOfiexD6hoiOOFRVJPJK8=";
            } {};

            yaya-containers = hfinal.callHackageDirect {
              pkg = "yaya-containers";
              ver = "0.2.0.0";
              sha256 = "5q61J7IAfGkOUFJSwU4Leqa/+z7vFdeAOsWXrsuXw1k=";
            } {};

            yaya-hedgehog = hfinal.callHackageDirect {
              pkg = "yaya-hedgehog";
              ver = "0.4.0.0";
              sha256 = "NIZVfKf2WscmnxDTBgRVZZIQ+Bpzg2mZO9VKOzt5V5w=";
            } {};

            yaya-quickcheck = hfinal.callHackageDirect {
              pkg = "yaya-quickcheck";
              ver = "0.3.0.0";
              sha256 = "Z0OPGZmJ1YnMkud5Y4yC6vud+pl1GgRX1/m2ZiQiLGA=";
            } {};

            yaya-unsafe = hfinal.callHackageDirect {
              pkg = "yaya-unsafe";
              ver = "0.5.0.0";
              sha256 = "Xy+ptpJTHyD0+0lvQ9shm4tB/q86tHIF15vCez/jxL0=";
            } {};
          }
          else {}
        );
    };

    homeConfigurations =
      builtins.listToAttrs
      (builtins.map
        (flaky.lib.homeConfigurations.example self [
          ({pkgs, ...}: {
            home.packages = [
              (pkgs.haskell.packages.${
                  self.lib.nixifyGhcVersion
                  (self.lib.systemDefaultGhcVersion pkgs.stdenv.hostPlatform.system)
                }
                .ghcWithPackages (hpkgs: [hpkgs.${pname}]))
            ];
          })
        ])
        supportedSystems);

    lib = {
      nixifyGhcVersion = version:
        "ghc" + nixpkgs.lib.replaceStrings ["."] [""] version;

      ## TODO: Extract this automatically from `pkgs.haskellPackages`.
      defaultGhcVersion = "9.12.5";

      ## GHC 9.12 and later fail to build on i686-linux (`ld.gold` runs out of
      ## address space linking the compiler).
      systemDefaultGhcVersion = system:
        if system == "i686-linux"
        then "9.10.3"
        else self.lib.defaultGhcVersion;

      ## Test the oldest revision possible for each minor release. If it’s not
      ## available in nixpkgs, test the oldest available, then try an older
      ## one via GitHub workflow. Additionally, check any revisions that have
      ## explicit conditionalization. And check whatever version `pkgs.ghc`
      ## maps to in the nixpkgs we depend on.
      testedGhcVersions = system:
        [
          "9.4.8"
          "9.6.7"
          "9.10.3"
        ]
        ++ nixpkgs.lib.optionals (system != "i686-linux") [
          "9.8.4" # There are a number of odd dependency compilation fallures
          ## See `systemDefaultGhcVersion`.
          "9.12.3"
          self.lib.defaultGhcVersion
          "9.14.1"
        ];

      ## The versions that are older than those supported by Nix that we
      ## prefer to test against.
      nonNixTestedGhcVersions = [
        # GHC 8.8 is the oldest supported by Yaya.
        "8.10.1"
        "9.0.1"
        "9.2.1"
        "9.4.1"
        "9.6.1"
        "9.8.1"
        "9.10.1"
        "9.12.1"
        "9.14.1"
      ];

      ## However, provide packages in the default overlay for _every_
      ## supported version.
      supportedGhcVersions = system:
        self.lib.testedGhcVersions system
        ++ nixpkgs.lib.optionals (system != "i686-linux") [
          "9.12.4"
        ];
    };
  }
  // flake-utils.lib.eachSystem supportedSystems
  (system: let
    pkgs = nixpkgs.legacyPackages.${system}.appendOverlays [
      ## NB: This uses `self.overlays.default` because packages need to be
      ##     able to find other packages in this flake as dependencies.
      self.overlays.default
    ];
  in {
    packages =
      {
        default =
          self.packages.${system}."${self.lib.nixifyGhcVersion (self.lib.systemDefaultGhcVersion system)}_all";
      }
      // flaky-haskell.lib.mkPackages
      pkgs
      (map self.lib.nixifyGhcVersion (self.lib.supportedGhcVersions system))
      cabalPackages;

    devShells =
      {
        default =
          self.devShells.${system}.${self.lib.nixifyGhcVersion (self.lib.systemDefaultGhcVersion system)};
      }
      // self.projectConfigurations.${system}.devShells
      // flaky-haskell.lib.mkDevShells
      pkgs
      (map self.lib.nixifyGhcVersion (self.lib.supportedGhcVersions system))
      cabalPackages
      (hpkgs:
        [self.projectConfigurations.${system}.packages.path]
        ## NB: Haskell Language Server no longer supports GHC <9.6.
        ++ nixpkgs.lib.optional
        (nixpkgs.lib.versionAtLeast hpkgs.ghc.version "9.6"
          ## TODO: With Nixpkgs 25.11, HLS complains about conflicting package
          ##       versions in these combinations, so skip it.
          && !(pkgs.stdenv.hostPlatform.isLinux
            && nixpkgs.lib.versionAtLeast hpkgs.ghc.version "9.8"
            && nixpkgs.lib.versionOlder hpkgs.ghc.version "9.10"))
        hpkgs.haskell-language-server);

    projectConfigurations =
      flaky.lib.projectConfigurations.haskell {inherit pkgs self;};

    checks = self.projectConfigurations.${system}.checks;
    formatter = self.projectConfigurations.${system}.formatter;
  })
