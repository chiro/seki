{
  description = "Pinned seki CI and real-river integration environment";

  inputs.nixpkgs.url =
    "github:NixOS/nixpkgs/c4761e97a7a1219b83355ea42658cecc5f6d9b40";
  inputs.nixpkgs-ghc.url =
    "github:NixOS/nixpkgs/3ec636362e1816bc2f0888fa0fa2c69f1bc9e504";

  outputs = { nixpkgs, nixpkgs-ghc, ... }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      toolchainPkgs = import nixpkgs-ghc { inherit system; };
      haskellPackages = toolchainPkgs.haskell.packages.ghc9103;
      ghc = haskellPackages.ghc;
      cabal = toolchainPkgs.cabal-install;
      sekiPackage = toolchainPkgs.haskell.lib.appendConfigureFlag
        (haskellPackages.callCabal2nix "seki" ./. { })
        "--enable-optimization=2";
      configCompiler = haskellPackages.ghcWithPackages (p: with p; [
        aeson binary bytestring containers directory filepath network
        process stm text transformers unix sekiPackage
      ]);
      configEnvironment = toolchainPkgs.writeShellApplication {
        name = "seki-config-env";
        runtimeInputs = [
          configCompiler cabal toolchainPkgs.stdenv.cc
          toolchainPkgs.coreutils
        ];
        text = ''
          export GHC_ENVIRONMENT=-
          exec "$@"
        '';
      };
      configTemplates = builtins.path {
        path = ./examples/config;
        name = "seki-config-templates";
      };
      configLauncher = toolchainPkgs.writeShellScriptBin "seki" ''
        unset SEKI_CONFIG_CABAL_CONFIG
        case $0 in
          /*) export SEKI_CONFIG_LAUNCHER="$0" ;;
          *) export SEKI_CONFIG_LAUNCHER="$PWD/$0" ;;
        esac
        export SEKI_CONFIG_GHC=${configCompiler}/bin/ghc
        export SEKI_CONFIG_CABAL=${cabal}/bin/cabal
        export SEKI_CONFIG_ENV=${configEnvironment}/bin/seki-config-env
        export SEKI_CONFIG_TEMPLATES=${configTemplates}
        export SEKI_CONFIG_DEFAULT=${sekiPackage}/bin/seki-default
        exec ${sekiPackage}/bin/seki "$@"
      '';
      configDelivery = toolchainPkgs.runCommand "seki-config-delivery" { } ''
        mkdir -p "$out/bin"
        ln -s ${configEnvironment}/bin/seki-config-env "$out/bin/seki-config-env"
        ln -s ${sekiPackage}/bin/seki-default "$out/bin/seki-default"
        ln -s ${sekiPackage}/bin/sekictl "$out/bin/sekictl"
        ln -s ${configLauncher}/bin/seki "$out/bin/seki"
      '';
      fcitx5WithMozc = pkgs.qt6Packages.fcitx5-with-addons.override {
        addons = [ pkgs.fcitx5-mozc ];
      };
      version = package: package.version or "unknown";
    in
    {
      packages.${system} = {
        default = configDelivery;
        config-delivery = configDelivery;
      };

      devShells.${system} = {
        unit = haskellPackages.shellFor {
          packages = _: [ sekiPackage ];
          withHoogle = false;
          nativeBuildInputs = [
            cabal
            pkgs.cbmc
            pkgs.coreutils
            pkgs.python3
            toolchainPkgs.fourmolu
            haskellPackages.weeder
          ];
        };

        ci = haskellPackages.shellFor {
          packages = _: [ sekiPackage ];
          withHoogle = false;
          nativeBuildInputs = [
            cabal
            fcitx5WithMozc
            pkgs.coreutils
            pkgs.dbus
            pkgs.dejavu_fonts
            pkgs.foot
            pkgs.glib
            pkgs.stdenv.cc
            pkgs.pkg-config
            pkgs.pixman
            pkgs.wlroots_0_20
            pkgs.wayland
            pkgs.libxkbcommon
            pkgs.river
            pkgs.waybar
            pkgs.python3
            pkgs.wlr-randr
            pkgs.wtype
            pkgs.xdotool
            pkgs.xterm
            pkgs.xwayland
          ];

          FONTCONFIG_FILE = pkgs.makeFontsConf {
            fontDirectories = [ pkgs.dejavu_fonts ];
          };
          WLR_RENDERER = "pixman";
        };
      };

      integrationVersions.${system} = {
        cabal-install = version cabal;
        dbus = version pkgs.dbus;
        fcitx5 = version pkgs.fcitx5;
        fcitx5-mozc = version pkgs.fcitx5-mozc;
        foot = version pkgs.foot;
        ghc = version ghc;
        nixpkgs = "c4761e97a7a1219b83355ea42658cecc5f6d9b40";
        nixpkgs-ghc = "3ec636362e1816bc2f0888fa0fa2c69f1bc9e504";
        renderer = "pixman";
        river = version pkgs.river;
        waybar = version pkgs.waybar;
        wlr-randr = version pkgs.wlr-randr;
        wlroots = version pkgs.wlroots_0_20;
        wtype = version pkgs.wtype;
        xdotool = version pkgs.xdotool;
        xterm = version pkgs.xterm;
        xwayland = version pkgs.xwayland;
      };
    };
}
