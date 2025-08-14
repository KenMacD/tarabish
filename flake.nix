{
  description = "Tarabish Elixir dev environment";

  # From:
  # * https://github.com/the-nix-way/dev-templates/blob/7209fa2f8cd9e4a6a25a3249b74dcaee7065a90f/elixir/flake.nix
  # * https://github.com/rajrajhans/phoenix-elixir-nix-starter/blob/cd8723791a429b9538a4b3b611b1d9d8f8572f0a/flake.nix

  inputs.nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";

  outputs = inputs: let
    supportedSystems = [
      "x86_64-linux"
      "aarch64-linux"
      "x86_64-darwin"
      "aarch64-darwin"
    ];
    forEachSupportedSystem = f:
      inputs.nixpkgs.lib.genAttrs supportedSystems (
        system:
          f {
            pkgs = import inputs.nixpkgs {
              inherit system;
              overlays = [inputs.self.overlays.default];
            };
          }
      );
  in {
    overlays.default = final: prev: rec {
      erlang = final.beam.interpreters.erlang_27;
      pkgs-beam = final.beam.packagesWith erlang;
      elixir = pkgs-beam.elixir_1_18;
    };

    devShells = forEachSupportedSystem (
      {pkgs}: {
        default = pkgs.mkShell {
          packages = with pkgs;
            [
              pkgs-beam.erlang-ls
              pkgs-beam.elixir

              nodejs_20

              # sh: line 1: watchman: command not found
              # https://github.com/parcel-bundler/watcher/pull/198
              watchman # 
            ]
            ++
            # Linux only
            pkgs.lib.optionals pkgs.stdenv.isLinux (
              with pkgs; [
                gigalixir
                inotify-tools
                libnotify
              ]
            )
            ++
            # macOS only
            pkgs.lib.optionals pkgs.stdenv.isDarwin (
              with pkgs; [
                terminal-notifier
              ]
            );
          shellHook = ''
            # this isolates mix to work only in local directory
            mkdir -p .nix-mix .nix-hex
            export MIX_HOME=$PWD/.nix-mix
            export HEX_HOME=$PWD/.nix-hex

            export MIX_ENV=dev
          '';
        };
      }
    );
  };
}
