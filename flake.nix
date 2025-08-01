{
  description = "";

  # https://nixpk.gs/pr-tracker.html?pr=423137
  #inputs.nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
  inputs.nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable-small";

  outputs = inputs: let
    supportedSystems = ["x86_64-linux"];
    forEachSupportedSystem = f:
      inputs.nixpkgs.lib.genAttrs supportedSystems (system:
        f {
          pkgs = import inputs.nixpkgs {
            inherit system;
            overlays = [inputs.self.overlays.default];
          };
        });
  in {
    overlays.default = final: prev: rec {
      # erlang = final.beam.interpreters.erlang_28;
      erlang = final.beam.interpreters.erlang_27;
      pkgs-beam = final.beam.packagesWith erlang;
      # elixir = pkgs-beam.elixir_1_19;
    };

    devShells = forEachSupportedSystem ({pkgs}: {
      default = pkgs.mkShell {
        packages = with pkgs; [
          thrift

          pkgs-beam.erlang
          pkgs-beam.rebar3
          pkgs-beam.erlang-ls

          nodejs
          pnpm
        ];
        shellHook = ''
        '';
      };
    });
  };
}
