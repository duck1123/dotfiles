{
  description = "Documentation tooling: the Doccupine CLI for MDX docs sites";
  homeManager =
    { inputs, pkgs, ... }:
    {
      # Packaged in modules/flake/packages.nix; brings its own node and pnpm.
      home.packages = [ inputs.self.packages.${pkgs.stdenv.hostPlatform.system}.doccupine ];
    };
}
