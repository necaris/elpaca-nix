{
  description = "Nix + Emacs (with Elpaca): package detection and lockfile tools";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      description = "Nix + Emacs (with Elpaca): package detection and lockfile tools";

      forAllSystems =
        f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      mkPackage =
        pkgs: epkgs:
        epkgs.melpaBuild {
          pname = "elpaca-nix";
          version = "0.1.0";
          commit = self.rev or self.dirtyRev or "unknown";
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [
              ./elpaca-nix.el
              ./LICENSE
            ];
          };
          packageRequires = [ epkgs.elpaca ];
          nativeBuildInputs = [ pkgs.git ];

          meta = {
            inherit description;
            homepage = "https://github.com/necaris/elpaca-nix";
            license = pkgs.lib.licenses.gpl3Plus;
            platforms = pkgs.lib.platforms.all;
          };
        };
    in
    {
      overlays.default = final: prev: {
        emacsPackagesFor =
          emacs:
          (prev.emacsPackagesFor emacs).overrideScope (
            efinal: _eprev: {
              elpaca-nix = mkPackage final efinal;
            }
          );
      };

      packages = forAllSystems (
        pkgs:
        let
          elpaca-nix = mkPackage pkgs pkgs.emacsPackages;
        in
        {
          inherit elpaca-nix;
          default = elpaca-nix;
        }
      );

      checks = forAllSystems (
        pkgs:
        let
          emacsWithLinters = (pkgs.emacsPackagesFor pkgs.emacs-nox).emacsWithPackages (epkgs: [
            epkgs.elpaca
            epkgs.package-lint
            epkgs.relint
          ]);
        in
        {
          package = self.packages.${pkgs.stdenv.hostPlatform.system}.elpaca-nix;

          tests = pkgs.runCommand "elpaca-nix-checks" {
            src = pkgs.lib.fileset.toSource {
              root = ./.;
              fileset = pkgs.lib.fileset.unions [
                ./elpaca-nix.el
                ./test
                ./Makefile
              ];
            };
            nativeBuildInputs = [
              emacsWithLinters
              pkgs.git
              pkgs.gnumake
            ];
          } ''
            cp -r "$src"/. .
            chmod -R u+w .
            make compile checkdoc lint relint test
            touch "$out"
          '';
        }
      );

      devShells = forAllSystems (
        pkgs:
        let
          emacsDev = (pkgs.emacsPackagesFor pkgs.emacs).emacsWithPackages (epkgs: [
            epkgs.elpaca
            epkgs.package-lint
            epkgs.relint
            epkgs.undercover
          ]);
        in
        {
          default = pkgs.mkShell {
            packages = [
              emacsDev
              pkgs.git
              pkgs.gnumake
            ];
          };
        }
      );
    };
}
