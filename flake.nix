{
  description = "Keymap support for use-package";

  inputs = {
    flake-parts = {
      inputs = {
        nixpkgs-lib = {
          follows = "nixpkgs";
        };
      };

      url = "git+https://github.com/hercules-ci/flake-parts.git?ref=main";
    };

    nixpkgs = {
      url = "git+https://github.com/NixOS/nixpkgs.git?ref=nixpkgs-unstable";
    };
  };

  outputs =
    inputs@{
      flake-parts,
      nixpkgs,
      self,
      ...
    }:
    let
      inherit (flake-parts.lib)
        mkFlake
        ;

      projectRoot = ./.;
    in
    mkFlake
      {
        inherit
          inputs
          ;
      }
      {
        imports = [
          flake-parts.flakeModules.partitions
        ];

        flake = {
          overlays = {
            default =
              _: prev:
              let
                inherit (prev)
                  emacsPackagesFor
                  ;

                emacs-use-package-keymap =
                  {
                    lib,
                    melpaBuild,
                    ...
                  }:
                  let
                    inherit (lib)
                      licenses
                      maintainers
                      ;
                  in
                  melpaBuild {
                    files = ''("*.el")'';

                    meta = {
                      description = "Keymap support for use-package";
                      homepage = "https://github.com/brsvh/emacs-use-package-keymap";
                      license = licenses.gpl3Plus;
                      maintainers = with maintainers; [ brsvh ];
                    };

                    pname = "use-package-keymap";
                    src = projectRoot + /lisp;
                    version = "0.1.0";
                  };

                scope = final: _: {
                  use-package-keymap = final.callPackage emacs-use-package-keymap { };
                };
              in
              {
                emacsPackagesFor = emacs: (emacsPackagesFor emacs).overrideScope scope;
              };
          };
        };

        partitionedAttrs = {
          devShells = "tool";
          formatter = "tool";
        };

        partitions = {
          tool = {
            extraInputsFlake = projectRoot + /tool;

            module =
              {
                ...
              }:
              {
                imports = [
                  (projectRoot + /tool/flake-module.nix)
                ];
              };
          };
        };

        perSystem =
          {
            lib,
            pkgs,
            system,
            ...
          }:
          let
            inherit (lib)
              getExe
              ;

            emacsPackages = pkgs.emacsPackagesFor pkgs.emacs;

            emacs = emacsPackages.emacsWithPackages (
              epkgs: with epkgs; [
                use-package-keymap
              ]
            );
          in
          {
            _module = {
              args = {
                pkgs = import nixpkgs {
                  inherit
                    system
                    ;

                  overlays = [
                    self.overlays.default
                  ];
                };
              };
            };

            apps = {
              default = {
                meta = {
                  description = "Run Emacs with use-package-keymap";
                };

                program = getExe (
                  pkgs.writeShellScriptBin "emacs-use-package-keymap" ''
                    # Make the packaged libraries available with -Q.
                    exec ${getExe emacs} \
                      --load ${emacs.deps}/share/emacs/site-lisp/subdirs.el \
                      "$@"
                  ''
                );

                type = "app";
              };
            };

            packages = rec {
              default = use-package-keymap;
              use-package-keymap = emacsPackages.use-package-keymap;
            };
          };

        systems = [
          "x86_64-linux"
        ];
      };
}
