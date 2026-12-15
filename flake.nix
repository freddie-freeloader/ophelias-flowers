{
  description = "Ophelia's Flowers, and the playable cottage";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.11";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      forEachSystem = f: nixpkgs.lib.genAttrs systems (system: f (import nixpkgs { inherit system; }));

      # Elm downloads packages into ELM_HOME from package.elm-lang.org.
      # The Nix build sandbox has no network, and the store is read-only,
      # so `nix run` compiles in a temporary copy when you start it.
      cottage =
        pkgs:
        pkgs.writeShellScriptBin "ophelias-house" ''
          set -euo pipefail
          unset LD_LIBRARY_PATH

          src=${self}
          elm=${pkgs.elmPackages.elm}/bin/elm
          python=${pkgs.python3}/bin/python3
          coreutils=${pkgs.coreutils}/bin
          export SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
          export NIX_SSL_CERT_FILE="$SSL_CERT_FILE"

          if [[ ! -f "$src/house/src/Main.elm" ]]; then
            echo "The cottage sources are missing from $src" >&2
            exit 1
          fi

          work=$("$coreutils/mktemp" -d)
          trap '$coreutils/rm -rf "$work"' EXIT
          "$coreutils/cp" -a "$src/." "$work/"
          "$coreutils/chmod" -R u+w "$work"

          export ELM_HOME="''${XDG_CACHE_HOME:-$HOME/.cache}/ophelias-flowers/elm"
          "$coreutils/mkdir" -p "$ELM_HOME"

          echo "Compiling the cottage…"
          (cd "$work/house" && "$elm" make src/Main.elm --output main.js)

          printf '\n%s\n%s\n\n' "Ophelia's cottage" "http://localhost:8000/house/"
          cd "$work"
          "$python" -m http.server 8000
        '';
    in
    {
      devShells = forEachSystem (pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs; [
            elmPackages.elm
            elmPackages.elm-test
            elmPackages.elm-format
            python3
            cacert
          ];
          shellHook = ''
            export SSL_CERT_FILE="${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt"
            export NIX_SSL_CERT_FILE="$SSL_CERT_FILE"
            echo "elm, elm-test, elm-format, and python3 are on PATH."
            echo "From house/: elm make src/Main.elm --output main.js && elm-test"
            echo "From the repo root: python3 -m http.server 8000"
            echo "Then open http://localhost:8000/house/"
          '';
        };
      });

      apps = forEachSystem (pkgs: {
        default = {
          type = "app";
          program = "${cottage pkgs}/bin/ophelias-house";
          meta.description = "Compile the cottage and serve it at http://localhost:8000/house/";
        };
      });
    };
}
