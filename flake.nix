{
  description = "rkt-polars - Racket bindings to polars built with Nix";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };

  outputs = { self, nixpkgs }:
    let
      supportedSystems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
      version = "0.4.8";
      rustVersion =
        (builtins.fromTOML (builtins.readFile ./rust/Cargo.toml)).package.version;
      # The Racket release this flake targets; nixpkgs supplies the actual
      # toolchain, and the `racket-version` check asserts it is at least this.
      minRacketVersion = "9.3";

      # Python with polars, for the side-by-side reference programs under
      # user-guide/ and bench/perf.py; numpy is what polars' to_numpy needs.
      python = pkgs: pkgs.python3.withPackages (ps: [ ps.polars ps.numpy ]);

      # The dev shell's setup, shared with `nix run .#bench` so that both run
      # the working tree through the same PLTUSERHOME; `rest` runs last, and
      # only once PLTUSERHOME is set.
      devSetup = pkgs: rust: rest: ''
        # No RKT_POLARS_COMPAT_LIB_PATH: the loader would prefer it to the
        # staged copy, which `nix run .#copy-native-libs` refreshes.

        # PLTUSERHOME must live outside the checkout: raco pkg install --link
        # rejects a link target that overlaps with a collects dir, and
        # PLTUSERHOME contains a collects dir.  The script keys it on the
        # checkout's canonical root (#158), or says why it cannot, and then
        # the rest of the setup is skipped.
        # shellcheck source=/dev/null disable=SC2154
        if . ${./scripts/devshell-home.sh} "${pkgs.coreutils}/bin:${pkgs.git}/bin"; then
          mkdir -p "$PLTUSERHOME"

          # A rename, never a rewrite in place: a racket in another shell may
          # have the library mapped (#265).
          PATH="${pkgs.coreutils}/bin:${pkgs.diffutils}/bin:$PATH" \
            ${pkgs.bash}/bin/bash ${./scripts/install-native-libs.sh} \
            ${rust}/lib "$project_root/polars/native-libs"

          PATH="${pkgs.coreutils}/bin:${pkgs.git}/bin:$PATH" \
            ${pkgs.bash}/bin/bash ${./scripts/remove-stale-skeletons.sh} "$project_root"

          # Stamp is keyed on info.rkt so dep changes auto-invalidate it.
          info_hash=$(${pkgs.coreutils}/bin/sha256sum "$project_root/info.rkt" | cut -c1-16)
          deps_stamp="$PLTUSERHOME/.setup-installed-$info_hash"
          if [ ! -f "$deps_stamp" ]; then
            echo "Setting up rkt-polars in $PLTUSERHOME (deps changed or first run)"
            rm -f "$PLTUSERHOME"/.setup-installed-* 2>/dev/null || true
            if raco pkg install --batch --auto --no-setup --link --scope user --skip-installed \
                 --name rkt-polars "$project_root" \
              && ${pkgs.bash}/bin/bash "$project_root/scripts/docs-check.sh" --record; then
              touch "$deps_stamp"
              echo "Done. Run 'raco test -e --timeout 600 -c polars' to test."
            else
              echo "rkt-polars setup FAILED — stamp not written; will retry next shell entry." >&2
            fi
          fi
          ${rest}
        fi
      '';

      # Resyntax is pinned so that a new upstream rule cannot turn an unrelated
      # PR red; its dependencies come from the catalog.  The pin is branch
      # `fast` of bkc39/resyntax: upstream, faster, with --jobs, --cache and
      # --make.
      resyntaxSource = "https://github.com/bkc39/resyntax.git#f6f1c61a90ca472bc95f2ffedf4d8a1f5477f951";
      lintSetup = pkgs: ''
        lint_id=$(printf '%s' "${resyntaxSource}" | ${pkgs.coreutils}/bin/sha256sum | cut -c1-16)
        lint_stamp="$PLTUSERHOME/.resyntax-installed-$lint_id"
        if [ ! -f "$lint_stamp" ]; then
          echo "Installing Resyntax in $PLTUSERHOME"
          rm -f "$PLTUSERHOME"/.resyntax-installed-* 2>/dev/null || true
          # install skips an older pin that is already present; update moves it.
          if raco pkg install --batch --auto --no-docs --scope user --skip-installed \
               "${resyntaxSource}" \
            && raco pkg update --batch --auto --update-deps --no-docs --scope user \
                 "${resyntaxSource}"; then
            touch "$lint_stamp"
          else
            echo "Resyntax setup FAILED — stamp not written; will retry next shell entry." >&2
          fi
        fi
        export PATH="$(racket -e '(require setup/dirs)(display (path->string (find-user-console-bin-dir)))'):$PATH"
      '';
    in
    {
      packages = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };

          # crates.io answers 403 to downloads that carry curl's default
          # User-Agent, which is what nixpkgs' fetchurl sends, so vendoring
          # from Cargo.lock fails in a fresh CI store.  static.crates.io
          # serves the identical tarballs (same checksums) at the same
          # /<crate>/<version>/download path with no User-Agent policy, so
          # point importCargoLock's fetcher there.
          importCargoLock = pkgs.rustPlatform.importCargoLock.override {
            fetchurl = args: pkgs.fetchurl (args // {
              url = builtins.replaceStrings
                [ "https://crates.io/api/v1/crates" ]
                [ "https://static.crates.io/crates" ]
                args.url;
            });
          };

          rust = pkgs.rustPlatform.buildRustPackage {
            pname = "rkt-polars-compat";
            version = rustVersion;
            src = pkgs.lib.cleanSource ./rust;
            cargoDeps = importCargoLock {
              lockFile = ./rust/Cargo.lock;
              # The tree of the bkc39/polars commit rust/Cargo.toml takes
              # every polars crate from; one hash covers them all.
              outputHashes."polars-0.55.2" = "sha256-tC+Jd5E288Cmxz+eofvdTjxRw5eTgUhOp3HUWIjy03o=";
            };

            # polars' `nightly` feature (std::simd) on the pinned stable rustc,
            # as nixpkgs builds Python polars; scripts/build-so.sh matches it.
            RUSTC_BOOTSTRAP = "1";

            doCheck = true;

            installPhase =
              let ext = pkgs.stdenv.hostPlatform.extensions.sharedLibrary;
              in ''
                runHook preInstall
                mkdir -p $out/lib
                find target -name "libcompat${ext}" -exec cp {} $out/lib/ \;
                runHook postInstall
              '';
          };

          # gregor-lib, threading-lib, and their non-distribution dependency
          # closure, captured as unpacked package source trees via a fixed-output derivation
          # (network is permitted here).  The sandboxed `racket` build below
          # installs these offline, so it never has to reach the package
          # catalog -- which is what made `nix flake check` fail on Linux,
          # whose build sandbox has no network.
          #
          # The sources are unpacked into directories rather than kept as
          # `raco pkg archive` zips on purpose: those zips embed each source
          # file's checkout mtime, so their bytes differ per build machine and
          # a fixed output hash never matches.  Nix's NAR hashing normalises
          # mtimes, so an unpacked tree hashes purely by content and is
          # identical on every platform.
          #
          # Bump `outputHash` when the gregor/cldr/tzinfo/memoize/threading
          # versions in the Racket release catalog change, or when a new
          # runtime dep is added to info.rkt; `nix build` prints the new hash
          # on mismatch.
          racket-deps = pkgs.stdenvNoCC.mkDerivation {
            name = "rkt-polars-racket-deps";
            dontUnpack = true;

            nativeBuildInputs = [ pkgs.racket pkgs.cacert pkgs.git pkgs.unzip ];

            buildPhase = ''
              runHook preBuild

              export HOME=$TMPDIR/home
              export PLTUSERHOME=$TMPDIR/plt
              export SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
              export GIT_SSL_CAINFO=$SSL_CERT_FILE
              mkdir -p "$PLTUSERHOME"

              # Resolve and download the runtime deps from info.rkt
              # (gregor-lib, threading-lib), the threading-doc build-dep (so the
              # docs can cross-reference `~>`), and their closure (network).  The
              # closure is whatever this Racket distribution does not already
              # provide, so enumerate it dynamically (below) rather than
              # hard-coding a list that drifts between distributions.
              #
              # tzdata is requested explicitly: tzinfo only depends on it on
              # Windows, falling back to the system /usr/share/zoneinfo
              # elsewhere -- but the Nix build sandbox has no system zoneinfo,
              # so we must ship the tzdata package's copy.
              raco pkg install --batch --auto --no-setup --scope user gregor-lib tzdata threading-lib threading-doc

              mapfile -t deps < <(racket -e \
                '(require pkg/lib)(for ([p (installed-pkg-names #:scope (quote user))]) (displayln p))')

              # Repack the closure, then unpack each into a per-package source
              # directory (content-addressed, mtime-free).
              raco pkg archive "$TMPDIR/archive" "''${deps[@]}"

              mkdir -p "$out"
              for z in "$TMPDIR"/archive/pkgs/*.zip; do
                name="$(basename "$z" .zip)"
                mkdir -p "$out/$name"
                unzip -q "$z" -d "$out/$name"
              done

              runHook postBuild
            '';

            dontInstall = true;

            outputHashMode = "recursive";
            outputHashAlgo = "sha256";
            outputHash = "sha256-/qmurgchaaPHSBQZuRz5khrkdgIYN/6W8ZbQxwSSuCA=";
          };

          racket = pkgs.stdenv.mkDerivation {
            pname = "rkt-polars";
            inherit version;
            src = pkgs.lib.cleanSource ./.;

            nativeBuildInputs = [ pkgs.racket ];
            buildInputs = [ rust ];

            FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.dejavu_fonts ]; };

            buildPhase = ''
              runHook preBuild

              export HOME=$TMPDIR/home
              export PLTUSERHOME=$TMPDIR/racket-home
              export RKT_POLARS_COMPAT_LIB_PATH=${rust}
              mkdir -p $PLTUSERHOME

              # Install gregor-lib's dependency closure offline from the
              # prefetched source trees so this sandboxed build needs no
              # network.  --copy moves them out of the read-only store so they
              # can be compiled.
              raco pkg install --batch --copy --no-docs --scope user ${racket-deps}/*/

              # threading-doc is a build-dep of the manual (it is what the
              # `~>` cross-reference resolves against).  Render it so the
              # polars docs can link to it and --check-pkg-deps sees the
              # dependency as used.
              raco setup --pkgs threading-doc

              mkdir -p ./polars/native-libs
              cp ${rust}/lib/libcompat.* ./polars/native-libs/

              raco pkg install --batch --no-setup --copy --scope user \
                --name rkt-polars "$PWD"

              # raco setup over rkt-polars, failing on the undefined tags and
              # duplicate keys it only warns about.
              bash scripts/docs-check.sh

              runHook postBuild
            '';

            doCheck = true;
            checkPhase = ''
              runHook preCheck
              export RKT_POLARS_COMPAT_LIB_PATH=${rust}
              raco test -e --timeout 600 -c polars
              raco test -e user-guide
              raco test -e -Q --empty-stdin -j 4 examples
              raco test -x bench
              runHook postCheck
            '';

            installPhase = ''
              runHook preInstall
              mkdir -p $out/share
              cp -r $PLTUSERHOME $out/share/racket-home
              runHook postInstall
            '';
          };

          copy-native-libs = pkgs.writeShellApplication {
            name = "copy-native-libs";
            meta.description = "Copy the Nix-built libcompat shared library into polars/native-libs";
            runtimeInputs = [ pkgs.coreutils pkgs.diffutils ];
            text = ''
              DEST="$(pwd)/polars/native-libs"
              ${pkgs.bash}/bin/bash ${./scripts/install-native-libs.sh} ${rust}/lib "$DEST"
              echo "Native libraries copied to $DEST"
              ls -la "$DEST"
            '';
          };

          bench = pkgs.writeShellApplication {
            name = "bench";
            meta.description = "Print the nycflights scoreboard and the rkt-polars / Python polars ratio table";
            runtimeInputs = [
              pkgs.racket
              (python pkgs)
              pkgs.coreutils
              pkgs.curl
              pkgs.gawk
            ];
            text = ''
              if [ ! -x bench/run.sh ] || [ ! -f polars/info.rkt ]; then
                echo "bench: run from the root of an rkt-polars checkout" >&2
                exit 1
              fi
            '' + devSetup pkgs rust ''
              exec ${pkgs.bash}/bin/bash bench/run.sh "$@"
            '' + ''
              echo "bench: the dev shell setup was skipped, so the bench did not run" >&2
              exit 1
            '';
          };
        in
        {
          default = racket;
          inherit rust racket racket-deps copy-native-libs bench;
        });

      apps = forAllSystems (system: {
        copy-native-libs = {
          type = "app";
          program = "${self.packages.${system}.copy-native-libs}/bin/copy-native-libs";
          meta.description = "Copy the Nix-built libcompat shared library into polars/native-libs";
        };
        bench = {
          type = "app";
          program = "${self.packages.${system}.bench}/bin/bench";
          meta.description = "Print the nycflights scoreboard and the rkt-polars / Python polars ratio table";
        };
      });

      checks = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          rustfmt = pkgs.stdenvNoCC.mkDerivation {
            pname = "rkt-polars-rustfmt";
            inherit version;
            src = pkgs.lib.cleanSource ./.;

            nativeBuildInputs = [
              pkgs.cargo
              pkgs.rustfmt
            ];

            doCheck = true;
            dontConfigure = true;
            dontBuild = true;

            checkPhase = ''
              runHook preCheck
              cargo fmt --manifest-path rust/Cargo.toml --check
              runHook postCheck
            '';

            installPhase = ''
              runHook preInstall
              touch $out
              runHook postInstall
            '';
          };
          # The flake pins Racket via nixpkgs rather than a version input, so
          # make the floor an explicit, CI-enforced fact instead of an accident
          # of flake.lock: `nix flake check` fails if a lock bump ever moves
          # Racket below the version rkt-polars targets.
          racket-version = pkgs.runCommand "rkt-polars-racket-version" {
            nativeBuildInputs = [ pkgs.racket ];
          } ''
            want=${minRacketVersion}
            banner=$(racket --version)
            have=$(printf '%s' "$banner" | sed -E 's/^.*v([0-9][0-9.]*).*$/\1/')
            echo "$banner (parsed: $have, required: >= $want)"

            lowest=$(printf '%s\n%s\n' "$have" "$want" | sort -V | head -1)
            if [ "$lowest" != "$want" ]; then
              echo "ERROR: rkt-polars requires Racket >= $want, but nixpkgs pins $have" >&2
              exit 1
            fi
            echo "OK: Racket $have >= $want"
            touch $out
          '';
          grepGate = name: script: pkgs.runCommand "rkt-polars-${name}" {
            src = pkgs.lib.cleanSource ./.;
            # shell-lint, and grep-gates-test, which runs it.
            nativeBuildInputs = [ pkgs.shfmt pkgs.jq ];
          } ''
            ${pkgs.bash}/bin/bash $src/scripts/${script}
            touch $out
          '';
          no-syntax-rule = grepGate "no-syntax-rule" "no-syntax-rule.sh";
          no-inline-tests = grepGate "no-inline-tests" "no-inline-tests.sh";
          rustls-only = grepGate "rustls-only" "rustls-only.sh";
          no-dynamic-wind = grepGate "no-dynamic-wind" "no-dynamic-wind.sh";
          shell-lint = grepGate "shell-lint" "shell-lint.sh";
          grep-gates-test = grepGate "grep-gates-test" "grep-gates-test.sh";
          docs-check-test = pkgs.runCommand "rkt-polars-docs-check-test" {
            src = pkgs.lib.cleanSource ./.;
          } ''
            cp -r $src/scripts scripts
            chmod -R u+w scripts
            patchShebangs scripts
            ${pkgs.bash}/bin/bash scripts/docs-check-test.sh
            touch $out
          '';
          build-so-darwin = pkgs.runCommand "rkt-polars-build-so-darwin" {
            src = pkgs.lib.cleanSource ./.;
          } ''
            ${pkgs.bash}/bin/bash $src/scripts/test-build-so.sh
            touch $out
          '';
          install-native-libs = pkgs.runCommand "rkt-polars-install-native-libs" {
            src = pkgs.lib.cleanSource ./.;
            nativeBuildInputs = [ pkgs.git ];
          } ''
            ${pkgs.bash}/bin/bash $src/scripts/install-native-libs-test.sh
            touch $out
          '';
          devshell-home = pkgs.runCommand "rkt-polars-devshell-home" {
            src = pkgs.lib.cleanSource ./.;
            nativeBuildInputs = [ pkgs.git ];
          } ''
            ${pkgs.bash}/bin/bash $src/scripts/devshell-home-test.sh
            touch $out
          '';
          # scripts/build-so.sh builds the released libraries with the rustc
          # rust/rust-toolchain.toml pins; this holds it to the release of the
          # rustc the flake's build, tests and dev shell use (rustup's build of
          # that release carries its own LLVM).
          release-toolchain =
            let
              pinned = (builtins.fromTOML (builtins.readFile ./rust/rust-toolchain.toml)).toolchain.channel;
            in
            pkgs.runCommand "rkt-polars-release-toolchain" { } ''
              pinned=${pkgs.lib.escapeShellArg pinned}
              flake=${pkgs.rustc.version}
              echo "rust/rust-toolchain.toml: $pinned; nixpkgs at flake.lock: rustc $flake"
              if [ "$pinned" != "$flake" ]; then
                echo "ERROR: the release toolchain is rustc $pinned, the flake's is $flake:" \
                  "set channel = \"$flake\" in rust/rust-toolchain.toml" \
                  "(scripts/refresh-toolchain.sh does)" >&2
                exit 1
              fi
              touch $out
            '';
          # Every polars crate comes from the bkc39/polars fork, at the one
          # rev rust/Cargo.toml gives each direct polars dependency.
          polars-fork =
            let
              manifest = builtins.fromTOML (builtins.readFile ./rust/Cargo.toml);
              lock = builtins.fromTOML (builtins.readFile ./rust/Cargo.lock);
              deps = manifest.dependencies // manifest.dev-dependencies;
              # Published on their own, outside the polars workspace.
              external = [ "polars-arrow-format" "polars-parquet-format" ];
              isPolars = name:
                (name == "polars" || pkgs.lib.hasPrefix "polars-" name)
                && !(builtins.elem name external);
              rev = deps.polars.rev or "";
              source = "git+https://github.com/bkc39/polars?rev=${rev}#${rev}";
              strayDeps = builtins.filter
                (name: (deps.${name}.git or "") != "https://github.com/bkc39/polars"
                       || (deps.${name}.rev or "") != rev)
                (builtins.filter isPolars (builtins.attrNames deps));
              strayLocks = map (pkg: "${pkg.name} ${pkg.version} ${pkg.source or "(path)"}")
                (builtins.filter (pkg: isPolars pkg.name && (pkg.source or "") != source)
                  lock.package);
              problems =
                pkgs.lib.optional (builtins.stringLength rev != 40)
                  "rust/Cargo.toml: polars has no full commit rev"
                ++ pkgs.lib.optional (manifest ? patch) "rust/Cargo.toml has a [patch] table"
                ++ map (name: "rust/Cargo.toml: ${name} is not the fork at ${rev}") strayDeps
                ++ map (entry: "rust/Cargo.lock: ${entry}") strayLocks;
            in
            pkgs.runCommand "rkt-polars-polars-fork" {
              report = pkgs.lib.concatStringsSep "\n" problems;
            } ''
              if [ -n "$report" ]; then
                printf 'ERROR: %b\n' "$report" >&2
                exit 1
              fi
              touch $out
            '';
        in
        {
          inherit rustfmt racket-version no-syntax-rule no-inline-tests rustls-only no-dynamic-wind shell-lint grep-gates-test docs-check-test install-native-libs devshell-home release-toolchain build-so-darwin polars-fork;
          inherit (self.packages.${system}) rust racket;
        });

      # `nix fmt` formats the flake itself.
      formatter = forAllSystems (system:
        (import nixpkgs { inherit system; }).nixfmt-rfc-style);

      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          rust = self.packages.${system}.rust;
        in
        {
          default = pkgs.mkShell {
            buildInputs = [
              pkgs.racket
              pkgs.rustc
              pkgs.cargo
              pkgs.rustfmt
              pkgs.clippy
              pkgs.stdenv.cc
              # `nix fmt` / the flake's formatter output.
              pkgs.nixfmt-rfc-style
              # scripts/shell-lint.sh.
              pkgs.shfmt
              pkgs.jq
              (python pkgs)
            ];

            RUSTC_BOOTSTRAP = "1";

            shellHook = devSetup pkgs rust (lintSetup pkgs);
          };
        });
    };
}
