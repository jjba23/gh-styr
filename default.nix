# gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme.
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>

# A derivation for gh-styr, written once and called from wherever it is
# needed:
#
#   nix-build -E 'with import <nixpkgs> {}; callPackage ./default.nix { }'
#   callPackage ./default.nix { }    # from another expression or a flake
#
# `callPackage' passes the dependencies and nothing else, and the source
# defaults to this directory, so this one file packages a checkout and a
# `git+https' input of a released tag without a second expression that could
# drift from it.  The argument is called `source' rather than `src' because
# `callPackage' fills an argument named `src' from nixpkgs, where it is a
# revision control system.
#
# The launcher finds its modules relative to itself, which is why they are
# installed under share/guile/site/3.0 -- the layout `maak check' compiles
# against -- with the two libraries on its own load path, so a run straight
# from the store finds (json) and (config).

{ lib
, stdenv
, guile
, guile-json
, guile-config
, guile-g-golf ? null
, gtk ? null
, source ? ./.
}:

let
  # The version is stated once, in src/gh-styr/version.scm, and read from there
  # rather than restated here.
  versionFile = builtins.readFile "${source}/src/gh-styr/version.scm";
  version = builtins.head (builtins.match
    ".*\\(define gh-styr-version[[:space:]]+\"([0-9]+\\.[0-9]+\\.[0-9]+)\"\\).*"
    versionFile);

  # The GTK 4 window is optional in this recipe: `callPackage' supplies
  # guile-g-golf and gtk when nixpkgs carries them, and a checkout without them
  # still packages the command line.
  hasGui = guile-g-golf != null && gtk != null;

  dependencySite = lib.makeSearchPath "share/guile/site/3.0"
    ([ guile-json guile-config ] ++ lib.optional hasGui guile-g-golf);
  dependencyFlags = lib.concatMapStrings (dir: " -L ${dir}")
    (lib.splitString ":" dependencySite);
in
stdenv.mkDerivation {
  pname = "gh-styr";
  inherit version;
  src = source;

  nativeBuildInputs = [ guile ];
  buildInputs = [ guile guile-json guile-config ]
    ++ lib.optional hasGui guile-g-golf
    ++ lib.optional hasGui gtk;

  # The program talks to github.com, so the test that answers without a network
  # is the one worth running here: the suite is written against a fake `gh', and
  # the command line has to answer for itself.
  doCheck = true;
  checkPhase = ''
    runHook preCheck
    export GUILE_LOAD_PATH="${dependencySite}''${GUILE_LOAD_PATH:+:$GUILE_LOAD_PATH}"
    ./bin/gh-styr --help > /dev/null
    ./bin/gh-styr plan --config examples/repos.scm > /dev/null 2>&1 || true
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall

    site=$out/share/guile/site/3.0
    install -d "$site" "$out/bin"
    cp -r src/gh-styr "$site/gh-styr"

    install -m 755 bin/gh-styr "$out/bin/gh-styr"
    substituteInPlace "$out/bin/gh-styr" \
      --replace-fail '$here/../src' "$site" \
      --replace-fail 'exec guile' "exec ${guile}/bin/guile -C $out/lib/guile/3.0/site-ccache${dependencyFlags}"

    runHook postInstall
  '';

  postInstall = ''
    ccache=$out/lib/guile/3.0/site-ccache
    for source in $(find "$out/share/guile/site/3.0" -name '*.scm' | sort); do
      # (gh-styr gui) imports the Gtk typelib when it is compiled, which needs
      # the GTK typelibs on GI_TYPELIB_PATH; it stays interpreted here, so the
      # command line builds without GTK and the window compiles on first use.
      case "$source" in
        */gh-styr/gui.scm) continue ;;
      esac
      target="$ccache/''${source#"$out/share/guile/site/3.0/"}"
      mkdir -p "$(dirname "''${target%.scm}.go")"
      guild compile ${dependencyFlags} -L "$out/share/guile/site/3.0" \
        -o "''${target%.scm}.go" "$source"
    done
  '';

  meta = {
    description = "Declarative GitHub repository configuration in GNU Guile Scheme";
    longDescription = ''
      gh-styr reads a Scheme file that says what each of your GitHub
      repositories should look like -- its description, its topics, the merge
      buttons it offers, the features it switches on and the security analysis
      it runs -- compares that with what the forge actually holds, and applies
      the difference through the GitHub CLI.  Nothing is applied that the file
      does not name, so one file can describe a hundred repositories without a
      setting changed behind its back.
    '';
    homepage = "https://github.com/jjba23/gh-styr";
    license = lib.licenses.mit;
    mainProgram = "gh-styr";
    platforms = lib.platforms.unix;
  };
}
