# The program as people get it: the web page beside it, its version and the
# commit it was built from written into it, and a folder that runs on any Linux
# of this architecture with nothing installed.
{
  pkgs,
  program,
  page,
  version,
  commit,
}:
let
  inherit (pkgs) lib;
  # What stands in the program, and what is written over it, as long
  write =
    placeholder: text:
    let
      room = lib.stringLength placeholder - lib.stringLength text;
    in
    ''
      LC_ALL=C grep -q '${placeholder}' reactivegas
      LC_ALL=C sed -i 's/${placeholder}/${text}${lib.fixedWidthString room " " ""}/g' reactivegas
    '';
  # Forty characters: changes that are not committed are said in the last six
  stamp =
    if lib.hasSuffix "-dirty" commit then
      "${builtins.substring 0 34 commit}-dirty"
    else
      builtins.substring 0 40 commit;
in
rec {
  reactivegas =
    pkgs.runCommand "reactivegas"
      {
        meta.mainProgram = "reactivegas";
      }
      ''
        mkdir -p $out/bin $out/share/reactivegas
        cp --no-preserve=mode ${program}/bin/reactivegas .
        ${write "@the-commit-goes-here-when-it-is-packed@" stamp}
        ${write "@the-version-goes-here-when-it-is-packed@" version}
        install -m 755 reactivegas $out/bin/reactivegas
        cp -rL ${page} $out/share/reactivegas/web
        $out/bin/reactivegas --version | grep -Fx 'reactivegas ${version} (commit ${stamp})'
      '';

  # lib/ holds the program, the C library and its loader; bin/reactivegas
  # starts them from wherever the folder is.
  bundle =
    pkgs.runCommand "reactivegas-bundle"
      {
        nativeBuildInputs = [ pkgs.patchelf ];
      }
      ''
        mkdir -p reactivegas/bin reactivegas/lib
        # The program's own loader says which libraries it takes: loader and C
        # library must be of the same version.
        loader=$(patchelf --print-interpreter ${reactivegas}/bin/reactivegas)
        "$loader" --list ${reactivegas}/bin/reactivegas \
          | sed -n 's|.* => \(/nix/store/[^ ]*\).*|\1|p' | sort -u \
          | while read -r l; do cp -L "$l" reactivegas/lib/; done
        cp -Lf "$loader" reactivegas/lib/ld-linux-x86-64.so.2
        chmod u+w reactivegas/lib/*
        cp ${reactivegas}/bin/reactivegas reactivegas/lib/reactivegas
        chmod u+w reactivegas/lib/reactivegas
        patchelf --remove-rpath reactivegas/lib/reactivegas
        cp -r --no-preserve=mode ${reactivegas}/share reactivegas/share
        cat > reactivegas/bin/reactivegas <<'EOS'
        #!/bin/sh
        me=$(readlink -f "$0" 2>/dev/null) || me=$0
        here=$(cd "''${me%/*}/.." && pwd) || exit 1
        exec "$here/lib/ld-linux-x86-64.so.2" --library-path "$here/lib" "$here/lib/reactivegas" "$@"
        EOS
        chmod +x reactivegas/bin/reactivegas
        mv reactivegas $out
      '';
}
