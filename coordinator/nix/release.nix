# The program as people get it: the web page beside it, the commit it was
# built from written into it, and an archive that runs on any Linux of this
# architecture with nothing installed.
{
  pkgs,
  program,
  page,
  commit,
}:
let
  inherit (pkgs) lib;
  placeholder = "@the-commit-goes-here-when-it-is-packed@";
  stamp = builtins.substring 0 40 commit;
  padded = stamp + lib.fixedWidthString (40 - lib.stringLength stamp) " " "";
in
rec {
  reactivegas =
    pkgs.runCommand "reactivegas"
      {
        meta.mainProgram = "reactivegas";
      }
      ''
        mkdir -p $out/bin $out/share/reactivegas
        LC_ALL=C grep -q '${placeholder}' ${program}/bin/reactivegas
        LC_ALL=C sed 's/${placeholder}/${padded}/g' ${program}/bin/reactivegas \
          > $out/bin/reactivegas
        chmod +x $out/bin/reactivegas
        cp -rL ${page} $out/share/reactivegas/web
        $out/bin/reactivegas --version | grep -F '(commit ${stamp})'
      '';

  # lib/ holds the program, the C library and its loader; bin/reactivegas
  # starts them from wherever the archive was unpacked.
  bundle =
    pkgs.runCommand "reactivegas-bundle"
      {
        nativeBuildInputs = [ pkgs.patchelf ];
      }
      ''
        mkdir -p reactivegas/bin reactivegas/lib $out
        ldd ${reactivegas}/bin/reactivegas | grep -o '/nix/store/[^ ]*' | sort -u \
          | while read -r l; do cp -L "$l" reactivegas/lib/; done
        chmod u+w reactivegas/lib/*
        cp ${reactivegas}/bin/reactivegas reactivegas/lib/reactivegas
        chmod u+w reactivegas/lib/reactivegas
        patchelf --remove-rpath reactivegas/lib/reactivegas
        cp -r ${reactivegas}/share reactivegas/share
        cat > reactivegas/bin/reactivegas <<'EOS'
        #!/bin/sh
        here=$(cd "$(dirname "$(readlink -f "$0")")/.." && pwd) || exit 1
        exec "$here/lib/ld-linux-x86-64.so.2" --library-path "$here/lib" "$here/lib/reactivegas" "$@"
        EOS
        chmod +x reactivegas/bin/reactivegas
        tar czf $out/reactivegas-linux-x86_64.tar.gz --sort=name --mtime=@1 \
          --owner=0 --group=0 --numeric-owner --mode=u+w reactivegas
      '';
}
