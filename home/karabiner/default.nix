# Karabiner-Elements の設定。app 本體は homebrew cask(machines/.../homebrew.nix)。
#
# 運用: GUI で設定する → `task karabiner:save` で repo へ取込む → commit。
# switch 時に repo の karabiner.json を ~/.config/karabiner/ へ複寫する(symlink にしない。
# Karabiner が GUI の變更を書き戻せるやうにするため)。
# 取込み前に switch すると GUI の變更が上書きされるので、差異があれば
# karabiner.json.hm-backup へ退避してから複寫する。
{ lib, pkgs, ... }:
{
  home.activation.karabiner = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    src=${./karabiner.json}
    dst="$HOME/.config/karabiner/karabiner.json"
    jq=${pkgs.jq}/bin/jq
    run mkdir -p "$HOME/.config/karabiner"
    if [ -L "$dst" ]; then
      run rm "$dst"
    fi
    if [ ! -e "$dst" ] || ! diff -q <($jq -S . "$src") <($jq -S . "$dst") >/dev/null 2>&1; then
      if [ -e "$dst" ]; then
        run cp "$dst" "$dst.hm-backup"
      fi
      run install -m 600 "$src" "$dst"
    fi
  '';
}
