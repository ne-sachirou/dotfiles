# Terminal.app の Molokai profile(window size・font 含む)。
#
# 運用: Terminal で設定する → `task terminal:save` で repo へ取込む → commit。
# switch 時は、Molokai profile が **無い時だけ** import し、起動時 profile にする
# (既にある時は觸れない。Terminal の設定は GUI が主)。
{ lib, ... }:
{
  home.activation.terminalProfile = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    plist="$HOME/Library/Preferences/com.apple.Terminal.plist"
    if ! /usr/libexec/PlistBuddy -c "Print :'Window Settings':Molokai" "$plist" >/dev/null 2>&1; then
      run /usr/bin/defaults write com.apple.Terminal "Window Settings" -dict-add Molokai "$(cat ${./Molokai.terminal})"
      run /usr/bin/defaults write com.apple.Terminal "Startup Window Settings" Molokai
    fi
  '';
}
