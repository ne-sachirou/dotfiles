# Terminal.app の Molokai profile(window size・font・Option を Meta として使ふ設定を含む)。
#
# 運用: Terminal で設定する → `task terminal:save` で repo へ取込む → commit。
# switch 時は、Molokai profile が **無い時だけ** import し、起動時 profile にする
# (既にある時は Option→Meta 設定のみ更新する。その他は GUI の設定を保つ)。
{ lib, ... }:
{
  home.activation.terminalProfile = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    plist="$HOME/Library/Preferences/com.apple.Terminal.plist"
    if ! /usr/libexec/PlistBuddy -c "Print :'Window Settings':Molokai" "$plist" >/dev/null 2>&1; then
      run /usr/bin/defaults write com.apple.Terminal "Window Settings" -dict-add Molokai "$(cat ${./Molokai.terminal})"
      run /usr/bin/defaults write com.apple.Terminal "Startup Window Settings" Molokai
    else
      if /usr/libexec/PlistBuddy -c "Print :'Window Settings':Molokai:useOptionAsMetaKey" "$plist" >/dev/null 2>&1; then
        run /usr/libexec/PlistBuddy -c "Set :'Window Settings':Molokai:useOptionAsMetaKey true" "$plist"
      else
        run /usr/libexec/PlistBuddy -c "Add :'Window Settings':Molokai:useOptionAsMetaKey bool true" "$plist"
      fi
    fi
  '';
}
