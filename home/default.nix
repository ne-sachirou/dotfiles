# home-manager の設定(ユーザー環境)。
# 旧 roles/* を Phase 4 以降で一つづつ此處へ移す。
{ ... }:
{
  imports = [
    ./agents
    ./direnv.nix
    ./emacs
    ./git
    ./karabiner
    ./misc.nix
    ./mise.nix
    ./packages.nix
    ./secret-files.nix
    ./ssh.nix
    ./terminal
    ./vim
    ./zsh
  ];

  home.stateVersion = "26.05";
}
