# nix-darwin の設定(システム全體)。
# ユーザー環境(dotfile・CLI tool)は home/ に書く(home-manager)。
{ inputs, lib, ... }:
let
  user = "ne-sachirou";
in
{
  imports = [
    ./homebrew.nix
    ./mackerel-agent.nix
    ./secrets.nix
  ];

  nixpkgs.hostPlatform = "aarch64-darwin";

  # unfree は原則許可しない。license が明記されてゐない(nixpkgs は unfree 扱ひの)
  # vim-hier だけを名指しで許可する。
  nixpkgs.config.allowUnfreePredicate = pkg: builtins.elem (lib.getName pkg) [ "vim-hier" ];

  # nix-darwin 26.05 の最新の stateVersion。新規導入なので最新にする。
  # 以後は、移行手順を讀まずに上げない。
  system.stateVersion = 7;

  # `homebrew.*` や `system.defaults.*` など、ユーザー單位の option が使ふ。
  system.primaryUser = user;

  users.users.${user}.home = "/Users/${user}";

  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];

  # 世代と未使用の store path を週一で掃除する。rollback できるのは 30 日分。
  nix.gc = {
    automatic = true;
    interval = {
      Weekday = 0;
      Hour = 3;
      Minute = 0;
    };
    options = "--delete-older-than 30d";
  };

  programs.zsh.enable = true;
  # compinit は home-manager 側(programs.zsh.enableCompletion)で行ふ。二重實行を避ける。
  programs.zsh.enableGlobalCompInit = false;

  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    extraSpecialArgs = { inherit inputs; };
    # 既存の dotfile と衝突した時は、止まらずに `.hm-backup` へ退避する(移行中の安全策)。
    backupFileExtension = "hm-backup";
    users.${user} = import ../../home;
  };

  # Phase 3: system.defaults, security.pam.services.sudo_local.touchIdAuth
  # Phase 6: agenix
}
