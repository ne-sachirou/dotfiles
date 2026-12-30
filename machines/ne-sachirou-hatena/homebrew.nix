# Homebrew(cask と Mac App Store の app)を宣言する。
# CLI tool は Homebrew ではなく Nix(home/ の home.packages)で入れる(D10)。
{ ... }:
{
  homebrew = {
    enable = true;

    onActivation = {
      # 適用の度に brew update / upgrade を走らせない(更新は意識して行ふ)。
      autoUpdate = false;
      upgrade = false;
      # 宣言に無い formula / cask / mas app は消す。Homebrew を足したい時は此の file に宣言する。
      cleanup = "zap";
    };

    taps = [ ];

    # 現時點では Nix に移せない CLI は無い。nixpkgs に無い物が見つかつた時だけ此處へ足す。
    brews = [ ];

    casks = [
      "1password-cli"
      "claude-code"
      "codex"
      "firefox"
      "gimp"
      "github"
      "imageoptim"
      "inkscape"
      "karabiner-elements"
      "notion"
      "obs"
      # cask が Ollama の公式最新 release を追跡する。
      "ollama-app"
    ];

    # Slack と Discord は會社の Self Service+ が導入・管理するので宣言しない。
    # (1Password も同樣。)
    masApps = {
      "The Unarchiver" = 425424353;
      # 既に App Store 版が導入濟。宣言しないと cleanup = "zap" が uninstall を試みて失敗する。
      "Xcode" = 497799835;
    };
  };
}
