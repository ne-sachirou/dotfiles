# nixpkgs に無い tool だけを mise で入れる(D6, D11)。
# 言語 runtime(go / node / python / rust)は Nix 側(home/packages.nix)。
# 此處に書いた tool は、適用後に `mise install` を實行して導入する。
{ ... }:
{
  programs.mise = {
    enable = true;
    enableZshIntegration = true;

    globalConfig.tools = {
      aqua = "latest";
      # cosense CLI(nixpkgs に無い)。npm は Nix 版の nodejs を使ふ。
      "npm:@helpfeel/cosense-cli" = "latest";
    };
  };
}
