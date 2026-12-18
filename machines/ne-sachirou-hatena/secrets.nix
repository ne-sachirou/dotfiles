# agenix(D2)。復號は darwin-rebuild の activation(root)で行ひ、/run/agenix/<name> に置く。
# identity は PQ(`age-keygen -pq`、ML-KEM-768 + X25519)。實機の /var/lib/agenix/key.txt に置き、
# 原本は 1Password に保存する(D8)。暗號文は公開 repo に置かず、非公開 repo(6.3)から讀む。
{ inputs, pkgs, ... }:
{
  imports = [ inputs.agenix.darwinModules.default ];

  age.identityPaths = [ "/var/lib/agenix/key.txt" ];

  # 個人の祕密。復號後は /run/agenix/<name>(root が作り、owner に讀ませる)。
  # 設定 file は home 側で symlink する(home/secret-files.nix、home/ssh.nix)。
  age.secrets =
    let
      user = name: {
        file = "${inputs.secrets}/${name}.age";
        owner = "ne-sachirou";
        mode = "0400";
      };
    in
    {
      litellm-api-key = user "litellm-api-key"; # zsh が LITELLM_API_KEY に讀む(codex)
      aws-config = user "aws-config"; # ~/.aws/config
      maven-settings = user "maven-settings"; # ~/.m2/settings.xml
      ssh-config-hatena = user "ssh-config-hatena"; # ~/.ssh/config から Include
      "sshuttle-hatena.conf" = user "sshuttle-hatena.conf"; # sshuttle-hatena が讀む
      # mackerel-agent は launchd daemon(root)が讀む(4.10)
      mackerel-apikey-ne-sachirou = {
        file = "${inputs.secrets}/mackerel-apikey-ne-sachirou.age";
        owner = "root";
        mode = "0400";
      };
    };

  # 暗號文の編輯・再暗號化用 CLI(`agenix -e` / `agenix -r`)
  environment.systemPackages = [ inputs.agenix.packages.${pkgs.stdenv.hostPlatform.system}.default ];
}
