# ssh(旧 roles/ssh)。
# 秘密鍵は 1Password の SSH agent が持つので、鍵 file は配布しない(舊 role の id_rsa 配布は廢止)。
# 仕事の Host 一覽は公開したくないので agenix で暗號化し、Include する(file が無ければ無視される)。
{ pkgs, ... }:
{
  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;

    includes = [ "/run/agenix/ssh-config-hatena" ];

    settings."*" = {
      IdentityAgent = ''"~/Library/Group Containers/2BUA8C4S2C.com.1password/t/agent.sock"'';
    };
  };

  # 舊 private-values の hatena/sshuttle.sh。引數は agenix の file(Hatena の network 構成)。
  home.packages = [
    (pkgs.writeShellApplication {
      name = "sshuttle-hatena";
      runtimeInputs = [ pkgs.sshuttle ];
      text = ''
        sudo pkill -f sshuttle || true
        sudo killall -HUP mDNSResponder
        sshuttle "@/run/agenix/sshuttle-hatena.conf"
      '';
    })
  ];
}
