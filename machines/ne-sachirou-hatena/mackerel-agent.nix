# Mackerel agent(旧 roles/mackerel_agent)。nixpkgs の mackerel-agent を launchd daemon(root)で動かす。
# - 新しい host として登録する(舊 host id は引き繼がない)。id は /var/lib/mackerel-agent に出來る。
# - apikey は agenix(/run/agenix/mackerel-apikey-ne-sachirou)。conf には書かず、起動時に
#   先頭へ足した conf を /var/lib/mackerel-agent に生成する(TOML の top-level key は table より前)。
# - speedtest plugin は動かさない。battery plugin(自作)は後で足す(BACKLOG 4.10)。
{ pkgs, ... }:
let
  stateDir = "/var/lib/mackerel-agent";
  apikeyFile = "/run/agenix/mackerel-apikey-ne-sachirou";

  baseConf = pkgs.writeText "mackerel-agent-base.conf" ''
    diagnostic = true
    roles = ["ne-sachirou:hatena-macbook"]
  '';

  start = pkgs.writeShellScript "mackerel-agent-start" ''
    set -eu
    # 起動直後は agenix の復號が未了の場合がある
    for _ in $(seq 1 120); do
      [ -r ${apikeyFile} ] && break
      sleep 1
    done
    [ -r ${apikeyFile} ] || { echo "apikey not found: ${apikeyFile}" >&2; exit 1; }

    umask 077
    mkdir -p ${stateDir}
    {
      printf 'apikey = "%s"\n' "$(cat ${apikeyFile})"
      cat ${baseConf}
    } > ${stateDir}/mackerel-agent.conf

    exec ${pkgs.mackerel-agent}/bin/mackerel-agent \
      -conf ${stateDir}/mackerel-agent.conf \
      -root ${stateDir} \
      -pidfile ${stateDir}/pid
  '';
in
{
  launchd.daemons.mackerel-agent.serviceConfig = {
    ProgramArguments = [ "${start}" ];
    RunAtLoad = true;
    KeepAlive = true;
    StandardOutPath = "/var/log/mackerel-agent.log";
    StandardErrorPath = "/var/log/mackerel-agent.log";
  };
}
