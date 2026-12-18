# agenix が /run/agenix に復號した file を、所定の場所へ symlink する。
# 復號は machines/*/secrets.nix。値は Nix store に入らない。
{ config, ... }:
let
  agenix = name: config.lib.file.mkOutOfStoreSymlink "/run/agenix/${name}";
in
{
  home.file = {
    ".aws/config".source = agenix "aws-config";
    ".m2/settings.xml".source = agenix "maven-settings";
  };
}
