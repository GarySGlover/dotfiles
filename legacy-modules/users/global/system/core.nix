{ pkgs, ... }:
{
  home.packages = with pkgs; [
    age
    git-crypt
    sops
    ssh-to-age
  ];
}
