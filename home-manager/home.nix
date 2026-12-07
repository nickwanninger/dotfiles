{ pkgs, config, ... }:

{
  home.username = config.username;
  home.homeDirectory = config.home;
  home.stateVersion = "26.05";

  # NOT sure about this!
  # home.enableNixpkgsReleaseCheck = false;

  home.packages = [

    pkgs.fish

    pkgs.neovim
    pkgs.direnv
    pkgs.emacs-nox
    pkgs.guile
    pkgs.meson
    pkgs.gmime3
    pkgs.gmime

    pkgs.nodejs_latest
    pkgs.git

    # The uv python package manager
    pkgs.uv

    pkgs.mosh

    pkgs.texliveFull

    # email stuff for mu4e
    pkgs.isync
    pkgs.mu
    pkgs.mu.mu4e
    pkgs.msmtp

    # Github CLI tool
    pkgs.gh


    pkgs.zig

    # pkgs.racket # The racket language
  ] ++ (if config.system != "aarch64-darwin" then
  [
    # Linux specific packages
    pkgs.poop # :)

  ] else []);

  home.file = {};

  home.sessionVariables = {
    EDITOR = "nvim";
  };



  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;
}
