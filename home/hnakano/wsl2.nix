# configuraion fraction specific to wsl2 home.
{ config, pkgs, lib, ... }:

let
  gcloud = pkgs.unstable.google-cloud-sdk;
  gcloudWithComp = gcloud.withExtraComponents (with gcloud.components; [
    gke-gcloud-auth-plugin
  ]);

  # Windows 側の Google Chrome (WSL 上では Chrome のみ使う前提でパスを固定)
  chrome = "/mnt/c/Program Files/Google/Chrome/Application/chrome.exe";
  # $BROWSER はスペースを含むパスを扱えないため、ラッパーを用意する
  chrome-wsl = pkgs.writeShellScriptBin "chrome-wsl" ''
    exec "${chrome}" "$@"
  '';

in {

  imports = [
    ./common.nix
    ./emacs/yasnippet
    ./language/wsl
  ];

  home.packages = with pkgs; [
    awscli2
    aws-vault
    gcloudWithComp
    kubernetes-helm
    eksctl
    minikube
    dataform-cli
    look-at-me-sideways
    sqlfluff
    lookml-parser
    obsidian
    unstable.claude-code
    chrome-wsl
  ];

  home.sessionVariables = {
    BROWSER = "chrome-wsl";
    AWS_VAULT_BACKEND = "pass";
    PIP_INDEX_URL = "https://pypi.flatt.tech/simple/";
    NODE_EXTRA_CA_CERTS = "${config.home.homeDirectory}/.certs/certificate_andpad.pem";
  };

  # https://nixos.wiki/wiki/Fish#Setting_fish_as_your_shell
  programs.bash.initExtra = lib.mkOrder 1501 ''
    if [[ $(${pkgs.procps}/bin/ps --no-header --pid=$PPID --format=comm) != "fish" && -z ''${BASH_EXECUTION_STRING} ]]
    then
      shopt -q login_shell && LOGIN_OPTION='--login' || LOGIN_OPTION=""
      exec ${pkgs.fish}/bin/fish $LOGIN_OPTION
    fi
  '';

  programs.fish.functions = {
    ec.body = "emacsclient -c";
  };

  # pinentry-tty が正しい端末に対して passphrase 入力を要求できるようにする。
  programs.fish.interactiveShellInit = ''
    set -gx GPG_TTY (tty)
  '';

  programs.emacs.extraPackages = epkgs: with epkgs; [
    my-early-init
    my-init-wsl
  ];

  # xdg-open: Windows 側の Chrome で開く
  xdg.desktopEntries.chrome-wsl = {
    name = "Google Chrome (Windows)";
    exec = "\"${chrome}\" %u";
    mimeType = [ "text/html" "x-scheme-handler/http" "x-scheme-handler/https" ];
    noDisplay = true;
  };

  xdg.mimeApps = {
    enable = true;
    defaultApplications = {
      "text/html" = "chrome-wsl.desktop";
      "x-scheme-handler/http" = "chrome-wsl.desktop";
      "x-scheme-handler/https" = "chrome-wsl.desktop";
      "x-scheme-handler/about" = "chrome-wsl.desktop";
    };
  };

  programs.password-store.settings = {
    PASSWORD_STORE_DIR = "${config.home.homeDirectory}/.local/share/password-store";
  };
}
