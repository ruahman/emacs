{ pkgs, ... }: {

  programs.emacs = {
    enable = true;
    package = pkgs.emacs;
    extraConfig = builtins.readFile ./init.el;
    extraPackages =
      epkgs: with epkgs; [
        # completion
        vertico # vertical mini-buffer
        marginalia # add marginals to mini-buffer
        orderless # affects order to mini-buffer
        consult # custome mini-buffers
        company
        tempel # templates

        # ui
        doom-themes
        nerd-icons
        nerd-icons-dired
        dashboard

        # org / notes
        org-superstar
        org-kanban
        org-drill # try org-srs (space repetition system)
        org-roam # second brain for personal study
        consult-org-roam
        denote # second brain for tech
        consult-denote

        # dev
        magit
        apheleia
        markdown-mode
        nix-mode
        toml-mode
        yaml-mode
        typescript-mode
        js2-mode
        python-mode

        # documents
        pdf-tools

        # tree-sitter grammars
        treesit-grammars.with-all-grammars
        treesit-auto
      ];
  };

  services.emacs = {
    enable = true;
    client.enable = true; # installs a desktop entry for emacsclient
  };
}
