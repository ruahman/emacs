{ pkgs, ... }: {

  programs.emacs = {
    enable = true;
    package = pkgs.emacs-pgtk;
    extraConfig = builtins.readFile ./init.el;
    extraPackages =
      epkgs: with epkgs; [
        # mini-buffers
        vertico # vertical mini-buffer
        marginalia # add marginals to mini-buffer
        orderless # affects order to mini-buffer
        consult # custome mini-buffers
        embark # actions on minibuffer candidates / thing at point
        embark-consult # embark <-> consult integration

        company # completion
        tempel # templates

        # ui
        doom-themes
        nerd-icons
        nerd-icons-dired
        dashboard

        # org / notes
        org-superstar
        org-kanban
        org-srs # spaced repetition (FSRS)
        # org-babel support for typst (not in nixpkgs, built from github)
        (trivialBuild {
          pname = "ob-typst";
          version = "1.0.0-unstable-2024-01-27";
          src = pkgs.fetchFromGitHub {
            owner = "Cj-bc";
            repo = "ob-typst";
            rev = "fa4aeb8d28e287f3d89c488e371bb93e62e7db8b";
            hash = "sha256-fltKyXmSEhHvLy/HgFGF9DxdYzNnST5FPyCB3tmfyTA=";
          };
        })
        # org-drill # try org-srs (space repetition system)
        org-roam # second brain for personal study
        org-roam-ui # graph view of roam notes in the browser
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
        typst-ts-mode

        # documents
        pdf-tools

        # ai
        gptel # LLM client; configured for the local ollama server
        # MCP server inside Emacs: lets AI agents (claude-code etc.) talk to the
        # running daemon over a unix socket (not in nixpkgs, built from github)
        (melpaBuild {
          pname = "mcp-server";
          version = "0.7.0-unstable-2026-11-10";
          src = pkgs.fetchFromGitHub {
            owner = "rhblind";
            repo = "emacs-mcp-server";
            rev = "6509202560334fbbd6e989c600293c860ca76be0";
            hash = "sha256-yF0ojr/+CGhCA7lhzhUijQ6qcWC6jY6EbgK6+8TM7jo=";
          };
          # tool modules live in tools/; flatten them onto the load-path
          files = ''("*.el" "tools/*.el")'';
        })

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
