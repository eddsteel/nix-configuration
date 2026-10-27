{ config, pkgs, lib, ... }:
let
  cfg = config.layers.git;
in with lib; {
  options.layers.git = {
    enable = mkEnableOption "Standard git configuration with configurable email/signing key";
    name = mkOption {};
    email = mkOption {};
    key = mkOption {};
    github-user = mkOption {};
    hub-token = mkOption {};
    emacs = mkOption { default = pkgs.emacs; };
    jj = mkOption { default = false; };
  };

  config = mkIf cfg.enable {
    home.packages = [ pkgs.hub pkgs.git-crypt pkgs.difftastic ];

    xdg.configFile."hub" = {
      text = ''
        github.com:
        - user: ${cfg.github-user}
          oauth_token: ${cfg.hub-token}
          protocol: https
      '';
      executable = true;
    };

    programs.jujutsu = {
      enable = cfg.jj;
      settings = {
        user.name = cfg.name;
        user.email = cfg.email;
        ui.default-command = "lg";
        aliases.lg = ["log" "--no-pager" "--limit" "10"];
        aliases.pr = ["util" "exec" "--" "sh" "-c" "hub pull-request --browse -h closest_bookmark(@)"];
        colors.prefix.underline = true;
        merge-tools.difft = {
          diff-args = ["--color=always" "$left" "$right"];
        };
        git.push-new-bookmarks = true;
        templates.git_push_bookmark = ''
          separate(
              "-",
               description.match(regex:"^[[:upper:]]+-[[:digit:]]+"),
               change_id.short())
        '';
        revsets.bookmark-advance-to = "@-";
        signing = {
          sign-all = true;
          backend = "gpg";
          key = cfg.key;
        };
      };
    };

    programs.git = {
      enable = true;
      settings = {
        user.name = cfg.name;
        user.email = cfg.email;
        github.user = cfg.github-user;
        branch.autosetuprebase = "always";
        color.ui = true;
        core.editor = "${cfg.emacs}/bin/emacsclient -s ${config.home.homeDirectory}/run/emacs/server";
        core.excludesFile = "${config.home.homeDirectory}/.config/git/ignore";
        init.defaultBranch = "main";
        pull.rebase = true;
        push.default = "current";
        rebase.autostash = true;
        rebase.update-refs = true;
        safe.directory = "*";        # Not using shared machine
        submodule.recurse = true;
        tag.forceSignedAnnotated = true;
        url."git@github.com:".insteadOf = [
          "gh:"
          "https://github.com"
        ];
        url."git@github.com:${cfg.github-user}/".pushInsteadOf = [
          "git://github.com/${cfg.github-user}/"
          "https://github.com/${cfg.github-user}/"
        ];
        alias = {
          lg = "log --branches --color --graph --pretty=format:'%Cred%h%Creset -%C(yellow)%d%Creset %s %Cgreen(%cr) %C(bold blue)<%aN> %GK? %Creset' --abbrev-commit";
          lgh = "!git lg -10 | head -n 10";
          nuke = "!git branch | while read b; do git branch -d $b; done";
          create = "!hub create";
          pr = "!hub pull-request --browse";
          cpr  = "!f() { git fetch -fu \${2:-origin} refs/pull/$1/head:pr/$1 && git checkout pr/$1; }; f";
          cpr-clean = "!git for-each-ref refs/heads/pr/* --format='%(refname)' | while read ref ; do branch=\${ref#refs/heads/} ; git branch -D $branch ; done";
          init-remote = "!ssh git@eddsteel.com git init --bare ";
          shove = "!git commit -am \"Shoved update $(date)\" && git pull --rebase && git push origin master";
          danglers = "!git fsck --lost-found | grep '^dangling commit' | sed 's/dangling commit //g' | xargs git show -s --oneline";
          decap = "reset HEAD^";
          poke = "commit --allow-empty --amend --reuse-message=HEAD";
          praise = "blame";
          clogp = "-c core.pager='less -p^commit.*$' log -p";
        };
      };
      signing.signByDefault = true;
      signing.key = cfg.key;
      signing.format = "openpgp";
      lfs.enable = true;
      ignores = ["/target/" "lib_managed/" "tags" ".history" ".ensime*"
                 "*~" ".#*" "*#" "*.elc" ".DS_Store" "*.bak" "*.pyc" "/.stack-work/"
                 "/GPATH" "/GRTAGS" "/GTAGS" ".tramp_history" ".agignore"
                 ".rgignore" ".sbt-hydra-history" "ensime.sbt" ".sbt-hydra-history"
                 "/node_modules" ".projectile" "/out/" ".envrc" ".env" ".tool-versions"
                 "/result" "/.idea/" "tf/" ".jj/" ".dir-locals.el"];
    };
  };
}
