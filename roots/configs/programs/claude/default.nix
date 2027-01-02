{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform.programs) claude git nushell;
  inherit (root.programs.claude) hooks plugins statusline;
in

{
  main = define.component {
    provides = [
      # `a` short for `agent`
      (nushell.abbreviation { a = "claude"; })

      (git.ignore "**/.claude/*.lock")
      (git.ignore "**/.claude/settings.local.json")
      (git.ignore "**/.claude/worktrees")
      (git.ignore "**/CLAUDE.local.md")

      # Swap `ctrl+o` (transcript) and `ctrl+g` (editor). Global bindings
      # take precedence over Chat.
      (claude.keybinding {
        Global = {
          "ctrl+o" = "chat:externalEditor";
          "ctrl+g" = "app:toggleTranscript";
        };
      })

      (claude.keybinding {
        Chat = {
          # Default keybind toggles fast mode. Emulator interprets `<esc>o`
          # as `meta+o`, conflicting with vim mode if I'm typing quickly.
          "meta+o" = "chat:newline";

          # Interrupts when pressed in vim's normal mode. Use `ctrl+c`.
          "escape" = null;

          "ctrl+g" = null;
          "ctrl+o" = "chat:externalEditor";
        };
      })

      (claude.settings {
        model = "claude-opus-5-6";

        theme = "dark";
        preferredNotifChannel = "terminal_bell";

        # settings.json is a read-only symlink into the Nix store, so Claude
        # Code's "don't ask again" toggle for auto mode can never persist.
        # Opt out of the confirmation up front.
        skipAutoPermissionPrompt = true;

        # Terrible idea and never should've been added.
        disableDeepLinkRegistration = "disable";

        # Too repetitive.
        spinnerTipsEnabled = false;

        # Default style narrates too much.
        outputStyle = "Concise";

        # Offensive.
        autoInstallIdeExtension = false;

        # Combat the doorway effect.
        externalEditorContext = true;

        # Plan iteration munches all my tokens.
        showClearContextOnPlanAccept = true;

        # I don't want uncommitted memory affecting Claude's decisions.
        autoMemoryEnabled = false;

        # Default only seems to render what's in the viewport. Tmux sadness.
        tui = "fullscreen";

        # What could go wrong.
        remoteControlAtStartup = true;

        # I never want these by default.
        disableClaudeAiConnectors = true;

        # I'm not their advertising billboard.
        attribution = {
          commit = "";
          pr = "";
          sessionUrl = false;
        };

        worktree = {
          baseRef = "head";
          symlinkDirectories = [
            ".claude/settings.local.json"
            ".direnv"
            ".envrc"
            ".vimrc.lua"
          ];
        };

        permissions.defaultMode = "auto";
      })
    ];
  };

  unit = define.group {
    includes = [
      claude.unit
      self.main
      hooks.agent-history.unit
      hooks.auto-format.unit
      hooks.block-env-files.unit
      hooks.notify.unit
      plugins.chrome-devtools.unit
      plugins.grafana.unit
      plugins.lua-lsp.unit
      plugins.nil-lsp.unit
      plugins.nushell-lsp.unit
      plugins.rust-lsp.unit
      plugins.typescript-lsp.unit
      statusline.unit
    ];
  };
}
