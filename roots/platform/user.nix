# A person on the machine, whose home is set up by Home Manager.
{
  types,
  user,
  define,
  ...
}:

let
  t = types;
in

{
  # A directory prefix trusted across tools. At or beneath one, the editor
  # sources a project-local vimrc, direnv loads `.envrc`, and Claude Code is
  # granted filesystem access, all without prompting. `~`-relative; readers
  # that need absolute paths expand it.
  trusted-directory = define.collection {
    scope = user.scope;
    type = t.str;
    allow-unread = true;
  };

  instance = user.scope.instance (input: {
    label = input.name;

    type = {
      name = user.name.type;
      full-name = user.full-name.type;
      email = user.email.type;
    };

    includes = [
      (user.name input.name)
      (user.full-name input.full-name)
      (user.email input.email)

      user.home-manager.mount.nixos
    ];
  });
}
