# A person on the machine, and facts about them.
{
  types,
  root,
  self,
  define,
  ...
}:

let
  user = self;
  t = types;
  inherit (root) home-manager host;
in

{
  scope = define.scope { };

  # Who they are, for anything that addresses or attributes them: the login,
  # git, group membership.
  identity = define.fact {
    scope = user.scope;
    allow-unread = true;

    type = {
      username = t.str;
      name = t.str;
      email = t.str;
    };
  };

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
    label = input.username;
    type = user.identity.type;

    includes = [
      (user.identity input)
      home-manager.unit
    ];
  });
}
