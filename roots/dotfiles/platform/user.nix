# A person on the machine, and facts about them.
{
  types,
  units,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (units.platform) home-manager host;
in

{
  scope = define.scope { };

  # Who they are, for anything that addresses or attributes them: the login,
  # git, group membership.
  identity = define.fact {
    scope = self.scope;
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
    scope = self.scope;
    type = t.str;
    allow-unread = true;
  };

  # Someone with no machine and no identity, for what is built outside a host.
  detached = self.scope.instance { label = "detached"; };

  instance = self.scope.instance (input: {
    label = input.username;
    type = self.identity.type;

    includes = [
      (self.identity input)
      home-manager.unit
    ];
  });
}
