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
  identity = define.fact (
    user.lib.optional {
      type = {
        username = t.str;
        name = t.str;
        email = t.str;
      };
    }
  );

  # A directory prefix trusted across tools. At or beneath one, the editor
  # sources a project-local vimrc, direnv loads `.envrc`, and Claude Code is
  # granted filesystem access, all without prompting. `~`-relative; readers
  # that need absolute paths expand it.
  trusted-directory = define.collection (user.lib.optional { type = t.str; });

  lib = {
    /**
      Fields for a fact or collection in a user's scope that nothing has to
      read.

      # Type

      ```
      optional :: Attrs -> Attrs
      ```
    */
    optional =
      fields:
      {
        scope = user.scope;
        allow-unread = true;
      }
      // fields;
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
