# Derived from which machines use each secret. See `roots/platform/secrets`.
(builtins.getFlake (toString ./.)).agenix.rules
