--- @meta

--- Where a picker runs. Given to everything a picker defines.
--- @class pick.Context
--- @field cwd string Absolute path of the directory to search.

--- What to offer.
--- @class pick.Source<T>
--- @field command string[] Runs in `cwd`. Prints one candidate per NUL byte.
--- @field parse fun(text: string, ctx: pick.Context): T Turn a candidate into
---   an item. Only called for candidates that get used.

--- A styled piece of a row.
--- @class pick.Segment
--- @field text string
--- @field hl? string Highlight group.
--- @field offset? integer Where `text` starts in the candidate, in bytes from
---   zero. Set it to highlight the matching characters.

--- What an item looks like up close.
--- @class pick.Preview
--- @field lines string[]
--- @field filetype? string Highlights the lines.
--- @field line? integer Line to point out, from one.

--- Something to do with an item. Runs after the picker closes, in the window
--- it was opened from.
--- @alias pick.Action<T> fun(item: T, ctx: pick.Context)

--- Plain data describing what to search and what can be done with it.
--- @class pick.Picker<T>
--- @field name string
--- @field source pick.Source<T>
--- @field format? fun(text: string): pick.Segment[] Style a row. Defaults to
---   the candidate as is.
--- @field preview? async fun(item: T, ctx: pick.Context): pick.Preview?
---   Cancelled when another item is selected.
--- @field actions table<string, pick.Action<T>> Actions by name.
--- @field keys? pick.Keys Added to the keys every picker has.

--- @class pick.Opts
--- @field cwd? string Directory to search. Defaults to the working directory.
--- @field query? string Initial query.

--- A candidate matching the query.
--- @class pick.Row
--- @field text string
--- @field positions integer[] Matching characters, counted from zero.

--- The best matches at one point in time.
--- @class pick.Page
--- @field query string What the rows match.
--- @field rows pick.Row[] Best match first.
--- @field matched integer How many candidates match, fetched or not.
--- @field total integer How many candidates exist.
--- @field loading boolean Whether more candidates are coming.

--- Finds the rows for a session. Reports through callbacks, always on the main
--- loop.
--- @class pick.Backend
--- @field search fun(self: pick.Backend, query: string)
--- @field fetch async fun(self: pick.Backend, limit: integer): pick.Page?
--- @field close fun(self: pick.Backend)

--- @class pick.Backend.Opts
--- @field command string[]
--- @field cwd string
--- @field query string
--- @field on_change fun() A fetch would return something new.
--- @field on_error fun(message: string)
--- @field on_exit fun() The backend died. Nothing more will come.

--- @alias pick.Backend.Start fun(opts: pick.Backend.Opts): pick.Backend
