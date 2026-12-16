--- @meta

--- Where a picker runs. Given to everything a picker defines.
--- @class pick.Context
--- @field cwd string Absolute path of the directory to search.

--- What makes a better match. `path` prefers matches in the file name.
--- @alias pick.Ranking 'default'|'path'

--- Offers what a command prints.
--- @class pick.source.Command<T>
--- @field command string[] Runs in `cwd`. Ends each candidate with a NUL byte.
--- @field parse fun(text: string, ctx: pick.Context): T Turn a candidate into
---   an item. Only called for candidates that get used.
--- @field ranking? pick.Ranking

--- Offers what a command finds, running it again for every query.
--- @class pick.source.Live<T>
--- @field live fun(query: string, ctx: pick.Context): string[]? The command to
---   run in `cwd`, if any. Prints a candidate per line, coloring what matched.
--- @field parse fun(text: string, ctx: pick.Context): T

--- Offers a list.
--- @class pick.source.List<T>
--- @field items fun(ctx: pick.Context): T[]
--- @field text fun(item: T): string The candidate to show and search.
--- @field ranking? pick.Ranking

--- What to offer.
--- @alias pick.Source<T>
--- | pick.source.Command<T>
--- | pick.source.Live<T>
--- | pick.source.List<T>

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

--- Pickers under a name. Nests to any depth.
--- @class pick.Group
--- @field name string
--- @field children (pick.Picker|pick.Group)[]

--- @class pick.Opts
--- @field cwd? string Directory to search. Defaults to the working directory.
--- @field query? string Initial query.

--- Part of a string, in bytes from zero.
--- @class pick.Range
--- @field first integer
--- @field last integer Exclusive.

--- A candidate matching the query.
--- @class pick.Row
--- @field index integer Place among all candidates, from one.
--- @field text string
--- @field matches pick.Range[] The parts that match.

--- The best matches at one point in time.
--- @class pick.Page
--- @field query string What the rows match.
--- @field rows pick.Row[] Best match first.
--- @field matched integer How many candidates match, fetched or not.
--- @field total integer How many candidates exist.
--- @field loading boolean Whether more candidates are coming.
--- @field error? string Why the query can't be answered.

--- Finds the rows for a session. Reports through callbacks, always on the main
--- loop.
--- @class pick.Backend
--- @field search fun(self: pick.Backend, query: string)
--- @field fetch async fun(self: pick.Backend, limit: integer): pick.Page?
--- @field close fun(self: pick.Backend)

--- @class pick.Backend.Opts
--- @field command? string[] Prints the candidates.
--- @field candidates? string[] The candidates themselves.
--- @field live? fun(query: string): string[]? Command answering a query.
--- @field ranking? pick.Ranking
--- @field cwd string
--- @field query string
--- @field on_change fun() A fetch would return something new.
--- @field on_error fun(message: string)
--- @field on_exit fun() The backend died. Nothing more will come.

--- @alias pick.Backend.Start fun(opts: pick.Backend.Opts): pick.Backend
