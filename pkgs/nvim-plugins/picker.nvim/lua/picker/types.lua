--- @meta

--- Where a picker runs. Given to everything a picker defines.
--- @class picker.Context
--- @field cwd string Absolute path of the directory to search.
--- @field buffer integer Buffer the picker was opened from.

--- What makes a better match. `path` prefers matches in the file name.
--- `history` breaks ties by the order given.
--- @alias picker.Ranking 'default'|'path'|'history'

--- Offers what a command prints.
--- @class picker.source.Command<T>
--- @field command string[]|fun(ctx: picker.Context): string[] Runs in `cwd`.
---   Ends each candidate with a NUL byte.
--- @field parse fun(text: string, ctx: picker.Context): T Turn a candidate into
---   an item. Only called for candidates that get used.
--- @field ranking? picker.Ranking

--- Offers what a command finds, running it again for every query.
--- @class picker.source.Live<T>
--- @field live fun(query: string, ctx: picker.Context): string[]? The command to
---   run in `cwd`, if any. Prints a candidate per line, coloring what matched.
--- @field parse fun(text: string, ctx: picker.Context): T

--- Offers a list.
--- @class picker.source.List<T>
--- @field items async fun(ctx: picker.Context): T[] Starts right away, in the
---   window the picker was opened from.
--- @field text fun(item: T): string The candidate to show and search.
--- @field ranking? picker.Ranking

--- What to offer.
--- @alias picker.Source<T>
--- | picker.source.Command<T>
--- | picker.source.Live<T>
--- | picker.source.List<T>

--- A styled piece of a row.
--- @class picker.Segment
--- @field text string
--- @field hl? string Highlight group.
--- @field offset? integer Where `text` starts in the candidate, in bytes from
---   zero. Set it to highlight the matching characters.

--- What an item looks like up close.
--- @class picker.Preview
--- @field lines string[]
--- @field filetype? string Highlights the lines.
--- @field line? integer Line to point out, from one.

--- Something to do with an item. Runs after the picker closes, in the window
--- it was opened from.
--- @alias picker.Action<T> fun(item: T, ctx: picker.Context)

--- Plain data describing what to search and what can be done with it.
--- @class picker.Picker<T>
--- @field name string
--- @field source picker.Source<T>
--- @field format? fun(text: string): picker.Segment[] Style a row. Defaults to
---   the candidate as is.
--- @field preview? async fun(item: T, ctx: picker.Context): picker.Preview?
---   Cancelled when another item is selected.
--- @field actions table<string, picker.Action<T>> Actions by name.
--- @field keys? picker.Keys Added to the keys every picker has.

--- Pickers under a name. Nests to any depth.
--- @class picker.Group
--- @field name string
--- @field children (picker.Picker|picker.Group)[]

--- @class picker.Opts
--- @field cwd? string Directory to search. Defaults to the working directory.
--- @field query? string Initial query.

--- Part of a string, in bytes from zero.
--- @class picker.Range
--- @field first integer
--- @field last integer Exclusive.

--- A candidate matching the query.
--- @class picker.Row
--- @field index integer Place among all candidates, from one.
--- @field text string
--- @field matches picker.Range[] The parts that match.

--- The best matches at one point in time.
--- @class picker.Page
--- @field query string What the rows match.
--- @field rows picker.Row[] Best match first.
--- @field matched integer How many candidates match, fetched or not.
--- @field total integer How many candidates exist.
--- @field loading boolean Whether more candidates are coming.
--- @field error? string Why the query can't be answered.

--- Finds the rows for a session. Reports through callbacks, always on the main
--- loop.
--- @class picker.Backend
--- @field search fun(self: picker.Backend, query: string)
--- @field fetch async fun(self: picker.Backend, limit: integer): picker.Page?
--- @field close fun(self: picker.Backend)

--- @class picker.Backend.Opts
--- @field command? string[] Prints the candidates.
--- @field candidates? vim.async.Task<string[]> Loads the candidates.
--- @field live? fun(query: string): string[]? Command answering a query.
--- @field ranking? picker.Ranking
--- @field cwd string
--- @field query string
--- @field on_change fun() A fetch would return something new.
--- @field on_error fun(message: string)
--- @field on_exit fun() The backend died. Nothing more will come.

--- @alias picker.Backend.Start fun(opts: picker.Backend.Opts): picker.Backend
