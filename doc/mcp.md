# Flame's MCP server

Flame's daemon is a [Model Context Protocol](https://modelcontextprotocol.io/) server, through
which an agent uses the REPL as a person does at a terminal or in the web REPL: it opens a
session for a project, or joins one there is; submits Scala to it; and reads what came back,
which is the result's name, type and value, what was printed, the compiler's diagnostics, or
the exception which was thrown. It answers in JSON, and every answer is of the daemon's own
sessions, which are the ones the terminal and the web REPL show.

## Connecting

There is nothing to configure. Every Flame daemon serves its tools from its start, and the
machine's Pyrocosm hub serves them at one address with those of every other Pyrocosm tool
whose daemon is running, each under its tool's name: Flame's `evaluate` is `flame_evaluate`,
and Fume's `runs` is `fume_runs`.

```sh
claude mcp add --transport http pyrocosm http://localhost:8090/mcp
```

Any client which speaks MCP's streamable HTTP transport connects the same way. The address is
the hub's, which is `http://localhost:8090` unless that port was taken when the hub started;
`flame hub log` says which it is.

Things to know:

 - The daemon starts with the first `flame` command, and the hub with the first daemon. A
   client which connects before then finds nothing there, and one which listed the tools
   before Flame's daemon started lists them again to see Flame's.
 - `mcp-port` in `~/.config/flame/config.tel`, or `--mcp-port` on the command which starts the
   daemon, gives the server a port of its own as well, where it serves Flame's tools alone,
   under their own names: `mcp-port 8095` serves it at `http://localhost:8095/mcp`.
 - `flame quit` stops the server with the daemon, and closes every session.
 - Whoever can call these tools can run code as the user the daemon runs as: that is what a
   REPL is for.

## Tools

A parameter with a `?` after it may be left out. A `session` is a session's name, as
`brave-otter`. A `workspace` is a directory, written in full.

| Tool | Parameters | Answers with |
|---|---|---|
| `sessions` | | `Session[]`: the daemon's sessions, in the order of their names, whoever started each |
| `open` | `workspace`, `name?` | `Opened`: starts a session for the project at or above `workspace`, and answers with it and with each command its configuration started it with; `name` calls it that, where a name is not to be chosen for it |
| `close` | `session` | `true` once the session is closed, with everything defined in it |
| `evaluate` | `session`, `code`, `wait?` | `Evaluation`: submits `code`, and answers with its result, or with an evaluation which is still `running` once `wait` milliseconds have passed: 15000 where it is not given, and never more than 60000 |
| `evaluation` | `session`, `input`, `wait?` | `Evaluation`: one input of a session, by its number, having waited `wait` milliseconds for it to end, and not at all where that is not given |
| `interrupt` | `session` | `Interruption`: asks every input the session is running to stop, as `/interrupt` does |
| `history` | `session`, `last?`, `before?` | `History`: the latest inputs of the session and what each was answered, the oldest first: `last` of them, 20 where it is not given and never more than 50, and only those numbered below `before` |
| `scope` | `session` | `Binding[]`: the names the session's inputs have defined, the newest first, each with its type |
| `completions` | `session`, `code`, `offset?`, `limit?` | `Completions`: what the REPL offers at the character `offset` of `code`, which is its end where that is not given; no more than `limit` of them, 50 where it is not given |
| `cancel` | `id` | `true` if the job was running, and is now called off: for an evaluation, its session is interrupted |
| `daemon` | | the daemon: its version, its pid, its machine, and the services it runs, each with its port |
| `jobs` | | `Job[]`: the jobs the daemon is carrying out and has lately carried out, the newest first |
| `job` | `id` | `Job[]`: the job of that id, or none |

The last four tools, and what they answer with, are the same in every Pyrocosm tool's server.
Each tool publishes the schema of what it answers with, which a client reads when it lists
the tools.

A tool which cannot answer fails with a message which says why, after its code:
`↯/f.19.8.1 there is no session called brave-otter; sessions lists those there are`.

| Code | What happened |
|---|---|
| `↯/f.19.8.1` | no session has that name |
| `↯/f.19.8.2` | the workspace is not a directory, or is not written in full |
| `↯/f.19.8.3` | there is already a session of the name asked for |
| `↯/f.19.8.4` | the name asked for is taken on this machine, by something of another tool's |
| `↯/f.19.8.5` | the session cannot be closed while somebody is in it |
| `↯/f.19.8.6` | the session keeps no input of that number |
| `↯/f.19.8.7` | the project's configuration file could not be read as a TEL document |

Code which does not compile, or which throws, is no failure of a tool: it is an evaluation,
whose `outcome` says how it ended.

There is one resource, `flame://docs`, which is this page.

## Sessions

A session is a compiler and everything its inputs have defined. There is one set of them in
the daemon, and every front-end is in it: the terminal REPL, the web REPL, the REST API, and
this server.

 - A session an agent opens is listed to a person, by `/session` and in the web REPL, and
   `flame --join brave-otter` joins it. What either of them defines there is defined for both.
 - An agent may `evaluate` in any session `sessions` lists, a person's included, without
   joining it: it is never counted among a session's `connections`, which are the terminals
   and pages in it.
 - A person who is in a session an agent is using has the session's definitions, but is not
   shown the agent's inputs as they are made: a front-end shows the lines which were typed at
   it. The agent's `history` has every input, whoever made it.
 - A session an agent opens lasts until it is closed, or the daemon stops. `close` does not
   close a session while a terminal or a page is in it, since it is theirs to leave.
 - A session a terminal or a page started without naming it is closed when the last of them
   leaves it, whether or not an agent has been using it.

`open` starts a session as `flame` run in the directory `workspace` would. Its inputs see
that directory as the working directory. It begins with what the project's
`.pyrocosm/flame/config.tel` says, at or above that directory, and what the user's
`~/.config/flame/config.tel` says where the project's is silent: each `set` as `/set`, each
`language` as `/language` (the project's alone), and each `classpath` entry as `/classload`,
an entry which is not written in full being under the project's root. Each is answered in
`startup`, where a classpath entry which is not there says so. A directory with no
configuration above it is a workspace too, and its session starts with nothing. The
environment of a session an agent opens is the daemon's, which is that of the `flame` command
which started the daemon.

A session's name is one Pyrocosm issues, as `brave-otter`, which nothing else the machine's
tools list is called; `open` may be given a `name` of the agent's choosing in its place.

## Evaluating

`code` is what would be typed at the prompt: an expression, one or more definitions, an
import, or a `/` command (`/classpath`, `/context`, `/set experimental`,
`/classload lib/extra.jar`, `/tasty`, `/bytecode`). It may be of several lines. A later input
may use what an earlier one defined.

```json
{ "session": "brave-otter", "code": "List(1, 2, 3).map(_*2)" }
```

An `Evaluation` has:

 - `input`, its number in the session, counted from one;
 - `running`, and once that is false its `outcome`: `ran`; `rejected`, since it did not
   compile; `threw`; `interrupted`; `crashed`, which is the compiler's doing; or `failed`,
   where the engine could not answer;
 - for a result, the `name` it is bound to, which later inputs may use, its type as `tpe`,
   and its `value` as the REPL shows it; where the type is a singleton's, as `2` is for
   `1 + 1`, `base` is the type it widens to;
 - `stdout` and `stderr`, which are what it printed on each;
 - `message`, which is what the REPL itself said: the confirmation of an import or a setting,
   a `def`'s signature, a command's listing;
 - `diagnostics`, each with its `severity` (`error`, `warning` or `info`), its `code` where it
   has one, and its `message`; and `marks`, which are the places in the code they are about,
   each a `line` and a `column` counted from one, and a `length`;
 - `thrown`, for an exception: its class as `exception`, its `message`, and its stack `trace`
   with each cause after it;
 - `started`, an instant, and `elapsed`, in milliseconds.

Every text is plain, without escape sequences. An instant is ISO 8601 text in UTC.

Things to know:

 - An evaluation is not waited for for ever. One which has not ended within its `wait` is
   answered as `running`, with what it has printed so far, and `evaluation` is asked with its
   `input`, as often as is wanted, until `running` is false. `evaluation` waits too, where it
   is given a `wait`. With a `wait` of 0, `evaluate` answers at once.
 - An evaluation which has outlasted a wait is a job of the daemon's, under the id its `job`
   gives: `jobs` lists it, and `cancel` interrupts it.
 - `interrupt`, and `cancel`, ask every input the session is running to stop, whoever
   submitted each: the engine does not tell them apart. An input which is sleeping, waiting,
   or checking for it ends as `interrupted`. The JVM offers no way to stop one which takes no
   notice: it is answered as `interrupted` two seconds later, and left running in the
   background, where what it defines cannot be used. An input which is still being compiled
   is not running yet, and is not interrupted.
 - A session compiles one input at a time, and runs them apart: a second input may be
   submitted while the first is running, and waits only if it uses what the first defines.
 - No text of an answer is longer than 20,000 characters, and none of an entry of `history`
   longer than 2,000. One which was cut short ends with `… (truncated)`, and its evaluation's
   `truncated` is true. No more than 50 diagnostics are listed.
 - A session's first input is slower than its later ones, since the compiler is loaded for
   it. A session which starts with no commands is warmed up as soon as it is opened.

## Reading a session

`history` answers with the session's inputs as evaluations, the oldest first, each with a
shorter text than `evaluation` gives. A session keeps its latest 200 inputs, and fewer where
their results are large; `inputs` is how many it has had. To read further back than the 20
it gives, ask again with `before` as the lowest number it gave.

`scope` lists what the inputs which are kept have named: each `val`, `var` and `def`, and each
result the REPL named itself, with its type, or a `def`'s signature, and the number of the
input which defined it. A name which was defined again is listed once, as it now is. Classes,
objects, givens, type aliases and imports are not listed: `history` has the inputs which made
them, and evaluating `/context` lists the imports.

`completions` asks what the REPL would offer at a place in a line, without evaluating
anything: the members of an expression after a `.`, the names in scope, keywords, and the `/`
commands and their parameters. Each has its `kind`, its `signature`, and Fuel's line of
documentation about it as `info`, where Fuel has compiled the project.
