                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                       ╭────────╮╌──╮                                                             ┃
┃                       │   ╭────╯   │                                                             ┃
┃                       │   │    │   │                                                             ┃
┃                       │   ╰──╮ │   │╭─────────╮╭───╮╌────╮╌────╮╭────────╮                       ┃
┃                       │   ╭──╯ │   ││   ╭─╮   ││   ╭─╮   ╭─╮   ││   ╭─╮  │                       ┃
┃                       │   │    │   ││   │ │   ││   │ │   │ │   ││   ╰─╯  │                       ┃
┃                       │   │    │   ││   │ │   ││   │ │   │ │   ││   ╭────╯                       ┃
┃                       │   │    │   ││   ╰─╯   ││   │ │   │ │   ││   ╰────╮                       ┃
┃                       ╰───╯    ╰───╯╰────╌╰───╯╰───╯ ╰───╯ ╰───╯╰────────╯                       ┃
┃                                                                                                  ┃
┃    Flame, version 0.2.0.                                                                         ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://propensive.dev/flame/                                                             ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package flame

import soundness.*

import filesystemBackends.javaBaseFilesystem
import pyrocosm.Tool

// What a launch of the REPL is configured with. Every key is a `Setting` (`flame.ui`), read
// through the cascade every Pyrocosm tool shares: its flag, then the `flame.*` system property,
// the `FLAME_*` environment variable, the project's `.pyrocosm/flame/config.tel` — in the
// invocation's working directory or the nearest ancestor holding one, resolved upwards exactly
// like `.git`, so `flame` can be launched from anywhere inside a project — and the user's
// `$XDG_CONFIG_HOME/flame/config.tel`. So anything a project, or a user, wants every session to
// start with can live in a file instead of being retyped per launch:
//
//   tel 1.0
//   set experimental            # a `/set` setting, as `--experimental` would enable it
//   language captureChecking    # a `/language` feature, as `--captureChecking` would enable it
//   classpath lib/extra.jar     # a JAR or directory `/classload`ed on startup, one per line
//   classpath out/classes
//   port 4319                   # `--port`
//   host build.example.com      # `--host`
//   join shared                 # `--join`: join this session if it exists
//   create scratch              # `--create`: start a new session with this name
//   history 1000                # keep up to this many prompt-history entries (default 100)
//
// `host`, `join`, `create` and `history` are single values, and the first source to give one
// wins. `set`, `language` and `classpath` are LISTS, and ONE source gives the whole list
// (`Tool#list`): a flag REPLACES the list a file configures, and the project's file the user's;
// nothing is merged. On the command line a list is written with `:` between its entries
// (`--classpath a.jar:b.jar`), and a flag which enables one setting by its name
// (`--experimental`) counts as the command line's list for its kind.
//
// A RELATIVE `classpath` entry resolves by where it was written (`Tool.Project#resolve`): one
// from a configuration file against the PROJECT root, the directory holding `.pyrocosm`,
// wherever `flame` is launched; one from a flag or a variable against the invocation's working
// directory. They are made absolute here, since the REPL server that `/classload`s them is a
// background process with a working directory of its own.
//
// `language` is read from the invocation and the project's file only: in the user's own files
// `language` is the language they read in (which every Pyrocosm tool shares), and never a
// feature of Scala's.
//
// A file is found and parsed by Pyrocosm's `Tool`, which also reads a bare `serve` from it to
// keep the web REPL running in the daemon; since `flame` runs as a daemon, `Tool` caches a parsed
// file against its modification time and size, so an edit is honoured by the very next launch. A
// file which is there and cannot be read as TEL is `unread`, for the launch to refuse: it is a
// configuration which is not valid, and nothing it was to say would otherwise be done.
object Workspace:
  case class Config
    ( sets:      Optional[Tool.Sourced[List[Text]]],
      languages: Optional[Tool.Sourced[List[Text]]],
      classpath: List[Text],
      host:      Optional[Text],
      join:      Optional[Tool.Sourced[Text]],
      create:    Optional[Tool.Sourced[Text]],
      history:   HistoryConfig,
      unread:    Optional[Text] )

  // The prompt-history configuration: the `file` the project's history is kept in, under Flame's
  // state for the project (`Tool#projectState`) and so outside the repository; the entry `limit`
  // (the `history` setting, or 100); and the `former` file, `.pyrocosm/flame/history` in the
  // repository, where one is left from when history was kept there, to be read once (see
  // `flame.History.open`). `file` is `Unset`, and history is not persisted, only where the
  // environment names no home for state.
  case class HistoryConfig(file: Optional[Text], limit: Int, former: Optional[Text])

  val defaultHistory: Int = 100

  // The `.pyrocosm/flame/history` file at or above `directory`, where there is one: the nearest
  // `.pyrocosm/flame` directory is sought upwards, as it was when the history was kept in it.
  def formerHistory(directory: Text): Optional[Text] =
    safely:
      val start: Path on Linux = directory.as[Path on Linux]

      (start :: start.ancestors)
      . map: dir => dir / Name[Linux](t".pyrocosm") / Name[Linux](t"flame")
      . filter(_.existent())
      . head
      . let: dir => dir / Name[Linux](t"history")
      . let: file => if file.existent() then file.encode else Unset

  // Where the history of the project at `root` is kept: `history` in Flame's state for it.
  def historyFile(root: Text)(using Environment): Optional[Text] =
    Flame.projectState(root).let: directory =>
      safely(directory / Name[Linux](t"history")).let(_.encode)

  // The REPL's TCP port as the project's file gives it, for `flame listen` and `flame --host`.
  def port(directory: Text): Optional[Int] =
    Flame.project(directory).atoms(t"port").head.let: (text: Text) => safely(text.as[Int])

  // A configuration file which exists and yet gave no document: it could not be read as TEL.
  private def unread(file: Optional[Path on Linux], document: Optional[Tel]): Optional[Text] =
    file.let: file =>
      if document.absent && safely(file.existent()).or(false) then file.encode else Unset

  // The configuration of a launch from `directory`. Reading a setting is what registers its
  // flag, for tab-completion and the manpage, so this is called outside `execute`, and only by
  // the command whose flags they are.
  def config(directory: Text, sessions: Text is Discoverable)
    ( using Cli, Interpreter, Environment, Configurator )
  :   Config =

    val project: Tool.Project = Flame.project(directory)
    def scalar(setting: Setting of Text): Optional[Text] = Tool.settingValue(setting)

    val languages: Optional[Tool.Sourced[List[Text]]] =
      Flame.list(ui.Language).let: listed =>
        if listed.origin == Tool.Origin.User then Unset else listed

    val unreadable: Optional[Text] =
      unread(project.file, project.config).or(unread(Flame.userFile, Flame.userConfig))

    Config
      ( sets      = Flame.list(ui.Set),
        languages = languages,
        classpath = Flame.paths(ui.Classpath, project).map(_.encode),
        host      = scalar(ui.Host),
        join      = Flame.sourced(ui.Join, sessions),
        create    = Flame.sourced(ui.Create),
        history   =
          HistoryConfig
            ( historyFile(project.root.encode),
              scalar(ui.History).let { (text: Text) => safely(text.as[Int]) }.or(defaultHistory),
              formerHistory(directory) ),
        unread    = unreadable )

  // The entries of a list a launch starts with, given those the command line enables by their
  // own flags (`named`, as `--experimental` is) and the list as the cascade gives it: the flags
  // are the command line's, with whatever else it lists, and so replace a list from a file;
  // without them the list is whichever source gave it. Each entry once.
  def chosen(named: List[Text], listed: Optional[Tool.Sourced[List[Text]]]): List[Text] =
    val invoked: List[Text] = listed.lay(Nil: List[Text]): listed =>
      if listed.origin == Tool.Origin.Invocation then listed.value else Nil

    if named.nil then listed.lay(Nil: List[Text])(_.value).distinct else (named + invoked).distinct
