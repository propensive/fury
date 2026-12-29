                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                 ╭───╮╭───╮                                                       ┃
┃                                 │   ││   │                                                       ┃
┃                                 │   │╰───╯                                                       ┃
┃                                 │   │╭───╮╭───╮╌────╮╭─────────╮                                 ┃
┃                                 │   ││   ││   ╭──╮  ││   ╭─╮   │                                 ┃
┃                                 │   ││   ││   │  ╰──╯│   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   ╰─╯   │                                 ┃
┃                                 ╰───╯╰───╯╰───╯      ╰─────╌╰──╯                                 ┃
┃                                                                                                  ┃
┃    LIRA, version 0.1.0.                                                                          ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://lira.nexus/                                                                       ┃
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
package fury

import soundness.*

import filesystemBackends.javaBaseFilesystem
import filesystemOptions.{createParents, dereferenceSymlinks, failOnPreexisting, moveAtomically}
import logging.silentLogging
import pyrocosm.Filing

// What Fury does to files, each by its path as text, which is how a build knows where its
// files are: every one is total, and answers with nothing, or that it was not done, where the
// filesystem would not do it. Each is galilei's operation, asked here once, in place of the
// JVM's own; what replaces a file whole, reads one, or lists what is beneath a directory is
// Pyrocosm's (`Filing`).
object Disk:
  def path(text: Text): Optional[Path on Linux] = safely(text.as[Path on Linux])

  def exists(file: Text): Boolean = path(file).lay(false)(Filing.exists(_))
  def directory(file: Text): Boolean = path(file).lay(false)(Filing.directory(_))

  // Whether it is a file, and no directory: a link to a file is one.
  def file(file: Text): Boolean =
    path(file).lay(false) { path => safely(path.entry() == File).or(false) }

  def data(file: Text): Optional[Data] = path(file).let(Filing.data(_))
  def text(file: Text): Optional[Text] = path(file).let(Filing.text(_))
  def replace(file: Text, data: Data): Boolean = path(file).lay(false)(Filing.replace(_, data))
  def replace(file: Text, text: Text): Boolean = path(file).lay(false)(Filing.replace(_, text))
  def wipe(file: Text): Unit = path(file).let(Filing.wipe(_))

  // The regular files beneath a directory, each by its whole path.
  def beneath(directory: Text): List[Text] =
    path(directory).lay(List[Text]())(Filing.beneath(_).map(_.encode))

  // What is in a directory, each by its whole path: nothing, of what is not one.
  def children(directory: Text): List[Text] =
    path(directory).lay(List[Text]()): path =>
      safely(path.children.to[List].map(_.encode)).or(Nil)

  // How large a file is, and when it was last changed, in milliseconds since the epoch.
  def size(file: Text): Long = path(file).let(Filing.stat(_)).lay(0L)(_(0))
  def modified(file: Text): Optional[Long] = path(file).let(Filing.stat(_)).let(_(1))

  // The directory is there, with those above it, once this has answered `true`.
  def ensure(directory: Text): Boolean = path(directory).lay(false): path =>
    Filing.directory(path) || safely(path.create[Directory](CreateFlag.Parents)).present ||
      Filing.directory(path)

  // Text is added to the end of a file, which is made, with the directories above it, if it
  // is not there.
  def append(file: Text, text: Text): Boolean = path(file).lay(false): path =>
    safely:
      if !path.existent() then path.create[File](CreateFlag.Parents)
      Eof(path).open(Write) { handle ?=> handle.write(Chain(text.sysData)) }

    . present

  // A file or a directory is moved in the one step the filesystem does atomically, or it is
  // not moved: onto a directory which has anything in it, it is not.
  def move(from: Text, to: Text): Boolean = path(from).lay(false): from =>
    path(to).lay(false) { to => safely(from.moveTo(to)).present }

  // Where a link says it points, or nothing for what is not a link, or is not there.
  def aim(link: Text): Optional[Text] = path(link).let: path =>
    safely:
      val backend: FilesystemBackend on Linux = summon[FilesystemBackend on Linux]

      if path.entry()(using filesystemOptions.preserveSymlinks) != Symlink then Unset
      else backend.linkTarget(path)

  // A link is made, at `link`, which says `target`; nothing may be there already.
  def link(link: Text, target: Text): Boolean = path(link).lay(false): link =>
    path(target).lay(false) { target => safely(target.symlinkTo(link)).present }

  // What is at a path is deleted, and nothing else: of a link, the link, and not what it
  // points to, which `wipe` would empty first.
  def unlink(file: Text): Unit = path(file).let: path =>
    safely(summon[FilesystemBackend on Linux].deleteIfExists(path))

  // A path's directory and its name.
  def parent(file: Text): Text = file.keep(file.s.lastIndexOf('/').max(0))
  def name(file: Text): Text = file.skip(file.s.lastIndexOf('/') + 1)
