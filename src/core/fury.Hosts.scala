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

// What Fury knows of the hosts a build file names (hosts.md §11), each as `<domain>/<name>` of its
// steward, and the release of it where it has releases. A host it does not know is read, and nothing is done about it.
//
//  - `openjdk.org/jdk`, with a release (`22`): a Java platform, which hosts what
//    is built for the JVM. Its interfaces are its modules (`jdk.incubator.vector`), of which
//    `java.base` need never be written.
//  - `android.com/platform`, with an API level (`34`): Android, which hosts what is
//    built for the JVM and dexed. A step it hosts is compiled against that platform.
//  - `freedesktop.org/pkg-config`: the libraries of the machine, whichever its operating system
//    is, which host what is built for the JVM or by Scala Native. Its interfaces are libraries
//    as their `pkg-config` files name them, each with its own release (`openssl 3`), and an
//    executable is linked with those of every step it includes.
//  - `opengroup.org/posix`: the commands of the machine (`grep`). Nothing checks them yet.
//
// The last two are named provisionally: what matters is that libraries and commands are of
// different hosts, since one name may be both.
object Hosts:
  val java: Text = t"openjdk.org/jdk"
  val android: Text = t"android.com/platform"
  val libraries: Text = t"freedesktop.org/pkg-config"
  val commands: Text = t"opengroup.org/posix"

  private val jvm: Text = t"jvm"
  private val nir: Text = t"nir"

  // Whether what is built for a universe can run on a host at all: a host which cannot is
  // not one of that build's, wherever it is written.
  def serves(host: Model.Host, realm: Text): Boolean =
    val universe: Text = Universes.base(realm)

    if host.name == java || host.name == android then universe == jvm
    else if host.name == libraries then universe == jvm || universe == nir
    else true

  def platform(hosts: List[Model.Host]): Optional[Model.Host] = hosts.seek(_.name == android)

  // The libraries the hosts name, each with the release of it which is meant.
  def linked(hosts: List[Model.Host]): List[Model.Interface] =
    hosts.filter(_.name == libraries).bind(_.interface)
