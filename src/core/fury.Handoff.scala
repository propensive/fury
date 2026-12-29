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

import pyrocosm.{Blobs, Channel}

object Handoff:
  // Derived once: the schema, its fingerprint (the protocol the handshake names) and the codec.
  lazy val codec: Channel.Codec[Handoff] =
    import Channel.derivation.throwing
    val schema: Tels = Tels.tels[Handoff](t"fury-handoff")

    Channel.Codec
      ( t"fury-handoff", schema, message => Channel.encode(message, schema),
        data => Channel.decode[Handoff](data) )

  // The port a Fury daemon takes work on where nothing says another, which is in Pyrocosm's
  // table of every tool's ports (`Ports`), so that no two are the same.
  val port: Int = pyrocosm.Ports.furyWork

  // A file of the inputs which is to be in what is made: where it is among the inputs, and
  // where it is to be among the classes.
  case class Placed(from: Text, to: Text)

  // What a compiler said, as it travels: `importance` is 0 for a note, 1 for a warning and 2
  // for an error; `file` is where the source is from the root of its build, since the two
  // machines keep it in different places; `span` is the span as the one number it is, where
  // there is one; and `markup` and `code` are empty where there is none.
  case class Note
    ( importance: Int,
      file:       Text,
      message:    Text,
      spanned:    Boolean,
      span:       Long,
      markup:     Text,
      code:       Text )

  // The step a message is about, where it is about one.
  def id(message: Handoff): Optional[Text] = message match
    case offer: Handoff.Offer       => offer.id
    case Handoff.Need(id, _)        => id
    case Handoff.Start(id)          => id
    case Handoff.Progress(id, _, _) => id
    case made: Handoff.Made         => made.id
    case Handoff.Failed(id, _, _)   => id
    case Handoff.Unmade(id, _)      => id
    case Handoff.Cancel(id)         => id
    case _                          => Unset

// What two Fury daemons say to each other, over a Pyrocosm `Channel`, when one hands a step to
// the other to compile. Either end of a link may ask, and either may be asked: the link is
// made by whichever machine may call the other, and work goes both ways along it.
//
// A step is handed over as the cache would be asked for it: by its key, which is a digest of
// everything it is made from. A machine which has that key already answers with what it
// has, and compiles nothing. Otherwise it is given what the step is made from, each thing by
// its digest, so that nothing a machine has had before is sent to it again: the classpath
// (a directory of classes as one jar), the compiler's plugins, and one bundle of the sources
// and resources, each at its path from the root of the build. Whatever is bulky travels as the
// raw frame after the `blob` which announces it, and never through this codec.
//
//   asker → worker   offer      a step: its key, the compiler, its options, and its inputs
//   worker → asker   need       the digests the worker lacks, which may be none
//   asker → worker   blob …     one chunk of one of them, followed by its bytes
//   asker → worker   start      everything is there; compile
//   worker → asker   progress   how far the compiler has got, and at least every few seconds
//   worker → asker   blob …     what was made, as one jar
//   worker → asker   made       the step compiled: what it made, by digest, and what was said
//   worker → asker   failed     the step did not compile, and what was said of it
//   worker → asker   unmade     the worker did not try, or could not: the asker compiles it
//   asker → worker   cancel     the asker no longer wants it
//   either           beat       the link is alive
//   either           load       how busy the machine is, and how busy it would be
//
// An asker which hears nothing for a while compiles the step itself, as it does when it is
// told `unmade`, or the link is lost; and it says nothing of where a step was compiled.
enum Handoff:
  case Offer
    ( id:        Text,
      key:       Text,
      step:      Text,
      universe:  Text,
      compiler:  Text,
      options:   List[Text],
      classpath: List[Blobs.Entry],
      plugins:   List[Blobs.Entry],
      inputs:    Blobs.Entry,
      scala:     List[Text],
      java:      List[Text],
      resources: List[Handoff.Placed],
      stack:     Long,
      javaStack: Long )

  case Need(id: Text, digests: List[Text])
  case Blob(digest: Text, offset: Int, last: Boolean)
  case Start(id: Text)

  // `permille` is how much of the compilation is done, in thousandths.
  case Progress(id: Text, permille: Int, stage: Text)

  // `output` is the classes as one jar; `interface`, `content` and `macros` are what the
  // worker's cache recorded of them, so that the asker need not work them out again.
  case Made
    ( id:        Text,
      output:    Blobs.Entry,
      interface: Text,
      content:   Text,
      macros:    Boolean,
      sources:   Int,
      notes:     List[Handoff.Note],
      millis:    Long )

  case Failed(id: Text, notes: List[Handoff.Note], millis: Long)
  case Unmade(id: Text, reason: Text)
  case Cancel(id: Text)
  case Beat

  // How many steps the machine is compiling, and how many it would compile at once.
  case Load(active: Int, room: Int)
