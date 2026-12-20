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

import java.nio.file as jnf
import java.util.zip as juz

// A jar made of several directories and jars, which is the one file some tools want of what
// is otherwise a classpath: a compiler plugin is one, since a plugin is found, and may find
// itself, by the one file it is given as.
//
// An entry which several of them have is the first's, but for the indexes which each part of
// a program adds its own lines to (`META-INF/services`, and Beneficence's `META-INF/givens`),
// which are joined.
object Jars:
  private def joined(name: String): Boolean =
    name.startsWith("META-INF/services/") || name.startsWith("META-INF/givens/")

  def assemble(entries: List[Text], file: Text): Optional[Text] =
    try
      val target: jnf.Path = jnf.Path.of(file.s).nn
      jnf.Files.createDirectories(target.getParent)
      val partial: jnf.Path = target.resolveSibling(target.getFileName.toString + ".part").nn
      val names: java.util.LinkedHashMap[String, java.io.ByteArrayOutputStream] =
        java.util.LinkedHashMap()

      def add(name: String, stream: java.io.InputStream): Unit =
        if !names.containsKey(name) then
          val bytes = java.io.ByteArrayOutputStream()
          stream.transferTo(bytes)
          names.put(name, bytes)
        else if joined(name) then stream.transferTo(names.get(name).nn)

      entries.each: entry =>
        val path: jnf.Path = jnf.Path.of(entry.s).nn

        if jnf.Files.isDirectory(path) then
          val walk = jnf.Files.walk(path).nn

          try
            walk.forEach: found =>
              if jnf.Files.isRegularFile(found) then
                val stream = jnf.Files.newInputStream(found).nn
                try add(path.relativize(found).toString, stream) finally stream.close()
          finally walk.close()
        else if jnf.Files.isRegularFile(path) then
          val zip = juz.ZipFile(path.toFile)

          try
            val all = zip.entries.nn

            while all.hasMoreElements do
              val found = all.nextElement.nn

              if !found.isDirectory && found.getName != "META-INF/MANIFEST.MF" then
                val stream = zip.getInputStream(found).nn
                try add(found.getName.nn, stream) finally stream.close()
          finally zip.close()

      val out = juz.ZipOutputStream(jnf.Files.newOutputStream(partial))

      try
        names.forEach: (name, bytes) =>
          val entry = juz.ZipEntry(name)
          entry.setTime(0L)
          out.putNextEntry(entry)
          bytes.nn.writeTo(out)
          out.closeEntry()
      finally out.close()

      jnf.Files.move(partial, target, jnf.StandardCopyOption.REPLACE_EXISTING)
      file

    catch case _: Exception => Unset
