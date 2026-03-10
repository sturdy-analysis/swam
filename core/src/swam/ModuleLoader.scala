/*
 * Copyright 2018 Lucas Satabin
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package swam

import cats.effect._
import fs2._
import scodec.bits._
import swam.binary._
import swam.syntax.Section._
import swam.syntax._

import java.nio.file.Path

/** Base class for anything that requires reading a module from stream or file.
  */
class ModuleLoader[F[_]](implicit F: Sync[F]) {

  def sectionOrderKey(section: Section): Int = section match {
    case _: Types    => 0
    case _: Imports  => 1
    case _: Functions => 2
    case _: Tables   => 3
    case _: Memories  => 4
    case _: Tags => 5
    case _: Globals  => 6
    case _: Exports  => 7
    case _: Start   => 8
    case _: Elements => 9
    case _: Datas     => 10
    case _: DataCount => 11
    case _: Code    => 12
    case _                 => Int.MaxValue
  }

  def specOrderKey(section: Section): Int = section match {
    case _: Types    => 0
    case _: Imports  => 1
    case _: Functions => 2
    case _: Tables   => 3
    case _: Memories  => 4
    case _: Globals  => 5
    case _: Exports  => 6
    case _: Start   => 7
    case _: Elements => 8
    case _: DataCount => 9
    case _: Code    => 10
    case _: Datas     => 11
    case _: Tags   => 13
    case _                 => Int.MaxValue
  }

  /** Reads a binary module from the given path. */
  def sections(path: Path, blocker: Blocker, chunkSize: Int = 1024)(implicit cs: ContextShift[F]): Stream[F, Section] =
    sections(io.file.readAll(path, blocker, chunkSize = chunkSize))

  def sections(bytes: Array[Byte]): Stream[F, Section] =
    sections(Stream.fromIterator(bytes.iterator))
  
  /** Reads a binary module from the given bytes. */
  def sections(bytes: Stream[F, Byte]): Stream[F, Section] = {
    def go(s: Stream[F, Byte]): Pull[F, Section, Unit] =
      ModuleStream.decoder(s.chunks.map(_.toBitVector)).flatMap {
        case Some(_) => Pull.raiseError(new BinaryException("unexpected end of input"))
        case None    => Pull.done
      }

    val parsed = bytes.pull
      .unconsN(8, allowFewer = false)
      .flatMap {
        case Some((headerBytes, tl)) =>
          val bv = ByteVector(headerBytes.toArray)
          if (bv == ModuleStream.header)
            Pull.pure(tl)
          else
            Pull.raiseError(new BinaryException(s"unexpected header ${bv.toHex(Bases.Alphabets.HexUppercase)}"))
        case None => Pull.raiseError(new BinaryException("unexpected end of input"))
      }
      .flatMap(go)
      .stream

    Stream.eval(parsed.compile.toList).flatMap { list =>
      val filtered = list.filter(sec => sec match {
        case Custom(_, _) => false
        case _ => true
      })
      val duplicates = filtered.groupBy(identity).collect { case (s, l) if l.size > 1 => s }
      if (duplicates.nonEmpty)
        Stream.raiseError(new BinaryException(s"duplicate sections found: ${duplicates.map(_.getClass.getSimpleName).mkString(", ")}"))
      else {
        val ids = filtered.map(specOrderKey)
        if (ids.nonEmpty && ids.zip(ids.tail).exists { case (a, b) => b < a })
          Stream.raiseError(new BinaryException("sections are not in the correct order"))
        else {
          val l = list.sortBy(sectionOrderKey)
          Stream.emits(l)
        }
      }
    }

  }

}
