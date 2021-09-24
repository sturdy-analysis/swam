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
package text

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import parser._
import runtime._
import fastparse._
import cats.effect._

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import scala.concurrent.ExecutionContext
import scala.io.Source

import scala.jdk.StreamConverters._

class SpecTests extends AnyFlatSpec with Matchers {
  behavior of "TestScript engine"

  def run(path: Path, code: String) = {
    implicit val cs = IO.contextShift(ExecutionContext.Implicits.global)
    val script = parse(code, TestScriptParser.script(_)).get.value
    Blocker[IO]
      .use { blocker =>
        val engine = new ScriptEngine(blocker)
        for {
          positioner <- WastPositioner[IO](path, blocker)
          res <- engine.run(script, positioner)
        } yield res
      }
      .unsafeRunSync()
  }

  val uri = classOf[ScriptEngine].getResource("/spec-test").toURI;

  Files.list(Paths.get(uri)).toScala(List).filter(p => p.toString.endsWith(".wast")).sorted.foreach { p =>
    it must s"run ${p.getFileName}" in {
      val file = Source.fromURI(p.toUri)
      val sourceCode = file.getLines().mkString("\n")
      file.close()
      run(p, sourceCode)
    }
  }

}
