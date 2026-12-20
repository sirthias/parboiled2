/*
 * Copyright 2009-2019 Mathias Doenitz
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

package org.parboiled2

import scala.util.Random
import org.parboiled2.util.Base64
import org.parboiled2.support.hlist.*
import utest.*

object Base64ParsingSpec extends TestSuite {

  class TestParser(val input: ParserInput) extends Parser with Base64Parsing

  private def randomChars(n: Int): String = {
    val random = new Random()
    Iterator.continually(random.nextPrintableChar()).take(n).mkString
  }

  val tests = Tests {

    test("Base64Parsing") {
      test("enable parsing of RFC2045 Strings")(
        test1("rfc2045String", Base64.rfc2045())
      )
      test("enable parsing of RFC2045 Blocks")(
        test1("rfc2045Block", Base64.rfc2045())
      )
      test("enable parsing of custom-Base64 Strings")(
        test1("base64CustomString", Base64.custom())
      )
      test("enable parsing of custom-Base64 Blocks")(
        test1("base64CustomBlock", Base64.custom())
      )
      test("reject RFC2045 Strings with trailing garbage")(
        testTrailingGarbage("rfc2045String", Base64.rfc2045())
      )
      test("reject RFC2045 Blocks with trailing garbage")(
        testTrailingGarbage("rfc2045Block", Base64.rfc2045())
      )
      test("reject custom-Base64 Strings with trailing garbage")(
        testTrailingGarbage("base64CustomString", Base64.custom())
      )
      test("reject custom-Base64 Blocks with trailing garbage")(
        testTrailingGarbage("base64CustomBlock", Base64.custom())
      )
    }

  }

  val (dispatch, rules) = DynamicRuleDispatch[TestParser, Array[Byte] :: HNil](
    "rfc2045String",
    "rfc2045Block",
    "base64CustomString",
    "base64CustomBlock"
  )

  def testParser(encoded: String) =
    new TestParser(encoded) with DynamicRuleHandler[TestParser, Array[Byte] :: HNil] {
      type Result = String
      def parser: TestParser                           = this
      def ruleNotFound(ruleName: String): Result       = "n/a"
      def success(result: Array[Byte] :: HNil): Result = new String(result.head, UTF8)
      def parseError(error: ParseError): Result        = throw error
      def failure(error: Throwable): Result            = throw error
    }

  def test1(ruleName: String, base64: Base64): Unit =
    (1 to 100).foreach { x =>
      val string  = randomChars(x)
      val encoded = base64.encodeToString(string.getBytes(UTF8), lineSep = false)
      val parser  = testParser(encoded)
      dispatch(parser, ruleName) ==> string
    }

  def testTrailingGarbage(ruleName: String, base64: Base64): Unit =
    (1 to 100).foreach { x =>
      val string  = randomChars(x)
      val encoded = base64.encodeToString(string.getBytes(UTF8), lineSep = false) + "!"
      val parser  = testParser(encoded)
      assertThrows[ParseError](dispatch(parser, ruleName))
    }
}
