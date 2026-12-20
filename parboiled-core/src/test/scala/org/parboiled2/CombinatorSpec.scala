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

import utest.*

object CombinatorSpec extends TestParserSpec {

  val tests = Tests {

    test("The Parser should correctly recognize/reject input for the") {

      test("`~` combinator")(new TestParser0 {
        def targetRule = rule('a' ~ 'b')
        "" must beMismatched
        "ab" must beMatched
        "ac" must beMismatched
        "a" must beMismatched
        "b" must beMismatched
      })

      test("`|` combinator")(new TestParser0 {
        def targetRule = rule(ch('a') | 'b')
        "" must beMismatched
        "a" must beMatched
        "b" must beMatched
        "c" must beMismatched
      })

      test("`zeroOrMore(Rule0)` modifier")(new TestParser0 {
        def targetRule = rule(zeroOrMore("a") ~ EOI)
        "" must beMatched
        "a" must beMatched
        "aa" must beMatched
        "b" must beMismatched
      })

      test("`Rule0.*` modifier")(new TestParser0 {
        def targetRule = rule(str("a").* ~ EOI)
        "" must beMatched
        "a" must beMatched
        "aa" must beMatched
        "b" must beMismatched
      })

      test("`zeroOrMore(Rule0).separatedBy('|')` modifier")(new TestParser0 {
        def targetRule = rule(zeroOrMore("a").separatedBy('|') ~ EOI)
        "" must beMatched
        "a" must beMatched
        "a|a" must beMatched
        "a|a|" must beMismatched
        "aa" must beMismatched
        "b" must beMismatched
      })

      test("`Rule0.*('|')` modifier")(new TestParser0 {
        def targetRule = rule(str("a").*('|') ~ EOI)
        "" must beMatched
        "a" must beMatched
        "a|a" must beMatched
        "a|a|" must beMismatched
        "aa" must beMismatched
        "b" must beMismatched
      })

      test("`zeroOrMore(Rule1[T])` modifier")(new TestParser1[Seq[String]] {
        def targetRule = rule(zeroOrMore(capture("a")) ~ EOI)
        "a" must beMatchedWith(Seq("a"))
        "aa" must beMatchedWith(Seq("a", "a"))
        "b" must beMismatched
        "" must beMatchedWith(Seq.empty)
      })

      test("`zeroOrMore(Rule[I, O <: I])` modifier")(new TestParser1[String] {
        def targetRule = rule(capture("a") ~ zeroOrMore(ch('x') ~> ((_: String) + 'x')) ~ EOI)
        "a" must beMatchedWith("a")
        "ax" must beMatchedWith("ax")
        "axx" must beMatchedWith("axx")
      })

      test("`oneOrMore(Rule0)` modifier")(new TestParser0 {
        def targetRule = rule(oneOrMore("a") ~ EOI)
        "a" must beMatched
        "aa" must beMatched
        "b" must beMismatched
        "" must beMismatched
      })

      test("`oneOrMore(Rule0).separatedBy('|')` modifier")(new TestParser0 {
        def targetRule = rule(oneOrMore("a").separatedBy('|') ~ EOI)
        "" must beMismatched
        "a" must beMatched
        "a|a" must beMatched
        "a|a|" must beMismatched
        "aa" must beMismatched
        "b" must beMismatched
      })

      test("`oneOrMore(Rule1[T])` modifier")(new TestParser1[Seq[String]] {
        def targetRule = rule(oneOrMore(capture("a")) ~ EOI)
        "a" must beMatchedWith(Seq("a"))
        "aa" must beMatchedWith(Seq("a", "a"))
        "b" must beMismatched
        "" must beMismatched
      })

      test("`Rule1[T].+` modifier")(new TestParser1[Seq[String]] {
        def targetRule = rule(capture("a").+ ~ EOI)
        "a" must beMatchedWith(Seq("a"))
        "aa" must beMatchedWith(Seq("a", "a"))
        "b" must beMismatched
        "" must beMismatched
      })

      test("`oneOrMore(Rule[I, O <: I])` modifier")(new TestParser1[String] {
        def targetRule = rule(capture("a") ~ oneOrMore(ch('x') ~> ((_: String) + 'x')) ~ EOI)
        "a" must beMismatched
        "ax" must beMatchedWith("ax")
        "axx" must beMatchedWith("axx")
      })

      test("`optional(Rule0)` modifier")(new TestParser0 {
        def targetRule = rule(optional("a") ~ EOI)
        "a" must beMatched
        "b" must beMismatched
        "" must beMatched
      })

      test("`optional(Rule1[T])` modifier")(new TestParser1[Option[String]] {
        def targetRule = rule(optional(capture("a")) ~ EOI)
        "a" must beMatchedWith(Some("a"))
        "" must beMatchedWith(None)
        "b" must beMismatched
        "ab" must beMismatched
      })

      test("`optional(Rule[I, O <: I])` modifier")(new TestParser1[String] {
        def targetRule = rule(capture("a") ~ optional(ch('x') ~> ((_: String) + 'x')) ~ EOI)
        "a" must beMatchedWith("a")
        "ax" must beMatchedWith("ax")
        "axx" must beMismatched
      })

      test("`Rule[I, O <: I].?` modifier")(new TestParser1[String] {
        def targetRule = rule(capture("a") ~ (ch('x') ~> ((_: String) + 'x')).? ~ EOI)
        "a" must beMatchedWith("a")
        "ax" must beMatchedWith("ax")
        "axx" must beMismatched
      })

      test("`!(Rule0)` modifier")(new TestParser0 {
        def targetRule = rule(!"a")
        "a" must beMismatched
        "b" must beMatched
        "" must beMatched
      })

      test("`&` modifier")(new TestParser0 {
        def targetRule = rule(&("a"))
        "a" must beMatched
        cursor ==> 0
        "b" must beMismatched
        "" must beMismatched
      })

      test("`1.times(Rule0)` modifier")(new TestParser0 {
        def targetRule = rule(1.times("a"))
        "a" must beMatched
        "" must beMismatched
      })

      test("`2.times(Rule0)` modifier (example 1)")(new TestParser0 {
        def targetRule = rule(2.times("x"))
        "" must beMismatched
        "x" must beMismatched
        "xx" must beMatched
        "xxx" must beMatched
      })

      test("`n.times(Rule0)` modifier (example 2)")(new TestParser0 {
        val n          = 2
        def targetRule = rule(n.times("x") ~ EOI)
        "x" must beMismatched
        "xx" must beMatched
        "xxx" must beMismatched
      })

      test("`2.times(Rule0).separatedBy('|')` modifier")(new TestParser0 {
        def targetRule = rule(2.times("x").separatedBy('|') ~ EOI)
        "xx" must beMismatched
        "x|x" must beMatched
        "x|x|" must beMismatched
      })

      test("`(2 to 4).times(Rule0)` modifier (example 1)")(new TestParser0 {
        def targetRule = rule((2 to 4).times("x"))
        "" must beMismatched
        "x" must beMismatched
        "xx" must beMatched
        "xxx" must beMatched
        "xxxx" must beMatched
        "xxxxx" must beMatched
      })

      test("`(2 to 4).times(Rule0)` modifier (example 2)")(new TestParser0 {
        def targetRule = rule((2 to 4).times("x") ~ EOI)
        "xx" must beMatched
        "xxx" must beMatched
        "xxxx" must beMatched
        "xxxxx" must beMismatched
      })

      test("`(2 to max).times(Rule0)` modifier where `max` is 4")(new TestParser0 {
        val max        = 4
        def targetRule = rule((2 to max).times("x") ~ EOI)
        "xx" must beMatched
        "xxx" must beMatched
        "xxxx" must beMatched
        "xxxxx" must beMismatched
      })

      test("`(2 to 4).times(Rule0).separatedBy('|')` modifier")(new TestParser0 {
        def targetRule = rule((2 to 4).times("x").separatedBy('|') ~ EOI)
        "xx" must beMismatched
        "x|" must beMismatched
        "x|x" must beMatched
        "x|x|" must beMismatched
        "x|x|x" must beMatched
        "x|x|x|" must beMismatched
        "x|x|x|x" must beMatched
        "x|x|x|x|" must beMismatched
        "x|x|x|x|x" must beMismatched
      })

      test("`(1 to 3).times(Rule1[T])` modifier")(new TestParser1[Seq[String]] {
        def targetRule = rule((1 to 3).times(capture("x")) ~ EOI)
        "" must beMismatched
        "x" must beMatchedWith(Seq("x"))
        "xx" must beMatchedWith(Seq("x", "x"))
        "xxx" must beMatchedWith(Seq("x", "x", "x"))
        "xxxx" must beMismatched
      })

      test("`2.times(Rule[I, O <: I])` modifier")(new TestParser1[String] {
        def targetRule = rule(capture("a") ~ 2.times(ch('x') ~> ((_: String) + 'x')) ~ EOI)
        "a" must beMismatched
        "ax" must beMismatched
        "axx" must beMatchedWith("axx")
        "axxx" must beMismatched
      })
    }
  }
}
