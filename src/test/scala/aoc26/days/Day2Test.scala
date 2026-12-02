package aoc26.days

import org.scalatest.flatspec.AnyFlatSpec

import aoc26.ExampleValidator

class Day2Test extends AnyFlatSpec {

  "Part 1" should "work with all the examples" in {
    assert(day2Part1Solution.solve(Vector("obbyb")) == 16)
    assert(day2Part1Solution.solve(Vector("roygbv")) == 11)
    assert(day2Part1Solution.solve(Vector("vbgyor")) == 30)
    assert(day2Part1Solution.solve(Vector("vvvvvv")) == 35)
  }

  "Part 2" should "work with all the examples" in {
    assert(day2Part2Solution.solve(Vector("rybryb")) == 32) // "rrbbyy"
    assert(day2Part2Solution.solve(Vector("vrvbvg")) == 33) // "rvvbg"
    assert(day2Part2Solution.solve(Vector("groovyyoyo")) == 55)
    assert(day2Part2Solution.solve(Vector("roygbvroygbvroygbv")) == 103)
  }

  "Pattern iterator" should "work correctly" in {
    assert(getPattern("a", 100) == "a" * 100)
    assert(getPattern("ab", 4) == "abab")
    assert(getPattern("aabb", 8) == "aabbaabb")

    assertThrows[AssertionError] {
      PatternIterator("")
    }
  }

  private def getPattern(pattern: String, size: Int): String = {
    val iterator = PatternIterator(pattern)
    val items = scala.collection.mutable.ArrayBuilder.make[Char]

    for (_ <- 0.until(size)) {
      items.addOne(iterator.getCurrent())
      iterator.next()
    }

    items.result().mkString("")
  }

}
