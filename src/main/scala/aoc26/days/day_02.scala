package aoc26.days

import aoc26.*

given day2Part1Solution: Solver[2, 1] = new Solver[2, 1]:

  override def solve(input: Vector[String]): Int = {
    val pattern = PatternIterator("roygbv")
    var distance = 0
    val program = input.head

    for (instruction <- program) {
      if (instruction == pattern.getCurrent()) {
        pattern.next()
        distance += 1
      }

      while (instruction != pattern.getCurrent()) {
        pattern.next()
        distance += 1
      }
    }

    distance
  }

given day2Part2Solution: Solver[2, 2] = new Solver[2, 2]:

  override def solve(input: Vector[String]): Int = {
    val inputChars = input.head.toCharArray
    val uniqueChars = inputChars.distinct
    val permutations = uniqueChars.permutations.map(_.mkString("")).toList
    val charCounts = inputChars.groupBy(identity).view.mapValues(_.length).toMap
    var maxDistance = -1

    for (permutation <- permutations) {
      val possibleSolution = permutation.toCharArray
        .map { char =>
          char.toString * charCounts(char)
        }
        .mkString("")
      val solution = day2Part1Solution.solve(Vector(possibleSolution))

      if (solution > maxDistance) {
        maxDistance = solution
      }
    }

    maxDistance
  }

class PatternIterator(pattern: String) {

  assert(pattern.nonEmpty)

  private var index = 0
  private val max = pattern.length

  def getCurrent(): Char = {
    pattern(index)
  }

  def next(): Unit = {
    index = (index + 1) % max
  }
}
