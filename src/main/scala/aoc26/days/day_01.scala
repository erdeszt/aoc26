package aoc26.days

import aoc26.*

given day1Part1Solution: Solver[1, 1] = new Solver[1, 1]:

  override def solve(input: Vector[String]): Int = {
    input.map(_.toInt).groupBy(identity).values.toList.sortBy(_.size).reverse.take(3).map(_.head).product
  }

given day1Part2Solution: Solver[1, 2] = new Solver[1, 2]:

  override def solve(input: Vector[String]): Int =
    input.map(_.toInt).groupBy(identity).values.toList.sortBy(_.size).take(3).map(_.head).product
