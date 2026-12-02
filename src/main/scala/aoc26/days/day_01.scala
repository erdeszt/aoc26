package aoc26.days

import aoc26.*
import cats.data.NonEmptyList

given day1Part1Solution: Solver[1, 1] = new Solver[1, 1]:

  override def solve(input: Vector[String]): Int = 
    createSortedOccurrenceList(input).reverse.take(3).map(_.head).product

given day1Part2Solution: Solver[1, 2] = new Solver[1, 2]:

  override def solve(input: Vector[String]): Int =
    createSortedOccurrenceList(input).take(3).map(_.head).product

private def createSortedOccurrenceList(input: Vector[String]): List[NonEmptyList[Int]] =
  groupByNEL(input.map(_.toInt))(identity).values.toList.sortBy(_.size)