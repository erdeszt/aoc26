package aoc26.days

import aoc26.*

given day3Part1Solution: Solver[3, 1] = new Solver[3, 1] {

  def generatePart1Candidates(row: Int, col: Int, grid: Grid): List[(Int, Int)] = {
    val builder = scala.collection.mutable.ArrayBuilder.make[(Int, Int)]
    for (nextTreePosition <- (col + 1).until(grid.width)) {
      if (grid.isTreeAt(row, nextTreePosition)) {
        builder.addOne((row, nextTreePosition))
      }
    }
    builder.result().toList
  }

  override def solve(input: Vector[String]): Int = {
    genericSolver(input, generatePart1Candidates)
  }

}

def day3Part1NonGeneric(input: Vector[String]): Int = {
  val grid = Grid.fromInput(input)

  var squares = 0

  grid.walk(()) { (row, col, position, _) =>
    if (position == Position.Tree) {
      for (nextTreePosition <- (col + 1).until(grid.width)) {
        val distance = nextTreePosition - col

        if (
          grid.isInBounds(row + distance, col + distance)
            && grid.isTreeAt(row, col + distance)
            && grid.isTreeAt(row + distance, col)
            && grid.isTreeAt(row + distance, col + distance)
        ) {
          squares += 1
        }
      }
    }
  }

  squares
}

def genericSolver(input: Vector[String], candidateGenerator: (Int, Int, Grid) => List[(Int, Int)]): Int = {
  type Coord = (row: Int, col: Int)

  val grid = Grid.fromInput(input)

  var squares = 0

  grid.walk(()) { (row, col, position, _) =>
    if (position == Position.Tree) {
      for ((candidateRow, candidateCol) <- candidateGenerator(row, col, grid)) {
        val horizontalDistance = candidateCol - col
        val verticalDistance = candidateRow - row
        // (row, col) is top left corner, (candidateRow, candidateCol) is top right corner
        val bottomRight: Coord = (candidateRow + horizontalDistance, candidateCol - verticalDistance)
        val bottomLeft: Coord = (bottomRight.row - verticalDistance, bottomRight.col - horizontalDistance)

        if (
          grid.isInBounds(bottomRight.row, bottomRight.col)
            && grid.isInBounds(bottomLeft.row, bottomLeft.col)
            && grid.isTreeAt(bottomRight.row, bottomRight.col)
            && grid.isTreeAt(bottomLeft.row, bottomLeft.col)
        ) {
          squares += 1
        }

      }
    }
  }

  squares
}

given day3Part2Solution: Solver[3, 2] = new Solver[3, 2] {

  def generatePart2Candidates(row: Int, col: Int, grid: Grid): List[(Int, Int)] = {
    val builder = scala.collection.mutable.ArrayBuilder.make[(Int, Int)]
    for (candidateRow <- row.until(grid.height)) {
      for (candidateCol <- (col + 1).until(grid.width)) {
        if (grid.isTreeAt(candidateRow, candidateCol)) {
          builder.addOne((candidateRow, candidateCol))
        }
      }
    }

    builder.result().toList
  }

  override def solve(input: Vector[String]): Int = {
    genericSolver(input, generatePart2Candidates)
  }

}

enum Position {
  case Tree
  case Ground

  def pp(): String = {
    this match {
      case Tree   => "#"
      case Ground => "."
    }
  }
}

object Position {
  def fromCharUnsafe(raw: Char): Position = {
    if (raw == '#') {
      Position.Tree
    } else if (raw == '.') {
      Position.Ground
    } else {
      throw new RuntimeException(s"Position parser error for: '${raw}'")
    }
  }
}

class Grid(private val grid: Map[Int, Map[Int, Position]]) {
  assert(grid.nonEmpty)
  assert(grid.values.forall(_.nonEmpty))

  val width: Int = grid.size
  val height: Int = grid.head._2.size

  def pp(): String = {
    walk(StringBuilder()) { (_, col, position, builder) =>
      builder.append(position.pp())
      if (col == width - 1) {
        builder.append("\n")
      }
      builder
    }.toString()
  }

  def walk[S](state: S)(walker: (Int, Int, Position, S) => S): S = {
    var mutableState = state
    for (row <- 0.until(height)) {
      for (col <- 0.until(width)) {
        val updatedState = walker(row, col, grid(row)(col), mutableState)

        mutableState = updatedState
      }
    }

    mutableState
  }

  def isTreeAt(row: Int, col: Int): Boolean = {
    grid(row)(col) == Position.Tree
  }

  def isInBounds(row: Int, col: Int): Boolean = {
    row >= 0 && row < height && col >= 0 && col < width
  }
}

object Grid {

  def fromInput(input: Vector[String]): Grid = {
    val grid = input.zipWithIndex.map { (line, row) =>
      row -> line.toCharArray.zipWithIndex.map { (rawPosition, col) =>
        col -> Position.fromCharUnsafe(rawPosition)
      }.toMap
    }.toMap

    Grid(grid)
  }
}
