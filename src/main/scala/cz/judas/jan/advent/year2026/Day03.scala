package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{Array2d, InputData, Position, RelativePosition}

object Day03:
  def part1(input: InputData): Int =
    val map = input.asArray2d
    map.indices
      .map: pos =>
        if isTree(map, pos) then
          val maxSideLength = (map.numRows - pos.row).min(map.numColumns - pos.column) - 1
          (1 to maxSideLength).count: sideLength =>
            isSquare(map, pos, RelativePosition(0, sideLength))
        else
          0
      .sum

  def part2(input: InputData): Int =
    val map = input.asArray2d
    map.indices
      .map: pos =>
        if isTree(map, pos) then
          (0 to pos.row).map: rowOffset =>
            ((pos.column + 1) until map.numColumns).count: columnOffset =>
              isSquare(map, pos, RelativePosition(-rowOffset, columnOffset - pos.column))
          .sum
        else
          0
      .sum

  private def isTree(map: Array2d, pos: Position): Boolean =
    map.get(pos).contains('#')

  private def isSquare(map: Array2d, corner: Position, side: RelativePosition): Boolean =
    val otherSide = side.rotateRight
    isTree(map, corner + side) && isTree(map, corner + otherSide) && isTree(map, corner + side + otherSide)