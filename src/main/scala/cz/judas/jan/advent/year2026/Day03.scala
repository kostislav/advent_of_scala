package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, Position, cartesianProduct}

object Day03:
  def part1(input: InputData): Int =
    val map = input.asArray2d
    var result = 0
    map.rowIndices.foreach: row1 =>
      map.columnIndices.foreach: col1 =>
        if map.get(Position(row1, col1)) == Some('#') then
          (1 until map.numRows.max(map.numColumns)).foreach: offset =>
            if map.get(Position(row1, col1 + offset)) == Some('#') && map.get(Position(row1 + offset, col1)) == Some('#') && map.get(Position(row1 + offset, col1 + offset)) == Some('#') then
              result += 1

    result

  def part2(input: InputData): Int =
    val map = input.asArray2d
    var result = 0
    val trees = map.indices.filter(pos => map.get(pos) == Some('#')).toSeq
    trees.cartesianProduct(trees).foreach:
      case (pos1, pos2) =>
        if pos1 != pos2 then
          val rowOffset = pos2.row - pos1.row
          val colOffset = pos2.column - pos1.column
          if map.get(Position(pos1.row - colOffset, pos1.column + rowOffset)) == Some('#') && map.get(Position(pos2.row - colOffset, pos2.column + rowOffset)) == Some('#') then
            result += 1

    result / 4


