package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData

object Day04:
  def part1(input: InputData): Int =
    input.lines
      .map(shortestInstructions)
      .sum

  def part2(input: InputData): Int =
    shortestInstructions(input.lines.mkString(""))

  private def shortestInstructions(barcode: String): Int =
    (1 to barcode.length)
      .iterator
      .find: length =>
        val chunks = barcode.grouped(length).toSeq
        (0 to length).forall: i =>
          val differentChars = chunks
            .flatMap(chunk => chunk.lift(i).filter(_ != '?'))
            .toSet
          differentChars.size <= 1
      .get
