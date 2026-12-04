package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData

import scala.collection.mutable

object Day04:
  def part1(input: InputData): Int =
    input.lines
      .map: barcode =>
        bleh(barcode)
      .sum

  def part2(input: InputData): Int =
    0

  private def matches(barcode: String, instructions: String): Boolean =
    barcode.zip(instructions.repeat(barcode.length))
      .forall((b, i) => b == '?' || b == i)

  private def startsWith(barcode: String, instructions: String): Boolean =
    barcode.zip(instructions)
      .forall((b, i) => b == '?' || b == i)

  private def bleh(barcode: String): Int =
    val queue = mutable.ArrayDeque("r", "o", "y", "g", "b", "v")
    var result: Option[Int] = None
    while result.isEmpty do
      val partialInstructions = queue.removeHead()
      if startsWith(barcode, partialInstructions) then
        if matches(barcode, partialInstructions) then
          result = Some(partialInstructions.length)
        else
          queue.addAll(
            Seq("r", "o", "y", "g", "b", "v")
              .map(next => s"${partialInstructions}${next}")
              .filter(instructions => startsWith(barcode, instructions))
          )
    result.get
