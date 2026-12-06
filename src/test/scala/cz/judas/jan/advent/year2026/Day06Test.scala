package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, Position}
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day06Test:
  private val input = InputData.fromString(
    """
      7-8
      6-9,8
      1-4,6
      5-7,6,2
      9-2,4
      3-1
      8-3
    """
  )

  @Test
  def part1Works(): Unit =
    assert(Day06.part1(input) == 6)

  @Test
  def part2Works(): Unit =
    val locations = Map(1 -> Position(11, 20), 2 -> Position(10, 22), 3 -> Position(12, 20))
    assert(Day06.part2(input, 7, locations) == Position(12, 22))
