package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day01Test:
  private val input = InputData.fromString(
    """
      57
      57
      55
      57
      76
      78
      57
      45
      43
      78
      43
      76
      43
      78
      57
      45
      57
      76
      43
      43
      76
    """
  )

  @Test
  def part1Works(): Unit =
    assert(Day01.part1(input) == 186276)

  @Test
  def part2Works(): Unit =
    assert(Day01.part2(input) == 193050)
