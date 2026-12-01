package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day01Test:
  private val input = InputData.fromString(
    """
    """
  )

  @Test
  def part1Works(): Unit =
    assert(Day01.part1(input) == 0)

  @Test
  def part2Works(): Unit =
    assert(Day01.part2(input) == 0)
