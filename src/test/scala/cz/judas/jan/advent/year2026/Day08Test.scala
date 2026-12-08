package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day08Test:
  private val input = InputData.fromString(
    """
      Seed: abcde
      Password start: 60
      Password length: 8
    """
  )

  @Test
  def part1Works(): Unit =
    assert(Day08.part1(input) == "dceacbed")

  @Test
  def part2Works(): Unit =
    assert(Day08.part2(input) == "edebcaac")
