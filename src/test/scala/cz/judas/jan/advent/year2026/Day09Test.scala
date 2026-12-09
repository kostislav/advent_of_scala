package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day09Test:
  private val input = InputData.fromString(
    """
      ..........
      .|.F..|...
      ..|....-..
      ...L.F-..J
      L...#...-.
      .....-...|
      ..7#L..|..
      |.........
      ..||..-.-.
      ..........
    """
  )

  @Test
  def part1Works(): Unit =
    assert(Day09.part1(input) == 1853455L)

  @Test
  def part2Works(): Unit =
    assert(Day09.part2(input) == 2663193L)
