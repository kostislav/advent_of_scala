package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day05Test:
  private val input = InputData.fromString("[9] [*9] [/2] [1->9] [oct] [bksp]")

  @Test
  def part1Works(): Unit =
    assert(Day05.part1(input) == 4268L)

  @Test
  def part2Works(): Unit =
    assert(Day05.part2(input) == 35332647L)
