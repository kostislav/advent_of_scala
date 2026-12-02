package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day02Test:
  @Test
  def part1Works(): Unit =
    assert(Day02.part1(InputData.fromString("obbvb")) == 16)
    assert(Day02.part1(InputData.fromString("roygbv")) == 11)
    assert(Day02.part1(InputData.fromString("vbgyor")) == 30)
    assert(Day02.part1(InputData.fromString("vvvvvv")) == 35)

  @Test
  def part2Works(): Unit =
    assert(Day02.part2(InputData.fromString("rybryb")) == 32)
    assert(Day02.part2(InputData.fromString("vrvbvg")) == 33)
    assert(Day02.part2(InputData.fromString("groovyyoyo")) == 55)
    assert(Day02.part2(InputData.fromString("roygbvroygbvroygbv")) == 103)
