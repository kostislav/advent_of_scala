package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day04Test:
  @Test
  def part1Works(): Unit =
    val input = InputData.fromString(
      """
        rgbrgbrgbr
        ?rv
        o??v???y
        ??bg?v??
        ??b?????
        ???
      """
    )

    assert(Day04.part1(input) == 16)

  @Test
  def part2Works(): Unit =
    val input = InputData.fromString(
      """
        rro??
        ?g
        ?g???
        ??r?????
        ??g?
        ??
        yy?v?o
        ???v
        b?g??
        ?y??v?or
        ????r?o
        ??
        ?????
        ?r??v?r
      """
    )
    
    assert(Day04.part2(input) == 16)
