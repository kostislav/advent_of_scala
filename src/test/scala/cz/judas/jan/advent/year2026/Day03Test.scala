package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.Test
import org.scalatest.Assertions.assert

class Day03Test:
  @Test
  def part1Works1(): Unit =
    val input = InputData.fromString(
      """
        #...#
        .....
        .....
        .....
        #...#
      """
    )
    assert(Day03.part1(input) == 1)

  @Test
  def part1Works2(): Unit =
    val input = InputData.fromString(
      """
        .#..#
        .....
        .....
        .#..#
        .....
      """
    )
    assert(Day03.part1(input) == 1)

  @Test
  def part1Works3(): Unit =
    val input = InputData.fromString(
      """
        .....
        .....
        .##..
        .##..
        .....
      """
    )
    assert(Day03.part1(input) == 1)

  @Test
  def part1Works4(): Unit =
    val input = InputData.fromString(
      """
        #.###
        .##.#
        ##.##
        .#.#.
        .##.#
      """
    )
    assert(Day03.part1(input) == 1)

  @Test
  def part1Works5(): Unit =
    val input = InputData.fromString(
      """
#..#
.##.
.##.
#..#
      """
    )
    assert(Day03.part1(input) == 2)

  @Test
  def part2Works1(): Unit =
    val input = InputData.fromString(
      """
.#...
....#
.....
#....
...#.
      """
    )
    assert(Day03.part2(input) == 1)
