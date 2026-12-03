package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData
import org.junit.jupiter.api.{Nested, Test}
import org.scalatest.Assertions.assert

class Day03Test:
  @Nested
  class Part1Test:
    @Test
    def example1(): Unit =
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
    def example2(): Unit =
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
    def example3(): Unit =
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
    def example4(): Unit =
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
    def example5(): Unit =
      val input = InputData.fromString(
        """
          #..#
          .##.
          .##.
          #..#
        """
      )
      assert(Day03.part1(input) == 2)

  @Nested
  class Part2Test:
    @Test
    def example1(): Unit =
      val input = InputData.fromString(
        """
          #...#
          .....
          .....
          .....
          #...#
        """
      )
      assert(Day03.part2(input) == 1)

    @Test
    def example2(): Unit =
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

    @Test
    def example3(): Unit =
      val input = InputData.fromString(
        """
          ..#..
          .....
          #...#
          .....
          ..#..
        """
      )
      assert(Day03.part2(input) == 1)

    @Test
    def example4(): Unit =
      val input = InputData.fromString(
        """
          ....#..
          .......
          #......
          .......
          ......#
          .......
          ..#....
        """
      )
      assert(Day03.part2(input) == 1)

    @Test
    def example5(): Unit =
      val input = InputData.fromString(
        """
          #..#..#
          .......
          .......
          #..#..#
          .......
          .......
          #..#..#
        """
      )
      assert(Day03.part2(input) == 6)

    @Test
    def example6(): Unit =
      val input = InputData.fromString(
        """
          ..#....
          ....#..
          .#....#
          ...#...
          #....#.
          ..#....
          ....#..
        """
      )
      assert(Day03.part2(input) == 6)

    @Test
    def example7(): Unit =
      val input = InputData.fromString(
        """
          #.###
          .##.#
          ##.##
          .#.#.
          .##.#
        """
      )
      assert(Day03.part2(input) == 5)

    @Test
    def example8(): Unit =
      val input = InputData.fromString(
        """
          #######
          #######
          #######
          #######
          #######
          #######
          #######
        """
      )
      assert(Day03.part2(input) == 196)
