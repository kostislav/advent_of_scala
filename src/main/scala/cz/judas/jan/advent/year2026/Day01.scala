package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, histogram}

object Day01:
  def part1(input: InputData): Int =
    input.linesAs[Int]
      .histogram
      .entriesDescending(Ordering.Int)
      .take(3)
      .map(_._1)
      .product

  def part2(input: InputData): Int =
    input.linesAs[Int]
      .histogram
      .entriesDescending(Ordering.Int)
      .reverse
      .take(3)
      .map(_._1)
      .product
