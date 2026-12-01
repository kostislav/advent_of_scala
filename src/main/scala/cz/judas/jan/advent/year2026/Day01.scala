package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{Histogram, InputData, histogram}

object Day01:
  def part1(input: InputData): Int =
    findItems(input, _.entriesDescending)

  def part2(input: InputData): Int =
    findItems(input, _.entriesAscending)

  private def findItems(input: InputData, sorter: Histogram[Int] => Ordering[Int] => Seq[(Int, Int)]): Int =
    val histogram = input.linesAs[Int]
      .histogram

    sorter(histogram)(Ordering.Int)
      .take(3)
      .map(_._1)
      .product
