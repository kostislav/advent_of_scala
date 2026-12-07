package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{AutoMap, InputData, Position, RelativePosition, floodFill, histogram, pattern}
import org.apache.commons.math3.linear.{Array2DRowRealMatrix, ArrayRealVector, CholeskyDecomposition, LUDecomposition, SingularValueDecomposition}

import scala.collection.mutable

object Day07:
  def part1(input: InputData): String =
    val locations = parseLocations(input)
    val result = bleh("SHOVEL", locations.toMap, mutable.Map())
    s"${result.row},${result.column}"

  def part2(input: InputData): String =
    val locations = parseLocations(input)

    val points = locations
      .flatMap: (location, specification) =>
        specification match
          case LocationSpecification.At(pos) =>
            Set(location)
          case LocationSpecification.Offset(xOffset, yOffset, source) =>
            Set(location, source)
          case LocationSpecification.Between(first, second) =>
            Set(location, first, second)
      .toSet

    val indexes = points.zipWithIndex.toMap
    //    println(points.size) // TODO

    val lhs = Array.ofDim[Double](locations.size * 2, indexes.size * 2)
    val rhs = Array.ofDim[Double](indexes.size * 2)

    locations
      .zipWithIndex
      .foreach:
        case ((location, specification), i) =>
          val xIndex = indexes(location) * 2
          val yIndex = xIndex + 1
          val lhsXRow = lhs(i * 2)
          val lhsYRow = lhs(i * 2 + 1)
          specification match
            case LocationSpecification.At(pos) =>
              lhsXRow(xIndex) = 1
              lhsYRow(yIndex) = 1
              rhs(i * 2) = pos.row
              rhs(i * 2 + 1) = pos.column
            case LocationSpecification.Offset(xOffset, yOffset, source) =>
              val sourceXIndex = indexes(source) * 2
              val sourceYIndex = sourceXIndex + 1
              lhsXRow(xIndex) = 1
              lhsYRow(yIndex) = 1
              lhsXRow(sourceXIndex) = -1
              lhsYRow(sourceYIndex) = -1
              rhs(i * 2) = xOffset
              rhs(i * 2 + 1) = yOffset
            case LocationSpecification.Between(first, second) =>
              val firstXIndex = indexes(first) * 2
              val firstYIndex = firstXIndex + 1
              val secondXIndex = indexes(second) * 2
              val secondYIndex = secondXIndex + 1

              lhsXRow(xIndex) = -2
              lhsYRow(yIndex) = -2
              lhsXRow(firstXIndex) = 1
              lhsYRow(firstYIndex) = 1
              lhsXRow(secondXIndex) = 1
              lhsYRow(secondYIndex) = 1

    val numRows = lhs.length
    val numColumns = lhs(0).length
    val realColumnIndexes = (0 until numColumns).to(mutable.Seq)
    (0 until numRows).foreach: i =>
      val (nextColumn, j) = (i until numColumns)
        .flatMap: candidateColumn =>
          (i until numRows)
            .find: row =>
              lhs(row)(candidateColumn) != 0.0
            .map((candidateColumn, _))
        .head

      if nextColumn != i then
        (0 until numRows).foreach: rowIndex =>
          val row = lhs(rowIndex)
          val tmp = row(i)
          row(i) = row(nextColumn)
          row(nextColumn) = tmp
        val tmp = realColumnIndexes(i)
        realColumnIndexes(i) = realColumnIndexes(nextColumn)
        realColumnIndexes(nextColumn) = tmp

      val tmp = lhs(i)
      lhs(i) = lhs(j)
      lhs(j) = tmp

      val tmp2 = rhs(i)
      rhs(i) = rhs(j)
      rhs(j) = tmp2

      val major = lhs(i)(i)
      if major != 1.0 then
        (i until numColumns).foreach: k =>
          lhs(i)(k) /= major
        rhs(i) /= major

      ((i + 1) until numRows).foreach: row =>
        if lhs(row)(i) != 0.0 then
          val coefficient = lhs(row)(i)
          (i until numColumns).foreach: k =>
            lhs(row)(k) -= coefficient * lhs(i)(k)
          rhs(row) -= coefficient * rhs(i)

//      lhs.zipWithIndex.foreach: (row, i) =>
//        println(s"${row.mkString("(", ", ", ")")} = ${rhs(i)}") // TODO
//      println() // TODO
//
//    println("-------") // TODO
//    println() // TODO

    (0 until (numRows - 1)).reverse.foreach: i =>
      ((i + 1) until numRows).foreach: j =>
        val coefficient = lhs(i)(j)
        if coefficient != 0.0 then
          (0 until numColumns).foreach: k =>
            lhs(i)(k) -= coefficient * lhs(j)(k)
          rhs(i) -= coefficient * rhs(j)

//      lhs.zipWithIndex.foreach: (row, i) =>
//        println(s"${row.mkString("(", ", ", ")")} = ${rhs(i)}") // TODO
//      println() // TODO

    println(rhs(realColumnIndexes(indexes("X") * 2))) // TODO
    println(rhs(realColumnIndexes(indexes("X") * 2 + 1))) // TODO
//    println(lhs.last.mkString("Array(", ", ", ")")) // TODO
    ""

  private def parseLocations(input: InputData): Seq[(String, LocationSpecification)] =
    input
      .lines
      .map: line =>
        val parts = line.split(" ")
        val specification = if line.contains(" at ") then
          val parts2 = parts.last.split(",")
          LocationSpecification.At(Position(parts2(0).toInt, parts2(1).toInt))
        else if line.contains(" from ") then
          val parts2 = parts(2).split(",")
          LocationSpecification.Offset(parts2(0).toInt, parts2(1).toInt, parts.last)
        else
          LocationSpecification.Between(parts(3), parts(5))
        parts(0) -> specification
      .toSeq
      //      .linesAs[LocationDescription].map(description => description.location -> description.where)

  private def bleh(location: String, locations: Map[String, LocationSpecification], resolved: mutable.Map[String, Position]): Position =
    resolved.get(location) match
      case Some(found) =>
        found
      case None =>
        locations(location) match
          case LocationSpecification.At(pos) =>
            resolved.put(location, pos)
            pos
          case LocationSpecification.Offset(xOffset, yOffset, source) =>
            val sourcePos = bleh(source, locations, resolved)
            val pos = sourcePos + RelativePosition(xOffset, yOffset)
            resolved.put(location, pos)
            pos
          case LocationSpecification.Between(first, second) =>
            val firstPos = bleh(first, locations, resolved)
            val secondPos = bleh(second, locations, resolved)
            val offset = (secondPos - firstPos) / 2
            val pos = firstPos + offset
            resolved.put(location, pos)
            pos

@pattern("{} is {}")
case class LocationDescription(location: String, where: LocationSpecification)

enum LocationSpecification:
  @pattern("at {}") case At(coordinate: Position)
  @pattern("{},{} from {}") case Offset(xOffset: Int, yOffset: Int, source: String)
  @pattern("between {} and {}") case Between(first: String, second: String)

enum LocationSpecification2:
  case At(coordinate: Int)
  case Offset(offset: Int, source: String)
  case Between(first: String, second: String)
