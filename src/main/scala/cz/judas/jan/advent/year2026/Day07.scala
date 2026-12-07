package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{AutoMap, InputData, Position, RelativePosition, floodFill, histogram, pattern}
import org.apache.commons.math3.linear.{Array2DRowRealMatrix, ArrayRealVector, CholeskyDecomposition, LUDecomposition, SingularValueDecomposition}

import scala.collection.mutable

object Day07:
  def part1(input: InputData): String =
    ""
//    val locations = parseLocations(input)
//    val result = bleh("SHOVEL", locations, mutable.Map())
//    s"${result.row},${result.column}"

  def part2(input: InputData): String =
    var locations = parseLocations(input)
//    var locations = parseLocations(input)
//      .flatMap: (location, specification) =>
//        val locationX = s"${location}_x"
//        val locationY = s"${location}_y"
//        specification match
//          case LocationSpecification.At(pos) =>
//            Seq(
//              locationX -> LocationSpecification2.At(pos.row),
//              locationY -> LocationSpecification2.At(pos.column),
//            )
//          case LocationSpecification.Offset(xOffset, yOffset, source) =>
//            Seq(
//              locationX -> LocationSpecification2.Offset(xOffset, s"${source}_x"),
//              locationY -> LocationSpecification2.Offset(yOffset, s"${source}_y"),
//            )
//          case LocationSpecification.Between(first, second) =>
//            Seq(
//              locationX -> LocationSpecification2.Between(s"${first}_x", s"${second}_x"),
//              locationY -> LocationSpecification2.Between(s"${first}_y", s"${second}_y"),
//            )
//      .to(mutable.Set)

    val relevantPoints = floodFill("X"): point =>
      locations
        .flatMap: (location, specification) =>
          val neighbors = specification match
            case LocationSpecification.At(pos) =>
              Set.empty
            case LocationSpecification.Offset(xOffset, yOffset, source) =>
              Set(source)
            case LocationSpecification.Between(first, second) =>
              Set(first, second)
          if location == point || neighbors.contains(point) then
            Set(location) ++ neighbors
          else
            Set.empty

    val relevantLocations = locations.filter: (location, specification) =>
      if relevantPoints.contains(location) then
        true
      else
        specification match
          case LocationSpecification.At(pos) =>
            false
          case LocationSpecification.Offset(xOffset, yOffset, source) =>
            relevantPoints.contains(source)
          case LocationSpecification.Between(first, second) =>
            relevantPoints.contains(first) || relevantPoints.contains(second)

//    val points = locations
//      .flatMap: (location, specification) =>
//        specification match
//          case LocationSpecification.At(pos) =>
//            Set(location)
//          case LocationSpecification.Offset(xOffset, yOffset, source) =>
//            Set(location, source)
//          case LocationSpecification.Between(first, second) =>
//            Set(location, first, second)
//      .toSet

    val indexes = relevantPoints.zipWithIndex.toMap
//    println(points.size) // TODO

    val lhs = Array.ofDim[Double](relevantLocations.size * 2, indexes.size * 2)
    val rhs = Array.ofDim[Double](indexes.size * 2)

    relevantLocations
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
              rhs(xIndex) = pos.row
              rhs(yIndex) = pos.column
            case LocationSpecification.Offset(xOffset, yOffset, source) =>
              val sourceXIndex = indexes(source) * 2
              val sourceYIndex = sourceXIndex + 1
              lhsXRow(xIndex) = 1
              lhsYRow(yIndex) = 1
              lhsXRow(sourceXIndex) = -1
              lhsYRow(sourceYIndex) = -1
              rhs(xIndex) = xOffset
              rhs(yIndex) = yOffset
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

    val solution = SingularValueDecomposition(Array2DRowRealMatrix(lhs)).getSolver.solve(ArrayRealVector(rhs))
    println(s"${solution.getEntry(indexes("X") * 2)},${solution.getEntry(indexes("X") * 2 + 1)}") // TODO
    //    println(locations.count(_._2.isInstanceOf[LocationSpecification.At])) // TODO
//
//    println(points.size) // TODO

//    val moreLocations = locations
//      .flatMap: (location, specification) =>
//        specification match
//          case LocationSpecification.At(pos) =>
//            Seq.empty
//          case LocationSpecification.Offset(offsetX, offsetY, source) =>
//            locations.flatMap: (otherLocation, otherSpecification) =>
//              if otherLocation != location && otherSpecification == specification then
////                println(s"Matched ${location} ${specification} to ${otherLocation} ${specification}") // TODO
//                Seq(location -> LocationSpecification.Offset(0, 0, otherLocation))
//              else if otherSpecification == LocationSpecification.Offset(-offsetX, -offsetY, location) then
////                println(s"Matched 2 ${location} ${specification} to ${otherLocation} ${specification}") // TODO
//                Seq(location -> LocationSpecification.Offset(0, 0, otherLocation))
//              else
//              else
//                Seq.empty
//          case LocationSpecification.Between(first, second) =>
//            locations.flatMap: (otherLocation, otherSpecification) =>
//              if otherLocation != location && (otherSpecification == specification || otherSpecification ==  LocationSpecification.Between(second, first)) then
////                println(s"Matched 3 ${location} ${specification} ${otherLocation} ${otherSpecification}") // TODO
//                Seq(location -> LocationSpecification.Offset(0, 0, otherLocation))
//              else
//                if otherLocation == location && specification != otherSpecification then
//                  otherSpecification match
//                    case LocationSpecification.Between(`first`, otherSecond) =>
////                      println(s"Matched 4 ${location} ${specification} ${otherLocation} ${otherSpecification}") // TODO
//                      Seq(second -> LocationSpecification.Offset(0, 0, otherSecond))
//                    case LocationSpecification.Between(otherFirst, `second`) =>
////                      println(s"Matched 5 ${location} ${specification} ${otherLocation} ${otherSpecification}") // TODO
//                      Seq(first -> LocationSpecification.Offset(0, 0, otherFirst))
//                    case _ =>
//                      Seq.empty
//                else
//                  Seq.empty
//
//    println(moreLocations.size) // TODO
//
//    locations = locations ++ moreLocations
//
//    val done = mutable.Map[String, Position]()
//    var stop = false
//
//    while !stop do
//      val newLocations = locations.filter: (location, specification) =>
//        specification match
//          case LocationSpecification.At(pos) =>
//            done.put(location, pos)
//            false
//          case LocationSpecification.Offset(offsetX, offsetY, source) =>
//            val offset = RelativePosition(offsetX, offsetY)
//            if done.contains(source) then
//              done.put(location, done(source) + offset)
//              false
//            else if done.contains(location) then
//              done.put(source, done(location) - offset)
//              false
//            else
//              true
//          case LocationSpecification.Between(first, second) =>
//            if done.contains(first) && done.contains(second) then
//              val pos = done(first) + (done(second) - done(first)) / 2
//              done.put(location, pos)
//              false
//            else if done.contains(first) && done.contains(location) then
//              val offset = done(location) - done(first)
//              done.put(second, done(location) + offset)
//              false
//            else if done.contains(second) && done.contains(location) then
//              val offset = done(second) - done(location)
//              done.put(first, done(location) - offset)
//              false
//            else
//              true
//
//      if newLocations.size == locations.size then
//        println(newLocations.size) // TODO
//        stop = true
//      else
//        locations = newLocations
//
//    println(done.size) // TODO
//
//    locations.foreach: (location, specification) =>
//      specification match
//        case LocationSpecification.At(pos) =>
//          ()
//        case LocationSpecification.Offset(offsetX, offsetY, source) =>
//          if done.contains(source) then
//            println(specification) // TODO
//            println(source) // TODO
//        case LocationSpecification.Between(first, second) =>
//          if done.contains(first) then
//            println(specification) // TODO
//            println(first) // TODO
//          if done.contains(second) then
//            println(specification) // TODO
//            println(second) // TODO

//    locations = locations + ("X" -> LocationSpecification.At(Position(0, 0)))
//    done.clear()
//
//    stop = false
//    while !stop do
//      val newLocations = locations.filter: (location, specification) =>
//        specification match
//          case LocationSpecification.At(pos) =>
//            done.put(location, pos)
//            false
//          case LocationSpecification.Offset(offsetX, offsetY, source) =>
//            val offset = RelativePosition(offsetX, offsetY)
//            if done.contains(source) then
//              done.put(location, done(source) + offset)
//              false
//            else if done.contains(location) then
//              done.put(source, done(location) - offset)
//              false
//            else
//              true
//          case LocationSpecification.Between(first, second) =>
//            if done.contains(first) && done.contains(second) then
//              done.put(location, done(first) + (done(second) - done(first)) / 2)
//              false
//            else if done.contains(first) && done.contains(location) then
//              val offset = done(location) - done(first)
//              done.put(second, done(location) + offset)
//              false
//            else if done.contains(second) && done.contains(location) then
//              val offset = done(second) - done(location)
//              done.put(first, done(location) - offset)
//              false
//            else
//              true
//
//      if newLocations.size == locations.size then
//        stop = true
//      else
//        locations = newLocations
//
//
//    val rows = done.values.map(_.row)
//    val cols = done.values.map(_.column)
//    val minRow = rows.min / 10
//    val maxRow = rows.max / 10
//    val minCol = cols.min / 10
//    val maxCol = cols.max / 10
//
//    val points = done.values.toSet.map(position => Position(position.row / 10, position.column / 10))
////    val shovel = done("SHOVEL")
////    val smallShovel = Position(shovel.row / 10, shovel.column / 10)
//    (minRow to maxRow).foreach: row =>
//      (minCol to maxCol).foreach: column =>
//        val pos = Position(row, column)
////        if pos == smallShovel then
////          print('S')
////        else if points.contains(pos) then
//        if points.contains(pos) then
//          print('X')
//        else
//          print(' ')
//      print('\n')
//
//    breke("X", locations)

//    val keke = locations
//      .flatMap: (location, specification) =>
//        specification match
//          case LocationSpecification.Between(first, second) =>
//            Seq(Set(first, second))
//          case LocationSpecification.At(_) =>
//            Seq.empty
//          case LocationSpecification.Offset(_, _, _) =>
//            Seq.empty
//
//    println(keke.histogram.asMap.filter(_._2 > 1)) // TODO

//    println(done.get("X")) // TODO

    ""

//  def breke(what: String, locations: Map[String, LocationSpecification]): Unit =
//    println(what) // TODO
//    locations(what) match
//      case LocationSpecification.At(pos) =>
//        ()
//      case LocationSpecification.Offset(_, _, pos) =>
//        breke(pos, locations)
//      case LocationSpecification.Between(start, end) =>
//        breke(start, locations)
//        breke(end, locations)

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
//      .toMap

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

//  private def bleh2(location: String, locations: Seq[(String, LocationSpecification)], resolved: mutable.Map[String, Position], visited: Set[String]): Position =
//    resolved.get(location) match
//      case Some(found) =>
//        found
//      case None =>
//
//        locations(location) match
//          case LocationSpecification.At(pos) =>
//            resolved.put(location, pos)
//            pos
//          case LocationSpecification.Offset(xOffset, yOffset, source) =>
//            val sourcePos = bleh2(source, locations, resolved)
//            val pos = sourcePos + RelativePosition(xOffset, yOffset)
//            resolved.put(location, pos)
//            pos
//          case LocationSpecification.Between(first, second) =>
//            val firstPos = bleh2(first, locations, resolved)
//            val secondPos = bleh2(second, locations, resolved)
//            val offset = (secondPos - firstPos) / 2
//            val pos = firstPos + offset
//            resolved.put(location, pos)
//            pos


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
