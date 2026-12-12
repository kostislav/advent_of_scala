package cz.judas.jan.advent

@main def entrypoint(): Unit =
  val (result, time) = run(year = 2026, day = 11, part = 2)
  println(result)
  println(s"It took ${time} ms")