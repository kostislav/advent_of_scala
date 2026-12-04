package cz.judas.jan.advent

@main def entrypoint(): Unit =
  val (result, time) = run(year = 2026, day = 4, part = 1)
  println(result)
  println(s"It took ${time} ms")