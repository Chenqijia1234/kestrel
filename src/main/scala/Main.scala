import kestrel.Parser

@main def hello(): Unit =
  println(Parser.apply("""fn () { 0; }"""))
