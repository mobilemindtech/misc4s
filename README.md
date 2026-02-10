# misc4s
Scala Miscellaneous


```scala

import misc4s.|>


def inc(x: Int): Int = x + 1

def main(args: String*): Unit =
  val result = 1 |> inc
  println(s"result=$result")

```