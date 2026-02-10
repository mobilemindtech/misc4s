package io.misc4s

extension [A, B](a: A)
  infix def |> (f: A => B): B = f(a)
