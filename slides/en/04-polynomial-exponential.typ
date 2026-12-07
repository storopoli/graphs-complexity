= Interlude: Polynomial and Exponential Functions

==

#align(horizon + center)[#image("../images/polynomials_meme.jpg", width: 50%)]

== Polynomial Functions

#align(horizon)[
  A function is polynomial if it can be expressed in the form

  $ f(n) = a_k dot.c n^k + a_(k-1) dot.c n^(k-1) + dots.c + a_1 dot.c n + a_0 $

  where:

  - $n$ is the input size
  - $k in NN_0$ is a non-negative integer constant (the degree)
  - $a_k, a_(k-1), dots, a_1, a_0$ are constant coefficients ($a_k != 0$ for $k > 0$)
]

== Examples

#align(horizon)[
  - $n$
  - $n^2 + 3n + 2$
  - $4n^4 + n^3 + 2n^2 + 7$
  - $n^(100) + 500n^(50) + 3000$
]

== Big-O Notation

#text(size: 15pt)[
  #align(horizon)[
    Big-O notation is used to describe the complexity of an algorithm.

    For example, in the function $n^3 + n^2 + 5n + 100$, the largest constant $k = 3$ will
    asymptotically#footnote[
      as the input size grows without bound, i.e., $n -> oo$.
    ]
    dominate the computation time, so the complexity is $O(n^3)$.

    Also, in Big-O notation, we disregard constant coefficients. For example, $O(3n^2)$ simplifies
    to $O(n^2)$ and
    $50 O(1)$ simplifies to $O(1)$.
  ]
]

== Types of Polynomial Complexity

#align(horizon)[
  - Constant: $O(1)$
  - Logarithmic: $O(log n)$
  - Linear: $O(n)$
  - Log-linear#footnote[also called linearithmic.]: $O(n log n)$
  - Quadratic: $O(n^2)$
  - Cubic: $O(n^3)$
  - Polynomial: $O(n^k)$
]

== Exponential Functions

#align(horizon)[
  A function has exponential growth when it grows on the order of

  $ c^n $

  for some constant $c > 1$ (e.g., $Theta(c^n)$).

  For example, $O(2^n)$ is an exponential upper bound#footnote[
    the exponent depends on $n$.
  ].
]

== Superpolynomial and Exponential Growth Classes

#align(horizon)[
  - Exponential: $2^n$ (more generally, $c^n$ with $c > 1$)
  - Factorial: $n!$
  - Superexponential: $n^n$
  - Doubly Exponential: $2^(2^n)$
]
