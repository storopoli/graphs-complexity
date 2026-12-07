#import "../common.typ": pseudocode-list

= Divide and Conquer

==

#align(horizon + center)[
  #image(
    "../images/divide_and_conquer_meme.png",
    width: 50%,
  )
]

== What is Divide and Conquer?

#align(horizon)[
  *Divide and Conquer* is an algorithm design paradigm that consists
  of dividing a problem into smaller subproblems,
  solving these subproblems recursively,
  and then combining the solutions to obtain the final solution.
]

== How Does It Work?

#align(horizon)[
  1. *Divide*: The problem is divided into smaller subproblems that
    are instances of the same type as the original problem.

  2. *Conquer*: The subproblems are solved recursively.
    If they are small enough, they are solved directly.

  3. *Combine*: The solutions of the subproblems are combined to
    solve the original problem.
]

== Classic Examples

#align(horizon)[
  - *_Merge Sort_*: A sorting algorithm that divides the _array_ in half,
    sorts each half, and then combines the two sorted halves.

  - *_Quick Sort_*: An algorithm that selects a pivot,
    divides the _array_ into _subarrays_ smaller and larger than the pivot,
    and then recursively sorts the _subarrays_.

  - *Binary Search*: A search method that
    divides the search space in half at each iteration.
]

== Master Theorem

#align(horizon)[
  In algorithm analysis,
  the #link("https://en.wikipedia.org/wiki/Master_theorem_(analysis_of_algorithms)")[*Master Theorem*]
  for divide and conquer recurrences provides
  an asymptotic analysis (using Big-O notation)
  for *recurrence relations* that occur in the analysis of
  many divide and conquer algorithms.

  #pagebreak()

  Consider a problem that can be solved using a recursive algorithm
  like the following:

  #figure(
    kind: "algorithm",
    supplement: [Algorithm],
    caption: [Example of Recursion],
    text(size: 12pt)[
      #pseudocode-list(title: smallcaps[Procedure $p$(input $x$ of size $n$)])[
        + *if* $n < "some constant" k$:
          + solve $x$ directly, without recursion
        + *else*:
          + create $a$ subproblems from $x$, each of size $n/b$
          + call procedure $p$ recursively on each subproblem
          + combine the results of the subproblems
      ]
    ],
  ) <master-theorem>

  #pagebreak()

  - The call tree has a node for each recursive call.
  - The leaf nodes are the base cases of the recursion:
    subproblems of size less than $k$ that are not solved recursively.
  - Each node performs an amount of work corresponding to the size of
    the subproblem $m$ given by $f(m)$.
  - The total amount of work performed by the complete algorithm is
    the sum of the work performed by all nodes in the tree.

  #pagebreak()

  #align(horizon + center)[
    #image(
      "../images/master_theorem_intuition.png",
      width: 100%,
    )
  ]

]

== Complexity Analysis

#align(horizon)[
  The complexity of divide and conquer algorithms can be
  expressed by the *Master Recurrence*:

  $ T(n) = a T(n / b) + f(n) quad (a >= 1, b > 1) $

  #pagebreak()

  Where:

  - $T(n)$: Execution time of the algorithm on an input of size $n$.
  - $a >= 1$: Number of subproblems.
  - $b > 1$: Factor by which the problem size is divided.
  - $f(n)$: Cost of dividing and combining the subproblems (asymptotically positive).

  #pagebreak()

  #text(size: 13pt)[
    The solution to this recurrence depends on the relationship between $f(n)$ and $n^(log_b a)$.

    - *Case 1*: if $f(n) = O(n^(log_b a - epsilon))$ for some constant $epsilon > 0$,
      then $T(n) = Theta(n^(log_b a))$.

    - *Case 2*: if $f(n) = Theta(n^(log_b a))$, then $T(n) = Theta(n^(log_b a) log n)$.

    - *Case 3*: if $f(n) = Omega(n^(log_b a + epsilon))$ for some constant $epsilon > 0$
      and if $a f(n/b) <= c f(n)$ for some constant $c < 1$ and all sufficiently large $n$,
      then $T(n) = Theta(f(n))$.
  ]
]

== Example: _Merge Sort_

#align(horizon)[
  #text(size: 14pt)[
    - *_Merge Sort_* divides the problem into 2 subproblems of size $n/2$:

    $ T(n) = 2 T(n / 2) + Theta(n) $

    - Here, $a = 2$, $b = 2$, $f(n) = Theta(n)$.

    - We calculate $n^(log_b a) = n^(log_2 2) = n^1$.

    - Since $f(n) = Theta(n^(log_b a))$, we are in *Case 2* of the Master Theorem.

    - Therefore, $T(n) = Theta(n log n)$.
  ]
]

== Example: _Quick Sort_ (Worst Case)

#align(horizon)[
  - In the worst case, *_Quick Sort_* divides the problem into
    one subproblem of size $n - 1$ and another of size 0:

  $ T(n) = T(n - 1) + O(n) $

  - This recurrence resolves to $T(n) = O(n^2)$.

  - In the best case (balanced partitions), the complexity is $O(n log n)$.
]

== Applications of Divide and Conquer

#align(horizon)[
  - *Multiplication of Large Integers*
    (#link("https://en.wikipedia.org/wiki/Karatsuba_algorithm")[Karatsuba Algorithm])
  - *Fast Fourier Transform*
    (#link("https://en.wikipedia.org/wiki/Fast_Fourier_transform")[FFT])
  - *Matrix Multiplication*
    (#link("https://en.wikipedia.org/wiki/Strassen_algorithm")[Strassen's Algorithm])
  - *Computational Geometry Problems*
    (#link("https://en.wikipedia.org/wiki/Convex_hull")[Convex Hull], etc.)
]

== Advantages and Disadvantages

#align(horizon)[
  #text(size: 14pt)[
    *Advantages*:

    - Can reduce the complexity of complex problems.
    - Utilizes recursion, facilitating the implementation of complex algorithms.

    *Disadvantages*:

    - May have time and space overhead due to recursive calls.
    - Not all problems are naturally divisible into smaller subproblems.
  ]
]

== Practical Part (C or pseudocode)

#align(horizon)[
  - *Problem*: Implement an algorithm that raises a number $x$
    to a power $n$ using the divide and conquer paradigm,
    optimizing for $O(log n)$.

  - *Hint*: Use the property that $x^n = (x^(n/2))^2$ for even $n$.
]
