= Computational Complexity

==

#align(horizon + center)[#image("../images/big_o_meme.jpg", width: 45%)]

== Definition

#align(horizon)[
  The computational complexity of an algorithm is the *number of computational
    operations (such as arithmetic operations, comparisons,
    and memory accesses) required for its execution*.

  #v(1em)

  This number clearly depends on the size and nature of the inputs.
]

== Bounded Complexity

#align(horizon)[
  If the complexity of an algorithm is bounded by a function $f(n)$, where $f$ is
  a polynomial function of $n$ (input size), then the algorithm is said to have
  *polynomial* complexity.

  #v(1em)

  Decision problems solvable by an algorithm with polynomial time complexity
  belong to the class $cal(P)$.
]

== Class $cal(P)$

#align(horizon)[
  A *decision problem* is a problem that has a *yes* or *no* answer. Such a
  problem belongs to the class $cal(P)$ if there exists a *deterministic*
  algorithm that solves any instance of the problem in *polynomial time*.
]

== Class $cal(N P)$

#align(horizon)[
  A decision problem belongs to the class $cal(N P)$ if there exists a
  *polynomial-time algorithm that _verifies_ a proposed solution (certificate)*
  for any "yes" instance.

  #v(1em)

  It is trivial to establish that $cal(P) subset.eq cal(N P)$.
]

== Examples of $cal(P)$ and $cal(N P)$ Problems

#align(horizon)[
  #text(size: 14pt)[
    - Class $cal(P)$ (decision problems):
      - Element search ("Is $x$ in the array?")
      - Graph connectivity ("Is there a path between $u$ and $v$?")
      - Existence of an Eulerian path

    - Class $cal(N P)$ (decision problems):
      - Integer factorization decision ("Does $N$ have a factor $1 < d <= k$?")
      - Existence of a Hamiltonian cycle
      - Traveling Salesman Problem (decision form)
  ]
]

== $cal(P)$ vs $cal(N P)$

#text(size: 9.8pt)[
  #table(
    columns: 3,
    align: left + horizon,
    table.header([], [*$cal(P)$*], [*$cal(N P)$*]),
    [*Solvability*],
    [Solvable efficiently in polynomial time.],
    [Efficient verification, but the solution may not be found efficiently.],

    [*Time Complexity*],
    [Polynomial-time algorithms are known.],
    [Efficient verification algorithms are known, but efficient solution algorithms
      are not guaranteed.],

    [*Nature of Solutions*],
    [Solutions can be found efficiently.],
    [Solutions, once proposed, can be verified efficiently.],

    [*Known Relationship*],
    [$cal(P)$ is a subset of $cal(N P)$.],
    [It is unknown whether $cal(P) = cal(N P)$ (or $cal(P) subset cal(N P)$).],
  )
]

== $cal(P)$ vs $cal(N P)$

#align(horizon + center)[#image("../images/p_vs_np.png")]

== $cal(N P)$-complete

#align(horizon)[
  An $cal(N P)$-complete problem is a problem in $cal(N P)$ that is *as hard as
    any other problem in $cal(N P)$*. If an $cal(N P)$-complete problem can be
  solved in polynomial time, then *all problems in $cal(N P)$* can also be
  solved in polynomial time (i.e., $cal(P) = cal(N P)$).
]

== Boolean Satisfiability (SAT)

#align(horizon)[
  The Boolean satisfiability problem (SAT) seeks to determine whether a
  *propositional formula can be made true* by means of an appropriate assignment
  ("solution") of truth values to its variables.

  $ (a or not b or c) and (not a or d or not e) and (b or not c or e) $

  where $a, b, c, d, e$ are boolean variables, and $and$ (`AND`), $or$ (`OR`),
  and $not$ (`NOT`) are boolean operators.

  #pagebreak()

  #v(1em)

  Although it is easy to verify whether a given assignment makes the formula true,
  there is no known *polynomial-time* algorithm for finding a satisfying
  assignment in the worst case.

  #v(1em)

  #link(
    "https://en.wikipedia.org/wiki/Cook%E2%80%93Levin_theorem",
  )[Cook and Levin proved]
  that every problem that can be easily verified can be solved as quickly as SAT,
  which is why it is NP-complete.
]

== $cal(N P)$-hard

#align(horizon)[
  An $cal(N P)$-hard problem is one to which every problem in $cal(N P)$ can be
  reduced in polynomial time.

  #v(1em)

  $cal(N P)$-hard problems do not need to be decision problems (or belong to
  $cal(N P)$). If an $cal(N P)$-hard problem that is also in $cal(N P)$ is solved
  in polynomial time, then $cal(P) = cal(N P)$.
]

== $cal(P)$ vs $cal(N P)$-complete and $cal(N P)$-hard

#align(horizon + center)[#image("../images/P_np_np-complete_np-hard.svg")]

== $cal(P)$ vs $cal(N P)$-complete and $cal(N P)$-hard

#align(horizon)[
  - $cal(N P)$-complete:
    - Traveling Salesman Problem in decision form: "Is there a Hamiltonian cycle
      with a cost less than or equal to $X$?"

  - $cal(N P)$-hard:
    - Traveling Salesman Problem in optimization form: "What is the minimum-cost
      Hamiltonian cycle?"
]

== Practical Section (C)

#text(size: 14pt)[
  #align(horizon)[
    #link("https://en.wikipedia.org/wiki/Knapsack_problem")[*Knapsack Problem*]

    You are an adventurer and have found a cave full of treasures. However, your
    backpack has limited capacity and you need to decide which items to take to
    maximize the total value, without exceeding the capacity of the backpack.

    You have a list of `n` items, where each item `i` has:

    - *Value*: $v[i]$ (in gold)
    - *Weight*: $w[i]$ (in kilograms)

    Your backpack's capacity is $W$ (in kilograms).

    #pagebreak()

    - Write an algorithm that determines the subset of items that maximizes the total
      value in the backpack without exceeding the total weight $W$.

    - Write an algorithm that, given items, capacity $W$, and a target value $V$,
      determines whether there exists a subset of items with total weight at most
      $W$ and total value at least $V$ (decision form).
  ]
]
