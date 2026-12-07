= Why study Graph Theory and Computational Complexity?

==

#align(horizon + center)[#image(
  "../images/algorithm_analysis_meme.jpg",
  width: 50%,
)]

== Computational Theory

#align(horizon)[
  *Computational theory* is a subfield of computer science and mathematics that
  seeks to determine which problems can be computed within a given computational
  model.

  *Computation* can be defined as the calculation of a function through an
  algorithm.
]

== #link("https://en.wikipedia.org/wiki/Alan_Turing")[Turing] vs. #link("https://en.wikipedia.org/wiki/Alonzo_Church")[Church]

#align(horizon + center)[
  #figure(
    grid(
      columns: 2,
      gutter: 2mm,
      image("../images/turing.jpg", width: 60%),
      image("../images/church.jpg", width: 60%),
    ),
    caption: "Alan Turing and Alonzo Church",
  )<turing-church>
]

#pagebreak()

#align(horizon)[
  - Turing proposed the *Turing machine* as a computational model.
  - Alonzo Church proposed *lambda calculus* as a computational model.
  - Both models are mathematically *equivalent*.
]

== Algorithm

#align(horizon)[
  An *algorithm* is a finite sequence of executable actions aimed at obtaining a
  solution to a particular type of problem.
]

== Graph Theory

#align(horizon)[
  Why study Graphs?

  #v(1em)

  #align(center)[
    _Almost_ everything you do in computing can be modeled as a *graph problem*.
  ]
]

== Computational Complexity

#align(horizon)[
  *Computational complexity* is a field in computer science that studies the
  amount of resources required to solve a computational problem#footnote[
    a decidable problem.
  ].
]

#pagebreak()

#align(horizon)[
  We use the $O$ notation to describe the complexity of an algorithm.
  - $O(1)$ (*constant* complexity):
    - Accessing an array
    - Inserting a node in a linked list
    - Insertion and removal in a queue
  - $O(log n)$ (*logarithmic* complexity):
    - Binary search
    - Insertion and removal in a balanced binary search tree

  #pagebreak()

  - $O(n)$ (*linear* complexity):
    - Traversing an array
    - Traversing a linked list
    - Comparing two strings
  - $O(n log n)$ (*log-linear* complexity):
    - _Quick Sort_ algorithm (average case)
    - _Merge Sort_ algorithm

  #pagebreak()

  - $O(n^2)$ (*quadratic* complexity):
    - Traversing a matrix
    - _Bubble Sort_ algorithm
    - _Insertion Sort_ algorithm
    - _Quick Sort_ algorithm (worst case)
  - $O(n^3)$ (*cubic* complexity):
    - Matrix multiplication (naive approach)
  - $O(n!)$ (*factorial* complexity):
    - Traveling salesman problem solution
    - Generating all permutations of a list
]
