#import "../common.typ": raw-render

= Graphs

==

#align(horizon + center)[#image(
  "../images/graph_isomorphism_meme.jpg",
  width: 50%,
)]

== What are Graphs?

Graphs are mathematical structures that model *relationships between objects*.

#align(horizon + center)[
  #figure(
    raw-render(```dot
    graph G {
      rankdir=LR;
      layout=dot;
      a -- {b, c};
      b -- {c, d};
      c -- e;
      d -- e;
      e -- f;
      {rank=same; a;};
      {rank=same; b; c;};
      {rank=same; d; e;};
      {rank=same; f;};
    }
    ```),
    caption: "Graph",
  ) <graph>
]

== Formally

Graphs are *ordered pairs* $G = (V, E)$ where:

- $V$ is a finite set of *vertices* (also called nodes)
- $E$ is a finite set of *edges* (also called arcs) represented by a pair of
  vertices $(u, v)$

The @graph, for example:

#text(size: 14pt)[
  $ V = \{a, b, c, d, e, f\} $
  $ E = \{(a, b), (a, c), (b, c), (b, d), (c, e), (d, e), (e, f)\} $
]

== Directed Graphs

Graphs can be *directed* or *_non_-directed*.

#align(horizon + center)[
  #figure(
    raw-render(```dot
    digraph G {
      rankdir=LR;
      layout=dot;
      a -> {b, c};
      b -> c;
      c -> e;
      d -> {b, e};
      e -> f;
      {rank=same; a;};
      {rank=same; b; c;};
      {rank=same; d; e;};
      {rank=same; f;};
    }
    ```),
    caption: "Directed Graph",
  ) <directed-graph>
]

== Weighted Graphs

Graphs can be *weighted*, meaning they have values associated with the edges.

#align(horizon + center)[
  #figure(
    raw-render(```dot
    graph G {
      rankdir=LR;
      layout=dot;
      a -- b [label=2];
      a -- c [label=3];
      b -- c [label=1];
      b -- d [label=4];
      c -- e [label=1];
      d -- e [label=2];
      e -- f [label=1];
      {rank=same; a;};
      {rank=same; b; c;};
      {rank=same; d; e;};
      {rank=same; f;};
    }
    ```),
    caption: "Weighted Graph",
  ) <weighted-graph>
]

== Graph Examples

#align(horizon)[
  - Computer networks
  - Social networks
  - City maps
  - Molecular structures
]

== #link(
  "https://en.wikipedia.org/wiki/Seven_Bridges_of_K%C3%B6nigsberg",
)[The 7 Bridges of Königsberg]

The first practical application of graph theory, solved by Euler in 1736.

#align(center)[
  *Is it possible to cross all bridges without repeating any?*
]

#align(horizon + center)[
  #figure(
    image("../images/konigsberg_briges.png", width: 35%),
    caption: "The 7 Bridges of Königsberg",
  ) <konigsberg-brigdes>
]

== #link(
  "https://en.wikipedia.org/wiki/Seven_Bridges_of_K%C3%B6nigsberg",
)[The 7 Bridges of Königsberg]

#align(horizon + center)[
  #figure(
    raw-render(```dot
    graph G {
      rankdir=LR;
      splines=curved;
      layout=neato;
      a[pos="-1,0!"];
      b[pos="0,1!"];
      c[pos="0,-1!"];
      d[pos="1,0!"];
      a -- {b, c, d};
      b:w -- a;
      c:w -- a;
      b -- d;
      c -- d;
    }
    ```),
    caption: "Graph of the 7 Bridges of Königsberg",
  ) <graph-konigsberg-brigdes>
]

== Solution to the 7 Bridges

#align(horizon)[
  The solution to the Königsberg problem was provided by Euler. An undirected
  graph has an Eulerian path if and only if it satisfies *two conditions*:

  - All vertices with non-zero degree belong to a *single connected component*
  - The graph has exactly *0* (Eulerian circuit) or *2* (open Eulerian path)
    *vertices of odd degree*
]

== #link(
  "https://en.wikipedia.org/wiki/Four_color_theorem",
)[The Four Color Theorem]

#align(horizon)[
  *No more than four colors are needed to color the regions of any map, so that two
    adjacent regions do not share the same color.*
]

#pagebreak()

#align(horizon + center)[
  #figure(
    image("../images/four_color_graph.svg", width: 50%),
    caption: "Abstracting a map with four colors using graphs",
  ) <four-color-map>
]

#text(size: 14pt)[
  The theorem was proven in 1976 by Kenneth Appel and Wolfgang Haken#footnote[
    one of the first theorems proved with the help of computers.
  ].
]

== Graph Applications

- Airline itineraries: Calculate the maximum flow in a directed graph.
- Routing software (GPS): Calculate the shortest path between two points.
- Solving a sudoku: Solve a graph coloring problem.
- Online search algorithms: Determine vertex centralities based on themes.
- Social networks: find the largest friend community.

== Subgraphs

A *subgraph* of a graph $G$ is another graph formed from a *subset of the
  vertices and edges of $G$*. The vertex subset must include all the edges'
vertices, but may include additional vertices.

#align(horizon + center)[
  #figure(
    image("../images/subgraph.svg", width: 40%),
    caption: "Subgraph",
  ) <subgraph>
]

== Induced Subgraph

An *induced subgraph* of $G$ formed from a vertex subset $V' subset.eq V$
includes *all edges of $G$* whose endpoints both belong to $V'$.

#align(horizon + center)[
  #figure(
    image("../images/induced_subgraph.svg", width: 50%),
    caption: "Induced Subgraph",
  ) <induced-subgraph>
]

== Isomorphism

#text(size: 13pt)[
  An isomorphism between graphs $G$ and $H$ is a bijection#footnote[
    a function that establishes a one-to-one correspondence between the elements of
    two sets.
  ]
  $f: V(G) -> V(H)$ preserving adjacency:
  $ forall u, v in V(G), quad (u, v) in E(G) <==> (f(u), f(v)) in E(H) $
]

#align(center)[
  #figure(
    grid(
      columns: (1fr, 1fr),
      gutter: 4mm,
      align: center + horizon,
      raw-render(
        ```dot
        graph G {
          layout=neato;
          node [shape=circle, style=filled, width=0.45, fixedsize=true];
          a [pos="0,1.2!", fillcolor="#ffcccc"];
          b [pos="1.14,0.37!", fillcolor="#ffe5cc"];
          c [pos="0.71,-0.97!", fillcolor="#ffffcc"];
          d [pos="-0.71,-0.97!", fillcolor="#ccffcc"];
          e [pos="-1.14,0.37!", fillcolor="#cce5ff"];
          a -- b;
          b -- c;
          c -- d;
          d -- e;
          e -- a;
        }
        ```,
        width: 40%,
      ),
      raw-render(
        ```dot
        graph H {
          layout=neato;
          node [shape=circle, style=filled, width=0.45, fixedsize=true];
          1 [pos="0,1.2!", fillcolor="#ffcccc"];
          4 [pos="1.14,0.37!", fillcolor="#ccffcc"];
          2 [pos="0.71,-0.97!", fillcolor="#ffe5cc"];
          5 [pos="-0.71,-0.97!", fillcolor="#cce5ff"];
          3 [pos="-1.14,0.37!", fillcolor="#ffffcc"];
          1 -- 2;
          2 -- 3;
          3 -- 4;
          4 -- 5;
          5 -- 1;
        }
        ```,
        width: 40%,
      ),
    ),
    caption: [Isomorphic graphs $G$ and $H$ ($a <-> 1, dots, e <-> 5$)],
  ) <isomorphic-graphs>
]

== Graph Representation

#align(horizon)[
  There are several ways to represent graphs, the most common are:

  - *Adjacency matrix*
  - *Adjacency list*
]

== Adjacency Matrix

#align(horizon)[
  An *adjacency matrix* is a square matrix $bold(A)$ of size $n times n$:

  $ bold(A)^(n times n) = a_(i j) $

  where $a_(i j)$ is the number of edges between vertices $i$ and $j$.
]

#pagebreak()

#align(horizon + center)[
  #figure(
    grid(
      columns: 2,
      gutter: 2mm,
      text[$
        bold(A) = mat(
          1, 1, 0, 0, 1, 0; 1, 0, 1, 0, 1, 0; 0, 1, 0, 1, 0, 0; 0, 0, 1, 0, 1, 1; 1, 1, 0, 1, 0, 0; 0, 0, 0, 1, 0, 0;
        )
      $],
      raw-render(
        ```dot
        graph G {
          layout=neato;
          rankdir=LR;
          1 -- {1, 2, 5};
          2 -- {3, 5};
          3 -- {4};
          4 -- {5, 6};
        }
        ```,
        width: 80%,
      ),
    ),
    caption: "Adjacency matrix and Graph",
  ) <adjacency-matrix>
]

#pagebreak()

#align(horizon)[
  Properties of an adjacency matrix#footnote[
    $n$ is the number of vertices in the graph.
  ]:

  - Symmetric for undirected graphs
  - Not necessarily symmetric for directed graphs
  - Space cost $O(n^2)$
  - Construction cost $O(n^2)$
  - Edge search cost $O(1)$
]

== Adjacency List

#align(horizon)[
  An *adjacency list* is a list of lists, where each list $L_i$ contains the
  vertices adjacent to vertex $i$.
]

#pagebreak()

#align(horizon + center)[
  #figure(
    grid(
      columns: 2,
      gutter: 2mm,
      table(
        columns: 2,
        table.header([*Vertex*], [*Neighbors*]),
        [1], [1, 2, 5],
        [2], [1, 3, 5],
        [3], [2, 4],
        [4], [3, 5, 6],
        [5], [1, 2, 4],
        [6], [4],
      ),
      raw-render(
        ```dot
        graph G {
          layout=neato;
          rankdir=LR;
          1 -- {1, 2, 5};
          2 -- {3, 5};
          3 -- {4};
          4 -- {5, 6};
        }
        ```,
        width: 80%,
      ),
    ),
    caption: "Adjacency list and Graph",
  ) <adjacency-list>
]

#pagebreak()

#align(horizon)[
  Properties of an adjacency list#footnote[
    $n$ is the number of vertices in the graph and $m$ is the number of edges.
  ]:

  - Space cost $O(n + m)$ (for both directed and undirected graphs)
  - Construction cost $O(n + m)$
  - Edge search cost $O("deg"(v))$ (worst case $O(n)$)
]

== Practical Section (C or pseudocode)

#align(horizon)[
  - Represent a directed and undirected graph
  - Parse a graph from an adjacency matrix
  - Parse a graph from an adjacency list
]

== Paths and Cycles

#align(horizon)[
  #text(size: 14pt)[
    A *path* is a sequence of vertices such that from each vertex there is an edge
    to the next vertex.

    A path is called *simple* if none of the vertices in the path are repeated. The
    *length* of the path is the number of edges the path uses, counting multiple
    edges more than once.

    The *cost* of a path in a weighted graph is the sum of the costs of the edges
    traversed.

    Two paths are *independent* if they share no vertices, except the first and
    last.
  ]
]

#pagebreak()

#align(horizon + center)[
  #figure(
    raw-render(```dot
    graph G {
      rankdir=LR;
      layout=dot;
      a -- b[color=red];
      a -- c;
      b -- c[color=red];
      a -- d;
      c -- e[color=red];
      d -- e;
      e -- f[color=red];
      {rank=same; a;};
      {rank=same; b; c;};
      {rank=same; d; e;};
      {rank=same; f;};
    }
    ```),
    caption: "Path of Length 4",
  ) <path>
]

#pagebreak()

#align(horizon)[
  A *cycle* is a path in which the *first and last vertices coincide*, but no
  other vertices are *repeated*.
]

#pagebreak()

#align(horizon + center)[
  #figure(
    raw-render(```dot
    graph G {
      rankdir=LR;
      layout=dot;
      a -- b;
      a -- c[color=red];
      b -- c;
      a -- d[color=red];
      c -- e[color=red];
      d -- e[color=red];
      e -- f;
      {rank=same; a;};
      {rank=same; b; c;};
      {rank=same; d; e;};
      {rank=same; f;};
    }
    ```),
    caption: "Cycle of Length 4",
  ) <cycle>
]

== Eulerian Path

#align(horizon)[
  An *Eulerian path* (or *Eulerian trail*) is a path that uses each edge
  exactly once (vertices may be repeated). If such a path exists, the graph is
  called traversable.

  An *Eulerian circuit* (often called an *Eulerian cycle*) is a closed trail
  that starts and ends at the same vertex and uses each edge exactly once.
]

== Hamiltonian Path

#align(horizon)[
  A *Hamiltonian path* is a path that visits each vertex exactly once.

  A *Hamiltonian cycle*#footnote[
    fun fact: one of the first zero-knowledge proof schemes (introduced by
    Manuel Blum in 1986) was based on finding a Hamiltonian cycle in a large
    graph. For more details, see #link("https://en.wikipedia.org/wiki/Zero-knowledge_proof#Hamiltonian_cycle_for_a_large_graph")[Wikipedia]
    and this #link("https://web.archive.org/web/20230103032937/http://euler.nmt.edu/~brian/students/pope.pdf")[introductory exposition].
  ] is a cycle that visits each vertex exactly once.
]

== #link(
  "https://en.wikipedia.org/wiki/Travelling_salesman_problem",
)[Traveling Salesman Problem]

The *traveling salesman problem* (TSP) is a problem that tries to determine the
shortest route to visit a series of cities (visiting each city only once),
returning to the starting city.

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      graph G {
        layout=neato;
        1[pos="0,0!"]
        2[pos="2,1!"]
        3[pos="4,0.5!"]
        4[pos="1,-1!"]
        5[pos="3,-1!"]
        1 -- 2[label=2];
        1 -- 4[label=3];
        1 -- 5[label=6];
        2 -- 3[label=4];
        2 -- 4[label=3];
        3 -- 4[label=7];
        3 -- 5[label=3];
        4 -- 5[label=3];
      }
      ```,
      width: 50%,
    ),
    caption: "Traveling Salesman Problem",
  ) <travelling-salesman-problem>
]

#pagebreak()

#align(horizon)[
  Formulating it in graph terms, the TSP is a problem of finding a Hamiltonian
  cycle $(v_1, v_2, dots, v_n, v_1)$ with minimum total cost:

  $ C = min_((v_1, dots, v_n)) sum_(i=1)^n c_(v_i, v_(i+1)), quad "with" v_(n+1) = v_1 $
]

== Practical Section (C or pseudocode)

#align(horizon)[
  - Find an Eulerian path in C
  - Find a Hamiltonian cycle in C
]
