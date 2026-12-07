#import "../common.typ": raw-render

= Trees

==

#align(horizon + center)[#image("../images/trees_meme.jpg", width: 50%)]

== What are Trees?

Trees are *connected* and *acyclic* undirected graphs.
A *rooted tree* is obtained by selecting one vertex as the root.

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      digraph G {
        a -> {b, c};
        b -> d;
        c -> {e, f};
      }
      ```,
      width: 36%,
    ),
    caption: "Tree",
  ) <tree>
]

#pagebreak()

#align(horizon)[
  #text(size: 12.5pt)[
    - *Root* (rooted tree): designated starting vertex. A rooted tree has exactly
      one root.
    - *Leaf* (rooted tree): vertex with no children (no outgoing edges in the
      directed representation).
    - *Level*: distance from the root.
    - *Height*: maximum level.
    - *Parent*: unique adjacent vertex one level closer to the root (except for
      the root).
    - *Child*: adjacent vertex one level farther from the root.
    - *Ancestor*: any vertex on the path from the root to a given vertex.
    - *Descendant*: any vertex in the subtree of a given vertex.
  ]
]

== Subtrees

Subtrees are trees that are subsets of a tree.

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      digraph G {
        a
        b
        c[color=red,fontcolor=red]
        e[color=red,fontcolor=red];
        f[color=red,fontcolor=red];
        a -> {b, c};
        b -> d;
        c -> {e, f}[color=red];
      }
      ```,
      width: 45%,
    ),
    caption: "Subtree",
  ) <subtree>
]

== Tree Types

#align(horizon + center)[
  #figure(
    raw-render(```dot
    digraph G {
      a -> b
      b -> c;
    }
    ```),
    caption: "Path Tree",
  ) <tree-path>
]

#pagebreak()

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      graph G {
        layout=circo;
        a -- {b, c, d, e , f, g};
      }
      ```,
      width: 66%,
    ),
    caption: "Star Tree",
  ) <tree-star>
]

#pagebreak()

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      // taken from https://stackoverflow.com/a/23430742
      digraph G {
        nodesep=0.2;
        ranksep=0.5;

        {node[style=invis,label=""]; cx_d;}

        {node[style=invis, label="", width=.1]; ocx_f; ocx_b;}

        {rank=same; b; f; cx_d}
        {rank=same; a; c; ocx_b}
        {rank=same; e; g; ocx_f}

        d -> b;
        d -> f;
        b -> a;
        b -> c;

        f -> e;
        f -> g;

        {
          edge[style=invis];

          // Distantiate nodes
          d -> cx_d;
          b -> cx_d -> f;

          // Force ordering between children
          f -> ocx_f;
          e -> ocx_f -> g;
          b -> ocx_b;
          a -> ocx_b -> c;
        }
      }
      ```,
      width: 50%,
    ),
    caption: "Binary Tree",
  ) <tree-binary>
]

== Balanced Trees

A binary tree is *height-balanced* if, *for every node*, the height difference
between its left and right subtrees is at most 1.

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      digraph G {
        a -> {b, c};
        b -> d;
        c -> {e, f};
      }
      ```,
      width: 36%,
    ),
    caption: "Balanced Tree",
  ) <balanced-tree>
]

#pagebreak()

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      digraph G {
        a -> {b, c};
        c -> {d, e};
        d -> f;
      }
      ```,
      width: 40%,
    ),
    caption: "Unbalanced Tree",
  ) <unbalanced-tree>
]

== Practical Section (C or pseudocode)

#align(horizon)[
  - Detect if a graph is a tree (i.e., if it is acyclic and connected)
  - Detect which vertex is the root of a directed (rooted) tree
]
