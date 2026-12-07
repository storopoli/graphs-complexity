= Interlúdio: Funções Polinomiais e Exponenciais

==

#align(horizon + center)[#image("../images/polynomials_meme.jpg", width: 50%)]

== Funções Polinomiais

#align(horizon)[
  Uma função é polinomial se ela pode ser expressa na forma

  $ f(n) = a_k dot.c n^k + a_(k-1) dot.c n^(k-1) + dots.c + a_1 dot.c n + a_0 $

  onde:

  - $n$ é o tamanho da entrada
  - $k in NN_0$ é uma constante inteira não negativa (o grau)
  - $a_k, a_(k-1), dots, a_1, a_0$ são coeficientes constantes ($a_k != 0$ para $k > 0$)
]

== Exemplos

#align(horizon)[
  - $n$
  - $n^2 + 3n + 2$
  - $4n^4 + n^3 + 2n^2 + 7$
  - $n^(100) + 500n^(50) + 3000$
]

== Notação $O$

#text(size: 15pt)[
  #align(horizon)[
    A notação $O$ é usada para descrever a complexidade de um algoritmo.

    Por exemplo, na função $n^3 + n^2 + 5n + 100$, a maior constante $k = 3$ assintoticamente#footnote[
      à medida que o tamanho da entrada cresce indefinidamente, ou seja, $n -> oo$.
    ]
    dominará o tempo de computação, então a complexidade é $O(n^3)$.

    Também em notação $O$, desconsideramos os coeficientes constantes. Por exemplo, $O(3n^2)$ é
    simplificado para $O(n^2)$ e
    $50 O(1)$ é simplificado para $O(1)$.
  ]
]

== Tipos de Complexidade Polinomial

#align(horizon)[
  - Constante: $O(1)$
  - Logarítmica: $O(log n)$
  - Linear: $O(n)$
  - Log-linear#footnote[também chamada de linearítmica.]: $O(n log n)$
  - Quadrática: $O(n^2)$
  - Cúbica: $O(n^3)$
  - Polinomial: $O(n^k)$
]

== Funções Exponenciais

#align(horizon)[
  Uma função tem crescimento exponencial quando cresce na ordem de

  $ c^n $

  para alguma constante $c > 1$ (por exemplo, $Theta(c^n)$).

  Por exemplo, $O(2^n)$ é um limite superior exponencial#footnote[
    o expoente depende de $n$.
  ].
]

== Classes de Crescimento Superpolinomial e Exponencial

#align(horizon)[
  - Exponencial: $2^n$ (mais geralmente, $c^n$ com $c > 1$)
  - Fatorial: $n!$
  - Superexponencial: $n^n$
  - Duplamente exponencial: $2^(2^n)$
]
