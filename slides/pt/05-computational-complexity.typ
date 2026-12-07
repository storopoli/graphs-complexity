= Complexidade Computacional

==

#align(horizon + center)[#image("../images/big_o_meme.jpg", width: 45%)]

== Definição

#align(horizon)[
  A complexidade computacional de um algoritmo é o *número de operações
    computacionais (tais como operações aritméticas, comparações,
    e acessos à memória) requerido para sua execução*.

  #v(1em)

  Este número claramente depende do tamanho e da natureza das entradas.
]

== Complexidade Limitada

#align(horizon)[
  Se a complexidade de um algoritmo é limitada por uma função $f(n)$, onde $f$ é
  uma função polinomial de $n$ (tamanho da entrada), então o algoritmo é dito ter
  complexidade *polinomial*.

  #v(1em)

  Problemas de decisão solucionáveis por um algoritmo com complexidade de tempo
  polinomial pertencem à classe $cal(P)$.
]

== Classe $cal(P)$

#align(horizon)[
  Um *problema de decisão* é um problema que tem como resposta *sim* ou *não*. Tal
  problema pertence à classe $cal(P)$ se existe um algoritmo *determinístico* que
  solucione qualquer instância do problema em *tempo polinomial*.
]

== Classe $cal(N P)$

#align(horizon)[
  Um problema de decisão pertence à classe $cal(N P)$ se existe um *algoritmo em
    tempo polinomial que _verifique_ uma solução proposta (certificado)* para
  qualquer instância com resposta "sim".

  #v(1em)

  É trivial estabelecer que $cal(P) subset.eq cal(N P)$.
]

== Exemplos de Problemas $cal(P)$ e $cal(N P)$

#align(horizon)[
  #text(size: 14pt)[
    - Classe $cal(P)$ (problemas de decisão):
      - Busca de elemento ("$x$ está no _array_?")
      - Conectividade em grafos ("Existe caminho entre $u$ e $v$?")
      - Existência de caminho Euleriano

    - Classe $cal(N P)$ (problemas de decisão):
      - Decisão de fatoração de inteiros ("$N$ tem fator $1 < d <= k$?")
      - Existência de ciclo Hamiltoniano
      - Problema do Caixeiro-Viajante (forma de decisão)
  ]
]

== $cal(P)$ vs $cal(N P)$

#text(size: 9.8pt)[
  #table(
    columns: 3,
    align: left + horizon,
    table.header([], [*$cal(P)$*], [*$cal(N P)$*]),
    [*Solvabilidade*],
    [Solucionável eficientemente em tempo polinomial.],
    [Verificação eficiente, mas a solução pode não ser encontrada eficientemente.],

    [*Complexidade de Tempo*],
    [Algoritmos de tempo polinomial são conhecidos.],
    [Algoritmos de verificação eficiente são conhecidos, mas algoritmos eficientes
      para a solução não são garantidos.],

    [*Natureza das Soluções*],
    [As soluções podem ser encontradas eficientemente.],
    [As soluções, uma vez propostas, podem ser verificadas eficientemente.],

    [*Relação Conhecida*],
    [$cal(P)$ é um subconjunto de $cal(N P)$.],
    [Não se sabe se $cal(P) = cal(N P)$ (ou $cal(P) subset cal(N P)$).],
  )
]

== $cal(P)$ vs $cal(N P)$

#align(horizon + center)[#image("../images/p_vs_np.png")]

== $cal(N P)$-completos

#align(horizon)[
  Um problema $cal(N P)$-completo é um problema em $cal(N P)$ que é *tão difícil
    quanto qualquer outro problema em $cal(N P)$*. Se um problema $cal(N P)$-completo
  puder ser resolvido em tempo polinomial, então *todos os problemas em $cal(N P)$*
  também podem ser resolvidos em tempo polinomial (ou seja, $cal(P) = cal(N P)$).
]

== Satisfatibilidade Booleana (SAT)

#align(horizon)[
  O problema de satisfatibilidade booleana (SAT) busca determinar se uma *fórmula
    proposicional pode ser tornada verdadeira* por meio de uma atribuição adequada
  ("solução") de valores de verdade para suas variáveis.

  $ (a or not b or c) and (not a or d or not e) and (b or not c or e) $

  onde $a, b, c, d, e$ são variáveis booleanas, e $and$ (`AND`), $or$ (`OR`) e
  $not$ (`NOT`) são operadores booleanos.

  #pagebreak()

  #v(1em)

  Embora seja fácil verificar se uma determinada atribuição torna a fórmula
  verdadeira, não se conhece nenhum algoritmo em *tempo polinomial* para
  encontrar uma atribuição satisfatória no pior caso.

  #v(1em)

  #link(
    "https://en.wikipedia.org/wiki/Cook%E2%80%93Levin_theorem",
  )[Cook e Levin provaram]
  que todo problema de fácil verificação pode ser resolvido tão rapidamente quanto
  o SAT, que, por isso, é NP-completo.
]

== $cal(N P)$-difíceis

#align(horizon)[
  Um problema $cal(N P)$-difícil é um problema para o qual todo problema em
  $cal(N P)$ pode ser reduzido em tempo polinomial.

  #v(1em)

  Problemas $cal(N P)$-difíceis não precisam ser problemas de decisão (nem estar
  em $cal(N P)$). Se um problema $cal(N P)$-difícil que também esteja em $cal(N P)$
  for resolvido em tempo polinomial, então $cal(P) = cal(N P)$.
]

== $cal(P)$ vs $cal(N P)$-completo e $cal(N P)$-difícil

#align(horizon + center)[#image("../images/P_np_np-complete_np-hard.svg")]

== $cal(P)$ vs $cal(N P)$-completo e $cal(N P)$-difícil

#align(horizon)[
  - $cal(N P)$-completo:
    - Problema do Caixeiro-Viajante na forma de decisão: "Existe um ciclo
      Hamiltoniano de custo menor ou igual a $X$?"

  - $cal(N P)$-difícil:
    - Problema do Caixeiro-Viajante na forma de otimização: "Qual é o ciclo
      Hamiltoniano de custo mínimo?"
]

== Parte Prática (C)

#text(size: 14pt)[
  #align(horizon)[
    #link(
      "https://en.wikipedia.org/wiki/Knapsack_problem",
    )[*Problema da Mochila (_Knapsack Problem_)*]

    Você é um aventureiro e encontrou uma caverna cheia de tesouros. No entanto, sua
    mochila tem uma capacidade limitada e você precisa decidir quais itens levar
    para maximizar o valor total, sem exceder a capacidade da mochila.

    Você tem uma lista de `n` itens, onde cada item `i` tem:

    - *Valor*: $v[i]$ (em ouro)
    - *Peso*: $w[i]$ (em quilogramas)

    A capacidade da sua mochila é $W$ (em quilogramas).

    #pagebreak()

    - Escrever um algoritmo que determine o subconjunto de itens que maximiza o valor
      total na mochila sem exceder o peso total $W$.

    - Escrever um algoritmo que, dados os itens, a capacidade $W$ e um valor-alvo
      $V$, determine se existe um subconjunto de itens com peso total no máximo $W$
      e valor total pelo menos $V$ (forma de decisão).
  ]
]
