#import "../common.typ": pseudocode-list, raw-render

= Algoritmos de Busca

==

#align(horizon + center)[#image(
  "../images/search_algorithms_meme.png",
  width: 100%,
)]

== O que é um Algoritmo de Busca?

#align(horizon)[
  Um *algoritmo de busca* é uma sequência de instruções que permite encontrar um
  determinado elemento dentro de uma estrutura de dados. É fundamental em ciência da
  computação, pois otimiza o acesso e a manipulação de dados.
]

== Por que Estudar Algoritmos de Busca?

#align(horizon)[
  - *Eficiência*: Algoritmos de busca eficientes economizam tempo e recursos.
  - *Fundamentos*: São a base para algoritmos mais complexos e estruturas de dados.
  - *Aplicações Práticas*: Usados em bancos de dados, sistemas operacionais,
    inteligência artificial, entre outros.
]

== Tipos de Algoritmos de Busca

#align(horizon)[
  - *Busca Linear* (_Linear Search_)
  - *Busca Binária* (_Binary Search_)
  - *Busca em Grafos*:
    - *Busca em Largura* (_Breadth-First Search - BFS_)
    - *Busca em Profundidade* (_Depth-First Search - DFS_)
]

== Busca Linear

=== Conceito

#align(horizon)[
  A *busca linear* é o algoritmo mais simples de busca. Ela percorre cada elemento
  da estrutura de dados até encontrar o elemento desejado ou até o final da estrutura.
]

#pagebreak()

=== Características da Busca Linear

#align(horizon)[
  - *Simples de Implementar*
  - *_Não_ Requer Estrutura Ordenada*
  - *Complexidade de Tempo*: $O(n)$, onde $n$ é o número de elementos.
]

#pagebreak()

=== Pseudoalgoritmo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [Busca Linear],
    text(size: 12pt)[
      #pseudocode-list(
        title: smallcaps[dada uma lista $A$ de $n$ elementos com valores $A_0, dots A_(n-1)$, e valor-alvo $T$:],
      )[
        + *para* $i$ de $0$ até $n - 1$:
          + *se* $A_i = T$:
            + *retornar* $i$
        + *retornar* _nulo_
      ]
    ],
  ) <linear-search>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 14pt)[
    ```c
    int busca_linear(int arr[], int n, int x) {
        for (int i = 0; i < n; i++) {
            if (arr[i] == x)
                // Elemento encontrado na posição i
                return i;
        }
        return -1;  // Elemento não encontrado
    }
    ```
  ]
]

#pagebreak()

=== Análise da Complexidade

#align(horizon)[
  - *Melhor Caso*: O elemento está na primeira posição; $O(1)$.
  - *Pior Caso*: O elemento está na última posição ou não está presente; $O(n)$.
  - *Caso Médio*: Em média, percorre metade dos elementos; $1/2 O(n) = O(n)$.
]

== Busca Binária

#align(horizon)[
  A *busca binária* é um algoritmo eficiente para encontrar um elemento em uma lista
  ordenada, reduzindo o espaço de busca pela metade a cada iteração.
]

#pagebreak()

=== Características da Busca Binária

#align(horizon)[
  - *Requer Estrutura Ordenada*
  - *Complexidade de Tempo*: $O(log n)$
  - *Mais Eficiente que a Busca Linear em Grandes Conjuntos de Dados*
]

#pagebreak()

=== Pseudoalgoritmo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [Busca Binária],
    text(size: 9pt)[
      #pseudocode-list(
        title: smallcaps[dada uma lista _ordenada_ $A$ de $n$ elementos com valores $A_0, dots A_(n-1)$, e valor-alvo $T$:],
      )[
        + $L := 0$; $R := n-1$.
        + *enquanto* $L <= R$:
          + $m := floor((L+R) / 2)$
          + *se* $A_m < T$:
            + $L := m+1$
          + *senão se* $A_m > T$:
            + $R := m-1$
          + *senão*:
            + *retornar* $m$
        + *retornar* _nulo_
      ]
    ],
  ) <binary-search>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 12pt)[
    ```c
    int busca_binaria(int arr[], int n, int x) {
        int inicio = 0, fim = n - 1;
        while (inicio <= fim) {
            int meio = inicio + (fim - inicio) / 2;
            if (arr[meio] == x)
            // Elemento encontrado
                return meio;
            if (arr[meio] < x)
                inicio = meio + 1;
            else
                fim = meio - 1;
        }
        // Elemento não encontrado
        return -1;
    }
    ```
  ]
]

#pagebreak()

=== Análise da Complexidade

#align(horizon)[
  - A cada iteração, o algoritmo reduz o espaço de busca pela metade.
  - *Complexidade de Tempo*: $O(log n)$
  - *Eficiência*: Muito mais rápido que a busca linear em grandes conjuntos de dados.
]

#pagebreak()

=== E se tivermos $k > 1$ pivôs?

#align(horizon)[
  #text(size: 14pt)[
    Em cada passo:

    - Divide o _array_ em $k+1$ partições
    - O espaço de busca é reduzido para $n / (k+1)$
    - As comparações aumentam de $1$ para $k$

    Total de comparações:

    - Total de iterações: $log_(k+1) n$
    - Total de comparações: $k dot.c log_(k+1) n$

    Complexidade:

    - $O (k dot.c (log n) / (log(k+1))) = O(log n)$
  ]
]

== Busca em Grafos

=== Tipos de Busca em Grafos

#align(horizon)[
  - *Busca em Largura* (_Breadth-First Search - BFS_)
  - *Busca em Profundidade* (_Depth-First Search - DFS_)
]

#pagebreak()

=== Aplicações

#align(horizon)[
  - *Encontrar Caminhos*: Entre dois vértices em um grafo.
  - *Verificar Conectividade*: Se todos os vértices são alcançáveis.
  - *Detecção de Ciclos*: Em grafos direcionados e não direcionados.
]

== Busca em Largura (BFS)

=== Conceito

#align(horizon)[
  A *busca em largura* explora um grafo visitando todos os vértices na mesma camada
  de distância da origem antes de passar para a próxima camada.
]

#pagebreak()

=== Características da BFS

#align(horizon)[
  - *Usa Fila (_Queue_)*
  - *Garante o Caminho Mais Curto em Grafos Não Ponderados*
  - *Complexidade de Tempo*: $O(V + E)$ com listas de adjacência ($O(V^2)$ com matriz de adjacência), onde $V$ é o número de vértices e $E$ é o número de arestas.
]

#pagebreak()

=== Pseudoalgoritmo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [Busca em Largura],
    text(size: 8pt)[
      #pseudocode-list(
        title: smallcaps[dado um grafo $G$, um vértice raiz _raiz_, e valor-alvo $T$:],
      )[
        + $Q := "fila"$
        + _raiz_.explorado $:= "verdadeiro"$
        + $Q$.enfileirar(_raiz_)
        + *enquanto* $!Q$.vazia():
          + $v := Q$.desenfileirar()
          + *se* $v = T$
            + *retornar* $v$
          + *para* todas as arestas de $v$ para $w$ *em* $G$.arestasAdjacentes(v):
            + *se* $!w$.explorado:
              + $w$.explorado $:= "verdadeiro"$
              + $w$.pai $:= v$
              + $Q$.enfileirar($w$)
        + *retornar* _nulo_
      ]
    ],
  ) <breadth-first-search>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 7pt)[
    ```c
    int bfs(int grafo[][MAX], int inicio, int n, int alvo) {
        int visitado[MAX] = {0};
        int fila[MAX], frente = 0, traseira = 0;

        visitado[inicio] = 1;
        fila[traseira++] = inicio;

        while (frente < traseira) {
            int atual = fila[frente++];
            if (atual == alvo)
                return atual;

            for (int i = 0; i < n; i++) {
                if (grafo[atual][i] && !visitado[i]) {
                    visitado[i] = 1;
                    fila[traseira++] = i;
                }
            }
        }
        return -1;
    }
    ```
  ]
  #text(size: 10pt)[
    Nota: usando matriz de adjacência o tempo é $O(V^2)$; com lista de adjacência é $O(V + E)$.
  ]
]

#pagebreak()

=== Ilustração da BFS

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      digraph BFS {
        rankdir=TB;
        node [shape=circle, style=filled, color=lightgrey];

        // Definição dos nós e suas labels
        A [label="A\n(1)"];
        B [label="B\n(2)"];
        C [label="C\n(3)"];
        D [label="D\n(4)"];
        E [label="E\n(5)"];
        F [label="F\n(6)"];
        G [label="G\n(7)"];
        H [label="H\n(8)"];

        // Definição das arestas
        A -> {B; C};
        B -> {D; E};
        C -> {F; G};
        E -> H;
      }
      ```,
      width: 37%,
    ),
    caption: "Ilustração da BFS em um dígrafo com os vértices numerados pela ordem de visitação",
  )
]

== Busca em Profundidade (DFS)

=== Conceito

#align(horizon)[
  A *busca em profundidade* explora o grafo o mais profundo possível antes de retroceder.
]

#pagebreak()

=== Características da DFS

#align(horizon)[
  - *Usa Pilha (_Stack_)* (pode ser implementada recursivamente)
  - *Não Garante o Caminho Mais Curto*
  - *Complexidade de Tempo*: $O(V + E)$ com listas de adjacência ($O(V^2)$ com matriz de adjacência)
]

#pagebreak()

=== Pseudoalgoritmo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [Busca em Profundidade],
    text(size: 10pt)[
      #pseudocode-list(
        title: smallcaps[dado um grafo $G$, um vértice $v$, e valor-alvo $T$:],
      )[
        + $v$.descoberto $:= "verdadeiro"$
        + *se* $v = T$
          + *retornar* $v$
        + *para* todas as arestas de $v$ para $w$ *em* $G$.arestasAdjacentes(v):
          + *se* $!w$.descoberto:
            + $r := "DFS"(G, w, T)$
            + *se* $r != "nulo"$:
              + *retornar* $r$
        + *retornar* _nulo_
      ]
    ],
  ) <depth-first-search>
]

#pagebreak()

=== Exemplo em C (Recursivo)

#align(horizon)[
  #text(size: 10.5pt)[
    ```c
    int dfs(int grafo[][MAX], int atual, int visitado[], int n, int alvo) {
        if (atual == alvo)
            return atual;
        visitado[atual] = 1;

        for (int i = 0; i < n; i++) {
            if (grafo[atual][i] && !visitado[i]) {
                int encontrado = dfs(grafo, i, visitado, n, alvo);
                if (encontrado != -1)
                    return encontrado;
            }
        }
        return -1;
    }
    ```
  ]
  #text(size: 9pt)[
    Nota: usando matriz de adjacência o tempo é $O(V^2)$; com lista de adjacência é $O(V + E)$.
  ]
]

#pagebreak()

=== Ilustração da DFS

#align(horizon + center)[
  #figure(
    raw-render(
      ```dot
      digraph DFS {
        rankdir=TB;
        node [shape=circle, style=filled, color=lightgrey];

        // Definição dos nós e suas labels
        A [label="A\n(1)"];
        B [label="B\n(2)"];
        C [label="C\n(6)"];
        D [label="D\n(3)"];
        E [label="E\n(4)"];
        F [label="F\n(7)"];
        G [label="G\n(8)"];
        H [label="H\n(5)"];

        // Definição das arestas
        A -> {B; C};
        B -> {D; E};
        C -> {F; G};
        E -> H;
      }
      ```,
      width: 37%,
    ),
    caption: "Ilustração da DFS em um dígrafo com os vértices numerados pela ordem de visitação",
  )
]

== Comparação entre BFS e DFS

#align(horizon)[
  #text(size: 12pt)[
    #table(
      columns: 3,
      align: left + horizon,
      table.header([*Característica*], [*BFS*], [*DFS*]),
      [*Estrutura de Dados*], [Fila (_Queue_)], [Pilha (_Stack_)],
      [*Uso de Memória*],
      [$O(V)$ no pior caso (largura da fronteira)],
      [$O(V)$ no pior caso (profundidade do caminho atual)],

      [*Caminho Mais Curto*],
      [Sim (em grafos não ponderados)],
      [Não necessariamente],

      [*Completo*], [Sim], [Sim],
      [*Aplicações*],
      [Caminho mais curto, nível dos nós],
      [Detecção de ciclos, ordenação topológica],
    )
  ]
]
