#import "../common.typ": pseudocode-list

= Algoritmos de Ordenação

==

#align(horizon + center)[
  #image(
    "../images/sorting_algorithms_meme.jpg",
    width: 60%,
  )
]

== Introdução

#align(horizon)[
  *Algoritmos de ordenação* são algoritmos que colocam elementos de uma lista em uma certa ordem.
  As ordens mais frequentemente usadas são ordem numérica e ordem lexicográfica.

  A ordenação é importante porque:

  - Organiza os dados para torná-los mais utilizáveis.
  - Otimiza a eficiência de outros algoritmos que requerem dados ordenados.
  - Facilita a busca e a representação de dados.
]

== Tipos de Algoritmos de Ordenação

#align(horizon)[
  #text(size: 14pt)[
    Os algoritmos de ordenação podem ser classificados com base em vários fatores:

    - *Baseados em comparação vs. Não comparação*: Se os elementos são comparados
      para determinar sua ordem.
    - *Estável vs. Instável*: Se elementos equivalentes mantêm sua ordem relativa
      original.
    - *Complexidade de Tempo*: Como o tempo de execução aumenta com o número de elementos.
    - *Complexidade de Espaço*: A quantidade de memória necessária além dos dados de entrada.
  ]
]

== Estável vs. Instável

#align(horizon + center)[
  #image(
    "../images/sort_stable_vs_unstable.png",
    width: 100%,
  )
]

== Algoritmos de Ordenação Comuns

#align(horizon)[
  - *_Bubble Sort_*
  - *_Selection Sort_*
  - *_Insertion Sort_*
  - *_Merge Sort_*
  - *_Quick Sort_*
  - *_Heap Sort_*
  - *_Counting Sort_*
  - *_Radix Sort_*
]

== _Bubble Sort_

#align(horizon)[
  *_Bubble Sort_* é um algoritmo simples baseado em comparação onde
  cada par de elementos adjacentes é comparado,
  e os elementos são trocados se estiverem na ordem errada.
  Este processo é repetido até que nenhuma troca seja necessária.

  É chamado de "bolha" porque elementos menores "sobem" para
  o topo da lista.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Compare cada par de itens adjacentes.
  2. Troque-os se estiverem na ordem errada.
  3. Repita os passos 1 e 2 para todos os elementos.
  4. Continue o processo até que uma passagem complete sem trocas.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Bubble Sort_],
    text(size: 12pt)[
      #pseudocode-list(title: smallcaps[Dado um _array_ $A$ de $n$ elementos:])[
        + *para* $i$ de $0$ até $n - 2$:
          + $"trocou" := "falso"$
          + *para* $j$ de $0$ até $n - i - 2$:
            + *se* $A[j] > A[j + 1]$:
              + troque $A[j]$ e $A[j + 1]$
              + $"trocou" := "verdadeiro"$
          + *se* *não* $"trocou"$:
            + *interromper*
      ]
    ],
  ) <bubble-sort>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 10pt)[
    ```c
    void bubble_sort(int arr[], int n) {
        for (int i = 0; i < n - 1; i++) {
            bool swapped = false;
            // Os últimos i elementos já estão na posição correta
            for (int j = 0; j < n - i - 1; j++) {
                if (arr[j] > arr[j + 1]) {
                    // Troca arr[j] e arr[j + 1]
                    int temp = arr[j];
                    arr[j] = arr[j + 1];
                    arr[j + 1] = temp;
                    swapped = true;
                }
            }
            if (!swapped) break;
        }
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*:
    - Melhor Caso: $O(n)$ (quando o _array_ já está ordenado)
    - Caso Médio: $O(n^2)$
    - Pior Caso: $O(n^2)$
  - *Complexidade de Espaço*: $O(1)$ (ordenamento _in-place_)
  - *Estabilidade*: Estável (elementos iguais mantêm sua ordem relativa)
]

== _Selection Sort_

#align(horizon)[
  *_Selection Sort_* divide a lista de entrada em duas partes:
  uma sublista de elementos ordenados construída da esquerda para a direita,
  e uma sublista dos elementos restantes não ordenados.
  Repetidamente seleciona o menor (ou maior) elemento da sublista não ordenada,
  trocando-o com o elemento não ordenado mais à esquerda.

  O processo continua movendo os limites da sublista um elemento à direita.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Defina o primeiro elemento não ordenado como o mínimo.
  2. Compare este mínimo com o próximo elemento.
  3. Se o próximo elemento for menor, defina-o como o novo mínimo.
  4. Continue até o final do _array_.
  5. Troque o mínimo com a primeira posição não ordenada.
  6. Mova o limite um elemento à direita.
  7. Repita até que o _array_ esteja ordenado.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Selection Sort_],
    text(size: 12pt)[
      #pseudocode-list(title: smallcaps[Dado um _array_ $A$ de $n$ elementos:])[
        + *para* $i$ de $0$ até $n - 2$:
          + $"minIdx" := i$
          + *para* $j$ de $i + 1$ até $n - 1$:
            + *se* $A[j] < A["minIdx"]$:
              + $"minIdx" := j$
          + troque $A[i]$ e $A["minIdx"]$
      ]
    ],
  ) <selection-sort>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 13pt)[
    ```c
    void selection_sort(int arr[], int n) {
        for (int i = 0; i < n - 1; i++) {
            int min_idx = i;
            for (int j = i + 1; j < n; j++) {
                if (arr[j] < arr[min_idx])
                    min_idx = j;
            }
            // Troca o menor elemento encontrado com
            // o primeiro elemento não ordenado
            int temp = arr[min_idx];
            arr[min_idx] = arr[i];
            arr[i] = temp;
        }
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*:
    - Melhor Caso: $O(n^2)$
    - Caso Médio: $O(n^2)$
    - Pior Caso: $O(n^2)$
  - *Complexidade de Espaço*: $O(1)$
  - *Estabilidade*: Instável (elementos iguais podem não manter sua ordem relativa)
]

== _Insertion Sort_

#align(horizon)[
  *_Insertion Sort_* constrói o _array_ ordenado final um elemento de cada vez.
  Assume que o primeiro elemento já está ordenado,
  então insere cada elemento subsequente na posição correta em relação
  à porção ordenada.

  É semelhante à forma como as pessoas organizam cartas em um jogo de baralho.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Comece pelo segundo elemento (índice $1$).
  2. Compare o elemento atual com os elementos na porção ordenada.
  3. Desloque todos os elementos maiores na porção ordenada uma posição à direita.
  4. Insira o elemento atual em sua posição correta.
  5. Repita até que o _array_ esteja ordenado.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Insertion Sort_],
    text(size: 12pt)[
      #pseudocode-list(title: smallcaps[Dado um _array_ $A$ de $n$ elementos:])[
        + *para* $i$ de $1$ até $n - 1$:
          + $"key" := A[i]$
          + $j := i - 1$
          + *enquanto* $j >= 0$ *e* $A[j] > "key"$:
            + $A[j + 1] := A[j]$
            + $j := j - 1$
          + $A[j + 1] := "key"$
      ]
    ],
  ) <insertion-sort>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 11pt)[
    ```c
    void insertion_sort(int arr[], int n) {
        for (int i = 1; i < n; i++) {
            int key = arr[i];
            int j = i - 1;

            // Move elementos de arr[0..i-1],
            // que são maiores que key,
            // para uma posição à frente
            // de sua posição atual
            while (j >= 0 && arr[j] > key) {
                arr[j + 1] = arr[j];
                j = j - 1;
            }
            arr[j + 1] = key;
        }
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*:
    - Melhor Caso: $O(n)$ (quando o _array_ já está ordenado)
    - Caso Médio: $O(n^2)$
    - Pior Caso: $O(n^2)$
  - *Complexidade de Espaço*: $O(1)$
  - *Estabilidade*: Estável
]

== _Merge Sort_

#align(horizon)[
  *_Merge Sort_* é um algoritmo de divisão e conquista que divide o _array_ ao meio,
  ordena cada metade e, em seguida, mescla-as de volta.

  É eficiente e tem um tempo de execução garantido de $O(n log n)$.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Se o _array_ tiver comprimento $0$ ou $1$, já está ordenado.
  2. Divida o _array_ em duas metades.
  3. Ordene recursivamente cada metade.
  4. Mescle as duas metades ordenadas em um _array_ ordenado.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Merge Sort_],
    text(size: 12pt)[
      #pseudocode-list(
        title: smallcaps[Função merge_sort(_array_ A, left, right):],
      )[
        + *se* $"left" < "right"$:
          + $"mid" := floor(("left" + "right") / 2)$
          + $"merge_sort"(A, "left", "mid")$
          + $"merge_sort"(A, "mid" + 1, "right")$
          + $"merge"(A, "left", "mid", "right")$
      ]
    ],
  ) <merge-sort>
]

#pagebreak()

=== Função `merge`

#align(horizon)[
  A função `merge` combina dois _subarrays_ ordenados em um _array_ ordenado.

  - _Subarray_ esquerdo: $A["left".."mid"]$
  - _Subarray_ direito: $A["mid"+1.."right"]$
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 6pt)[
    ```c
    void merge(int arr[], int l, int m, int r) {
        int n1 = m - l + 1;
        int n2 = r - m;
        // Cria arrays temporários
        int L[n1], R[n2];
        // Copia os dados para os arrays temporários L[] e R[]
        for (int i = 0; i < n1; i++)
            L[i] = arr[l + i];
        for (int j = 0; j < n2; j++)
            R[j] = arr[m + 1 + j];
        // Mescla os arrays temporários de volta em arr[l..r]
        int i = 0, j = 0, k = l;
        while (i < n1 && j < n2) {
            if (L[i] <= R[j]) {
                arr[k++] = L[i++];
            } else {
                arr[k++] = R[j++];
            }
        }
        // Copia os elementos restantes de L[], se houver
        while (i < n1)
            arr[k++] = L[i++];
        // Copia os elementos restantes de R[], se houver
        while (j < n2)
            arr[k++] = R[j++];
    }
    ```
  ]
]

#pagebreak()

#align(horizon)[
  #text(size: 12pt)[
    ```c
    void merge_sort(int arr[], int l, int r) {
        if (l < r) {
            int m = l + (r - l) / 2;
            merge_sort(arr, l, m);
            merge_sort(arr, m + 1, r);
            merge(arr, l, m, r);
        }
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*:
    - Melhor Caso: $O(n log n)$
    - Caso Médio: $O(n log n)$
    - Pior Caso: $O(n log n)$
  - *Complexidade de Espaço*: $O(n)$ (devido aos _arrays_ auxiliares)
  - *Estabilidade*: Estável
]

== _Quick Sort_

#align(horizon)[
  *_Quick Sort_* é um algoritmo de divisão e conquista que seleciona um elemento *pivô*
  e particiona o _array_ em torno do pivô,
  de modo que elementos menores que o pivô fiquem à esquerda,
  e elementos maiores fiquem à direita.

  Em seguida, ordena recursivamente os _subarrays_ em ambos os lados do pivô.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Escolha um elemento pivô.
  2. Particione o _array_ em dois _subarrays_:
    - Elementos menores que o pivô.
    - Elementos maiores que o pivô.
  3. Aplique recursivamente os passos acima aos _subarrays_.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Quick Sort_],
    text(size: 12pt)[
      #pseudocode-list(
        title: smallcaps[Função quick_sort(_array_ A, low, high):],
      )[
        + *se* $"low" < "high"$:
          + $"pi" := "partition"(A, "low", "high")$
          + $"quick_sort"(A, "low", "pi" - 1)$
          + $"quick_sort"(A, "pi" + 1, "high")$
      ]
    ],
  ) <quick-sort>
]

#pagebreak()

=== Função `partition`

#align(horizon)[
  A função `partition` rearranja o _array_ de modo que:

  - Todos os elementos menores que o pivô venham antes dele.
  - Todos os elementos maiores que o pivô venham após ele.
  - O pivô está em sua posição final ordenada.

  Ela retorna o índice do pivô.
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 9pt)[
    ```c
    int partition(int arr[], int low, int high) {
        int pivot = arr[high]; // pivô
        int i = low - 1;       // Índice do menor elemento

        for (int j = low; j <= high - 1; j++) {
            // Se o elemento atual é menor ou igual ao pivô
            if (arr[j] <= pivot) {
                i++;    // incrementa o índice do menor elemento
                int temp = arr[i];
                arr[i] = arr[j];
                arr[j] = temp;
            }
        }
        // Troca arr[i + 1] e arr[high] (ou pivô)
        int temp = arr[i + 1];
        arr[i + 1] = arr[high];
        arr[high] = temp;

        return i + 1;
    }
    ```
  ]
]

#pagebreak()

#align(horizon)[
  #text(size: 14pt)[
    ```c
    void quick_sort(int arr[], int low, int high) {
        if (low < high) {
            int pi = partition(arr, low, high);

            // Separa a ordenação dos elementos antes
            // e depois da partição
            quick_sort(arr, low, pi - 1);
            quick_sort(arr, pi + 1, high);
        }
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*:
    - Melhor Caso: $O(n log n)$
    - Caso Médio: $O(n log n)$
    - Pior Caso: $O(n^2)$
      (quando o menor ou maior elemento é sempre escolhido como pivô)
  - *Complexidade de Espaço*: $O(log n)$ médio, $O(n)$ pior caso (pilha de recursão)
  - *Estabilidade*: Instável
]

== _Heap Sort_

#align(horizon)[
  *_Heap Sort_* envolve construir um `max heap` a partir dos dados de entrada,
  e então repetidamente extrair o elemento máximo do _heap_
  e reconstruir o _heap_.

  Utiliza as propriedades de uma estrutura de dados _heap_ para ordenar elementos.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Construa um `max heap` a partir dos dados de entrada.
  2. Troque a raiz (valor máximo) do _heap_ com o último elemento.
  3. Reduza o tamanho do _heap_ em um.
  4. Aplique `heapify` ao elemento raiz para obter novamente o maior elemento na raiz.
  5. Repita os passos 2 a 4 enquanto o tamanho do _heap_ for maior que 1.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Heap Sort_],
    text(size: 12pt)[
      #pseudocode-list(title: smallcaps[Função heap_sort(_array_ A, n):])[
        + *para* $i$ de $floor(n / 2) - 1$ decrescendo até $0$:
          + $"heapify"(A, n, i)$
        + *para* $i$ de $n - 1$ decrescendo até $1$:
          + troque $A[0]$ e $A[i]$
          + $"heapify"(A, i, 0)$
      ]
    ],
  ) <heap-sort>
]

#pagebreak()

=== Função `heapify`

#align(horizon)[
  A função `heapify` garante que a subárvore enraizada no índice $i$ satisfaça
  a propriedade de _max heap_.

  - Se os filhos do nó $i$ forem _max heaps_
    mas o nó $i$ pode ser menor que seus filhos.
  - Troque o nó $i$ com seu maior filho.
  - Recursivamente aplique `heapify` na subárvore afetada.
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 9pt)[
    ```c
    void heapify(int arr[], int n, int i) {
        int largest = i;   // Inicializa largest como raiz
        int l = 2 * i + 1; // esquerda = 2*i + 1
        int r = 2 * i + 2; // direita = 2*i + 2
        // Se o filho esquerdo é maior que a raiz
        if (l < n && arr[l] > arr[largest])
            largest = l;
        // Se o filho direito é maior que largest até agora
        if (r < n && arr[r] > arr[largest])
            largest = r;
        // Se largest não é a raiz
        if (largest != i) {
            int swap = arr[i];
            arr[i] = arr[largest];
            arr[largest] = swap;
            // Aplica heapify recursivamente na subárvore afetada
            heapify(arr, n, largest);
        }
    }
    ```
  ]
]

#pagebreak()

#align(horizon)[
  #text(size: 12pt)[
    ```c
    void heap_sort(int arr[], int n) {
        // Constrói o heap (rearranja o array)
        for (int i = n / 2 - 1; i >= 0; i--)
            heapify(arr, n, i);

        // Um a um extrai um elemento do heap
        for (int i = n - 1; i > 0; i--) {
            // Move a raiz atual para o fim
            int temp = arr[0];
            arr[0] = arr[i];
            arr[i] = temp;

            // chama max heapify no heap reduzido
            heapify(arr, i, 0);
        }
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*:
    - Melhor Caso: $O(n log n)$
    - Caso Médio: $O(n log n)$
    - Pior Caso: $O(n log n)$
  - *Complexidade de Espaço*: $O(1)$ iterativo ($O(log n)$ na pilha com `heapify` recursivo)
  - *Estabilidade*: Instável
]

== _Counting Sort_

#align(horizon)[
  *_Counting Sort_* é um algoritmo de ordenação de inteiros que opera contando
  o número de objetos que possuem valores de chave distintos (tipo um _hashing_).
  Não é uma ordenação por comparação e tem um tempo de execução de $O(n + k)$ onde $k$
  é o intervalo dos dados de entrada.

  É eficiente quando o intervalo dos dados de entrada não é significativamente maior
  que o número de objetos a serem ordenados.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Encontre o elemento máximo no _array_.
  2. Inicialize um _array_ de contagem de tamanho ($max + 1$) com zeros.
  3. Armazene a contagem de cada elemento em seu índice respectivo.
  4. Modifique o _array_ de contagem adicionando as contagens anteriores.
  5. Construa o _array_ de saída colocando os elementos em suas posições corretas.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [_Counting Sort_],
    text(size: 10pt)[
      #pseudocode-list(title: smallcaps[Dado um _array_ $A$ de $n$ elementos:])[
        + $max := "find_max"(A)$
        + inicialize o _array_ de contagem $C[0..max]$
        + *para* cada elemento em $A$:
          + $C["elemento"] := C["elemento"] + 1$
        + *para* $i$ de $1$ até $max$:
          + $C[i] := C[i] + C[i - 1]$
        + *para* $i$ de $n - 1$ decrescendo até $0$:
          + $"saída"[C[A[i]] - 1] := A[i]$
          + $C[A[i]] := C[A[i]] - 1$
        + copie o _array_ de saída para $A$
      ]
    ],
  ) <counting-sort>
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 5.8pt)[
    ```c
    void counting_sort(int arr[], int n) {
        int output[n];
        int max = arr[0];
        // Encontra o maior elemento no array
        for (int i = 1; i < n; i++) {
            if (arr[i] > max)
                max = arr[i];
        }
        int count[max + 1];
        // Inicializa o array de contagem com zeros
        for (int i = 0; i <= max; ++i)
            count[i] = 0;
        // Armazena a contagem de cada elemento
        for (int i = 0; i < n; i++)
            count[arr[i]]++;
        // Armazena a contagem cumulativa
        for (int i = 1; i <= max; i++)
            count[i] += count[i - 1];
        // Encontra o índice de cada elemento do array original no array de contagem e
        // coloca os elementos no array de saída
        for (int i = n - 1; i >= 0; i--) {
            output[count[arr[i]] - 1] = arr[i];
            count[arr[i]]--;
        }
        // Copia os elementos ordenados para o array original
        for (int i = 0; i < n; i++)
            arr[i] = output[i];
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*: $O(n + k)$ onde $k$ é o intervalo dos valores de entrada ($max + 1$ para inteiros não negativos).
  - *Complexidade de Espaço*: $O(n + k)$
  - *Estabilidade*: Estável
  - *Limitação*: A implementação mostrada assume inteiros não negativos (negativos exigem deslocamento) e funciona melhor quando $k$ não é significativamente maior que $n$.
]

== _Radix Sort_

#align(horizon)[
  *_Radix Sort_* é um algoritmo de ordenação não por comparação que ordena dados
  com chaves inteiras agrupando chaves por dígitos individuais que compartilham
  a mesma posição significativa e valor.

  Ele usa _Counting Sort_ como uma sub-rotina para ordenar elementos.
]

#pagebreak()

=== Passos do Algoritmo

#align(horizon)[
  1. Encontre o número máximo para saber o número de dígitos.
  2. Faça `counting_sort` para cada dígito, começando do dígito menos significativo
    para o mais significativo.
]

#pagebreak()

=== Pseudocódigo

#align(horizon)[
  #figure(
    kind: "algorithm",
    supplement: [Algoritmo],
    caption: [Radix Sort],
    text(size: 12pt)[
      #pseudocode-list(title: smallcaps[Função radix_sort(_array_ A, n):])[
        + $max := "find_max"(A)$
        + *para* $"exp" := 1$; $floor("max" / "exp") > 0$; $"exp" *= 10$:
          + $"counting_sort_by_digit"(A, n, "exp")$
      ]
    ],
  ) <radix-sort>
]

#pagebreak()

=== Função `counting_sort_by_digit`

#align(horizon)[
  A função `counting_sort_by_digit` ordena o _array_ de acordo
  com o dígito representado por `exp` (expoente).

  - Para $"exp" = 1$, ordena de acordo com o dígito menos significativo.
  - Para $"exp" = 10$, ordena de acordo com o segundo dígito menos significativo.
]

#pagebreak()

=== Exemplo em C

#align(horizon)[
  #text(size: 9pt)[
    ```c
    void counting_sort_by_digit(int arr[], int n, int exp) {
        int output[n];
        int count[10] = {0};
        // Armazena a contagem de ocorrências em count[]
        for (int i = 0; i < n; i++)
            count[(arr[i] / exp) % 10]++;
        // Altera count[i] para que count[i] contenha a posição real
        // deste dígito no array de saída
        for (int i = 1; i < 10; i++)
            count[i] += count[i - 1];
        // Constrói o array de saída
        for (int i = n - 1; i >= 0; i--) {
            output[count[(arr[i] / exp) % 10] - 1] = arr[i];
            count[(arr[i] / exp) % 10]--;
        }
        // Copia o array de saída para arr[], de modo que arr[] agora
        // contenha números ordenados de acordo com o dígito atual
        for (int i = 0; i < n; i++)
            arr[i] = output[i];
    }
    ```
  ]
]

#pagebreak()

#align(horizon)[
  #text(size: 14pt)[
    ```c
    void radix_sort(int arr[], int n) {
        // Encontra o número máximo para saber o número de dígitos
        int max = arr[0];
        for (int i = 1; i < n; i++)
            if (arr[i] > max)
                max = arr[i];

        // Faz counting sort para cada dígito
        for (int exp = 1; max / exp > 0; exp *= 10)
            counting_sort_by_digit(arr, n, exp);
    }
    ```
  ]
]

#pagebreak()

=== Análise de Complexidade

#align(horizon)[
  - *Complexidade de Tempo*: $O(d dot.c (n + b))$
    - $d$: Número de dígitos
    - $b$: Base do sistema numérico (10 para decimal)
  - *Complexidade de Espaço*: $O(n + b)$
  - *Estabilidade*: Estável
  - *Limitação*: A implementação mostrada assume inteiros não negativos e funciona melhor quando $d$ não é significativamente grande.
]

== Comparação de Algoritmos de Ordenação

#align(horizon)[
  #text(size: 7.5pt)[
    #table(
      columns: 7,
      align: left + horizon,
      table.header(
        [*Algoritmo*],
        [*Melhor Caso*],
        [*Caso Médio*],
        [*Pior Caso*],
        [*Espaço*],
        [*Estável*],
        [*Método*],
      ),

      [*_Bubble Sort_*],
      [$O(n)$],
      [$O(n^2)$],
      [$O(n^2)$],
      [$O(1)$],
      [Sim],
      [Troca],

      [*_Selection Sort_*],
      [$O(n^2)$],
      [$O(n^2)$],
      [$O(n^2)$],
      [$O(1)$],
      [Não],
      [Seleção],

      [*_Insertion Sort_*],
      [$O(n)$],
      [$O(n^2)$],
      [$O(n^2)$],
      [$O(1)$],
      [Sim],
      [Inserção],

      [*_Merge Sort_*],
      [$O(n log n)$],
      [$O(n log n)$],
      [$O(n log n)$],
      [$O(n)$],
      [Sim],
      [Intercalação],

      [*_Quick Sort_*],
      [$O(n log n)$],
      [$O(n log n)$],
      [$O(n^2)$],
      [$O(log n)$ / $O(n)$],
      [Não],
      [Partição],

      [*_Heap Sort_*],
      [$O(n log n)$],
      [$O(n log n)$],
      [$O(n log n)$],
      [$O(1)$ / $O(log n)$],
      [Não],
      [Seleção],

      [*_Counting Sort_*],
      [$O(n + k)$],
      [$O(n + k)$],
      [$O(n + k)$],
      [$O(n + k)$],
      [Sim],
      [Contagem],

      [*_Radix Sort_*],
      [$O(d(n + b))$],
      [$O(d(n + b))$],
      [$O(d(n + b))$],
      [$O(n + b)$],
      [Sim],
      [Dígito],
    )
  ]
  #text(size: 7.5pt)[
    Espaço _Quick Sort_: $O(log n)$ médio, $O(n)$ pior caso. _Heap Sort_: $O(1)$ iterativo, $O(log n)$ recursivo. _Counting Sort_: $k$ = intervalo. _Radix Sort_: $d$ = dígitos, $b$ = base.
  ]
]

== Seção Prática (C ou pseudocódigo)

#align(horizon)[
  - *Tarefa*: Implemente um algoritmo de ordenação de sua escolha
    e analise sua complexidade de tempo e espaço.
  - *Tarefa*: Modifique o algoritmo _Quick Sort_ para usar um pivô aleatório
    para melhorar o desempenho em _arrays_ já ordenados.
  - *Tarefa*: Implemente uma versão estável do _Selection Sort_.
]
