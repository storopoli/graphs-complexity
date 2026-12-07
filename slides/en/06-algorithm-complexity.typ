= Identifying Algorithm Complexity

==

#align(horizon + center)[#image(
  "../images/recursion_joker_debugging_meme.jpg",
  width: 80%,
)]

== Introduction

#align(horizon)[
  Complexity analysis is essential for evaluating the *efficiency of algorithms*.
  It helps us predict the behavior of an algorithm as the input size increases,
  which is crucial for *optimization* and choosing the *right algorithm* for a
  specific application.
]

== Big-O Notation

#align(horizon)[
  Big-O notation ($O$) describes an *asymptotic upper bound* on an algorithm's
  resource usage (most commonly its *worst-case runtime*) in terms of the
  *input size $n$*.
]

== Steps to Determine Complexity

#align(horizon)[
  1. *Identify the dominant operations*: Focus on operations that are executed
    repeatedly, such as loops, recursions, and function calls.

  #pagebreak()

  2. *Estimate how many times these operations are executed*: Analyze the depth and
    number of iterations of loops and recursions.

  #pagebreak()

  3. *Ignore non-dominant terms and constants*: In Big-O notation, we ignore constant
    multiplicative factors and lower-order terms.

  #pagebreak()

  4. *Choose the appropriate Big-O notation*: Use the result from the previous steps
    to identify the correct Big-O complexity.
]

#pagebreak()

#align(horizon + center)[#image(
  "../images/recursion_world_burn_meme.jpeg",
  width: 80%,
)]

== Control Structures

#align(horizon)[
  #text(size: 11.5pt)[
    - *Sequential Structures*: constant complexity $O(1)$
    - *Conditional Structures*: constant complexity $O(1)$ (plus the executed branch)
    - *Simple Loop* ($n$ iterations of $O(1)$ work): linear complexity $O(n)$
    - *Nested Loop* ($n times n$ iterations of $O(1)$ work): quadratic complexity $O(n^2)$
    - *Recursion*:
      - *Linear* ($T(n) = T(n-1) + O(1)$): $O(n)$
      - *Divide-and-Conquer*: depends on subproblems and per-level work (e.g., $O(log n)$ Binary Search, $O(n log n)$ Merge Sort)
      - *Exponential* (e.g., naive Fibonacci): $O(2^n)$
  ]
]

== Sequential Structures

#align(horizon)[
  Control structures that do not involve loops or recursion have constant
  complexity $O(1)$.

  ```c
  int x = 5;
  int y = 10;
  int z = x + y;  // O(1)
  ```
]

== Conditional Structures

#align(horizon)[
  Simple conditional structures, such as `if`-`else`, do not affect complexity,
  but the execution of internal blocks should be considered.

  ```c
  if (x > y) {
      z = x - y;  // O(1)
  } else {
      z = y - x;  // O(1)
  }
  // Total complexity: O(1)
  ```
]

== Loops

#align(horizon)[
  The complexity of a loop depends on the number of iterations:

  - *Simple Loop*:

    ```c
    for (int i = 0; i < n; i++) {
        // O(1) operation
    }
    // Total complexity: O(n)
    ```

  #pagebreak()

  - *Nested Loop*:

    ```c
    for (int i = 0; i < n; i++) {
        for (int j = 0; j < n; j++) {
            // O(1) operation
        }
    }
    // Total complexity: O(n^2)
    ```

  #pagebreak()

  - *Loop with multiplicative increment*:

    ```c
    for (int i = 1; i < n; i *= 2) {
        // O(1) operation
    }
    // Total complexity: O(log n)
    ```
]

== Recursion

#align(horizon + center)[#image(
  "../images/recursion_joker_stackoverflow_meme.jpeg",
  width: 80%,
)]

#pagebreak()

#align(horizon)[
  The complexity of recursive algorithms depends on the number of recursive calls
  and the input size in each call.

  - *Linear Recursion*:

    ```c
    void linear_recursion(int n) {
        if (n == 0) return;
        // O(1) operation
        linear_recursion(n-1);
    }
    // Total complexity: O(n)

    ```

  #pagebreak()

  - *Divide-and-Conquer Recursion*:

    ```c
    void divide_and_conquer_recursion(int n) {
        if (n == 0) return;
        // O(1) operation
        divide_and_conquer_recursion(n/2);
    }
    // Total complexity: O(log n)

    ```

  #pagebreak()

  - *Binary Recursion (like Merge Sort)*:

    ```c
    void merge_sort(int arr[], int n) {
        if (n < 2) return;
        int mid = n / 2;
        merge_sort(arr, mid);
        merge_sort(arr + mid, n - mid);
        merge(arr, mid, n - mid);  // O(n)
    }
    // Total complexity: O(n log n)
    ```

  #pagebreak()

  - *Exponential Recursion*:
    ```c
    int fibonacci(int n) {
        if (n <= 1) return n;
        return fibonacci(n-1) + fibonacci(n-2);
    }
    // Total complexity: O(2^n)
    ```
]

== Practical Example - Linear Search

#align(horizon)[
  ```c
  int linear_search(int arr[], int n, int x) {
      for (int i = 0; i < n; i++) {
          if (arr[i] == x) return i;
      }
      return -1;
  }
  // Total complexity: O(n)
  ```
]

== Practical Example - Binary Search

#align(horizon)[
  ```c
  int binary_search(int arr[], int n, int x) {
      int start = 0, end = n - 1;
      while (start <= end) {
          int mid = start + (end - start) / 2;
          if (arr[mid] == x) return mid;
          if (arr[mid] < x) start = mid + 1;
          else end = mid - 1;
      }
      return -1;
  }
  // Total complexity: O(log n)
  ```
]

== Practical Example - Bubble Sort

#text(size: 14pt)[
  #align(horizon)[
    ```c
    void bubble_sort(int arr[], int n) {
        for (int i = 0; i < n-1; i++) {
            for (int j = 0; j < n-i-1; j++) {
                if (arr[j] > arr[j+1]) {
                    // swap elements
                    int temp = arr[j];
                    arr[j] = arr[j+1];
                    arr[j+1] = temp;
                }
            }
        }
    }
    // Total complexity: O(n^2)
    ```
  ]
]

== Practical Section (C or pseudocode)

#align(horizon)[
  - Implement and determine the complexity of an algorithm that counts the number of
    occurrences of an element in a matrix.

  - Find a way to reduce the complexity of calculating Fibonacci.
]
