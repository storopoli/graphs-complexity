#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define BASE 10  // Base of numeral system (decimal)

/**
 * Function to get the maximum value in a non-empty array.
 *
 * @param arr The array to search.
 * @param n The size of the array (must be > 0).
 * @return The maximum value in the array.
 */
int get_max(const int arr[], int n) {
  int max = arr[0];
  for (int i = 1; i < n; i++)
    if (arr[i] > max) max = arr[i];
  return max;
}

/**
 * Function to perform Counting Sort based on a specific digit represented by
 * exp using a pre-allocated output buffer.
 *
 * @param arr The array to sort (assumes non-negative integers).
 * @param output Pre-allocated temporary buffer of size n.
 * @param n The size of the array.
 * @param exp The power of BASE representing the digit position.
 */
void counting_sort_by_digit(int arr[], int output[], int n, int exp) {
  int count[BASE] = {0};

  // Store count of occurrences in count[]
  for (int i = 0; i < n; i++) count[(arr[i] / exp) % BASE]++;

  // Change count[i] so that count[i] now contains actual position of this digit
  // in output[]
  for (int i = 1; i < BASE; i++) count[i] += count[i - 1];

  // Build the output array
  for (int i = n - 1; i >= 0; i--) {
    int digit = (arr[i] / exp) % BASE;
    output[count[digit] - 1] = arr[i];
    count[digit]--;
  }

  // Copy the output array to arr[]
  memcpy(arr, output, (size_t)n * sizeof(int));
}

/**
 * Function to perform Radix Sort on an array of non-negative integers.
 *
 * @param arr The array to sort (assumes all elements are >= 0).
 * @param n The size of the array.
 */
void radix_sort(int arr[], int n) {
  if (n <= 1) return;

  // Validate non-negative precondition and find maximum value
  for (int i = 0; i < n; i++) {
    if (arr[i] < 0) {
      fprintf(stderr, "Radix sort requires non-negative integers\n");
      exit(1);
    }
  }

  int max = get_max(arr, n);
  int *output = (int *)malloc((size_t)n * sizeof(int));
  if (!output) {
    fprintf(stderr, "Memory allocation failed\n");
    exit(1);
  }

  // Do counting sort for every digit (guarding against exp * BASE overflow)
  for (int exp = 1;; exp *= BASE) {
    counting_sort_by_digit(arr, output, n, exp);
    if (max / exp < BASE) break;
  }

  free(output);
}

/**
 * Main function to demonstrate Radix Sort and measure execution time.
 */
int main(void) {
  int N_values[] = {100000, 200000, 400000, 800000};
  int num_tests = (int)(sizeof(N_values) / sizeof(N_values[0]));
  int max_value = 1000000;  // Define a maximum value for elements in the array

  for (int t = 0; t < num_tests; t++) {
    int N = N_values[t];
    int *arr = (int *)malloc((size_t)N * sizeof(int));
    if (!arr) {
      fprintf(stderr, "Memory allocation failed\n");
      return 1;
    }

    // Seed the random number generator
    srand(123);

    // Fill the array with random integers between 0 and max_value
    for (int i = 0; i < N; i++) {
      arr[i] = rand() % (max_value + 1);
    }

    // Measure the start time
    clock_t start_time = clock();

    // Perform Radix Sort
    radix_sort(arr, N);

    // Measure the end time
    clock_t end_time = clock();

    // Calculate the elapsed time in seconds
    double time_spent = (double)(end_time - start_time) / CLOCKS_PER_SEC;

    // Verify that the array is sorted
    int is_sorted = 1;
    for (int i = 1; i < N; i++) {
      if (arr[i - 1] > arr[i]) {
        is_sorted = 0;
        break;
      }
    }

    // Print the result and time
    printf("Radix Sort with N = %d\n", N);
    if (is_sorted)
      printf("Array is sorted.\n");
    else
      printf("Array is NOT sorted.\n");
    printf("Time taken: %f seconds\n\n", time_spent);

    // Free the allocated memory
    free(arr);
  }

  return 0;
}
