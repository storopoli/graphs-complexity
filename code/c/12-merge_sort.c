#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

/**
 * Function to merge two sorted subarrays of arr[] using a shared scratch
 * buffer. First subarray is arr[left..mid]; second is arr[mid+1..right].
 *
 * @param arr The main array containing both subarrays.
 * @param temp Pre-allocated scratch buffer of at least right + 1 elements.
 * @param left The starting index of the first subarray.
 * @param mid The ending index of the first subarray.
 * @param right The ending index of the second subarray.
 */
void merge(int arr[], int temp[], int left, int mid, int right) {
  int i = left;
  int j = mid + 1;
  int k = left;

  while (i <= mid && j <= right) {
    if (arr[i] <= arr[j]) {
      temp[k++] = arr[i++];
    } else {
      temp[k++] = arr[j++];
    }
  }

  while (i <= mid) temp[k++] = arr[i++];
  while (j <= right) temp[k++] = arr[j++];

  memcpy(arr + left, temp + left, (size_t)(right - left + 1) * sizeof(int));
}

/**
 * Recursive helper for Merge Sort.
 */
void merge_sort_rec(int arr[], int temp[], int left, int right) {
  if (left < right) {
    // Same as (left + right)/2 but avoids overflow
    int mid = left + (right - left) / 2;

    merge_sort_rec(arr, temp, left, mid);
    merge_sort_rec(arr, temp, mid + 1, right);
    merge(arr, temp, left, mid, right);
  }
}

/**
 * Function to perform Merge Sort on an array.
 *
 * @param arr The array to sort.
 * @param n The size of the array.
 */
void merge_sort(int arr[], int n) {
  if (n <= 1) return;

  int *temp = (int *)malloc((size_t)n * sizeof(int));
  if (!temp) {
    fprintf(stderr, "Memory allocation failed\n");
    exit(1);
  }

  merge_sort_rec(arr, temp, 0, n - 1);
  free(temp);
}

/**
 * Main function to demonstrate Merge Sort and measure execution time.
 */
int main(void) {
  int N_values[] = {100000, 200000, 400000, 800000};
  int num_tests = (int)(sizeof(N_values) / sizeof(N_values[0]));

  for (int t = 0; t < num_tests; t++) {
    int N = N_values[t];
    int *arr = (int *)malloc((size_t)N * sizeof(int));
    if (!arr) {
      fprintf(stderr, "Memory allocation failed\n");
      return 1;
    }

    // Seed the random number generator
    srand(123);

    // Fill the array with random integers
    for (int i = 0; i < N; i++) {
      arr[i] = rand();
    }

    // Measure the start time
    clock_t start_time = clock();

    // Perform Merge Sort
    merge_sort(arr, N);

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
    printf("Merge Sort with N = %d\n", N);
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
