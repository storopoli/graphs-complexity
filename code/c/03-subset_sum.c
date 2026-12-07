#include <stdint.h>
#include <stdio.h>

/** Function that verifies if there is a subset that sums to the target
 * @param set[] The set of numbers
 * @param n The size of the set (must be in [0, 63])
 * @param target The target sum
 * @return 1 if there is a subset that sums to the target, 0 otherwise
 */
int subset_sum(const int set[], int n, int target) {
  if (n < 0 || n >= 64) return 0;

  uint64_t num_subsets = (uint64_t)1 << n;
  // Iterate through all possible subsets
  for (uint64_t i = 0; i < num_subsets; i++) {
    int sum = 0;
    for (int j = 0; j < n; j++) {
      // Verify if the j-th element is in the subset
      if (i & ((uint64_t)1 << j)) {
        sum += set[j];
      }
    }
    // If the subset sums to the target, return 1
    if (sum == target) {
      return 1;
    }
  }
  return 0;
}

/** Main function */
int main(void) {
  int set[] = {1, 2, 3, 4, 5};
  int n = (int)(sizeof(set) / sizeof(set[0]));
  int target = 9;

  if (subset_sum(set, n, target)) {
    printf("Yes, there is a subset that sums to %d\n", target);
  } else {
    printf("No, there isn't a subset that sums to %d\n", target);
  }

  return 0;
}
