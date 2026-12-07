const std = @import("std");
const print = std.debug.print;
const time = std.time;
const Timestamp = std.Io.Timestamp;
const Random = std.Random;
const mem = std.mem;

/// Recursive helper to perform Quick Sort on `arr[low..high+1]`.
fn quickSortRec(arr: []usize, low: usize, high: usize) void {
    if (low < high) {
        const pi = partition(arr, low, high);

        if (pi > 0) {
            quickSortRec(arr, low, pi - 1);
        }
        quickSortRec(arr, pi + 1, high);
    }
}

/// Function to perform Quick Sort on an array.
///
/// # Parameters
///
/// - `arr`: The array to sort.
fn quickSort(arr: []usize) void {
    if (arr.len <= 1) return;
    quickSortRec(arr, 0, arr.len - 1);
}

/// Function to partition the array on the basis of pivot element.
///
/// # Parameters
///
/// - `arr`: The array to partition.
/// - `low`: The starting index.
/// - `high`: The ending index.
///
/// # Returns
///
/// The partition index.
fn partition(arr: []usize, low: usize, high: usize) usize {
    const pivot = arr[high]; // Choose the last element as pivot
    var i = low;
    var j = low;

    while (j < high) : (j += 1) {
        // If current element is smaller than or equal to pivot
        if (arr[j] <= pivot) {
            // Swap arr[i] and arr[j]
            mem.swap(usize, &arr[i], &arr[j]);
            i += 1;
        }
    }
    // Swap arr[i] and arr[high] (or pivot)
    mem.swap(usize, &arr[i], &arr[high]);

    return i;
}

/// Function to verify if an array is sorted.
///
/// # Parameters
///
/// - `arr`: The array to check.
fn isSorted(arr: []const usize) bool {
    const n = arr.len;
    if (n <= 1) return true;

    for (0..n - 1) |i| {
        if (arr[i] > arr[i + 1]) {
            return false;
        }
    }
    return true;
}

/// Main function to demonstrate Quick Sort and measure execution time.
pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const allocator = init.gpa;
    const N_values = [_]usize{ 100_000, 200_000, 400_000, 800_000 };

    for (N_values) |N| {
        // Seed the random number generator per test for reproducibility
        var rng = Random.DefaultPrng.init(123);
        const rand = rng.random();

        // Allocate memory for the array
        const arr = try allocator.alloc(usize, N);
        defer allocator.free(arr);

        // Fill the array with random integers
        for (0..N) |i| {
            arr[i] = rand.uintLessThan(usize, N);
        }

        // Measure the start time
        const start = Timestamp.now(io, .awake);

        // Perform Quick Sort
        quickSort(arr);

        // Measure the end time
        const end = Timestamp.now(io, .awake);

        // Calculate the elapsed time in seconds
        const elapsed: f64 = @floatFromInt(end.nanoseconds - start.nanoseconds);
        const time_spent = elapsed / time.ns_per_s;

        // Verify that the array is sorted
        const is_sorted = isSorted(arr);

        // Print the result and time
        print("Quick Sort with N = {d}\n", .{N});
        if (is_sorted) {
            print("Array is sorted.\n", .{});
        } else {
            print("Array is NOT sorted.\n", .{});
        }
        print("Time taken: {d} seconds\n\n", .{time_spent});
    }
}
