const std = @import("std");
const print = std.debug.print;
const time = std.time;
const Timestamp = std.Io.Timestamp;
const Allocator = std.mem.Allocator;
const Random = std.Random;

/// Base of numeral system (decimal)
const BASE: usize = 10;

/// Function to perform Radix Sort on an array of unsigned integers.
///
/// # Parameters
///
/// - `alloc`: The allocator to use for the temporary output buffer.
/// - `arr`: The array to sort.
fn radixSort(alloc: Allocator, arr: []usize) !void {
    if (arr.len <= 1) return;

    const output = try alloc.alloc(usize, arr.len);
    defer alloc.free(output);

    // Find the maximum number to know the number of digits
    const max = getMax(arr);

    // Do counting sort for every digit (guarding against exp * BASE overflow)
    var exp: usize = 1;
    while (true) {
        countingSortByDigit(arr, output, exp);
        if (max / exp < BASE) break;
        exp *= BASE;
    }
}

/// Function to get the maximum value in a non-empty array.
///
/// # Parameters
///
/// - `arr`: The array to search (must be non-empty).
///
/// # Returns
///
/// The maximum value in the array.
fn getMax(arr: []const usize) usize {
    var max: usize = arr[0];
    for (arr[1..]) |value| {
        if (value > max) {
            max = value;
        }
    }
    return max;
}

/// Function to perform Counting Sort based on a specific digit represented by `exp`.
///
/// # Parameters
///
/// - `arr`: The array to sort.
/// - `output`: Pre-allocated output buffer of the same length as `arr`.
/// - `exp`: The power of BASE representing the digit position.
fn countingSortByDigit(arr: []usize, output: []usize, exp: usize) void {
    const n = arr.len;
    if (n <= 1) return;

    // Initialize count array
    var count: [BASE]usize = @splat(0);

    // Store count of occurrences in count[]
    for (arr) |value| {
        const digit = (value / exp) % BASE;
        count[digit] += 1;
    }

    // Change count[i] so that count[i] now contains actual position of this digit in output[]
    for (1..BASE) |i| {
        count[i] += count[i - 1];
    }

    // Build the output array (traverse backward for stability)
    var i: usize = n;
    while (i > 0) {
        i -= 1;
        const value = arr[i];
        const digit = (value / exp) % BASE;
        count[digit] -= 1;
        output[count[digit]] = value;
    }

    // Copy the output array back to arr[]
    @memcpy(arr, output);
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

/// Main function to demonstrate Radix Sort and measure execution time.
pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const allocator = init.gpa;
    const N_values = [_]usize{ 100_000, 200_000, 400_000, 800_000 };
    const max_value: usize = 1_000_000;

    for (N_values) |N| {
        // Seed the random number generator per test for reproducibility
        var rng = Random.DefaultPrng.init(123);
        const rand = rng.random();

        // Allocate memory for the array
        const arr = try allocator.alloc(usize, N);
        defer allocator.free(arr);

        // Fill the array with random integers between 0 and max_value
        for (0..N) |i| {
            arr[i] = rand.uintAtMost(usize, max_value);
        }

        // Measure the start time
        const start = Timestamp.now(io, .awake);

        // Perform Radix Sort
        try radixSort(allocator, arr);

        // Measure the end time
        const end = Timestamp.now(io, .awake);

        // Calculate the elapsed time in seconds
        const elapsed: f64 = @floatFromInt(end.nanoseconds - start.nanoseconds);
        const time_spent = elapsed / time.ns_per_s;

        // Verify that the array is sorted
        const is_sorted = isSorted(arr);

        // Print the result and time
        print("Radix Sort with N = {d}\n", .{N});
        if (is_sorted) {
            print("Array is sorted.\n", .{});
        } else {
            print("Array is NOT sorted.\n", .{});
        }
        print("Time taken: {d} seconds\n\n", .{time_spent});
    }
}
