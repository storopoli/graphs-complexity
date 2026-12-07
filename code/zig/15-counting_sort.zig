const std = @import("std");
const print = std.debug.print;
const time = std.time;
const Timestamp = std.Io.Timestamp;
const Allocator = std.mem.Allocator;
const Random = std.Random;

/// Function to perform Counting Sort on an array.
///
/// # Parameters
///
/// - `alloc`: The allocator to use for temporary arrays.
/// - `arr`: The array to sort.
/// - `max_value`: The maximum possible value in the array.
fn countingSort(alloc: Allocator, arr: []usize, max_value: usize) !void {
    const n = arr.len;
    if (n <= 1) return;

    // Create count array with size max_value + 1, initialized to zero
    const count = try alloc.alloc(usize, max_value + 1);
    defer alloc.free(count);
    @memset(count, 0);

    // Create output array
    const output = try alloc.alloc(usize, n);
    defer alloc.free(output);

    // Store the count of each element
    for (arr) |value| {
        count[value] += 1;
    }

    // Change count[i] so that count[i] now contains actual position
    // of this element in output array
    var total: usize = 0;
    for (0..max_value + 1) |i| {
        const old_count = count[i];
        count[i] = total;
        total += old_count;
    }

    // Build the output array
    for (arr) |value| {
        const index = count[value];
        output[index] = value;
        count[value] += 1;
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

/// Main function to demonstrate Counting Sort and measure execution time.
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

        // Perform Counting Sort
        try countingSort(allocator, arr, max_value);

        // Measure the end time
        const end = Timestamp.now(io, .awake);

        // Calculate the elapsed time in seconds
        const elapsed: f64 = @floatFromInt(end.nanoseconds - start.nanoseconds);
        const time_spent = elapsed / time.ns_per_s;

        // Verify that the array is sorted
        const is_sorted = isSorted(arr);

        // Print the result and time
        print("Counting Sort with N = {d}\n", .{N});
        if (is_sorted) {
            print("Array is sorted.\n", .{});
        } else {
            print("Array is NOT sorted.\n", .{});
        }
        print("Time taken: {d} seconds\n\n", .{time_spent});
    }
}
