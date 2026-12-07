const std = @import("std");
const print = std.debug.print;
const time = std.time;
const Timestamp = std.Io.Timestamp;
const Allocator = std.mem.Allocator;
const Random = std.Random;

/// Function to merge two sorted subarrays of `arr` using a shared scratch buffer.
/// First subarray is `arr[left..mid+1]`.
/// Second subarray is `arr[mid+1..right+1]`.
fn merge(arr: []usize, temp: []usize, left: usize, mid: usize, right: usize) void {
    var i: usize = left;
    var j: usize = mid + 1;
    var k: usize = left;

    while (i <= mid and j <= right) {
        if (arr[i] <= arr[j]) {
            temp[k] = arr[i];
            i += 1;
        } else {
            temp[k] = arr[j];
            j += 1;
        }
        k += 1;
    }

    while (i <= mid) : ({
        i += 1;
        k += 1;
    }) {
        temp[k] = arr[i];
    }

    while (j <= right) : ({
        j += 1;
        k += 1;
    }) {
        temp[k] = arr[j];
    }

    @memcpy(arr[left .. right + 1], temp[left .. right + 1]);
}

/// Recursive helper for Merge Sort.
fn mergeSortRec(arr: []usize, temp: []usize, left: usize, right: usize) void {
    if (left < right) {
        // Same as (left + right)/2 but avoids overflow
        const mid: usize = left + (right - left) / 2;

        mergeSortRec(arr, temp, left, mid);
        mergeSortRec(arr, temp, mid + 1, right);
        merge(arr, temp, left, mid, right);
    }
}

/// Function to perform Merge Sort on an array.
///
/// # Parameters
///
/// - `alloc`: The allocator to use for the temporary scratch buffer.
/// - `arr`: The array to sort.
fn mergeSort(alloc: Allocator, arr: []usize) !void {
    if (arr.len <= 1) return;

    const temp = try alloc.alloc(usize, arr.len);
    defer alloc.free(temp);

    mergeSortRec(arr, temp, 0, arr.len - 1);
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

/// Main function to demonstrate Merge Sort and measure execution time.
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

        // Perform Merge Sort
        try mergeSort(allocator, arr);

        // Measure the end time
        const end = Timestamp.now(io, .awake);

        // Calculate the elapsed time in seconds
        const elapsed: f64 = @floatFromInt(end.nanoseconds - start.nanoseconds);
        const time_spent = elapsed / time.ns_per_s;

        // Verify that the array is sorted
        const is_sorted = isSorted(arr);

        // Print the result and time
        print("Merge Sort with N = {d}\n", .{N});
        if (is_sorted) {
            print("Array is sorted.\n", .{});
        } else {
            print("Array is NOT sorted.\n", .{});
        }
        print("Time taken: {d} seconds\n\n", .{time_spent});
    }
}
