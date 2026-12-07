const std = @import("std");
const print = std.debug.print;

/// Number of vertices in the graph
const N = 5;
/// Maximum number of edges in a simple undirected graph
const MAX_EDGES = N * (N - 1) / 2;
/// Maximum length of an Eulerian path/circuit (edges + 1)
const MAX_PATH_LENGTH = MAX_EDGES + 1;

/// Find Eulerian Path or Circuit in an undirected graph using Hierholzer's algorithm.
///
/// # Parameters
///
/// - `input_graph`: Adjacency matrix of the graph (not modified)
fn findPath(input_graph: *const [N][N]i32) void {
    var graph: [N][N]i32 = input_graph.*;
    var numofadj: [N]i32 = @splat(0);
    var stack: [MAX_PATH_LENGTH]usize = @splat(0);
    var path: [MAX_PATH_LENGTH]usize = @splat(0);
    var top: usize = 0;
    var path_length: usize = 0;
    var total_edges: usize = 0;

    // Find out number of edges each vertex has
    for (0..N) |i| {
        for (0..N) |j| {
            numofadj[i] += graph[i][j];
        }
        total_edges += @intCast(numofadj[i]);
    }
    total_edges /= 2;

    if (total_edges == 0) {
        print("No Solution\n", .{});
        return;
    }

    // Find out how many vertices have an odd degree
    var startpoint: ?usize = null;
    var numofodd: i32 = 0;
    var idx_i: usize = N;
    while (idx_i > 0) : (idx_i -= 1) {
        const idx = idx_i - 1;
        if (@mod(numofadj[idx], 2) == 1) {
            numofodd += 1;
            startpoint = idx;
        }
    }

    // An undirected graph has an Eulerian path iff 0 or 2 vertices have odd degree
    if (numofodd != 0 and numofodd != 2) {
        print("No Solution\n", .{});
        return;
    }

    // For an Eulerian circuit (0 odd vertices), start at a vertex with edges
    if (startpoint == null) {
        for (0..N) |i| {
            if (numofadj[i] > 0) {
                startpoint = i;
                break;
            }
        }
    }

    var cur: usize = startpoint.?;

    // Run Hierholzer's algorithm until stack is empty and current vertex has no edges
    while (top > 0 or numofadj[cur] > 0) {
        if (numofadj[cur] == 0) {
            path[path_length] = cur;
            path_length += 1;
            top -= 1;
            cur = stack[top];
        } else {
            for (0..N) |j| {
                if (graph[cur][j] == 1) {
                    stack[top] = cur;
                    top += 1;
                    graph[cur][j] = 0;
                    graph[j][cur] = 0;
                    numofadj[cur] -= 1;
                    numofadj[j] -= 1;
                    cur = j;
                    break;
                }
            }
        }
    }

    // Add the last vertex to the path
    path[path_length] = cur;
    path_length += 1;

    // Verify connectivity: all edges must have been traversed
    if (path_length != total_edges + 1) {
        print("No Solution\n", .{});
        return;
    }

    // Print the path in forward order
    var idx: usize = path_length;
    while (idx > 0) : (idx -= 1) {
        print("{d}", .{path[idx - 1]});
        if (idx > 1) {
            print(" -> ", .{});
        }
    }
    print("\n", .{});
}

/// Main function
pub fn main() !void {
    // Test case 1 (Eulerian path: odd vertices 1 and 4):
    // 0 --- 1
    // |    | \
    // |    2--3
    // 4
    const graph1: [N][N]i32 = .{
        .{ 0, 1, 0, 0, 1 },
        .{ 1, 0, 1, 1, 0 },
        .{ 0, 1, 0, 1, 0 },
        .{ 0, 1, 1, 0, 0 },
        .{ 1, 0, 0, 0, 0 },
    };

    print("Test Case 1:\n", .{});
    findPath(&graph1);

    // Test case 2 (No solution: 4 odd vertices 0, 1, 2, 4):
    //   0 --- 1 --- 2
    //   |\   / \   /|
    //   | \ /   \ / |
    //   |  4-----+  |
    //   3-----------2 (3 connected to 0 and 2)
    const graph2: [N][N]i32 = .{
        .{ 0, 1, 0, 1, 1 },
        .{ 1, 0, 1, 0, 1 },
        .{ 0, 1, 0, 1, 1 },
        .{ 1, 0, 1, 0, 0 },
        .{ 1, 1, 1, 0, 0 },
    };

    print("Test Case 2:\n", .{});
    findPath(&graph2);

    // Test case 3 (Eulerian path: odd vertices 3 and 4, 7 edges):
    //   0 --- 1 --- 2
    //    \   / \   /
    //     \ /   \ /
    //      4 --- 3
    const graph3: [N][N]i32 = .{
        .{ 0, 1, 0, 0, 1 },
        .{ 1, 0, 1, 1, 1 },
        .{ 0, 1, 0, 1, 0 },
        .{ 0, 1, 1, 0, 1 },
        .{ 1, 1, 0, 1, 0 },
    };

    print("Test Case 3:\n", .{});
    findPath(&graph3);

    // Test case 4 (Eulerian circuit with isolated vertex 0: triangle 1-2-3)
    const graph4: [N][N]i32 = .{
        .{ 0, 0, 0, 0, 0 },
        .{ 0, 0, 1, 1, 0 },
        .{ 0, 1, 0, 1, 0 },
        .{ 0, 1, 1, 0, 0 },
        .{ 0, 0, 0, 0, 0 },
    };

    print("Test Case 4:\n", .{});
    findPath(&graph4);

    // Test case 5 (Disconnected graph with two components: 0-1 and 2-3-4)
    const graph5: [N][N]i32 = .{
        .{ 0, 1, 0, 0, 0 },
        .{ 1, 0, 0, 0, 0 },
        .{ 0, 0, 0, 1, 1 },
        .{ 0, 0, 1, 0, 1 },
        .{ 0, 0, 1, 1, 0 },
    };

    print("Test Case 5:\n", .{});
    findPath(&graph5);
}
