const std = @import("std");
const print = std.debug.print;
const time = std.time;
const Timestamp = std.Io.Timestamp;
const Allocator = std.mem.Allocator;

/// Node structure for adjacency list
const Node = struct {
    vertex: usize,
    next: ?*Node,
};

/// Graph structure
const Graph = struct {
    numVertices: usize,
    adjLists: []?*Node,
    visited: []bool,

    /// Deinitialize the graph by freeing allocated memory
    fn deinit(self: *Graph, alloc: Allocator) void {
        for (self.adjLists) |nodePtr| {
            var node = nodePtr;
            while (node) |currentNode| {
                const nextNode = currentNode.next;
                alloc.destroy(currentNode);
                node = nextNode;
            }
        }
        alloc.free(self.adjLists);
        alloc.free(self.visited);
    }
};

/// Function to create a node
fn createNode(alloc: Allocator, v: usize) !*Node {
    const newNode = try alloc.create(Node);
    newNode.* = Node{
        .vertex = v,
        .next = null,
    };
    return newNode;
}

/// Function to create a graph
fn createGraph(alloc: Allocator, vertices: usize) !*Graph {
    const graph = try alloc.create(Graph);
    errdefer alloc.destroy(graph);

    const adjLists = try alloc.alloc(?*Node, vertices);
    errdefer alloc.free(adjLists);

    const visited = try alloc.alloc(bool, vertices);
    errdefer alloc.free(visited);

    @memset(adjLists, null);
    @memset(visited, false);

    graph.* = Graph{
        .numVertices = vertices,
        .adjLists = adjLists,
        .visited = visited,
    };
    return graph;
}

/// Function to add edge to an undirected graph
fn addEdge(alloc: Allocator, graph: *Graph, src: usize, dest: usize) !void {
    // Add edge from src to dest
    var newNode = try createNode(alloc, dest);
    newNode.next = graph.adjLists[src];
    graph.adjLists[src] = newNode;

    // Since the graph is undirected, add edge from dest to src also
    newNode = try createNode(alloc, src);
    newNode.next = graph.adjLists[dest];
    graph.adjLists[dest] = newNode;
}

/// Iterative DFS algorithm using an explicit heap stack to avoid stack overflow
/// on deep graphs.
fn dfs(alloc: Allocator, graph: *Graph, startVertex: usize) !void {
    if (startVertex >= graph.numVertices) return;

    const stack = try alloc.alloc(usize, graph.numVertices);
    defer alloc.free(stack);

    var top: usize = 0;
    graph.visited[startVertex] = true;
    stack[top] = startVertex;
    top += 1;

    while (top > 0) {
        top -= 1;
        const vertex = stack[top];

        var temp = graph.adjLists[vertex];
        while (temp) |node| {
            const adjVertex = node.vertex;
            if (!graph.visited[adjVertex]) {
                graph.visited[adjVertex] = true;
                stack[top] = adjVertex;
                top += 1;
            }
            temp = node.next;
        }
    }
}

/// Main function to demonstrate DFS and measure execution time.
pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const allocator = init.gpa;
    const N_values = [_]usize{ 1_000, 5_000, 10_000, 20_000, 50_000 };

    for (N_values) |N| {
        const graph = try createGraph(allocator, N);
        defer allocator.destroy(graph);
        defer graph.deinit(allocator);

        // Build a connected graph (e.g., a chain)
        for (0..N - 1) |i| {
            try addEdge(allocator, graph, i, i + 1);
        }

        // Measure start time
        const start = Timestamp.now(io, .awake);

        // Perform DFS starting from vertex 0
        try dfs(allocator, graph, 0);

        // Measure end time
        const end = Timestamp.now(io, .awake);

        // Calculate the elapsed time in seconds
        const elapsed: f64 = @floatFromInt(end.nanoseconds - start.nanoseconds);
        const time_spent = elapsed / time.ns_per_s;

        // Print the result
        print("DFS with N = {d}\n", .{N});
        print("Time taken: {d} seconds\n\n", .{time_spent});
    }
}
