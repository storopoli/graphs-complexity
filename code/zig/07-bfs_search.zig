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

/// Error definitions for Queue operations
const QueueError = error{
    QueueFull,
    QueueEmpty,
};

/// Dynamically sized FIFO queue for BFS
const Queue = struct {
    items: []usize,
    front: usize,
    rear: usize,

    fn init(alloc: Allocator, capacity: usize) !Queue {
        const items = try alloc.alloc(usize, capacity);
        return Queue{
            .items = items,
            .front = 0,
            .rear = 0,
        };
    }

    fn deinit(self: *Queue, alloc: Allocator) void {
        alloc.free(self.items);
    }

    fn isEmpty(self: *const Queue) bool {
        return self.front == self.rear;
    }

    fn enqueue(self: *Queue, value: usize) QueueError!void {
        if (self.rear >= self.items.len) return QueueError.QueueFull;
        self.items[self.rear] = value;
        self.rear += 1;
    }

    fn dequeue(self: *Queue) QueueError!usize {
        if (self.isEmpty()) return QueueError.QueueEmpty;
        const item = self.items[self.front];
        self.front += 1;
        return item;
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

/// BFS algorithm
fn bfs(alloc: Allocator, graph: *Graph, startVertex: usize) !void {
    if (startVertex >= graph.numVertices) return;

    var q = try Queue.init(alloc, graph.numVertices);
    defer q.deinit(alloc);

    graph.visited[startVertex] = true;
    try q.enqueue(startVertex);

    while (!q.isEmpty()) {
        const currentVertex = try q.dequeue();

        var temp = graph.adjLists[currentVertex];
        while (temp) |node| {
            const adjVertex = node.vertex;

            if (!graph.visited[adjVertex]) {
                graph.visited[adjVertex] = true;
                try q.enqueue(adjVertex);
            }
            temp = node.next;
        }
    }
}

/// Main function to demonstrate BFS and measure execution time.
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

        // Perform BFS starting from vertex 0
        try bfs(allocator, graph, 0);

        // Measure end time
        const end = Timestamp.now(io, .awake);

        // Calculate the elapsed time in seconds
        const elapsed: f64 = @floatFromInt(end.nanoseconds - start.nanoseconds);
        const time_spent = elapsed / time.ns_per_s;

        // Print the result
        print("BFS with N = {d}\n", .{N});
        print("Time taken: {d} seconds\n\n", .{time_spent});
    }
}
