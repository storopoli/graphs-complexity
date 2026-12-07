#include <stdio.h>
#include <string.h>

/** Number of vertices in the graph */
#define N 5
/** Maximum number of edges in a simple undirected graph */
#define MAX_EDGES (N * (N - 1) / 2)
/** Maximum length of an Eulerian path/circuit (edges + 1) */
#define MAX_PATH_LENGTH (MAX_EDGES + 1)

/** Find Eulerian Path or Circuit in an undirected graph using Hierholzer's
 * algorithm.
 * @param input_graph Adjacency matrix of the graph (not modified)
 */
void find_path(const int input_graph[N][N]) {
  int graph[N][N];
  memcpy(graph, input_graph, sizeof(graph));

  int numofadj[N];
  int stack[MAX_PATH_LENGTH];
  int path[MAX_PATH_LENGTH];
  int top = 0;
  int path_length = 0;
  int total_edges = 0;

  // Find out number of edges each vertex has
  for (int i = 0; i < N; i++) {
    numofadj[i] = 0;
    for (int j = 0; j < N; j++) {
      numofadj[i] += graph[i][j];
    }
    total_edges += numofadj[i];
  }
  total_edges /= 2;

  if (total_edges == 0) {
    printf("No Solution\n");
    return;
  }

  // Find out how many vertices have an odd degree
  int startpoint = -1;
  int numofodd = 0;
  for (int i = N - 1; i >= 0; i--) {
    if (numofadj[i] % 2 == 1) {
      numofodd++;
      startpoint = i;
    }
  }

  // An undirected graph has an Eulerian path iff 0 or 2 vertices have odd
  // degree (and all non-isolated vertices lie in one connected component).
  if (numofodd != 0 && numofodd != 2) {
    printf("No Solution\n");
    return;
  }

  // For an Eulerian circuit (0 odd vertices), start at a vertex with edges
  if (startpoint == -1) {
    for (int i = 0; i < N; i++) {
      if (numofadj[i] > 0) {
        startpoint = i;
        break;
      }
    }
  }

  int cur = startpoint;

  // Run Hierholzer's algorithm until stack is empty and current has no edges
  while (top > 0 || numofadj[cur] > 0) {
    if (numofadj[cur] == 0) {
      path[path_length++] = cur;
      cur = stack[--top];
    } else {
      for (int i = 0; i < N; i++) {
        if (graph[cur][i] == 1) {
          stack[top++] = cur;
          graph[cur][i] = 0;
          graph[i][cur] = 0;
          numofadj[cur]--;
          numofadj[i]--;
          cur = i;
          break;
        }
      }
    }
  }

  // Add the last vertex to the path
  path[path_length++] = cur;

  // Verify connectivity: all edges must have been traversed
  if (path_length != total_edges + 1) {
    printf("No Solution\n");
    return;
  }

  // Print the path in forward order
  for (int i = path_length - 1; i >= 0; i--) {
    printf("%d", path[i]);
    if (i > 0) {
      printf(" -> ");
    }
  }
  printf("\n");
}

/** Main function */
int main(void) {
  /* Test case 1 (Eulerian path: odd vertices 1 and 4)

       0 --- 1
       |    | \
       |    2--3
       4

  */
  const int graph1[N][N] = {{0, 1, 0, 0, 1},
                            {1, 0, 1, 1, 0},
                            {0, 1, 0, 1, 0},
                            {0, 1, 1, 0, 0},
                            {1, 0, 0, 0, 0}};

  printf("Test Case 1:\n");
  find_path(graph1);

  /* Test case 2 (No solution: 4 odd vertices 0, 1, 2, 4)

       0 --- 1 --- 2
       |\   / \   /|
       | \ /   \ / |
       |  4-----+  |
       3-----------2 (3 connected to 0 and 2)

  */
  const int graph2[N][N] = {{0, 1, 0, 1, 1},
                            {1, 0, 1, 0, 1},
                            {0, 1, 0, 1, 1},
                            {1, 0, 1, 0, 0},
                            {1, 1, 1, 0, 0}};

  printf("Test Case 2:\n");
  find_path(graph2);

  /* Test case 3 (Eulerian path: odd vertices 3 and 4, 7 edges)

       0 --- 1 --- 2
        \   / \   /
         \ /   \ /
          4 --- 3

  */
  const int graph3[N][N] = {{0, 1, 0, 0, 1},
                            {1, 0, 1, 1, 1},
                            {0, 1, 0, 1, 0},
                            {0, 1, 1, 0, 1},
                            {1, 1, 0, 1, 0}};

  printf("Test Case 3:\n");
  find_path(graph3);

  /* Test case 4 (Eulerian circuit with isolated vertex 0: triangle 1-2-3) */
  const int graph4[N][N] = {{0, 0, 0, 0, 0},
                            {0, 0, 1, 1, 0},
                            {0, 1, 0, 1, 0},
                            {0, 1, 1, 0, 0},
                            {0, 0, 0, 0, 0}};

  printf("Test Case 4:\n");
  find_path(graph4);

  /* Test case 5 (Disconnected graph with two components: 0-1 and 2-3-4) */
  const int graph5[N][N] = {{0, 1, 0, 0, 0},
                            {1, 0, 0, 0, 0},
                            {0, 0, 0, 1, 1},
                            {0, 0, 1, 0, 1},
                            {0, 0, 1, 1, 0}};

  printf("Test Case 5:\n");
  find_path(graph5);

  return 0;
}
