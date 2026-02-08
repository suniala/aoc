import java.util.*;
import java.util.stream.*;

/**
 * @author AS
 */
void main() throws Exception {
    var content = """
            162,817,812
            57,618,57
            906,360,560
            592,479,940
            352,342,300
            466,668,158
            542,29,236
            431,825,988
            739,650,466
            52,470,668
            216,146,977
            819,987,18
            117,168,530
            805,96,715
            346,949,466
            970,615,88
            941,993,340
            862,61,35
            984,92,344
            425,690,689
            """;
    // var content = Files.readString(Path.of("data/day8.txt"));

    // Parse
    record Point(int x, int y, int z) {
        long distSq(Point p) {
            long dx = x - p.x, dy = y - p.y, dz = z - p.z;
            return dx*dx + dy*dy + dz*dz;
        }
    }
    record Edge(int i, int j, long distSq) {}

    var boxes = content.lines()
            .filter(line -> !line.isBlank())
            .map(line -> line.split(","))
            .map(p -> new Point(Integer.parseInt(p[0]), Integer.parseInt(p[1]), Integer.parseInt(p[2])))
            .toList();

    var edges = IntStream.range(0, boxes.size())
            .boxed()
            .flatMap(i -> IntStream.range(i + 1, boxes.size())
                    .mapToObj(j -> new Edge(i, j, boxes.get(i).distSq(boxes.get(j)))))
            .sorted(Comparator.comparingLong(Edge::distSq))
            .toList();

    // Union-Find with path compression
    class UnionFind {
        int[] parent, rank;
        int components;
        UnionFind(int n) {
            parent = new int[n];
            rank = new int[n];
            components = n;
            for (int i = 0; i < n; i++) parent[i] = i;
        }
        int find(int x) {
            if (parent[x] != x) parent[x] = find(parent[x]);
            return parent[x];
        }
        boolean union(int x, int y) {
            int rx = find(x), ry = find(y);
            if (rx == ry) return false;
            if (rank[rx] < rank[ry]) parent[rx] = ry;
            else if (rank[rx] > rank[ry]) parent[ry] = rx;
            else { parent[ry] = rx; rank[rx]++; }
            components--;
            return true;
        }
        List<Integer> componentSizes() {
            var sizes = new HashMap<Integer, Integer>();
            for (int i = 0; i < parent.length; i++)
                sizes.merge(find(i), 1, Integer::sum);
            return sizes.values().stream()
                    .sorted(Comparator.reverseOrder())
                    .toList();
        }
    }

    // Part 1: Process N shortest edges, multiply 3 largest component sizes
    var uf1 = new UnionFind(boxes.size());
    edges.stream()
            .limit(boxes.size() == 20 ? 10 : 1000)
            .forEach(e -> uf1.union(e.i, e.j));

    var part1 = uf1.componentSizes().stream()
            .limit(3)
            .reduce(1, (a, b) -> a * b);

    assert boxes.size() != 20 || part1 == 40 : "Part 1 sample failed: expected 40, got " + part1;
    IO.println("Part 1: " + part1);

    // Part 2: Connect until single circuit, multiply X coords of last connection
    var uf2 = new UnionFind(boxes.size());
    var lastEdge = edges.stream()
            .filter(e -> uf2.union(e.i, e.j))
            .dropWhile(e -> uf2.components > 1)
            .findFirst()
            .orElseThrow();

    var part2 = boxes.get(lastEdge.i).x * boxes.get(lastEdge.j).x;
    assert boxes.size() != 20 || part2 == 25272 : "Part 2 sample failed: expected 25272, got " + part2;
    IO.println("Part 2: " + part2);
}