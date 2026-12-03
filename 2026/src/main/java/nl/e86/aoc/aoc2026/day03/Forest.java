package nl.e86.aoc.aoc2026.day03;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static nl.e86.aoc.aoc2026.util.Logger.log;

public class Forest {
    private static final char TREE = '#';

    private final int areaHeight;
    private final int areaWidth;
    private final Map<Coordinate, Boolean> treesMap = new HashMap<>();

    public Forest(List<String> input) {
        areaHeight = input.size();
        areaWidth = input.get(0).length();
        int rowIndex = 0;
        for (String inputLine : input) {
            for (int columnIndex = 0; columnIndex < inputLine.length(); ++columnIndex) {
                char value = inputLine.charAt(columnIndex);
                Coordinate c = new Coordinate(columnIndex, rowIndex);
                treesMap.put(c, value == TREE);
            }
            rowIndex++;
        }
    }

    public int findSquares() {
        int numberOfSquares = 0;
        for (int i = 2; i <= Math.min(areaHeight, areaWidth); ++i) {
            numberOfSquares += findSquares(i);
        }
        return numberOfSquares;
    }

    private int findSquares(int dimension) {
        int numberOfSquares = 0;
        for (int i = 0; i + dimension <= areaWidth; ++i) {
            for (int j = 0; j + dimension <= areaHeight; ++j) {
                Coordinate topLeft = new Coordinate(i, j);
                Coordinate topRight = new Coordinate(i, j + dimension - 1);
                Coordinate bottomLeft = new Coordinate(i + dimension - 1, j);
                Coordinate bottomRight = new Coordinate(i + dimension - 1, j + dimension - 1);
                if (treesMap.get(topLeft)
                        && treesMap.get(topRight)
                        && treesMap.get(bottomLeft)
                        && treesMap.get(bottomRight)) {
                    numberOfSquares++;
                }
            }
        }
        return numberOfSquares;
    }
}
