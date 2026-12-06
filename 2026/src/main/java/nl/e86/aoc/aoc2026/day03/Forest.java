package nl.e86.aoc.aoc2026.day03;

import nl.e86.aoc.aoc2026.util.Coordinate;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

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
        return findSquares(false);
    }

    public int findSquares(boolean includeRotation) {
        int numberOfSquares = 0;
        for (int i = 2; i <= Math.min(areaHeight, areaWidth); ++i) {
            numberOfSquares += findSquares(i, includeRotation);
        }
        return numberOfSquares;
    }

    private int findSquares(int dimension, boolean includeRotation) {
        // dimension 2 => 1 orientation
        // dimension 3 => 2 orientations
        // dimension 4 => 3 orientations
        int numberOfSquares = 0;
        for (int i = 0; i + dimension <= areaWidth; ++i) {
            for (int j = 0; j + dimension <= areaHeight; ++j) {
                Coordinate topLeft = new Coordinate(i, j);
                Coordinate topRight = new Coordinate(i + dimension - 1, j);
                Coordinate bottomLeft = new Coordinate(i, j + dimension - 1);
                Coordinate bottomRight = new Coordinate(i + dimension - 1, j + dimension - 1);
                if (treesMap.get(topLeft)
                        && treesMap.get(topRight)
                        && treesMap.get(bottomLeft)
                        && treesMap.get(bottomRight)) {
                    numberOfSquares++;
                }
                if (includeRotation) {
                    for (int n = 1; n < dimension - 1; ++n) {
                        Coordinate topLeftRotated = new Coordinate(i + n, j);
                        Coordinate topRightRotated = new Coordinate(i + dimension - 1, j + n);
                        Coordinate bottomLeftRotated = new Coordinate(i, j + dimension - 1 - n);
                        Coordinate bottomRightRotated = new Coordinate(i + dimension - 1 - n, j + dimension - 1);
                        if (treesMap.get(topLeftRotated)
                                && treesMap.get(topRightRotated)
                                && treesMap.get(bottomLeftRotated)
                                && treesMap.get(bottomRightRotated)) {
                            numberOfSquares++;
                        }
                    }
                }
            }
        }
        return numberOfSquares;
    }
}
