package nl.e86.aoc.aoc2026.util;

import java.util.Objects;

public class Coordinate {
    private int x;
    private int y;

    public Coordinate(int x, int y) {
        this.x = x;
        this.y = y;
    }

    public int getX() {
        return this.x;
    }

    public int getY() {
        return this.y;
    }

    @Override
    public boolean equals(Object o) {
        boolean result = false;
        if (o instanceof Coordinate) {
            result = ((Coordinate)o).x == this.x && ((Coordinate)o).y == y;
        }
        return result;
    }

    @Override
    public int hashCode() {
        return Objects.hash(x, y);
    }

    @Override
    public String toString() {
        return "Coordinate(" + x + "," + y + ")";
    }
}
