package nl.e86.aoc.aoc2026.day02;

import java.util.Arrays;
import java.util.Optional;

public enum Color {
    // roygbv
    // red (r), orange (o), yellow (y), green (g), blue (b), and violet (v)

    RED('r'),
    ORANGE('o'),
    YELLOW('y'),
    GREEN('g'),
    BLUE('b'),
    VIOLET('v');

    private final char character;

    Color(char c) {
        this.character = c;
    }

    public char getCharacter() {
        return character;
    }

    /**
     * Returns the distance to the next color.
     * @param nextColor the next color.
     * @return the distance to that color.
     */
    public int next(Color nextColor) {
        int distance;
        int thisOrdinal = this.ordinal();
        int thatOrdinal = nextColor.ordinal();
        if (thisOrdinal < thatOrdinal) {
            distance = thatOrdinal - thisOrdinal;
        } else {
            distance = (Color.values().length + thatOrdinal) - thisOrdinal;
        }
        return distance;
    }

    public static Optional<Color> fromChar(char c) {
        return Arrays.stream(Color.values())
                .filter(color -> color.getCharacter() == c)
                .findAny();
    }
}
