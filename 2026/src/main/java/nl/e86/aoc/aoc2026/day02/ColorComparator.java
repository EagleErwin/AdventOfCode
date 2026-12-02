package nl.e86.aoc.aoc2026.day02;

import java.util.Comparator;

public class ColorComparator implements Comparator<Color> {
    @Override
    public int compare(Color o1, Color o2) {
        if (o1 == o2) {
            return 0;
        } else if (o1 == Color.RED) {
            return -1;
        } else if (o2 == Color.RED) {
            return 1;
        } else {
            return -o1.compareTo(o2);
        }
    }
}
