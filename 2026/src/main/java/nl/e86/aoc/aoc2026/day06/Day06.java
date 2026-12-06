package nl.e86.aoc.aoc2026.day06;

import nl.e86.aoc.aoc2026.util.Coordinate;
import nl.e86.aoc.aoc2026.util.InputDataReader;
import nl.e86.aoc.aoc2026.util.Logger;

import java.util.List;

public class Day06 {
    public static String calculatePart1(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        Grid lightsGrid = new Grid();

        for (String line : inputValues) {
            lightsGrid.addLightFromInput(line);
        }

        Light centerLight = lightsGrid.getCenterLight();
        return String.valueOf(centerLight.getId());
    }

    public static String calculatePart2(String filename) {
        int id = 2026;
        List<String> inputValues = InputDataReader.readInput(filename);
        Grid lightsGrid = new Grid();

        for (String line : inputValues) {
            lightsGrid.addLightFromInput(line);
        }
        lightsGrid.solve();
        Coordinate location = lightsGrid.getLocationOf(new Light(id));
        return location.getX() + "," + location.getY();
    }

    public static void main(String[] args) {
        System.out.println("Part 1: " + calculatePart1("day06.input"));

        System.out.println("Part 2: " + calculatePart2("day06.input"));
    }
}