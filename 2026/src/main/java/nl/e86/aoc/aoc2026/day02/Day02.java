package nl.e86.aoc.aoc2026.day02;

import nl.e86.aoc.aoc2026.util.InputDataReader;
import nl.e86.aoc.aoc2026.util.Logger;

import java.util.List;
import java.util.Optional;

public class Day02 {
    public static String calculatePart1(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        List<Color> program = inputValues.get(0).chars().mapToObj(i -> (char) i)
                .map(Color::fromChar)
                .flatMap(Optional::stream)
                .toList();

        int totalDistance = 0;
        Color currentColor = Color.RED;
        for (int i = 0; i < program.size(); ++i) {
            Color nextColor = program.get(i);
            totalDistance += currentColor.next(nextColor);
            Logger.log("Step size: " + currentColor.next(nextColor));
            currentColor = nextColor;
        }
        return String.valueOf(totalDistance);
    }

    public static String calculatePart2(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        List<Color> program = inputValues.get(0).chars().mapToObj(i -> (char) i)
                .map(Color::fromChar)
                .flatMap(Optional::stream)
                .sorted(new ColorComparator())
                .toList();

        Logger.log(program.toString());
        int totalDistance = 0;
        Color currentColor = Color.RED;
        for (int i = 0; i < program.size(); ++i) {
            Color nextColor = program.get(i);
            totalDistance += currentColor.next(nextColor);
            Logger.log("Step size: " + currentColor.next(nextColor));
            currentColor = nextColor;
        }
        return String.valueOf(totalDistance);
    }

    public static void main(String[] args) {
        System.out.println("Part 1: " + calculatePart1("day02.input"));

        System.out.println("Part 2: " + calculatePart2("day02.input"));
    }
}