package nl.e86.aoc.aoc2026.day03;

import nl.e86.aoc.aoc2026.util.InputDataReader;
import nl.e86.aoc.aoc2026.util.Logger;

import java.util.List;

public class Day03 {
    public static String calculatePart1(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        Forest forest = new Forest(inputValues);

        int numberOfSquares = forest.findSquares();
        return String.valueOf(numberOfSquares);
    }

    public static String calculatePart2(String filename) {
        Logger.enable();
        List<String> inputValues = InputDataReader.readInput(filename);
        Forest forest = new Forest(inputValues);

        int numberOfSquares = forest.findSquares(true);

        return String.valueOf(numberOfSquares);
    }

    public static void main(String[] args) {
        System.out.println("Part 1: " + calculatePart1("day03.input"));

        System.out.println("Part 2: " + calculatePart2("day03.input"));
    }
}