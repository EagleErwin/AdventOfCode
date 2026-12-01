package nl.e86.aoc.aoc2026.day01;

import nl.e86.aoc.aoc2025.util.InputDataReader;

import java.util.*;

public class Day01 {
    public static String calculatePart1(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        HashMap<Integer, Integer> totals = new HashMap<>();
        inputValues.stream()
                .map(Integer::parseInt)
                .forEach(value -> {
                    if (totals.containsKey(value)) {
                        totals.put(value, totals.get(value) + 1);
                    } else {
                        totals.put(value, 1);
                    }
                });
        Integer result = totals.entrySet().stream()
                .sorted(Map.Entry.comparingByValue(Collections.reverseOrder()))
                .limit(3)
                .map(Map.Entry::getKey)
                .reduce((a, b) -> a * b)
                .orElse(0);
        return String.valueOf(result);
    }

    public static String calculatePart2(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        HashMap<Integer, Integer> totals = new HashMap<>();
        inputValues.stream()
                .map(Integer::parseInt)
                .forEach(value -> {
                    if (totals.containsKey(value)) {
                        totals.put(value, totals.get(value) + 1);
                    } else {
                        totals.put(value, 1);
                    }
                });
        Integer result = totals.entrySet().stream()
                .sorted(Map.Entry.comparingByValue())
                .limit(3)
                .map(Map.Entry::getKey)
                .reduce((a, b) -> a * b)
                .orElse(0);
        return String.valueOf(result);
    }

    public static void main(String[] args) {
        System.out.println("Part 1: " + calculatePart1("day01.input"));

        System.out.println("Part 2: " + calculatePart2("day01.input"));
    }
}