package nl.e86.aoc.aoc2026.day05;

import nl.e86.aoc.aoc2026.util.InputDataReader;
import nl.e86.aoc.aoc2026.util.Logger;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

import static nl.e86.aoc.aoc2026.util.Logger.log;

public class Day05 {
    public static String calculatePart1(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);
        String inputButtons = inputValues.getFirst();
        Set<Button> availableButtons = Arrays.stream(inputButtons.split(" "))
                .map(ButtonFactory::getButton)
                .collect(Collectors.toUnmodifiableSet());

        Set<Integer> possibleValues = new HashSet<>();

        for (Button b1 : availableButtons) {
            for (Button b2 : availableButtons) {
                for (Button b3 : availableButtons) {
                    int displayValue = 0;
                    possibleValues.add(b3.press(b2.press(b1.press(displayValue))));
                }
            }
        }

        int result = 0;
        for (Integer v : possibleValues) {
            log(v);
            result += v;
        }

        return String.valueOf(result);
    }

    public static String calculatePart2(String filename) {
        List<String> inputValues = InputDataReader.readInput(filename);

        return String.valueOf(0);
    }

    public static void main(String[] args) {
        System.out.println("Part 1: " + calculatePart1("day05.input"));

        System.out.println("Part 2: " + calculatePart2("day05.input"));
    }
}