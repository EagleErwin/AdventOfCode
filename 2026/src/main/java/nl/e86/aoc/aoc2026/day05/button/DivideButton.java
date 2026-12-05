package nl.e86.aoc.aoc2026.day05.button;

import nl.e86.aoc.aoc2026.day05.Button;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class DivideButton implements Button {

    private static final Pattern BUTTON_TEXT_PATTERN = Pattern.compile("^\\[/(\\d)]$");

    private final int divisionFactor;

    public DivideButton(String buttonText) {
        Matcher matcher = BUTTON_TEXT_PATTERN.matcher(buttonText);
        String division = "";
        if (matcher.matches()) {
            division = matcher.group(1);
        } else {
            System.err.println("Unable to create DivideButton from " + buttonText);
        }
        this(Integer.parseInt(division));
    }

    private DivideButton(int divisionFactor) {
        this.divisionFactor = divisionFactor;
    }

    @Override
    public int press(int input) {
        return input / divisionFactor;
    }

    public static boolean isCreatableFrom(String buttonText) {
        return BUTTON_TEXT_PATTERN.matcher(buttonText).matches();
    }
}
