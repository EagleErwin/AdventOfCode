package nl.e86.aoc.aoc2026.day05.button;

import nl.e86.aoc.aoc2026.day05.Button;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class AppendButton implements Button {
    private static final Pattern BUTTON_TEXT_PATTERN = Pattern.compile("^\\[(\\d)]$");
    private final int valueToAppend;

    public AppendButton(String buttonText) {
        Matcher matcher = BUTTON_TEXT_PATTERN.matcher(buttonText);
        String value = "";
        if (matcher.matches()) {
            value = matcher.group(1);
        } else {
            System.err.println("Unable to create AppendButton from " + buttonText);
        }
        this(Integer.parseInt(value));
    }

    private AppendButton(int valueToAppend) {
        this.valueToAppend = valueToAppend;
    }

    @Override
    public int press(int input) {
        return Integer.parseInt(String.valueOf(input) + valueToAppend);
    }

    public static boolean isCreatableFrom(String buttonText) {
        return BUTTON_TEXT_PATTERN.matcher(buttonText).matches();
    }
}
