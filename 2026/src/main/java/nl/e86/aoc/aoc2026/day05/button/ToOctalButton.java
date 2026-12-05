package nl.e86.aoc.aoc2026.day05.button;

import nl.e86.aoc.aoc2026.day05.Button;

import java.util.regex.Pattern;

public class ToOctalButton implements Button {

    private static final Pattern BUTTON_TEXT_PATTERN = Pattern.compile("^\\[oct]$");

    public ToOctalButton(String buttonText) {
        super();
    }

    @Override
    public int press(int input) {
        return Integer.parseInt(Integer.toOctalString(input));
    }

    public static boolean isCreatableFrom(String buttonText) {
        return BUTTON_TEXT_PATTERN.matcher(buttonText).matches();
    }
}
