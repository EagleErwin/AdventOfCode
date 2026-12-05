package nl.e86.aoc.aoc2026.day05.button;

import nl.e86.aoc.aoc2026.day05.Button;

import java.util.regex.Pattern;

public class BackspaceButton implements Button {

    private static final Pattern BUTTON_TEXT_PATTERN = Pattern.compile("^\\[bksp]$");

    public BackspaceButton(String buttonText) {
        super();
    }

    @Override
    public int press(int input) {
        int result;
        String inputAsString = String.valueOf(input);
        String newString = inputAsString.substring(0, inputAsString.length() - 1);
        if (newString.isEmpty()) {
            result = 0;
        } else {
            result = Integer.parseInt(newString);
        }
        return result;
    }

    public static boolean isCreatableFrom(String buttonText) {
        return BUTTON_TEXT_PATTERN.matcher(buttonText).matches();
    }
}
