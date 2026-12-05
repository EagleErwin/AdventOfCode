package nl.e86.aoc.aoc2026.day05.button;

import nl.e86.aoc.aoc2026.day05.Button;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class MultiplyButton implements Button {

    private static final Pattern BUTTON_TEXT_PATTERN = Pattern.compile("^\\[\\*(\\d)]$");

    private final int multiplication;

    public MultiplyButton(String buttonText) {        Matcher matcher = BUTTON_TEXT_PATTERN.matcher(buttonText);
        String mult = "";
        if (matcher.matches()) {
            mult = matcher.group(1);
        } else {
            System.err.println("Unable to create MultiplyButton from " + buttonText);
        }
        this(Integer.parseInt(mult));
    }

    private MultiplyButton(int multiplication) {
        this.multiplication = multiplication;
    }

    @Override
    public int press(int input) {
        return input * multiplication;
    }

    public static boolean isCreatableFrom(String buttonText) {
        return BUTTON_TEXT_PATTERN.matcher(buttonText).matches();
    }
}
