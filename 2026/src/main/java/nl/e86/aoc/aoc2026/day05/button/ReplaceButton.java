package nl.e86.aoc.aoc2026.day05.button;

import nl.e86.aoc.aoc2026.day05.Button;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class ReplaceButton implements Button {

    private static final Pattern BUTTON_TEXT_PATTERN = Pattern.compile("^\\[(\\d)->(\\d)]$");
    private final char oldValue;
    private final char newValue;

    public ReplaceButton(String buttonText) {
        int o = 0;
        int n = 0;
        Matcher matcher = BUTTON_TEXT_PATTERN.matcher(buttonText);
        if (matcher.matches()) {
            o = Integer.parseInt(matcher.group(1));
            n = Integer.parseInt(matcher.group(2));
        } else {
            System.err.println("Unable to create ReplaceButton from " + buttonText);
        }
        this(o, n);
    }

    private ReplaceButton(int oldValue, int newValue) {
        this.oldValue = Character.forDigit(oldValue, 10);
        this.newValue = Character.forDigit(newValue, 10);
    }

    @Override
    public int press(int input) {
        String inputAsString = String.valueOf(input);
        StringBuilder sb = new StringBuilder();
        for (char c : inputAsString.toCharArray()) {
            if (c == oldValue) {
                sb.append(newValue);
            } else {
                sb.append(c);
            }
        }
        return Integer.parseInt(sb.toString());
    }

    public static boolean isCreatableFrom(String buttonText) {
        return BUTTON_TEXT_PATTERN.matcher(buttonText).matches();
    }
}
