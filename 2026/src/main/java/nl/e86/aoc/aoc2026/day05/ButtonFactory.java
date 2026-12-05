package nl.e86.aoc.aoc2026.day05;

import nl.e86.aoc.aoc2026.day05.button.*;

public class ButtonFactory {
    public static Button getButton(String buttonAsString) {
        Button result;
        if (AppendButton.isCreatableFrom(buttonAsString)) {
            result = new AppendButton(buttonAsString);
        } else if (MultiplyButton.isCreatableFrom(buttonAsString)) {
            result = new MultiplyButton(buttonAsString);
        } else if (DivideButton.isCreatableFrom(buttonAsString)) {
            result = new DivideButton(buttonAsString);
        } else if (ReplaceButton.isCreatableFrom(buttonAsString)) {
            result = new ReplaceButton(buttonAsString);
        } else if (ToOctalButton.isCreatableFrom(buttonAsString)) {
            result = new ToOctalButton(buttonAsString);
        } else if (BackspaceButton.isCreatableFrom(buttonAsString)) {
            result = new BackspaceButton(buttonAsString);
        } else {
            System.err.println("Unable to create button from " + buttonAsString);
            result = null;
        }
        return result;
    }
}
