package nl.e86.aoc.aoc2026.day05;

public interface Button {
    /**
     * Returns the new screen value if this button is pressed with the provided value on the screen.
     * @param input the current value on the screen.
     * @return the new value on the screen.
     */
    int press(int input);
}
