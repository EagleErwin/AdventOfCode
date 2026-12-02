package nl.e86.aoc.aoc2026.util;

public class Logger {
    private static boolean logEnabled = false;

    public static void enable() {
        Logger.logEnabled = true;
    }

    public static void log(String logLine) {
        if (logEnabled) {
            System.out.println(logLine);
        }
    }
}
