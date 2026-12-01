package nl.e86.aoc.aoc2026.day01;

import org.junit.Assert;
import org.junit.Ignore;
import org.junit.Test;

public class Day01Test {
    @Test
    public void testDay01_1() {
        String output = Day01.calculatePart1("day01.1.input");
        Assert.assertEquals(186276, Integer.parseInt(output));
    }

    @Ignore
    @Test
    public void testDay01_2() {
        String output = Day01.calculatePart2("day01.1.input");
        Assert.assertEquals(6, Integer.parseInt(output));
    }
}
