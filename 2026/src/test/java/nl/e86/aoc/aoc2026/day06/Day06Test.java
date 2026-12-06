package nl.e86.aoc.aoc2026.day06;

import org.junit.Assert;
import org.junit.Ignore;
import org.junit.Test;

public class Day06Test {
    @Test
    public void testDay06_1() {
        String output = Day06.calculatePart1("day06.1.input");
        Assert.assertEquals(6, Integer.parseInt(output));
    }

    @Ignore
    @Test
    public void testDay06_2() {
        String output = Day06.calculatePart2("day06.1.input");
        Assert.assertEquals(-1, Integer.parseInt(output));
    }
}
