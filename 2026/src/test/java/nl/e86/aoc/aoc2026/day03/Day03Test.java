package nl.e86.aoc.aoc2026.day03;

import org.junit.Assert;
import org.junit.Test;

public class Day03Test {
    @Test
    public void testDay03_1() {
        String output = Day03.calculatePart1("day03.1.input");
        Assert.assertEquals(1, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_2() {
        String output = Day03.calculatePart1("day03.2.input");
        Assert.assertEquals(1, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_3() {
        String output = Day03.calculatePart1("day03.3.input");
        Assert.assertEquals(1, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_4() {
        String output = Day03.calculatePart1("day03.4.input");
        Assert.assertEquals(1, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_5() {
        String output = Day03.calculatePart1("day03.5.input");
        Assert.assertEquals(2, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_6() {
        String output = Day03.calculatePart1("day03.6.input");
        Assert.assertEquals(2, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_7() {
        String output = Day03.calculatePart1("day03.7.input");
        Assert.assertEquals(2, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_8() {
        String output = Day03.calculatePart1("day03.8.input");
        Assert.assertEquals(2, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_9() {
        String output = Day03.calculatePart1("day03.9.input");
        Assert.assertEquals(5, Integer.parseInt(output));
    }

    @Test
    public void testDay03_1_10() {
        String output = Day03.calculatePart1("day03.10.input");
        Assert.assertEquals(30, Integer.parseInt(output));
    }
}
