package nl.e86.aoc.aoc2026.day02;

import org.junit.Assert;
import org.junit.Test;

public class Day02Test {
    @Test
    public void testDay02_1() {
        String output = Day02.calculatePart1("day02.1.input");
        Assert.assertEquals(16, Integer.parseInt(output));
    }

    @Test
    public void testDay02_1_2() {
        String output = Day02.calculatePart1("day02.2.input");
        Assert.assertEquals(11, Integer.parseInt(output));
    }

    @Test
    public void testDay02_1_3() {
        String output = Day02.calculatePart1("day02.3.input");
        Assert.assertEquals(30, Integer.parseInt(output));
    }

    @Test
    public void testDay02_1_4() {
        String output = Day02.calculatePart1("day02.4.input");
        Assert.assertEquals(35, Integer.parseInt(output));
    }

    @Test
    public void testDay02_2() {
        String output = Day02.calculatePart2("day02.5.input");
        Assert.assertEquals(32, Integer.parseInt(output));
    }

    @Test
    public void testDay02_2_2() {
        String output = Day02.calculatePart2("day02.6.input");
        Assert.assertEquals(33, Integer.parseInt(output));
    }

    @Test
    public void testDay02_2_3() {
        String output = Day02.calculatePart2("day02.7.input");
        Assert.assertEquals(55, Integer.parseInt(output));
    }

    @Test
    public void testDay02_2_4() {
        String output = Day02.calculatePart2("day02.8.input");
        Assert.assertEquals(103, Integer.parseInt(output));
    }
}
