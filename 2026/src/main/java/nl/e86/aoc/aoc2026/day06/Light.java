package nl.e86.aoc.aoc2026.day06;

import java.util.Collections;
import java.util.HashSet;
import java.util.Objects;
import java.util.Set;

public class Light {
    private final int lightId;
    private final Set<Light> neighbours = new HashSet<>();

    public Light(int lightId) {
        this.lightId = lightId;
    }

    public int getId() {
        return lightId;
    }

    public Set<Light> getNeighbours() {
        return Collections.unmodifiableSet(neighbours);
    }

    public boolean isCorner() {
        return neighbours.size() == 2;
    }

    public boolean isBorder() {
        return neighbours.size() == 3;
    }

    public void addNeighbour(Light neighbour) {
        this.neighbours.add(neighbour);
    }

    @Override
    public boolean equals(Object o) {
        if (o == null || getClass() != o.getClass()) return false;
        Light light = (Light) o;
        return lightId == light.lightId;
    }

    @Override
    public int hashCode() {
        return Objects.hashCode(lightId);
    }

    @Override
    public String toString() {
        return "Light(" + lightId + ")";
    }
}
