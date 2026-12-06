package nl.e86.aoc.aoc2026.day06;

import nl.e86.aoc.aoc2026.util.Coordinate;

import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static nl.e86.aoc.aoc2026.util.Logger.log;

public class Grid {
    private static final Pattern INPUT_STRING_PATTERN = Pattern.compile("^(\\d+)-([\\d+,]+)$");
    private Set<Light> lights = new HashSet<>();
    private boolean constructed = false;
    private int gridSize = -1;

    private Map<Coordinate, Light> lightsMap = new HashMap<>();

    public void addLightFromInput(String input) {
        Matcher matcher = INPUT_STRING_PATTERN.matcher(input);
        if (matcher.matches()) {
            int lightId = Integer.parseInt(matcher.group(1));
            Set<Light> newNeighbours = Arrays.stream(matcher.group(2).split(","))
                    .map(Integer::parseInt)
                    .map(Light::new)
                    .collect(Collectors.toSet());
            Light currentLight = getOrAdd(new Light(lightId));
            for (Light n : newNeighbours) {
                Light addedLight = getOrAdd(n);
                addedLight.addNeighbour(currentLight);
                currentLight.addNeighbour(addedLight);
            }
        } else {
            System.err.println("Unable to create light from input: " + input);
        }
    }

    private Light getOrAdd(Light newLight) {
        return lights.stream()
                .filter(newLight::equals)
                .findFirst()
                .orElseGet(() -> {
                    lights.add(newLight);
                    return newLight;
                });
    }

    public Light getCenterLight() {
        if (!constructed) {
            construct();
        }
        Coordinate center = new Coordinate((gridSize - 1) / 2, (gridSize - 1) / 2);
        return lightsMap.get(center);
    }

    private void construct() {
        if (constructed) {
            return;
        }
        lights.stream()
                .filter(Light::isCorner)
                .findFirst()
                .ifPresent(l -> {
                    Coordinate position = new Coordinate(0, 0);
                    lightsMap.put(position, l);
                });
        int x = 0;
        int y = 0;
        Light currentLight = lightsMap.get(new Coordinate(x, y));
        int startId = currentLight.getId();
        log("Found a corner, using as top left: " + startId);
        // Fill the top row
        while (!currentLight.isCorner() || currentLight.getId() == startId) {
            for (Light n : currentLight.getNeighbours()) {
                if ((n.isBorder() || n.isCorner()) && !lightsMap.containsValue(n)) {
                    x++;
                    currentLight = n;
                    lightsMap.put(new Coordinate(x, y), currentLight);
                    log("Found the element for " + new Coordinate(x, y) + ": " + currentLight);
                    break;
                }
            }
        }
        log("Finished the top row. Top right corner: " + lightsMap.get(new Coordinate(x, y)).getId());
        gridSize = lightsMap.size();
        log("Grid width: "+ gridSize);

        for (y = 1; y < gridSize; ++y) {
            // Find the first element in the row
            x = 0;
            Light lightAboveCurrent = lightsMap.get(new Coordinate(x, y - 1));
            for (Light l : lightAboveCurrent.getNeighbours()) {
                if ((l.isBorder() || l.isCorner()) && !lightsMap.containsValue(l)) {
                    currentLight = l;
                    lightsMap.put(new Coordinate(x, y), currentLight);
                    log("Found the element for " + new Coordinate(x, y) + ": " + currentLight);
                    break;
                }
            }
            boolean added = true;
            while (added) {
                added = false;
                Light lightAboveNext = lightsMap.get(new Coordinate(x + 1, y - 1));
                // Find the light that has currentLight and light above as neighbours.
                for (Light n : currentLight.getNeighbours()) {
                    if (n.getNeighbours().contains(lightAboveNext) && !lightsMap.containsValue(n)) {
                        x++;
                        currentLight = n;
                        lightsMap.put(new Coordinate(x, y), currentLight);
                        log("Found the element for " + new Coordinate(x, y) + ": " + currentLight);
                        added = true;
                        break;
                    }
                }
            }
            log("Next row: " + (y + 1));

        }
        constructed = true;
    }
}
