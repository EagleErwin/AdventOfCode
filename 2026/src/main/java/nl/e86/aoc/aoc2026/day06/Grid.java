package nl.e86.aoc.aoc2026.day06;

import nl.e86.aoc.aoc2026.util.Coordinate;

import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static nl.e86.aoc.aoc2026.util.Logger.log;

public class Grid {
    private static final Pattern INPUT_STRING_PATTERN = Pattern.compile("^(\\d+)-([\\d+,]+)$");

    /*
    The light with ID 1 goes at coordinates 47,30.
    The light with ID 2 goes at coordinates 29,59.
    The light with ID 3 goes at coordinates 56,35.
     */
    private static final Map<Light, Coordinate> DESIRED_POSITIONS = new HashMap<>();
    static {
        DESIRED_POSITIONS.put(new Light(1), new Coordinate(47, 30));
        DESIRED_POSITIONS.put(new Light(2), new Coordinate(29, 59));
        DESIRED_POSITIONS.put(new Light(3), new Coordinate(56, 35));
    }

    private Map<Coordinate, Light> lightsMap = new HashMap<>();
    private final Set<Light> lights = new HashSet<>();
    private boolean constructed = false;
    private int gridSize = -1;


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
        Coordinate center = new Coordinate(0,0);
        return lightsMap.get(center);
    }

    public Coordinate getLocationOf(Light l) {
        if (!constructed) {
            construct();
        }
        for (Map.Entry<Coordinate, Light> entry : lightsMap.entrySet()) {
            if (entry.getValue().equals(l)) {
                return entry.getKey();
            }
        }
        System.err.println("Light " + l + " not found.");
        return null;
    }

    public void solve() {
        if (!constructed) {
            construct();
        }

        if (isSolved()) {
            return;
        }
        for (int i = 0; i < 3; ++i) {
            rotate();
            if (isSolved()) {
                return;
            }
        }
        flip();
        if (isSolved()) {
            return;
        }
        for (int i = 0; i < 3; ++i) {
            rotate();
            if (isSolved()) {
                return;
            }
        }

        System.err.println("Failed to solve grid.");
    }

    private boolean isSolved() {
        boolean solved = true;
        Coordinate pos1 = getLocationOf(new Light(1));
        Coordinate pos2 = getLocationOf(new Light(2));
        Coordinate pos3 = getLocationOf(new Light(3));

        int xOffset = DESIRED_POSITIONS.get(new Light(1)).getX() - pos1.getX();
        int yOffset = DESIRED_POSITIONS.get(new Light(1)).getY() - pos1.getY();

        if (pos2.getX() + xOffset == DESIRED_POSITIONS.get(new Light(2)).getX()
                && pos2.getY() + yOffset == DESIRED_POSITIONS.get(new Light(2)).getY()
                && pos3.getX() + xOffset == DESIRED_POSITIONS.get(new Light(3)).getX()
                && pos3.getY() + yOffset ==  DESIRED_POSITIONS.get(new Light(3)).getY()) {
            log("Solved anyway!");
            log("Position of 1 " + getLocationOf(new Light(1)));
            log("Position of 2 " + getLocationOf(new Light(2)));
            log("Position of 3 " + getLocationOf(new Light(3)));

            // Transpose
            HashMap<Coordinate, Light> transposedLightsMap = new HashMap<>();
            for (Map.Entry<Coordinate, Light> entry : lightsMap.entrySet()) {
                Coordinate currentCoordinate = entry.getKey();
                int newX = currentCoordinate.getX() + xOffset;
                int newY = currentCoordinate.getY() + yOffset;
                Coordinate newCoordinate = new Coordinate(newX, newY);
                transposedLightsMap.put(newCoordinate, entry.getValue());
            }
            lightsMap = transposedLightsMap;
            solved = true;
        }

        return solved;
    }

    private void rotate() {
        if (!constructed) {
            construct();
        }
        HashMap<Coordinate, Light> rotatedLightsMap = new HashMap<>();
        for (Map.Entry<Coordinate, Light> entry : lightsMap.entrySet()) {
            Coordinate currentCoordinate = entry.getKey();
            Coordinate newCoordinate = new Coordinate(currentCoordinate.getY(), -currentCoordinate.getX());
            rotatedLightsMap.put(newCoordinate, entry.getValue());
        }
        lightsMap = rotatedLightsMap;
    }

    private void flip() {
        if (!constructed) {
            construct();
        }
        HashMap<Coordinate, Light> rotatedLightsMap = new HashMap<>();
        for (Map.Entry<Coordinate, Light> entry : lightsMap.entrySet()) {
            Coordinate currentCoordinate = entry.getKey();
            Coordinate newCoordinate = new Coordinate(currentCoordinate.getX(), -currentCoordinate.getY());
            rotatedLightsMap.put(newCoordinate, entry.getValue());
        }
        lightsMap = rotatedLightsMap;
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

        // Transform to CCS
        HashMap<Coordinate, Light> transposedLightsMap = new HashMap<>();
        for (Map.Entry<Coordinate, Light> entry : lightsMap.entrySet()) {
            Coordinate currentCoordinate = entry.getKey();
            int newX = currentCoordinate.getX() - (gridSize - 1) / 2;
            int newY = currentCoordinate.getY() - (gridSize - 1) / 2;
            Coordinate newCoordinate = new Coordinate(newX, newY);
            transposedLightsMap.put(newCoordinate, entry.getValue());
        }
        lightsMap = transposedLightsMap;
        constructed = true;
    }
}
