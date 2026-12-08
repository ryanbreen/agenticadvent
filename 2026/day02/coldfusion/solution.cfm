<cfscript>
colors = "roygbv";
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
program = fileRead(inputPath).trim();

// Distance from color index `from` to the next waypoint of color index `to` (1..6).
function distance(from, to) {
    return (to - from - 1 + 6) % 6 + 1;
}

function part1() {
    var pos = 0;
    var total = 0;
    for (var ch in program.toCharArray()) {
        var target = colors.indexOf(ch);
        total += distance(pos, target);
        pos = target;
    }
    return total;
}

function part2() {
    var counts = [0, 0, 0, 0, 0, 0];
    for (var ch in program.toCharArray()) {
        counts[colors.indexOf(ch) + 1]++;
    }
    var pos = 0;
    var total = 0;
    // Furthest first: same color (6), then the one just before it (5), and so on.
    for (var remaining = len(program); remaining > 0; remaining--) {
        for (var step = 0; step < 6; step++) {
            var target = (pos - step + 6) % 6;
            if (counts[target + 1] > 0) {
                counts[target + 1]--;
                total += distance(pos, target);
                pos = target;
                break;
            }
        }
    }
    return total;
}

writeOutput("Part 1: " & part1() & chr(10));
writeOutput("Part 2: " & part2() & chr(10));
</cfscript>
