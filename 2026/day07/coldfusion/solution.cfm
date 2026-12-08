<cfscript>
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
lines = listToArray(fileRead(inputPath).trim(), chr(10));

// Every instruction is a linear equation: sum(coeff * location) = (kx, ky).
// Locations defined more than once give extra equations that pin down
// otherwise unknown base locations, so solve the whole system by elimination.
solved = {};   // location -> {kx, ky, c: {other location: coeff}}, meaning loc = k - sum(c * other)

function reduce(eq) {
    var changed = true;
    while (changed) {
        changed = false;
        for (var loc in eq.c.keyArray()) {
            if (!solved.keyExists(loc) || !eq.c.keyExists(loc)) continue;
            var coeff = eq.c[loc];
            var s = solved[loc];
            eq.c.delete(loc);
            eq.kx -= coeff * s.kx;
            eq.ky -= coeff * s.ky;
            for (var other in s.c) {
                eq.c[other] = (eq.c[other] ?: 0) - coeff * s.c[other];
                if (abs(eq.c[other]) < 1e-9) eq.c.delete(other);
            }
            changed = true;
        }
    }
}

function absorb(eq) {
    reduce(eq);
    if (eq.c.isEmpty()) return;
    var pivot = eq.c.keyArray()[1];
    var a = eq.c[pivot];
    eq.c.delete(pivot);
    for (var other in eq.c) eq.c[other] /= a;
    solved[pivot] = {kx: eq.kx / a, ky: eq.ky / a, c: eq.c};
}

function position(loc) {
    var s = solved[loc];
    var x = s.kx;
    var y = s.ky;
    for (var other in s.c) {
        var p = position(other);
        x -= s.c[other] * p.x;
        y -= s.c[other] * p.y;
    }
    return {x: x, y: y};
}

function show(loc) {
    var p = position(loc);
    return round(p.x) & "," & round(p.y);
}

for (line in lines) {
    words = listToArray(trim(line), " ");
    name = words[1];
    if (words[3] == "at") {
        xy = listToArray(words[4]);
        absorb({c: {"#name#": 1}, kx: val(xy[1]), ky: val(xy[2])});
    } else if (words[3] == "between") {
        absorb({c: {"#name#": 2, "#words[4]#": -1, "#words[6]#": -1}, kx: 0, ky: 0});
    } else {
        delta = listToArray(words[3]);
        absorb({c: {"#name#": 1, "#words[5]#": -1}, kx: val(delta[1]), ky: val(delta[2])});
    }
}

writeOutput("Part 1: " & show("SHOVEL") & chr(10));
writeOutput("Part 2: " & show("X") & chr(10));
</cfscript>
