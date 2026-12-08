<cfscript>
// Day 8: Word Pass
// The extended string is never built: each position is traced back through
// the step that produced it until it lands inside the seed.
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
lines = listToArray(fileRead(inputPath).trim(), chr(10));
seed = trim(listLast(lines[1], ":"));
passStart = val(listLast(lines[2], ":"));
passLength = val(listLast(lines[3], ":"));
seedLen = len(seed);
partTwoOffset = 100000000000000;

// Length of the string after step n
function lengthAfter(n) {
    return seedLen + n * (n + 1) / 2;
}

// Smallest step whose result contains position p
function stepFor(p) {
    var n = int(sqr(2 * max(p - seedLen, 0)));
    while (n > 0 && lengthAfter(n - 1) >= p) n--;
    while (lengthAfter(n) < p) n++;
    return n;
}

// Letter at 1-based position p of the extended string
function letterAt(p) {
    while (p > seedLen) {
        var n = stepFor(p);
        var offset = p - lengthAfter(n - 1);
        p = 2 * n - offset;
    }
    return mid(seed, p, 1);
}

function password(start) {
    var out = createObject("java", "java.lang.StringBuilder").init();
    for (var i = 0; i < passLength; i++) {
        out.append(letterAt(start + i));
    }
    return out.toString();
}

writeOutput("Part 1: " & password(passStart) & chr(10));
writeOutput("Part 2: " & password(passStart + partTwoOffset) & chr(10));
</cfscript>
