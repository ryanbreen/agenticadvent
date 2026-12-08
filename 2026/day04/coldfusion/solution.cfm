<cfscript>
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
lines = listToArray(fileRead(inputPath).trim(), chr(10));

// Smallest period p such that every residue class mod p holds at most one distinct known color.
function minPeriod(required string barcode) {
    var chars = barcode.toCharArray();
    var n = arrayLen(chars);
    for (var p = 1; p < n; p++) {
        var seen = [];
        arraySet(seen, 1, p, "");
        var ok = true;
        for (var i = 1; i <= n; i++) {
            var c = chars[i];
            if (c == "?") continue;
            var slot = (i - 1) % p + 1;
            if (seen[slot] == "") {
                seen[slot] = c;
            } else if (seen[slot] != c) {
                ok = false;
                break;
            }
        }
        if (ok) return p;
    }
    return max(n, 1);
}

part1 = 0;
for (line in lines) {
    part1 += minPeriod(trim(line));
}
part2 = minPeriod(arrayToList(lines.map((l) => trim(l)), ""));

writeOutput("Part 1: " & part1 & chr(10));
writeOutput("Part 2: " & part2 & chr(10));
</cfscript>
