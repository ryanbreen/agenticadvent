<cfscript>
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
inputText = fileRead(inputPath).trim();

MAX_VALUE = 9999;

// Each button becomes a closure from displayed value to new value.
function makeButton(label) {
    if (label == "oct") {
        return function(v) { return val(formatBaseN(v, 8)); };
    }
    if (label == "bksp") {
        return function(v) { return int(v / 10); };
    }
    if (left(label, 1) == "*") {
        var factor = val(mid(label, 2, len(label)));
        return function(v) { return v * factor; };
    }
    if (left(label, 1) == "/") {
        var divisor = val(mid(label, 2, len(label)));
        return function(v) { return int(v / divisor); };
    }
    if (find("->", label)) {
        var from = listFirst(label, "-");
        var to = listLast(label, ">");
        return function(v) { return val(replace(v, from, to, "all")); };
    }
    return function(v) { return v == 0 ? val(label) : val(v & label); };
}

buttons = reMatch("\[([^\]]+)\]", inputText).map(function(token) {
    return makeButton(mid(token, 2, len(token) - 2));
});

function part1() {
    var seen = {0: true};
    var frontier = [0];
    for (var step = 1; step <= 3; step++) {
        var next = [];
        for (var value in frontier) {
            for (var press in buttons) {
                var result = press(value);
                if (!seen.keyExists(result)) {
                    seen[result] = true;
                    next.append(result);
                }
            }
        }
        frontier = next;
    }
    return structKeyArray(seen).reduce(function(sum, k) { return sum + k; }, 0);
}

function part2() {
    var seen = {0: true};
    var stack = [0];
    while (!stack.isEmpty()) {
        var value = stack.pop();
        for (var press in buttons) {
            var result = press(value);
            if (result <= MAX_VALUE && !seen.keyExists(result)) {
                seen[result] = true;
                stack.append(result);
            }
        }
    }
    return structKeyArray(seen).reduce(function(sum, k) { return sum + k; }, 0);
}

writeOutput("Part 1: " & part1() & chr(10));
writeOutput("Part 2: " & part2() & chr(10));
</cfscript>
