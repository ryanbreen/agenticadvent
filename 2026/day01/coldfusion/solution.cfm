<cfscript>
// Tally how often each ID appears
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
counts = {};
for (id in listToArray(fileRead(inputPath), chr(10) & chr(13))) {
    id = trim(id);
    counts[id] = (counts[id] ?: 0) + 1;
}

// Sort IDs by frequency, most common first
ids = structKeyArray(counts);
arraySort(ids, function(a, b) {
    return counts[b] - counts[a];
});

function product(selected) {
    var result = 1;
    for (var id in selected) {
        result *= val(id);
    }
    return result;
}

writeOutput("Part 1: " & product(ids.slice(1, 3)) & chr(10));
writeOutput("Part 2: " & product(ids.slice(ids.len() - 2, 3)) & chr(10));
</cfscript>
