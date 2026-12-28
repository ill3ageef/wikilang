// Which pages does an article link to that also link back to it?
// Those two-way links are usually its closest relatives.

fun contains(xs, x) {
    for (var i = 0; i < len(xs); i = i + 1) {
        if (get(xs, i) == x) return true;
    }
    return false;
}

var page = "Honey bee";
var out = links(page);
var into = backlinks(page);

var mutual = list();
for (var i = 0; i < len(out); i = i + 1) {
    var p = get(out, i);
    if (contains(into, p)) mutual = append(mutual, p);
}

print page + " links to " + len(out) + " pages and " + len(into) + " pages link to it.";
print len(mutual) + " of them go both ways. The first 15:";
for (var i = 0; i < len(mutual) and i < 15; i = i + 1) {
    print "  " + get(mutual, i);
}
