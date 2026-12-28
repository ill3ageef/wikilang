// What do two articles have in common? Find the pages that both of them link to.
// Comparing two long lists one item at a time is slow here: this takes about 20 seconds.

fun contains(xs, x) {
    for (var i = 0; i < len(xs); i = i + 1) {
        if (get(xs, i) == x) return true;
    }
    return false;
}

fun intersect(a, b) {
    var out = list();
    for (var i = 0; i < len(a); i = i + 1) {
        var x = get(a, i);
        if (contains(b, x)) out = append(out, x);
    }
    return out;
}

fun common(a, b) {
    var both = intersect(links(a), links(b));
    print a + " and " + b + " both link to " + len(both) + " pages, including:";
    for (var i = 0; i < len(both) and i < 10; i = i + 1) {
        print "  " + get(both, i);
    }
}

common("Espresso", "Cappuccino");
