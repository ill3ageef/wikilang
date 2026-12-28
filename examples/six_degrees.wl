// How many clicks does it take to get from one article to another?

fun route(from, to) {
    var p = path(from, to, 6);
    if (p == nil) {
        print from + " -> " + to + ": no route within 6 clicks";
        return;
    }
    print (len(p) - 1) + " clicks: " + join(p, " -> ");
}

route("Pizza", "Moon");
route("Octopus", "Quantum mechanics");
route("Chess", "Black hole");
route("Coffee", "Mount Everest");
