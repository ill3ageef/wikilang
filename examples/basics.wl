// A tour of the language itself. No Wikipedia needed.

// Variables, strings and numbers.
var name = "WikiLang";
print "Hello from " + name + "!";

// Recursive functions.
fun fib(n) {
    if (n < 2) return n;
    return fib(n - 1) + fib(n - 2);
}

// Loops and lists.
var fibs = list();
for (var i = 0; i < 15; i = i + 1) {
    fibs = append(fibs, fib(i));
}
print "The first 15 Fibonacci numbers: " + join(fibs, ", ");

// Functions are values: pass one to another.
fun map(xs, f) {
    var out = list();
    for (var i = 0; i < len(xs); i = i + 1) {
        out = append(out, f(get(xs, i)));
    }
    return out;
}

fun square(x) { return x * x; }
print "Squares: " + join(map(list(1, 2, 3, 4, 5), square), " ");

// while loops: how many times must you fold a sheet of paper (0.1 mm thick)
// before it is thicker than the Moon is far away (384,400 km)?
var thickness = 0.0001;   // in metres
var folds = 0;
while (thickness < 384400000) {
    thickness = thickness * 2;
    folds = folds + 1;
}
print "Folds to reach the Moon: " + folds;

// and, or, and nil.
var nothing = nil;
if (nothing == nil and folds > 40) print "nil means no value, and " + folds + " > 40.";
