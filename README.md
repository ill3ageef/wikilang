# WikiLang

A small scripting language for exploring Wikipedia. It has the usual building blocks (variables, functions, `if`, loops, lists) plus built-ins that read Wikipedia's link graph, such as finding the chain of links from one article to another.

```
print path("Bahrain", "Scala (programming language)", 100);
// [Bahrain, ISO 3166, Common Language Infrastructure, Scala (programming language)]
```

## Running

You need [Scala CLI](https://scala-cli.virtuslab.org/).

```
scala-cli run . -- myscript.wl   # run a file
scala-cli run .                  # start the REPL
```

Answers from Wikipedia are cached in `~/.cache/wikilang/en.json`, so a second run with the same pages is fast.

## The language

```
// Comments start with two slashes.
var pages = links("Bahrain");
print len(pages);

fun firstN(xs, n) {
    var result = list();
    for (var i = 0; i < n; i = i + 1) {
        result = append(result, get(xs, i));
    }
    return result;
}

print join(firstN(pages, 3), ", ");
```

- **Values:** numbers, strings, `true`, `false`, `nil`, lists and functions
- **Statements:** `var`, `fun`, `return`, `if`/`else`, `while`, `for`, `print`, and `{ }` blocks
- **Operators:** `+ - * /`, `== != < <= > >=`, `!`, `and`, `or`

### Built-in functions

| Function | What it does |
| --- | --- |
| `links(title)` | Titles of the pages that the page links to |
| `backlinks(title)` | Titles of the pages that link to the page |
| `path(from, to, maxDepth)` | The shortest chain of links from `from` to `to`, or `nil` if there's none within `maxDepth` steps |
| `list(a, b, ...)` | A new list |
| `len(x)` | Length of a list or string |
| `get(list, i)` | The item at index `i`, counting from 0 |
| `append(list, x)` | A new list with `x` added at the end |
| `concat(a, b)` | Two lists joined together |
| `join(list, sep)` | The items joined into one string |
| `clock()` | Seconds since 1970, for timing |

## Editor support

[vscode-wikilang/](vscode-wikilang/) is a VS Code extension that adds syntax highlighting and `Cmd+/` comment toggling for `.wl` files. See its [README](vscode-wikilang/README.md) for how to install it.
