import gleam/int
import gleam/io
import gleam/list
import gleam/option
import gleam/string
import neotoma/code
import neotoma/compile
import neotoma/ir/grammar as g
import neotoma/passes/prohibit_indirect_lr
import neotoma/syntax

pub fn main() -> Nil {
  let grammar =
    g.Grammar(
      name: "generate_abstract_memoization_test",
      rules: [
        g.Definition(
          name: "start",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Terminal(g.String("(")))),
              g.Primary(g.Labeled(
                g.Primary(
                  g.OneOrMore(g.Primary(g.Atomic(g.Nonterminal("inner")))),
                ),
                "Inner",
              )),
              g.Primary(g.Atomic(g.Terminal(g.String(")")))),
            ],
            option.Some(code.Unparsed("Inner")),
          ),
        ),
        g.Definition(
          name: "inner",
          expr: g.Primary(g.Atomic(g.Terminal(g.Anything))),
        ),
      ],
      top_level_code: option.None,
    )

  case compile.compile(grammar) {
    Ok(output) -> io.println(output)
    Error(compile.CyclesDetected(prohibit_indirect_lr.CyclesDetected(cycles:))) -> {
      let cycles =
        list.map(cycles, string.join(_, " -> ")) |> string.join("\n  ")
      io.print_error(
        "Indirect left-recursion detected in grammar:\n  " <> cycles <> "\n",
      )
      Nil
    }
    Error(compile.CodeError(parse_error)) -> handle_parse_errors(parse_error)
    Error(compile.InvalidLabels(labels)) -> {
      list.each(labels, fn(il) {
        io.print_error(
          "Invalid variable binding '" <> il.binding <> "' in rule " <> il.rule,
        )
      })
      Nil
    }
  }
}

fn handle_parse_errors(parse_error: syntax.ParseError) -> Nil {
  let format_location = fn(loc) {
    case loc {
      syntax.Line(l) -> "line " <> int.to_string(l)
      syntax.LineAndColumn(line:, column:) ->
        "line " <> int.to_string(line) <> " column " <> int.to_string(column)
    }
  }
  let #(message, location) = case parse_error {
    syntax.ParserError(message, location) -> #(
      "Parser error " <> message,
      location,
    )
    syntax.ScannerError(syntax.Illegal(string), location) -> #(
      "Scanner error: illegal " <> string,
      location,
    )
    syntax.ScannerError(syntax.Unterminated(string), location) -> #(
      "Scanner error: unterminated " <> string,
      location,
    )
    syntax.ScannerError(syntax.Indentation, location) -> #(
      "Scanner error: indentation",
      location,
    )
    syntax.ScannerError(syntax.WhiteSpace, location) -> #(
      "Scanner error: whitespace",
      location,
    )
    syntax.ScannerError(syntax.StringConcat, location) -> #(
      "Scanner error: string concat",
      location,
    )
    syntax.ScannerError(syntax.Base(string), location) -> #(
      "Scanner error: base " <> string,
      location,
    )
    syntax.ScannerError(syntax.Unknown(string), location) -> #(
      "Scanner error: " <> string,
      location,
    )
  }

  io.println(message <> " @ " <> format_location(location))
}
