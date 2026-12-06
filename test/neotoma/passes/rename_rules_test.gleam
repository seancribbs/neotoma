import birdie
import gleam/option
import neotoma/ir/grammar as g
import neotoma/passes/rename_rules
import pprint

pub fn rename_rules_removes_reserved_names_test() {
  let title = "rename_rules_removes_reserved_names_test"
  let input =
    g.Grammar(
      name: title,
      rules: [
        g.Definition(
          name: "file",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Terminal(g.String("(")))),
              g.Primary(g.Atomic(g.Nonterminal("string"))),
              g.Primary(g.Atomic(g.Terminal(g.String(")")))),
            ],
            option.None,
          ),
        ),
        g.Definition(
          name: "string",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.String(".")))),
            g.Primary(g.Atomic(g.Nonterminal("file"))),
          ]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> rename_rules.rename_rules
  |> pprint.format
  |> birdie.snap(title)
}
