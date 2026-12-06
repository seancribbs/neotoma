import gleam/option
import gleam/set
import neotoma/ir/switch_op as g
import neotoma/passes/memo_analysis

pub fn memo_analysis_chooses_self_recursive_rules_test() {
  let title = "memo_analysis_chooses_self_recursive_rules"
  let input =
    // expression <- number expression_tail
    // expression_tail <- "+" number expression_tail / "-" number expression_tail / EPSILON
    // number <- [0-9]
    g.Grammar(
      title,
      [
        g.Definition(
          name: "expression",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Nonterminal("number"))),
              g.Primary(g.Atomic(g.Nonterminal("expression_tail"))),
            ],
            option.None,
          ),
        ),
        g.Definition(
          name: "expression_tail",
          expr: g.Choice([
            g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("+")))),
                g.Primary(g.Atomic(g.Nonterminal("number"))),
                g.Primary(g.Atomic(g.Nonterminal("expression_tail"))),
              ],
              option.None,
            ),
            g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("-")))),
                g.Primary(g.Atomic(g.Nonterminal("number"))),
                g.Primary(g.Atomic(g.Nonterminal("expression_tail"))),
              ],
              option.None,
            ),
            g.Primary(g.Atomic(g.Epsilon)),
          ]),
        ),
        g.Definition(
          name: "number",
          expr: g.Primary(
            g.Switch([
              #("0", option.None),
              #("1", option.None),
              #("2", option.None),
              #("3", option.None),
              #("4", option.None),
              #("5", option.None),
              #("6", option.None),
              #("7", option.None),
              #("8", option.None),
              #("9", option.None),
            ]),
          ),
        ),
      ],
      option.None,
    )

  assert set.from_list(["expression_tail"])
    == memo_analysis.memo_analysis(input)
}

pub fn memo_analysis_chooses_mutually_recursive_rules_test() {
  let title = "memo_analysis_chooses_mutually_recursive_rules"
  let input =
    // expression <- number expression_tail
    // expression_tail <- "+" number expression_tail / "-" number expression_tail / EPSILON
    // number <- [0-9]
    g.Grammar(
      title,
      [
        g.Definition(
          name: "expression",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Nonterminal("conditional"))),
            g.Primary(g.Atomic(g.Nonterminal("comparison"))),
            g.Primary(g.Atomic(g.Terminal(g.String("dummy")))),
          ]),
        ),
        g.Definition(
          name: "conditional",
          expr: g.Choice([
            g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("if")))),
                g.Primary(g.Atomic(g.Nonterminal("expression"))),
                g.Primary(g.Atomic(g.Terminal(g.String("then")))),
                g.Primary(g.Atomic(g.Nonterminal("expression"))),
                g.Primary(g.Atomic(g.Terminal(g.String("else")))),
                g.Primary(g.Atomic(g.Nonterminal("expression"))),
              ],
              option.None,
            ),
            g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("if")))),
                g.Primary(g.Atomic(g.Nonterminal("expression"))),
                g.Primary(g.Atomic(g.Terminal(g.String("then")))),
                g.Primary(g.Atomic(g.Nonterminal("expression"))),
              ],
              option.None,
            ),
          ]),
        ),
        g.Definition(
          name: "comparison",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.String("compare")))),
            g.Primary(g.Atomic(g.Nonterminal("expression"))),
            g.Primary(g.Atomic(g.Nonterminal("expression"))),
          ]),
        ),
      ],
      option.None,
    )

  assert set.from_list(["comparison", "conditional"])
    == memo_analysis.memo_analysis(input)
}
