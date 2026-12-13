import birdie
import gleam/option
import neotoma/code
import neotoma/ir/grammar as g
import neotoma/ir/mini_erl
import neotoma/passes/expand_charclasses
import neotoma/passes/expand_repetition
import neotoma/passes/flatten_cases
import neotoma/passes/generate_abstract
import neotoma/passes/memo_analysis
import neotoma/passes/process_code_blocks
import neotoma/passes/prohibit_indirect_lr
import neotoma/passes/rename_rules
import neotoma/passes/rewrite_simple_lr
import neotoma/passes/simplify
import neotoma/passes/uniquify
import pprint

pub fn uniquify_renames_generated_variables_test() {
  let title = "uniquify_renames_generated_variables_test"
  let p1 =
    g.Grammar(
      name: title,
      rules: [
        g.Definition(
          name: "a",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.String("todo")))),
            g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("do_this")))),
                g.Primary(g.Atomic(g.Nonterminal("b"))),
              ],
              option.None,
            ),
            g.Primary(g.Atomic(g.Terminal(g.String("done")))),
          ]),
        ),
        g.Definition(
          name: "b",
          expr: g.Primary(g.Atomic(g.Terminal(g.String("doing")))),
        ),
      ],
      top_level_code: option.None,
    )
    |> prepasses

  p1
  |> uniquify.uniquify
  |> pprint.format
  |> birdie.snap(title)
}

pub fn uniquify_retains_user_supplied_variables_test() {
  let title = "uniquify_retains_user_supplied_variables_test"
  let p1 =
    g.Grammar(
      name: title,
      rules: [
        g.Definition(
          name: "a",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.String("todo")))),
            g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("do_this")))),
                g.Primary(g.Labeled(
                  g.Primary(g.Atomic(g.Nonterminal("b"))),
                  "B",
                )),
              ],
              option.Some(code.Generated(mini_erl.Variable("B", mini_erl.User))),
            ),
            g.Primary(g.Atomic(g.Terminal(g.String("done")))),
          ]),
        ),
        g.Definition(
          name: "b",
          expr: g.Primary(g.Atomic(g.Terminal(g.String("doing")))),
        ),
      ],
      top_level_code: option.None,
    )
    |> prepasses

  p1
  |> uniquify.uniquify
  |> pprint.format
  |> birdie.snap(title)
}

pub fn uniquify_renames_repetition_expansion_vars_test() {
  let title = "uniquify_renames_repetition_expansion_vars_test"
  let p1 =
    g.Grammar(
      name: title,
      rules: [
        g.Definition(
          name: "root",
          expr: g.Primary(
            g.ZeroOrMore(g.Sequence(
              [
                g.Primary(g.Atomic(g.Terminal(g.String("a")))),
                g.Primary(g.Atomic(g.Terminal(g.Anything))),
              ],
              option.None,
            )),
          ),
        ),
      ],
      top_level_code: option.None,
    )
    |> prepasses

  p1
  |> uniquify.uniquify
  |> pprint.format
  |> birdie.snap(title)
}

fn prepasses(grammar: g.Grammar) -> List(mini_erl.Form) {
  let assert Ok(g1) =
    grammar
    |> rename_rules.rename_rules
    |> expand_charclasses.expand_charclasses
    |> expand_repetition.expand_repetition
    |> rewrite_simple_lr.rewrite_simple_lr
    |> prohibit_indirect_lr.prohibit_indirect_lr
  let g = simplify.simplify(g1)
  let memos = memo_analysis.memo_analysis(g)

  let assert Ok(phase2) = process_code_blocks.process_code_blocks(g)

  phase2
  |> generate_abstract.generate_abstract_rule_functions(memos)
  |> flatten_cases.flatten_cases
}
