import neotoma/passes/rename_rules
import birdie
import gleam/option
import neotoma/ir/grammar as g
import neotoma/ir/mini_erl as a
import neotoma/ir/norep_code
import neotoma/passes/expand_charclasses
import neotoma/passes/expand_repetition
import neotoma/passes/flatten_cases
import neotoma/passes/generate_abstract
import neotoma/passes/generate_prelude
import neotoma/passes/memo_analysis
import neotoma/passes/process_code_blocks
import neotoma/passes/prohibit_indirect_lr
import neotoma/passes/rewrite_simple_lr
import neotoma/passes/simplify
import pprint

pub fn generate_prelude_adds_toplevel_forms_test() {
  // a <- "todo" / "do_this" b / "done";
  // b <- "doing";
  let title = "generate_prelude_adds_toplevel_forms_test"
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

  generate_prelude.generate_prelude(p1.0, p1.1)
  |> pprint.format
  |> birdie.snap(title)
}

fn prepasses(grammar: g.Grammar) -> #(List(a.Form), norep_code.Grammar) {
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

  let forms =
    phase2
    |> generate_abstract.generate_abstract_rule_functions(memos)
    |> flatten_cases.flatten_cases

  #(forms, phase2)
}
