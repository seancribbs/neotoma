import gleam/result
import neotoma/ir/grammar as g
import neotoma/passes/check_labels
import neotoma/passes/concrete_erlang
import neotoma/passes/eliminate_dead_matches
import neotoma/passes/expand_charclasses
import neotoma/passes/expand_repetition
import neotoma/passes/flatten_cases
import neotoma/passes/generate_abstract
import neotoma/passes/generate_prelude
import neotoma/passes/memo_analysis
import neotoma/passes/process_code_blocks
import neotoma/passes/prohibit_indirect_lr
import neotoma/passes/prune_unused_vars
import neotoma/passes/rename_rules
import neotoma/passes/rewrite_simple_lr
import neotoma/passes/simplify
import neotoma/passes/uniquify
import neotoma/syntax

pub type CompileError {
  CyclesDetected(prohibit_indirect_lr.CyclesDetected)
  CodeError(syntax.ParseError)
  InvalidLabels(List(check_labels.InvalidLabel))
}

pub fn compile(grammar: g.Grammar) -> Result(String, CompileError) {
  use _ <- result.try(result.map_error(
    check_labels.check_labels(grammar),
    InvalidLabels,
  ))

  let phase1 =
    grammar
    |> rename_rules.rename_rules()
    |> expand_charclasses.expand_charclasses
    |> expand_repetition.expand_repetition
    |> rewrite_simple_lr.rewrite_simple_lr
    |> prohibit_indirect_lr.prohibit_indirect_lr

  use g1 <- result.try(result.map_error(phase1, CyclesDetected))
  let g = simplify.simplify(g1)
  let memos = memo_analysis.memo_analysis(g)

  use phase2 <-
    result.map(
      result.map_error(process_code_blocks.process_code_blocks(g), CodeError),
      _,
    )

  phase2
  |> generate_abstract.generate_abstract_rule_functions(memos)
  |> flatten_cases.flatten_cases()
  |> uniquify.uniquify()
  |> prune_unused_vars.prune_unused_vars()
  |> eliminate_dead_matches.eliminate_dead_matches()
  |> generate_prelude.generate_prelude(phase2)
  |> concrete_erlang.lower
  |> syntax.format
}
