import birdie
import neotoma/syntax
import pprint

pub fn abstract_printing_test() {
  let pp = "neotoma" |> syntax.abstract() |> syntax.format()

  assert pp == "<<110, 101, 111, 116, 111, 109, 97>>"
  // Pretty printer prints the individual codepoints of each character
}

pub fn parse_forms_returns_scanner_errors_test() {
  let contents = "\"foo"

  syntax.parse_forms(contents)
  |> pprint.format
  |> birdie.snap("parse_forms_returns_scanner_errors_test")
}

pub fn parse_forms_returns_parser_errors_test() {
  let contents =
    "
  -define(line, true).
  -define(FMT(F,A), lists:flatten(io_lib:format(F,A))).
  "

  syntax.parse_forms(contents)
  |> pprint.format
  |> birdie.snap("parse_forms_returns_parser_errors_test")
}

pub fn parse_exprs_returns_scanner_errors_test() {
  let contents = "\"foo"

  syntax.parse_exprs(contents)
  |> pprint.format
  |> birdie.snap("parse_exprs_returns_scanner_errors_test")
}

pub fn parse_exprs_returns_parser_errors_test() {
  let contents = "Foo,"

  syntax.parse_exprs(contents)
  |> pprint.format
  |> birdie.snap("parse_exprs_returns_parser_errors_test")
}
