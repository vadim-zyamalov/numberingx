// SPDX-License-Identifier: CC0-1.0

#import "numerado-vars.typ": *
#import "numerado-func.typ": *

/// Parse a style object into a specification dictionary
#let parse-style-spec(s) = {
  assert(type(s) == dictionary, message: "Invalid style: " + repr(s) + ".")
  assert("system" in s, message: repr(s) + " is missing a `system` key.")

  let sys = s.system
  // sys can be either solo string or array of "fixed" and integer.
  assert(
    sys in system-list or (type(sys) == array and sys.len() == 2 and sys.at(0) == "fixed" and type(sys.at(1)) == int),
    message: "Invalid system: " + repr(sys) + ".",
  )

  let style = (
    system: none,
    offset: none,
    fallback: none,
    min: none,
    max: none,
    negative: none,
    symbols: none,
  )

  (style.system, style.offset) = if type(sys) == array { sys } else { (sys, none) }

  style.fallback = if "fallback" in s {
    assert(
      type(s.fallback) == str,
      message: "Invalid fallback value: " + repr(s.fallback) + ".",
    )
    s.fallback
  } else {
    "decimal"
  }

  (style.min, style.max) = if "range" in s {
    assert(
      type(s.range) == array and s.range.len() == 2 and s.range.all(n => type(n) == int or n == "inf"),
      message: repr(s.range) + " is not a valid range.",
    )
    s.range.map(x => if x == "inf" { calc.inf } else { x })
  } else {
    (range-min.at(style.system), calc.inf)
  }

  style.negative = if style.system in allow-negative {
    if "negative" in s {
      assert(
        type(s.negative) in (str, content),
        message: "Invalid negative marker: " + repr(s.negative) + ".",
      )
      s.negative
    } else {
      "-"
    }
  }

  style.symbols = if s.system == "additive" {
    assert(
      "additive-symbols" in s,
      message: repr(s) + " is missing an `additive-symbols` key.",
    )
    assert(
      type(s.additive-symbols) == array and s.additive-symbols.len() > 0 and s.additive-symbols.all(is-value-symbol),
      message: "Invalid symbols: " + repr(s.additive-symbols) + ".",
    )
    s.additive-symbols
  } else {
    assert("symbols" in s, message: repr(s) + " is missing a `symbols` key.")
    assert(
      type(s.symbols) == array and s.symbols.len() > 0 and s.symbols.all(sym => type(sym) in (str, content)),
      message: "Invalid symbols: " + repr(s.symbols) + ".",
    )
    s.symbols
  }

  style
}

/// Parse a format string without ids being resolved.
/// Input: string
/// Output: dictionary containing the array of pieces and the final suffix.
/// Each piece is a dictionary of prefix and style id.
#let parse-format-to-ids(fmt) = {
  let pieces = ()
  let (acc, lex) = ("", fmt)
  while lex.len() > 0 {
    let i = lex.position(regex("[{}]"))
    if i == none {
      /// No {} --- no
      acc += lex
      lex = ""
    } else if lex.at(i + 1) == lex.at(i) {
      /// Account for double curly bracket
      acc += lex.slice(0, i + 1)
      lex = lex.slice(i + 2)
    } else if lex.at(i) == "{" {
      /// Pushing prefix-id pair
      let j = lex.position("}")
      assert(
        j != none,
        message: "Unclosed format rule in format string \"" + fmt + "\".",
      )
      pieces.push((prefix: acc + lex.slice(0, i), id: lex.slice(i + 1, j)))
      acc = ""
      lex = lex.slice(j + 1)
    } else {
      /// Lonely } is found
      assert(
        false,
        message: "Unpaired closing brace in format string \"" + fmt + "\".",
      )
    }
  }
  (pieces: pieces, suffix: acc)
}

/// Parse a format string and resolve style ids into specifications.
/// Input: string
/// Output: dictionary containing the array of pieces and the final suffix.
/// Each piece is a dictionary of prefix and style specification.
#let parse-format-to-specs(fmt, styles) = {
  let (pieces, suffix) = parse-format-to-ids(fmt)
  pieces = pieces.map(((prefix, id)) => {
    (prefix: prefix, style: get-style-by-id(id, styles))
  })
  (pieces: pieces, suffix: suffix)
}
