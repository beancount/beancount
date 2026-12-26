use beancount_core::{BinaryOp, NumberExpr, number_expr_to_decimal, parse_decimal_literal};
use rust_decimal::Decimal;
use std::str::FromStr;

#[test]
fn validates_thousands_grouping() {
  for (raw, expected) in [
    ("12,345", "12345"),
    ("123,456.78", "123456.78"),
    ("1,000,000.00", "1000000.00"),
    ("- 227000", "-227000"),
  ] {
    let value = parse_decimal_literal(raw).unwrap_or_else(|err| panic!("{raw}: {err}"));
    assert_eq!(value, Decimal::from_str(expected).unwrap());
  }

  for raw in [
    "1,,000",
    "12,,000",
    "1,000,,000",
    ",000",
    "1234,567",
    "1,23,45,67,890.00",
    "1,00.00",
    "1,.00",
    "1.,00",
    "1.0,0",
    "1.000,",
    "10,00",
    "10,",
  ] {
    let err = parse_decimal_literal(raw).unwrap_err();
    assert!(
      err.message.contains("Invalid number format"),
      "{raw}: {}",
      err.message
    );
  }
}

#[test]
fn arithmetic_errors_do_not_panic() {
  let div_by_zero = NumberExpr::Binary {
    left: Box::new(NumberExpr::Literal("1".to_string())),
    op: BinaryOp::Div,
    right: Box::new(NumberExpr::Literal("0".to_string())),
  };
  let err = number_expr_to_decimal(&div_by_zero).unwrap_err();
  assert!(err.message.contains("DivisionByZero"), "{}", err.message);

  let invalid = NumberExpr::Binary {
    left: Box::new(NumberExpr::Literal("0".to_string())),
    op: BinaryOp::Div,
    right: Box::new(NumberExpr::Literal("0".to_string())),
  };
  let err = number_expr_to_decimal(&invalid).unwrap_err();
  assert!(err.message.contains("InvalidOperation"), "{}", err.message);
}
