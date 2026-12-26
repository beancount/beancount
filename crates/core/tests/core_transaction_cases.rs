#[path = "core_common.rs"]
mod common;
use beancount_core::{KeyValueValue, NumberExpr, Transaction};
use beancount_parser::ast::{Directive, PriceOperator, TransactionBody};
use common::{lines, parse_as};
use jiff::civil::date;

#[test]
fn transaction_directive_with_postings() {
  let input = lines(&[
    r#"2011-01-01 * "Payee" "Narration""#,
    r#"  txn_meta: FALSE"#,
    r#"  Assets:Cash  -10 USD {100 USD, "label", *, 2011-02-02} @ EUR"#,
    r#"    raw: 123"#,
    r#"  Expenses:Food 10 USD {{1 # 2 USD}} @@ 2 EUR"#,
    r#"    status: pending"#,
  ]);

  let txn: Transaction = parse_as(&input, "book.bean");

  assert_eq!(txn.txn.as_deref(), Some("*"));
  assert_eq!(txn.payee.as_deref(), Some("Payee"));
  assert_eq!(txn.narration.as_deref(), Some("Narration"));
  assert_eq!(txn.key_values.len(), 1);
  assert!(matches!(
    txn.key_values[0].value,
    Some(KeyValueValue::Bool(false))
  ));
  assert_eq!(txn.postings.len(), 2);

  let p1 = &txn.postings[0];
  assert_eq!(p1.account, "Assets:Cash");
  assert!(matches!(p1.price_operator, Some(PriceOperator::PerUnit)));
  let cost1 = p1.cost_spec.as_ref().expect("p1 cost");
  assert!(cost1.raw.contains('*'));
  assert_eq!(cost1.date, Some(date(2011, 2, 2)));
  assert_eq!(cost1.label, None);
  let cost1_amount = cost1.amount.as_ref().expect("p1 cost amount");
  assert!(matches!(cost1_amount.per, Some(NumberExpr::Literal(ref n)) if n == "100"));
  assert_eq!(cost1_amount.currency.as_deref(), Some("USD"));
  let price1 = p1.price_annotation.as_ref().expect("p1 price");
  assert!(matches!(price1.number, NumberExpr::Missing));
  assert_eq!(price1.currency.as_deref(), Some("EUR"));
  assert!(matches!(
    p1.key_values[0].value,
    Some(KeyValueValue::Number(NumberExpr::Literal(ref s))) if s == "123"
  ));

  let p2 = &txn.postings[1];
  assert_eq!(p2.account, "Expenses:Food");
  assert!(matches!(p2.price_operator, Some(PriceOperator::Total)));
  let p2_cost = p2.cost_spec.as_ref().expect("p2 cost");
  assert!(p2_cost.is_total);
  let p2_amount = p2_cost.amount.as_ref().expect("p2 cost amount");
  assert!(matches!(p2_amount.per, Some(NumberExpr::Literal(ref n)) if n == "1"));
  assert!(matches!(p2_amount.total, Some(NumberExpr::Literal(ref n)) if n == "2"));
  assert_eq!(p2_amount.currency.as_deref(), Some("USD"));
  let price2 = p2.price_annotation.as_ref().expect("p2 price");
  assert!(matches!(price2.number, NumberExpr::Literal(ref n) if n == "2"));
  assert_eq!(price2.currency.as_deref(), Some("EUR"));
  assert!(
    matches!(p2.key_values[0].value, Some(KeyValueValue::UnquotedString(ref s)) if s == "pending")
  );
}

#[test]
fn transaction_with_custom_flag() {
  let input = lines(&[
    r#"2015-01-01 P "Padding""#,
    r#"  Assets:Cash           1 USD"#,
    r#"  Equity:Other         -1 USD"#,
  ]);

  let txn: Transaction = parse_as(&input, "book.bean");

  assert_eq!(txn.txn.as_deref(), Some("P"));
  assert_eq!(txn.postings.len(), 2);
  assert_eq!(txn.postings[0].account, "Assets:Cash");
  assert_eq!(txn.postings[1].account, "Equity:Other");
}

#[test]
fn transaction_tags_and_links_content() {
  let input = lines(&[
    r#"2013-06-22 * "Payee" "Narr"  #b ^link1"#,
    r#"  Assets:Cash 1 USD"#,
    r#"  #c ^link2 #a"#,
  ]);

  let directives = beancount_parser::parse_lossy(&input);

  assert_eq!(directives.len(), 1, "{:?}", directives);
  let txn = match &directives[0] {
    Directive::Transaction(txn) => txn,
    other => panic!("expected transaction, got {other:?}"),
  };
  assert_eq!(
    txn
      .body
      .iter()
      .filter(|item| matches!(item, TransactionBody::Posting(_)))
      .count(),
    1
  );
  assert_eq!(
    txn.tags.iter().map(|tag| tag.content).collect::<Vec<_>>(),
    vec!["b"]
  );
  assert_eq!(
    txn
      .links
      .iter()
      .map(|link| link.content)
      .collect::<Vec<_>>(),
    vec!["link1"]
  );
}

#[test]
fn transaction_body_comment_can_be_indented() {
  let input = lines(&[
    r#"2013-06-22 * "Payee" "Narr""#,
    r#"  ; body comment"#,
    r#"  Assets:Cash 1 USD"#,
  ]);

  let directives = beancount_parser::parse_lossy(&input);
  assert_eq!(directives.len(), 1, "{:?}", directives);
  let txn = match &directives[0] {
    Directive::Transaction(txn) => txn,
    other => panic!("expected transaction, got {other:?}"),
  };
  assert_eq!(txn.body.len(), 2);
  assert_eq!(txn.span.end, input.len());
  match &txn.body[0] {
    TransactionBody::Comment(comment) => {
      assert_eq!(comment.text.content, "  ; body comment");
    }
    other => panic!("expected body comment, got {other:?}"),
  }
  match &txn.body[1] {
    TransactionBody::Posting(posting) => {
      assert_eq!(posting.content.account.content, "Assets:Cash");
    }
    other => panic!("expected posting, got {other:?}"),
  }
}

#[test]
fn transaction_body_comments_between_postings() {
  let input = lines(&[
    r#"2015-06-07 * "x""#,
    r#"  ; before"#,
    r#"  Assets:Cash 1 USD"#,
    r#"  ; between"#,
    r#"  Expenses:Food -1 USD"#,
    r#"  ; after"#,
  ]);

  let txn: Transaction = parse_as(&input, "book.bean");
  assert_eq!(txn.postings.len(), 2);
  assert_eq!(txn.postings[0].account, "Assets:Cash");
  assert_eq!(txn.postings[1].account, "Expenses:Food");
}

#[test]
fn transaction_body_tags_links_before_postings() {
  let input = lines(&[
    r#"2015-06-07 * "x""#,
    r#"  #trip ^link ; body comment"#,
    r#"  Assets:Cash 1 USD"#,
    r#"  Expenses:Food -1 USD"#,
  ]);

  let txn: Transaction = parse_as(&input, "book.bean");
  assert_eq!(txn.tags.len(), 1);
  assert_eq!(txn.tags[0], "trip");
  assert_eq!(txn.links.len(), 1);
  assert_eq!(txn.links[0], "link");
  assert_eq!(txn.postings.len(), 2);
}

#[test]
fn transaction_stops_before_leaking_comment() {
  let input = lines(&[
    r#"2013-06-22 * "Payee" "Narr""#,
    r#"  Assets:Cash 1 USD"#,
    r#"; unrelated top-level comment"#,
    r#"2013-06-23 * "Next" "Narr2""#,
    r#"  Assets:Cash 2 USD"#,
  ]);

  let directives = beancount_parser::parse_lossy(&input);
  assert_eq!(directives.len(), 3);

  assert!(matches!(directives[0], Directive::Transaction(_)));
  assert!(matches!(directives[1], Directive::Comment(_)));
  assert!(matches!(directives[2], Directive::Transaction(_)));
}

#[test]
fn transaction_with_tags_and_inline_comments() {
  let input = lines(&[
    r#"2010-01-12 *   "Payee"  "Narration"   #tag1  ; headercmt"#,
    r#"    Assets:Cash   -10   USD    ;comment1"#,
    r#"        Expenses:Food  10   USD   ;comment2"#,
  ]);

  let txn: Transaction = parse_as(&input, "book.bean");

  assert_eq!(txn.date, date(2010, 1, 12));
  assert_eq!(txn.txn.as_deref(), Some("*"));
  assert_eq!(txn.payee.as_deref(), Some("Payee"));
  assert_eq!(txn.narration.as_deref(), Some("Narration"));
  assert_eq!(txn.tags.len(), 1);
  assert_eq!(txn.tags[0], "tag1");
  assert_eq!(txn.links.len(), 0);

  assert_eq!(txn.postings.len(), 2);

  let posting1 = &txn.postings[0];
  assert_eq!(posting1.account, "Assets:Cash");
  let amount1 = posting1.amount.as_ref().expect("posting1 amount");
  assert!(matches!(amount1.number, NumberExpr::Literal(ref n) if n == "-10"));
  assert_eq!(amount1.currency.as_deref(), Some("USD"));
  assert_eq!(posting1.comment.as_deref(), Some("comment1"));

  let posting2 = &txn.postings[1];
  assert_eq!(posting2.account, "Expenses:Food");
  let amount2 = posting2.amount.as_ref().expect("posting2 amount");
  assert!(matches!(amount2.number, NumberExpr::Literal(ref n) if n == "10"));
  assert_eq!(amount2.currency.as_deref(), Some("USD"));
  assert_eq!(posting2.comment.as_deref(), Some("comment2"));
}
