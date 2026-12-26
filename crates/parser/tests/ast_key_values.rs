#[path = "ast_common.rs"]
mod common;
use beancount_parser::ast::{Directive, KeyValueValue, MetadataItem, NumberExpr};
use common::{expect_ast_at, parse_ast};

#[test]
fn collects_key_values_on_note_and_document() {
  let input = [
    "2013-01-01 note Assets:Cash \"hello\"",
    "  key: \"value\"",
    "  num: 42",
    "",
    "2013-01-02 document Assets:Cash \"a.pdf\" #t ^l",
    "  desc: \"receipt\"",
    "",
  ]
  .join("\n");

  let directives = parse_ast(&input, "meta.bean");
  assert_eq!(directives.len(), 2);

  let note = expect_ast_at(&directives, 0, |d| match d {
    Directive::Note(n) => Some(n),
    _ => None,
  });
  assert_eq!(note.key_values.len(), 2);

  let MetadataItem::KeyValue(line0) = &note.key_values[0] else {
    panic!("expected key value, got {:?}", note.key_values[0]);
  };
  assert_eq!(line0.content.key.content, "key");
  assert_eq!(
    line0.content.value.as_ref().map(|v| &v.content),
    Some(&KeyValueValue::String("\"value\""))
  );

  let MetadataItem::KeyValue(line1) = &note.key_values[1] else {
    panic!("expected key value, got {:?}", note.key_values[1]);
  };
  assert_eq!(line1.content.key.content, "num");
  assert!(matches!(
    line1.content.value.as_ref().map(|v| &v.content),
    Some(KeyValueValue::Number { expr: NumberExpr::Literal(literal), .. }) if literal.content == "42"
  ));

  let doc = expect_ast_at(&directives, 1, |d| match d {
    Directive::Document(d) => Some(d),
    _ => None,
  });
  assert_eq!(doc.key_values.len(), 1);
  let MetadataItem::KeyValue(line) = &doc.key_values[0] else {
    panic!("expected key value, got {:?}", doc.key_values[0]);
  };
  assert_eq!(line.content.key.content, "desc");
  assert_eq!(
    line.content.value.as_ref().map(|v| &v.content),
    Some(&KeyValueValue::String("\"receipt\""))
  );
}

#[test]
fn parses_unquoted_string_value() {
  let input = ["2013-01-01 note Assets:Cash \"hello\"", "  key: value", ""].join("\n");

  let directives = parse_ast(&input, "meta.bean");
  assert_eq!(directives.len(), 1);

  let note = expect_ast_at(&directives, 0, |d| match d {
    Directive::Note(n) => Some(n),
    _ => None,
  });
  let MetadataItem::KeyValue(line) = &note.key_values[0] else {
    panic!("expected key value, got {:?}", note.key_values[0]);
  };
  assert_eq!(line.content.key.content, "key");
  assert_eq!(
    line.content.value.as_ref().map(|v| &v.content),
    Some(&KeyValueValue::UnquotedString("value"))
  );
}

#[test]
fn number_value_preserves_raw_source() {
  let input = [
    "pushmeta a: -(1-2)",
    "pushmeta b: (1+2)*3",
    "pushmeta c: 1+2",
    "",
  ]
  .join("\n");

  let directives = parse_ast(&input, "meta.bean");
  assert_eq!(directives.len(), 3);
  let raw_values: Vec<String> = directives
    .iter()
    .map(|directive| match directive {
      Directive::PushMeta(pm) => pm
        .value
        .as_ref()
        .map(|value| value.content.as_str().into_owned())
        .unwrap_or_default(),
      other => panic!("expected pushmeta, got {other:?}"),
    })
    .collect();
  assert_eq!(raw_values, vec!["-(1-2)", "(1+2)*3", "1+2"]);
}

#[test]
fn preserves_comments_in_metadata_block() {
  let input = [
    "2013-01-01 open Assets:Cash",
    "  foo: 1 ; first comment",
    "  ; standalone comment",
    "  bar: 2",
    "",
  ]
  .join("\n");

  let directives = parse_ast(&input, "meta.bean");
  assert_eq!(directives.len(), 1);
  let open = expect_ast_at(&directives, 0, |d| match d {
    Directive::Open(open) => Some(open),
    _ => None,
  });

  assert_eq!(open.key_values.len(), 3);
  let MetadataItem::KeyValue(foo) = &open.key_values[0] else {
    panic!("expected key value, got {:?}", open.key_values[0]);
  };
  assert_eq!(foo.content.key.content, "foo");
  assert_eq!(
    foo.comment.as_ref().map(|comment| comment.content),
    Some(" first comment")
  );
  let MetadataItem::Comment(comment) = &open.key_values[1] else {
    panic!("expected comment, got {:?}", open.key_values[1]);
  };
  assert_eq!(comment.text.content, "  ; standalone comment");
  let MetadataItem::KeyValue(bar) = &open.key_values[2] else {
    panic!("expected key value, got {:?}", open.key_values[2]);
  };
  assert_eq!(bar.content.key.content, "bar");
  assert_eq!(bar.comment, None);
}
