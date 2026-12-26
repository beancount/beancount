use chumsky::error::Rich;
use chumsky::prelude::*;
use chumsky::text::whitespace;
use smallvec::SmallVec;

use crate::Error;
use crate::ast;
use crate::utils::{looks_like_currency, looks_like_date, split_tags_links_group};

use super::number::number_expr_parser;

pub(super) fn ws0_parser<'src>() -> impl Parser<'src, &'src str, (), Error<'src>> {
  choice((just(' '), just('\t'))).repeated().ignored()
}

pub(super) fn ws1_parser<'src>() -> impl Parser<'src, &'src str, (), Error<'src>> {
  choice((just(' '), just('\t')))
    .repeated()
    .at_least(1)
    .ignored()
}

pub(super) fn eol<'src>() -> impl Parser<'src, &'src str, (), Error<'src>> {
  choice((just("\r\n"), just("\n"))).ignored()
}

pub(super) fn line_end<'src>() -> impl Parser<'src, &'src str, (), Error<'src>> {
  choice((eol(), end()))
}

pub(super) fn not_eol_parser<'src>() -> impl Parser<'src, &'src str, char, Error<'src>> {
  any().filter(|c: &char| *c != '\n' && *c != '\r')
}

pub(super) fn keyword_span_parser<'src>(
  keyword: &'static str,
) -> impl Parser<'src, &'src str, ast::Span, Error<'src>> {
  just(keyword).map_with(|_, e| {
    let span: SimpleSpan = e.span();
    ast::Span::from_range(span.start, span.end)
  })
}

pub(super) fn quoted_string_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  // Only \" is special; all other characters, including backslashes, are taken literally.
  let escape_quote = just('\\').ignore_then(just('"'));
  // Allow newlines in quoted strings; only an unescaped '"' terminates.
  let unescaped = any().filter(|c: &char| *c != '"');

  just('"')
    .ignore_then(choice((escape_quote, unescaped)).repeated().to_slice())
    .then_ignore(just('"'))
    .map_with(|_: &str, e| {
      let span: SimpleSpan = e.span();
      let slice: &str = e.slice();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), slice)
    })
}

pub(super) fn bare_string_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  any()
    .filter(|c: &char| !c.is_whitespace())
    .repeated()
    .at_least(1)
    .to_slice()
    .map_with(|value: &str, e| {
      let span: SimpleSpan = e.span();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), value)
    })
}

fn is_account_body_char(c: char) -> bool {
  c.is_alphanumeric() || c == '-'
}

pub(super) fn account_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  let first_head = one_of('A'..='Z');
  let first_tail = any().filter(|c: &char| is_account_body_char(*c)).repeated();

  let next_head = any().filter(|c: &char| c.is_uppercase() || c.is_numeric());
  let next_tail = any().filter(|c: &char| is_account_body_char(*c)).repeated();

  first_head
    .then(first_tail)
    .then(
      just(':')
        .ignore_then(next_head.then(next_tail))
        .repeated()
        .at_least(1),
    )
    .to_slice()
    .map_with(|value: &str, e| {
      let span: SimpleSpan = e.span();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), value)
    })
}

pub(super) fn spanned_token_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  any()
    .filter(|c: &char| !c.is_whitespace())
    .repeated()
    .at_least(1)
    .to_slice()
    .map_with(|value: &str, e| {
      let span: SimpleSpan = e.span();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), value)
    })
}

pub(super) fn date_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  let digit = any().filter(|c: &char| c.is_ascii_digit());
  digit
    .repeated()
    .exactly(4)
    .then_ignore(just('-'))
    .then(digit.repeated().exactly(2))
    .then_ignore(just('-'))
    .then(digit.repeated().exactly(2))
    .to_slice()
    .map_with(|value: &str, e| {
      let span: SimpleSpan = e.span();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), value)
    })
}

pub(super) fn rest_trimmed_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  not_eol_parser()
    .filter(|c: &char| *c != ';')
    .repeated()
    .to_slice()
    .map_with(|value: &str, e| {
      let span: SimpleSpan = e.span();
      let start = span.start;
      let trimmed = value.trim();
      if trimmed.is_empty() {
        return ast::WithSpan::new(ast::Span::from_range(start, start), trimmed);
      }
      let offset = value.find(trimmed).unwrap_or(0);
      let span = ast::Span::from_range(start + offset, start + offset + trimmed.len());
      ast::WithSpan::new(span, trimmed)
    })
}

pub(super) fn tags_links_line_parser<'src>()
-> impl Parser<'src, &'src str, Vec<ast::WithSpan<&'src str>>, Error<'src>> {
  any()
    .filter(|c: &char| *c != '\n' && *c != '\r' && *c != ';')
    .repeated()
    .at_least(1)
    .to_slice()
    .map_with(|line: &str, e| {
      let span: SimpleSpan = e.span();
      let start = span.start;
      let trimmed = line.trim();
      let offset = line.find(trimmed).unwrap_or(0);
      let group_span =
        ast::Span::from_range(start + offset, start + offset + trimmed.len());
      let group = ast::WithSpan::new(group_span, trimmed);
      split_tags_links_group(group)
    })
    .filter(|tokens: &Vec<_>| {
      tokens
        .first()
        .is_some_and(|t| t.content.starts_with('#') || t.content.starts_with('^'))
    })
}

pub(super) fn inline_comment_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  ws0_parser()
    .ignore_then(just(';'))
    .ignore_then(not_eol_parser().repeated().to_slice())
    .map_with(|text: &str, e| {
      let span: SimpleSpan = e.span();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), text)
    })
}

pub(super) fn key_value_parser<'src>()
-> impl Parser<'src, &'src str, ast::KeyValue<'src>, Error<'src>> {
  let key = any()
    .filter(|c: &char| !c.is_whitespace() && *c != ':')
    .repeated()
    .at_least(1)
    .to_slice()
    .map_with(|value: &str, e| {
      let span: SimpleSpan = e.span();
      ast::WithSpan::new(ast::Span::from_range(span.start, span.end), value)
    });

  let bool_value = bare_string_parser().filter(|value| {
    value.content.eq_ignore_ascii_case("true")
      || value.content.eq_ignore_ascii_case("false")
  });

  let date_value = bare_string_parser().filter(|value| looks_like_date(value.content));

  let number_value = number_expr_parser().map_with(|expr, e| {
    let span = ast::Span::from_simple_span(e.span());
    let raw: &str = e.slice();
    ast::WithSpan::new(span, ast::KeyValueValue::Number { raw, expr })
  });

  let value = choice((
    quoted_string_parser().map(|value| value.map(ast::KeyValueValue::String)),
    bool_value.map(|value| {
      value.map(|raw| ast::KeyValueValue::Bool(raw.eq_ignore_ascii_case("true")))
    }),
    date_value.map(|value| value.map(ast::KeyValueValue::Date)),
    number_value,
    bare_string_parser().map(|value| value.map(ast::KeyValueValue::UnquotedString)),
  ));

  ws0_parser()
    .ignore_then(key)
    .then_ignore(ws0_parser())
    .then_ignore(just(':'))
    .then_ignore(ws0_parser())
    .then(value.or_not())
    .then_ignore(ws0_parser())
    .map_with(|(key, value), e| {
      let span: SimpleSpan = e.span();
      ast::KeyValue {
        span: ast::Span::from_range(span.start, span.end),
        key,
        value,
      }
    })
}

pub(super) fn indented_key_value_parser<'src>()
-> impl Parser<'src, &'src str, ast::KeyValue<'src>, Error<'src>> {
  let ws1 = ws1_parser();
  ws1.ignore_then(key_value_parser().filter(|kv| is_key_token(kv.key.content)))
}

pub(super) fn key_value_block_parser<'src>()
-> impl Parser<'src, &'src str, SmallVec<[ast::MetadataItem<'src>; 4]>, Error<'src>> + 'src
{
  choice((
    indented_key_value_line_parser().map(ast::MetadataItem::KeyValue),
    indented_comment_line_parser().map(ast::MetadataItem::Comment),
  ))
  .repeated()
  .at_least(1)
  .collect::<SmallVec<[ast::MetadataItem<'src>; 4]>>()
}

pub(super) fn indented_comment_line_parser<'src>()
-> impl Parser<'src, &'src str, ast::Comment<'src>, Error<'src>> + 'src {
  ws1_parser()
    .ignore_then(just(';'))
    .ignore_then(not_eol_parser().repeated())
    .to_slice()
    .map_with(|text: &str, e| {
      let span: SimpleSpan = e.span();
      let span = ast::Span::from_range(span.start, span.end);
      ast::Comment {
        span,
        text: ast::WithSpan::new(span, text),
      }
    })
    .then_ignore(line_end())
}

pub(super) fn indented_key_value_line_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithOptionalComment<'src, ast::KeyValue<'src>>, Error<'src>>
+ 'src {
  indented_key_value_parser()
    .then(inline_comment_parser().or_not())
    .then_ignore(line_end())
    .map_with(move |(mut kv, comment), e| {
      let span: SimpleSpan = e.span();
      let span = ast::Span::from_range(span.start, span.end);
      kv.span = span;
      ast::WithOptionalComment {
        content: kv,
        comment,
      }
    })
}

pub(super) fn is_key_token(raw: &str) -> bool {
  let mut chars = raw.chars();
  let first = match chars.next() {
    Some(val) => val,
    None => return false,
  };
  if !first.is_ascii_lowercase() {
    return false;
  }
  chars.all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_')
}

pub(super) fn currency_token_parser<'src>()
-> impl Parser<'src, &'src str, ast::WithSpan<&'src str>, Error<'src>> {
  bare_string_parser().filter(|value| looks_like_currency(value.content))
}

pub(super) fn raw_directive_recovery_parser<'src>()
-> impl Parser<'src, &'src str, ast::Directive<'src>, Error<'src>> + 'src {
  let eol = choice((just("\r\n").to(()), just('\n').to(())));
  let restart = choice((
    eol
      .then(any().filter(|c: &char| !matches!(c, ' ' | '\t' | '\n' | '\r')))
      .to(()),
    eol.then(ws0_parser()).then(just(';')).to(()),
    end().to(()),
  ))
  .rewind();

  restart
    .not()
    .ignore_then(any())
    .repeated()
    .at_least(0)
    .to_slice()
    .then(eol.or_not())
    .try_map(
      |(consumed, newline): (&str, Option<()>), span: SimpleSpan| {
        if consumed.is_empty() && newline.is_none() {
          Err(recovery_error(span))
        } else {
          Ok((consumed, newline))
        }
      },
    )
    .map_with(move |(_consumed, _newline), e| {
      let span: SimpleSpan = e.span();
      let consumed: &str = e.slice();

      let (text, end) = if consumed.ends_with("\r\n") {
        (
          &consumed[..consumed.len().saturating_sub(2)],
          span.end.saturating_sub(2),
        )
      } else if consumed.ends_with('\n') {
        (
          &consumed[..consumed.len().saturating_sub(1)],
          span.end.saturating_sub(1),
        )
      } else {
        (consumed, span.end)
      };

      ast::Directive::Raw(ast::Raw {
        span: ast::Span::from_range(span.start, end),
        text,
      })
    })
}

fn recovery_error<'src>(span: SimpleSpan) -> Rich<'src, char> {
  Rich::custom(span, "expected directive")
}

pub(super) fn directive_end_parser2<'src>()
-> impl Parser<'src, &'src str, (), Error<'src>> + 'src {
  eol().repeated().then_ignore(choice((
    end(),
    any()
      .filter(|c: &char| !(*c).is_whitespace())
      .ignored()
      .rewind(),
  )))
}

pub(super) fn directive_end_parser<'src>()
-> impl Parser<'src, &'src str, (), Error<'src>> + 'src {
  choice((
    whitespace().repeated().then(end()).ignored(),
    eol()
      .then(any().filter(|c: &char| !(*c).is_whitespace()))
      .ignored(),
  ))
  .ignored()
  .rewind()
}
