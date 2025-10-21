use nom::{
    branch::alt,
    bytes::complete::tag,
    character::complete::{char, multispace0},
    combinator::map,
    multi::separated_list0,
    number::complete::double,
    sequence::{delimited, preceded, separated_pair, terminated},
    IResult, Parser,
};
use nom::error::{Error as NomError, ErrorKind};
use std::collections::BTreeMap;

#[derive(Debug)]
enum JsonValue {
    String(String),
    Number(f64),
    #[allow(unused)]       
    Boolean(bool),
    Null,
    Array(Vec<JsonValue>),
    Object(std::collections::BTreeMap<String, JsonValue>),
}
fn parse_null(input:&str)->IResult<&str,JsonValue>{
    map(tag("null"), |_| JsonValue::Null).parse(input) 
}
fn parse_boolean(input:&str)->IResult<&str,JsonValue>{
    alt((
        map(tag("true"), |_| JsonValue::Boolean(true)),
        map(tag("false"), |_| JsonValue::Boolean(false)),
    )).parse(input)
}
fn parse_num(input:&str)->IResult<&str,JsonValue>
{
    map(double, JsonValue::Number).parse(input)
}
fn parse_str(input: &str) -> IResult<&str, JsonValue> {
    if !input.starts_with('"') {
        return Err(nom::Err::Error(NomError::new(input, ErrorKind::Char)));
    }

    let mut result = String::new();
    let len = input.len();
    let mut i = 1usize;
    let mut last = i;

    while i < len {
        let ch = input[i..].chars().next().unwrap();
        let ch_len = ch.len_utf8();
        match ch {
            '"' => {
                result.push_str(&input[last..i]);
                return Ok((&input[i + 1..], JsonValue::String(result)));
            }
            '\\' => {
                result.push_str(&input[last..i]);
                let esc_idx = i + ch_len;
                if esc_idx >= len {
                    return Err(nom::Err::Error(NomError::new(&input[i..], ErrorKind::Escaped)));
                }
                let esc = input[esc_idx..].chars().next().unwrap();
                i = esc_idx + esc.len_utf8();
                match esc {
                    '"' => result.push('"'),
                    '\\' => result.push('\\'),
                    '/' => result.push('/'),
                    'b' => result.push('\u{0008}'),
                    'f' => result.push('\u{000C}'),
                    'n' => result.push('\n'),
                    'r' => result.push('\r'),
                    't' => result.push('\t'),
                    'u' => {
                        if i + 4 > len {
                            return Err(nom::Err::Error(NomError::new(&input[esc_idx..], ErrorKind::Escaped)));
                        }
                        let digits = &input[i..i + 4];
                        let code = u16::from_str_radix(digits, 16)
                            .map_err(|_| nom::Err::Error(NomError::new(digits, ErrorKind::Escaped)))?;
                        i += 4;
                        let mut scalar = code as u32;

                        if (0xD800..=0xDBFF).contains(&code) {
                            if i + 2 > len || !input[i..].starts_with("\\u") {
                                return Err(nom::Err::Error(NomError::new(&input[i..], ErrorKind::Escaped)));
                            }
                            if i + 6 > len {
                                return Err(nom::Err::Error(NomError::new(&input[i..], ErrorKind::Escaped)));
                            }
                            let low_digits = &input[i + 2..i + 6];
                            let low = u16::from_str_radix(low_digits, 16)
                                .map_err(|_| nom::Err::Error(NomError::new(low_digits, ErrorKind::Escaped)))?;
                            if !(0xDC00..=0xDFFF).contains(&low) {
                                return Err(nom::Err::Error(NomError::new(low_digits, ErrorKind::Escaped)));
                            }
                            scalar = 0x10000
                                + (((code as u32 - 0xD800) << 10) | (low as u32 - 0xDC00));
                            i += 6;
                        }

                        if let Some(c) = char::from_u32(scalar) {
                            result.push(c);
                        } else {
                            return Err(nom::Err::Error(NomError::new(digits, ErrorKind::Escaped)));
                        }

                        last = i;
                        continue;
                    }
                    _ => {
                        return Err(nom::Err::Error(NomError::new(
                            &input[esc_idx..esc_idx + esc.len_utf8()],
                            ErrorKind::Escaped,
                        )));
                    }
                }
                last = i;
            }
            _ => {
                if ch <= '\u{1F}' {
                    return Err(nom::Err::Error(NomError::new(&input[i..], ErrorKind::Escaped)));
                }
                i += ch_len;
            }
        }
    }

    Err(nom::Err::Error(NomError::new(input, ErrorKind::Escaped)))
}
fn parse_value(input: &str) -> IResult<&str, JsonValue> {
    preceded(multispace0,alt((
        parse_null,
        parse_boolean,
        parse_num,
        parse_str,
        parse_array,
        parse_object
    ))).parse(input)
}
fn parse_array(input: &str) -> IResult<&str, JsonValue> {
    map(
        delimited(
            delimited(multispace0, char('['), multispace0),
            separated_list0(
                delimited(multispace0, char(','), multispace0),
                parse_value,
            ),
            delimited(multispace0, char(']'), multispace0),
        ),
        JsonValue::Array,
    ).parse(input)
  }


fn parse_pair(input: &str) -> IResult<&str, (String, JsonValue)> {
    map(
        separated_pair(
            delimited(multispace0, parse_str, multispace0),
            delimited(multispace0, char(':'), multispace0),
            parse_value,
        ),
        |(k, v)| match k {
            JsonValue::String(s) => (s, v),
            _ => unreachable!("JSON 键必须是字符串"),
        },
    ).parse(input)
}

fn parse_object(input: &str) -> IResult<&str, JsonValue> {
    map(
        delimited(
            delimited(multispace0, char('{'), multispace0),
            separated_list0(
                delimited(multispace0, char(','), multispace0),
                parse_pair,
            ),
            delimited(multispace0, char('}'), multispace0),
        ),
        |pairs: Vec<(String, JsonValue)>| JsonValue::Object(pairs.into_iter().collect::<BTreeMap<_, _>>()),
    ).parse(input)
}

fn parse_json(input: &str) -> IResult<&str, JsonValue> {
    terminated(
        preceded(multispace0, parse_value),
        multispace0,
    ).parse(input)
}

fn main() {
    let json_str=r#"
{
  "string": "Hello \"JSON\"!\nNew line & unicode: 吃葡萄不吐葡萄皮",
  "escaped_string": "Escapes: \\\" \\\\ \\u0041 \\t \\r \\n",
  "integer": 42,
  "negative_integer": -7,
  "floating_point": 3.14159,
  "scientific_notation": -1.23e-4,
  "boolean_true": true,
  "boolean_false": false,
  "null_value": null,
  "array": [
    "text",
    0,
    1.5,
    true,
    false,
    null,
    [
      "nested array",
      {
        "deep_object": "value"
      }
    ]
  ],
  "object": {
    "empty_object": {},
    "empty_array": [],
    "nested": {
      "key": "value",
      "another_array": [
        1,
        2,
        3,
        {
          "deep_key": "deep_value"
        }
      ]
    }
  }
}
"#;
    let res=parse_json(json_str);
    println!("{:#?}",res);
    // println!("{:?}",parse_null("null"));
    // println!("{:?}",parse_boolean("true"));
    // println!("{:?}",parse_num("123.45"));
    // println!("{:?}",parse_num("-67e+8"));
    // println!("{:?}",parse_num("0"));
    // println!("{:?}",parse_num("-0.001"));
    // println!("{:?}",parse_str(r#""Hello, \"world\"!""#));
    // println!("{:?}",parse_array(r#"[  "text", 0, 1.5, true, false, null,
    //     [ "nested array", { "deep_object": "value" } ] ]"#));
}
