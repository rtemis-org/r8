//! A chart as an element of a page of the web, and as a page of its own.
//!
//! The script that draws holds its libraries, so that a page requests nothing: it is
//! packed in `charts.js.gz`, and a page unpacks it.

use std::fmt::Write;
use std::sync::LazyLock;

use rtemis_r8::chart::Chart;

/// The script `charts.js.gz` in Base64.
static SCRIPT: LazyLock<String> = LazyLock::new(|| base64(include_bytes!("charts.js.gz")));

/// `document of a chart -> HTML`: an element that draws the chart that `document` states,
/// as [`Chart::document()`] writes it. Its identifier `id` is the page's own. Until the chart is
/// drawn, or where no script runs, the element shows the text `undrawn`. The script that
/// draws stands in one element of a page, given by `with_script`, in any order with the others.
pub fn chart_element(id: &str, document: &str, undrawn: &str, with_script: bool) -> String {
    let mut out = format!(
        "<div class=\"r8-chart\" id=\"{}\">{}</div>\
         <script>(globalThis.r8charts ??= []).push([{}, {}])</script>",
        escaped(id),
        escaped(undrawn),
        script_string(id),
        script_string(document)
    );
    if with_script {
        let _ = write!(
            out,
            "<script>(async()=>{{const s=document.createElement(\"script\");\
             s.textContent=await new Response(new Blob([Uint8Array.from(atob(\"{}\"),\
             c=>c.charCodeAt(0))]).stream().pipeThrough(new DecompressionStream(\"gzip\"))).text();\
             document.head.append(s)}})()</script>",
            *SCRIPT
        );
    }
    out
}

/// `chart -> HTML`: a page that draws `chart` at the size of its window, in the light or
/// the dark colors that the system prefers. It holds the values that it draws, and its
/// policy lets it request nothing.
pub fn chart_page(chart: &Chart) -> String {
    let undrawn = "This chart is not drawn. Open the page in a current browser that runs scripts.";
    format!(
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n\
         <meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; \
         script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data: blob:\">\n\
         <title>{}</title>\n<style>\n\
         :root {{ color-scheme: light dark; }}\n\
         body {{ margin: 0; background: #ffffff; font-family: sans-serif; }}\n\
         @media (prefers-color-scheme: dark) {{ body {{ background: #181818; }} }}\n\
         .r8-chart {{ box-sizing: border-box; height: 100vh !important; }}\n\
         </style>\n</head>\n<body>\n{}\n\
         <script>matchMedia(\"(prefers-color-scheme: dark)\").addEventListener(\"change\", \
         (e) => {{ document.body.dataset.scheme = e.matches ? \"dark\" : \"light\"; }});</script>\n\
         </body>\n</html>\n",
        escaped(&chart.to_string()),
        chart_element("chart", &chart.document(), undrawn, true)
    )
}

/// `text` within an element or an attribute in double quotes of HTML.
pub fn escaped(text: &str) -> String {
    let text = text.replace('&', "&amp;").replace('<', "&lt;");
    text.replace('>', "&gt;").replace('"', "&quot;")
}

/// `text` as a string of a script. Without `<` it neither ends the script's element nor
/// starts a comment.
fn script_string(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + text.len() / 8 + 2);
    out.push('"');
    for c in text.chars() {
        match c {
            '"' | '\\' => out.extend(['\\', c]),
            '<' | '\0'..' ' => {
                let _ = write!(out, "\\u{:04x}", u32::from(c));
            }
            c => out.push(c),
        }
    }
    out + "\""
}

fn base64(bytes: &[u8]) -> String {
    const DIGITS: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for three in bytes.chunks(3) {
        let at = |i: usize| u32::from(three.get(i).copied().unwrap_or(0));
        let bits = at(0) << 16 | at(1) << 8 | at(2);
        for i in 0..4 {
            out.push(match i <= three.len() {
                true => char::from(DIGITS[(bits >> (18 - 6 * i)) as usize & 63]),
                false => '=',
            });
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn base64_is_that_of_rfc_4648() {
        for (bytes, text) in [
            ("", ""),
            ("f", "Zg=="),
            ("fo", "Zm8="),
            ("foo", "Zm9v"),
            ("foob", "Zm9vYg=="),
            ("fooba", "Zm9vYmE="),
            ("foobar", "Zm9vYmFy"),
        ] {
            assert_eq!(base64(bytes.as_bytes()), text);
        }
        assert_eq!(base64(&[0xfb, 0xff]), "+/8=");
        // The first bytes of a gzip file.
        assert!(SCRIPT.starts_with("H4sI"));
    }

    #[test]
    fn no_text_of_a_chart_ends_its_element() {
        let document = "{\"a\":\"</script><!--<b> \\\" \\\\ é\u{2028}\"}\n\t";
        let element = chart_element("a\"b", document, "a < b & c", false);
        assert_eq!(element.matches("</script").count(), 1);
        assert!(
            element.starts_with(r#"<div class="r8-chart" id="a&quot;b">a &lt; b &amp; c</div>"#)
        );
        let (_, string) = element.split_once("push([\"a\\\"b\", ").expect("a script");
        let string = string.strip_suffix("])</script>").expect("its end");
        assert!(!string.contains('<'));
        // JSON reads the string as a script does.
        assert_eq!(
            serde_json::from_str::<String>(string).expect("a string"),
            document
        );
    }

    #[test]
    fn one_element_of_a_page_holds_the_script() {
        let [without, with] = [false, true].map(|s| chart_element("a", "{}", "", s));
        assert!(!without.contains("DecompressionStream"));
        let script = with.strip_prefix(&without).expect("the element first");
        assert!(script.contains(&*SCRIPT));
        assert_eq!(script.matches("<script>").count(), 1);
    }
}
