//! Text output: lines of spans, each tagged with a role, which an encoder
//! writes as plain text, ANSI, HTML, or markdown; the choice of the output
//! type from the facts a host gathers; and the size of a value's memory.
//! Every interface of R8 prints through it, so a value reads the same in
//! each.

/// What a span of text is, which the theme maps to a style.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Role {
    /// The angle brackets around a type in a header.
    Bracket,
    /// A type's name.
    TypeName,
    /// An enum value's variant.
    Variant,
    /// A field's name, of a struct or a parameter.
    FieldName,
    /// A column's name, in a table's print.
    ColumnName,
    /// A field's value, or the head of a vector.
    Scalar,
    /// A measurement or count, such as a size or a length.
    Summary,
    /// The name of a double type.
    TypeNumber,
    /// The name of an integer type.
    TypeInteger,
    /// The name of a factor type.
    TypeCategorical,
    /// The name of a character type.
    TypeString,
    /// The name of a logical type.
    TypeBoolean,
    /// The name of a Date or POSIXct type.
    TypeDatetime,
    /// The name of any other base type: table, list, raw, JSON, maps, and R objects.
    TypeOther,
    /// Text an impl returns, which each encoder escapes.
    UserText,
    /// Emphasis for an impl's text, strong.
    Strong,
    /// Emphasis for an impl's text.
    Emphasis,
    /// Secondary text.
    Muted,
    /// Text to draw the eye to.
    Highlight,
    /// A missing value, such as a missing cell of a table and the count of them.
    Missing,
    /// A parameter that a generic dispatches on, in its print.
    Dispatch,
    /// A name in a message, written in backticks, such as a column's.
    Name,
    /// The label `Suggestion:` of a message, which leads to its actions.
    Suggestion,
    /// The code of an error, in brackets after its headline.
    ErrorCode,
    /// The code of a warning.
    WarningCode,
    /// The code of a message of information.
    InfoCode,
    /// Text without a role, such as separators and indentation.
    Plain,
}

impl Role {
    /// The role's name, as R and the encoders' class names write it.
    pub fn name(self) -> &'static str {
        match self {
            Role::Bracket => "bracket",
            Role::TypeName => "type_name",
            Role::Variant => "variant",
            Role::FieldName => "field_name",
            Role::ColumnName => "column_name",
            Role::Scalar => "scalar",
            Role::Summary => "summary",
            Role::TypeNumber => "type_number",
            Role::TypeInteger => "type_integer",
            Role::TypeCategorical => "type_categorical",
            Role::TypeString => "type_string",
            Role::TypeBoolean => "type_boolean",
            Role::TypeDatetime => "type_datetime",
            Role::TypeOther => "type_other",
            Role::UserText => "user_text",
            Role::Strong => "strong",
            Role::Emphasis => "emphasis",
            Role::Muted => "muted",
            Role::Highlight => "highlight",
            Role::Missing => "missing",
            Role::Dispatch => "dispatch",
            Role::Name => "name",
            Role::Suggestion => "suggestion",
            Role::ErrorCode => "error_code",
            Role::WarningCode => "warning_code",
            Role::InfoCode => "info_code",
            Role::Plain => "plain",
        }
    }

    /// The role of a name; `None` for an unknown name.
    pub fn from_name(name: &str) -> Option<Role> {
        Some(match name {
            "bracket" => Role::Bracket,
            "type_name" => Role::TypeName,
            "variant" => Role::Variant,
            "field_name" => Role::FieldName,
            "column_name" => Role::ColumnName,
            "scalar" => Role::Scalar,
            "summary" => Role::Summary,
            "type_number" => Role::TypeNumber,
            "type_integer" => Role::TypeInteger,
            "type_categorical" => Role::TypeCategorical,
            "type_string" => Role::TypeString,
            "type_boolean" => Role::TypeBoolean,
            "type_datetime" => Role::TypeDatetime,
            "type_other" => Role::TypeOther,
            "user_text" => Role::UserText,
            "strong" => Role::Strong,
            "emphasis" => Role::Emphasis,
            "muted" => Role::Muted,
            "highlight" => Role::Highlight,
            "missing" => Role::Missing,
            "dispatch" => Role::Dispatch,
            "name" => Role::Name,
            "suggestion" => Role::Suggestion,
            "error_code" => Role::ErrorCode,
            "warning_code" => Role::WarningCode,
            "info_code" => Role::InfoCode,
            "plain" => Role::Plain,
            _ => return None,
        })
    }
}

/// A run of text with one role.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Span {
    /// The text as the caller gave it, which every encoder writes with its
    /// control characters escaped ([`escape_controls`]).
    pub text: String,
    /// What the text is.
    pub role: Role,
    /// The text is written fainter than its role's style, so that it stands behind the
    /// text around it.
    pub is_faint: bool,
}

impl Span {
    /// A span of `text` with `role`.
    pub fn new(text: impl Into<String>, role: Role) -> Span {
        Span {
            text: text.into(),
            role,
            is_faint: false,
        }
    }

    /// The span's text as plain text, its control characters escaped
    /// ([`escape_controls`]).
    pub fn plain(&self) -> String {
        plain_text(&self.text)
    }
}

/// A line of text: its nesting depth and its spans. Every encoder indents a
/// line by two spaces per level of depth; the html encoder also records the
/// depth in the attribute `data-depth`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Line {
    /// The nesting depth: 0 for a value's header, 1 for its fields, and one
    /// more for the fields of each nested value.
    pub depth: usize,
    /// The spans of the line, without its indentation.
    pub spans: Vec<Span>,
}

impl Line {
    /// A line of `spans` at `depth`.
    pub fn new(depth: usize, spans: Vec<Span>) -> Self {
        Self { depth, spans }
    }

    /// The indentation of the line: two spaces per level of depth.
    pub fn indent(&self) -> String {
        "  ".repeat(self.depth)
    }

    /// The plain text of the line, its indentation included.
    pub fn plain(&self) -> String {
        let mut out = self.indent();
        for s in &self.spans {
            out.push_str(&plain_text(&s.text));
        }
        out
    }
}

impl From<Vec<Span>> for Line {
    /// A line of depth 0.
    fn from(spans: Vec<Span>) -> Self {
        Self::new(0, spans)
    }
}

/// Lines of spans: the layout of a value, or text an impl returns.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Text {
    /// The lines.
    pub lines: Vec<Line>,
}

impl Text {
    /// The plain text of each line, the reference that every encoding
    /// reduces to when its markup is removed.
    pub fn plain_lines(&self) -> Vec<String> {
        self.lines.iter().map(Line::plain).collect()
    }
}

/// The plain text, its lines joined by line breaks ([`encode_plain()`]).
impl std::fmt::Display for Text {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&encode_plain(self))
    }
}

/// The text of a span as plain text, in every role: its control characters
/// escaped ([`escape_controls`]), so that the width of the plain text is the
/// width that each encoding prints.
fn plain_text(text: &str) -> String {
    escape_controls(text).into_owned()
}

/// Whether a text that R8 shows writes the character `c` as an escape: a
/// control character of C0, DEL, or C1 (Unicode's general category Cc), or a
/// character that embeds, overrides, or isolates the direction of the text
/// after it (U+202A to U+202E, and U+2066 to U+2069), by which a terminal
/// shows characters in another order than the text holds them. The marks
/// U+200E, U+200F, and U+061C, which text of mixed scripts needs, are written
/// as they are.
pub(crate) fn is_escaped(c: char) -> bool {
    c.is_control() || matches!(c, '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}')
}

/// `text` with each control character of C0, DEL, and C1, the tab and the line
/// breaks included, and each character that embeds, overrides, or isolates a
/// direction (U+202A to U+202E, and U+2066 to U+2069) written as Rust's
/// `char::escape_default` writes it: `\t`, `\n`, `\r`, `\u{1b}` for the escape
/// that starts an ANSI sequence, and `\u{202e}`; every other character as it
/// is. Each place of R8 that shows a text writes these characters through this
/// function: the spans of every encoding, a name of a document
/// (`call::shown_name()`), a quoted text (`layout::quote()`, `rtemis-r8-io`'s
/// `message::quote()`), and a label of one line (`layout::escaped_line()`, the
/// labels of a progress line), so that a terminal shows each character of a
/// text from a file or a caller as text.
pub fn escape_controls(text: &str) -> std::borrow::Cow<'_, str> {
    if !text.chars().any(is_escaped) {
        return std::borrow::Cow::Borrowed(text);
    }
    let mut out = String::with_capacity(text.len() + 8);
    for c in text.chars() {
        if is_escaped(c) {
            out.extend(c.escape_default());
        } else {
            out.push(c);
        }
    }
    std::borrow::Cow::Owned(out)
}

/// The output types of text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OutputType {
    /// Text without markup.
    Plain,
    /// Text with ANSI escape sequences for a terminal.
    Ansi,
    /// HTML.
    Html,
    /// Markdown.
    Markdown,
}

impl OutputType {
    /// The output type of a name: `plain`, `ansi`, `html`, or `markdown`.
    pub fn from_name(name: &str) -> Option<OutputType> {
        Some(match name {
            "plain" => OutputType::Plain,
            "ansi" => OutputType::Ansi,
            "html" => OutputType::Html,
            "markdown" => OutputType::Markdown,
            _ => return None,
        })
    }

    /// The type's name.
    pub fn name(self) -> &'static str {
        match self {
            OutputType::Plain => "plain",
            OutputType::Ansi => "ansi",
            OutputType::Html => "html",
            OutputType::Markdown => "markdown",
        }
    }
}

/// The colors an ANSI encoding may use.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorDepth {
    /// The 256-color palette.
    Colors256,
    /// 24-bit color.
    TrueColor,
}

/// The kind of host that writes the text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HostKind {
    /// The Positron console, or another front end of its R kernel, Ark.
    Positron,
    /// The RStudio console, with `console_color` when `RSTUDIO_CONSOLE_COLOR`
    /// is set.
    RStudio {
        /// The console renders color.
        console_color: bool,
    },
    /// R.app on macOS (`AQUA`) or Rgui on Windows, which render no ANSI.
    NoAnsiGui,
    /// Any other host, such as `Rscript`, a shell, or a server.
    Other,
}

/// The facts of a host's session from which it determines the output type
/// of `print()` where no other source of the setting `output_type` gives one
/// ([`crate::settings`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Facts {
    /// The environment variable `NO_COLOR` is set.
    pub no_color: bool,
    /// knitr is running, which prints through its own methods.
    pub knitr: bool,
    /// The kind of host.
    pub host: HostKind,
    /// Standard output is a terminal.
    pub terminal: bool,
    /// The environment variable `COLORTERM` is `truecolor` or `24bit`.
    pub truecolor: bool,
}

/// The color depth of ANSI output from a host's facts: 24-bit color where
/// `COLORTERM` says so, and 256 colors otherwise.
pub fn color_depth(facts: &Facts) -> ColorDepth {
    if facts.truecolor {
        ColorDepth::TrueColor
    } else {
        ColorDepth::Colors256
    }
}

/// The output type and color depth that a host's session shows: plain under
/// `NO_COLOR` or knitr; ANSI in 24-bit color in Positron, in 256 colors in
/// RStudio with console color; plain in R.app and Rgui; ANSI in a terminal,
/// in the depth of [`color_depth`]; and plain in any other host.
pub fn determine(facts: &Facts) -> (OutputType, ColorDepth) {
    let depth = color_depth(facts);
    if facts.no_color || facts.knitr {
        return (OutputType::Plain, depth);
    }
    match facts.host {
        HostKind::Positron => (OutputType::Ansi, ColorDepth::TrueColor),
        HostKind::RStudio {
            console_color: true,
        } => (OutputType::Ansi, ColorDepth::Colors256),
        HostKind::NoAnsiGui => (OutputType::Plain, depth),
        _ if facts.terminal => (OutputType::Ansi, depth),
        _ => (OutputType::Plain, depth),
    }
}

/// Text as plain lines joined by line breaks.
pub fn encode_plain(text: &Text) -> String {
    text.plain_lines().join("\n")
}

/// A color: its hex code and the index of the nearest color of the xterm
/// 256-color palette.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Color {
    /// Red, green, and blue.
    pub rgb: [u8; 3],
    /// The index in the 256-color palette.
    pub index: u8,
}

impl Color {
    /// The color of a hex code, `#RRGGBB`; `None` for another text.
    pub fn from_hex(hex: &str) -> Option<Color> {
        let h = hex.strip_prefix('#')?;
        if h.len() != 6 || !h.is_ascii() {
            return None;
        }
        let byte = |i: usize| u8::from_str_radix(&h[i..i + 2], 16).ok();
        let rgb = [byte(0)?, byte(2)?, byte(4)?];
        Some(Color {
            rgb,
            index: nearest_256(rgb),
        })
    }

    /// The hex code, `#RRGGBB`.
    pub fn hex(self) -> String {
        format!("#{:02X}{:02X}{:02X}", self.rgb[0], self.rgb[1], self.rgb[2])
    }
}

/// The index of the color of the xterm 256-color palette nearest to `rgb`,
/// among the 6x6x6 cube (16 to 231) and the gray ramp (232 to 255), by
/// squared distance.
fn nearest_256(rgb: [u8; 3]) -> u8 {
    const LEVELS: [i32; 6] = [0, 95, 135, 175, 215, 255];
    let distance = |c: [i32; 3]| -> i32 { (0..3).map(|k| (i32::from(rgb[k]) - c[k]).pow(2)).sum() };
    let mut best = (i32::MAX, 16u8);
    for i in 16..=255u8 {
        let c = if i < 232 {
            let j = usize::from(i - 16);
            [LEVELS[j / 36], LEVELS[(j / 6) % 6], LEVELS[j % 6]]
        } else {
            let v = 8 + 10 * i32::from(i - 232);
            [v, v, v]
        };
        let d = distance(c);
        if d < best.0 {
            best = (d, i);
        }
    }
    best.1
}

/// The style of a role: a color, or the host's default when `None`, and
/// weight and slant.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Style {
    /// The color.
    pub color: Option<Color>,
    /// Bold.
    pub bold: bool,
    /// Italic.
    pub italic: bool,
}

impl Style {
    /// Whether the style leaves text unstyled.
    pub fn is_plain(self) -> bool {
        self.color.is_none() && !self.bold && !self.italic
    }
}

/// What a call changes in the style of a role: a part that is `None` keeps the
/// style's own.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct StyleChange {
    /// The color; `Some(None)` gives the host's default.
    pub color: Option<Option<Color>>,
    /// Bold.
    pub bold: Option<bool>,
    /// Italic.
    pub italic: Option<bool>,
}

/// The styles of the roles. Encoders take a theme as an argument.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Theme {
    styles: Vec<(Role, Style)>,
}

/// rtemis teal, `#6CA3A0`.
const TEAL: Color = Color {
    rgb: [0x6C, 0xA3, 0xA0],
    index: 73,
};
/// rtemis orange, `#F08904`, the color of a missing value.
const ORANGE: Color = Color {
    rgb: [0xF0, 0x89, 0x04],
    index: 208,
};
/// A darker orange, `#9C5400`, the color of a missing value on light pages, with a WCAG
/// contrast of 5.7 on white, where [`ORANGE`] has 2.5.
const ORANGE_LIGHT: &str = "#9C5400";
/// Gray, `#808080`.
const GRAY: Color = Color {
    rgb: [0x80, 0x80, 0x80],
    index: 244,
};
/// rtemis red, `#EA384A`, the color of an error's code.
const RED: &str = "#EA384A";
/// rtemis light orange, `#FDB808`, the color of a warning's code.
const LIGHT_ORANGE: &str = "#FDB808";
/// rtemis blue, `#466D96`, the color of the code of a message of
/// information.
const BLUE: &str = "#466D96";

/// rtemis green, `#0F6A66`.
const GREEN: Color = Color {
    rgb: [0x0F, 0x6A, 0x66],
    index: 23,
};

/// The roles of base-type names with a color, in the order of the colors
/// of [`TYPE_COLORS`], [`TYPE_COLORS_LIGHT`], and [`TYPE_COLORS_DARK`].
const TYPE_ROLES: [Role; 6] = [
    Role::TypeNumber,
    Role::TypeInteger,
    Role::TypeCategorical,
    Role::TypeString,
    Role::TypeBoolean,
    Role::TypeDatetime,
];

/// The colors of base-type names, after rtemislive's column types at OKLCH
/// lightness of about 0.6, each with WCAG contrast of 4.06 to 4.12 on white
/// and on `#1E1E1E`.
const TYPE_COLORS: [&str; 6] = [
    "#2E81CC", "#008C92", "#128F5A", "#CC566E", "#866BD8", "#C056AC",
];

/// The mauve of a dispatched parameter, with a WCAG contrast of 3.9 on white
/// and 4.3 on `#1E1E1E`; on light pages, 5.5 on white; on dark pages, 8.3 on
/// `#1E1E1E`.
const DISPATCH: &str = "#A8737F";
const DISPATCH_LIGHT: &str = "#8E5A66";
const DISPATCH_DARK: &str = "#D2AEB6";

/// rtemislive's colors of column types on light pages.
const TYPE_COLORS_LIGHT: [&str; 6] = [
    "#006BB9", "#00757A", "#00784A", "#7D0830", "#7550D1", "#AE379B",
];

/// rtemislive's colors of column types on dark pages.
const TYPE_COLORS_DARK: [&str; 6] = [
    "#69AAEA", "#00BDC5", "#45BF82", "#B94960", "#A696EB", "#DA81C7",
];

impl Theme {
    /// R8's theme, which reads on light and dark backgrounds: brackets,
    /// variants, highlights, and the names of a message in rtemis teal; type
    /// names and strong text bold; summaries and muted text in gray; emphasis
    /// in italic; the names of base types in rtemislive's colors of column
    /// types; a message's label `Suggestion:` bold in rtemis orange, and its
    /// code in rtemis red for an error, light orange for a warning, and blue
    /// for information, the colors of rtemis's messages of each level; and
    /// the default color elsewhere.
    pub fn rtemis() -> Theme {
        Theme::rtemis_base()
            .with_type_colors(&TYPE_COLORS)
            .with_dispatch(DISPATCH)
    }

    /// The theme with the role [`Role::Dispatch`] in the color `hex`.
    fn with_dispatch(self, hex: &str) -> Theme {
        let color = Color::from_hex(hex).expect("the dispatch color is a hex code");
        self.with(
            Role::Dispatch,
            Style {
                color: Some(color),
                ..Style::default()
            },
        )
    }

    /// The theme with the base-type roles in `colors`, in the order of
    /// [`TYPE_ROLES`].
    fn with_type_colors(mut self, colors: &[&str; 6]) -> Theme {
        for (role, hex) in TYPE_ROLES.iter().zip(colors) {
            let color = Color::from_hex(hex).expect("a type color is a hex code");
            self = self.with(
                *role,
                Style {
                    color: Some(color),
                    ..Style::default()
                },
            );
        }
        self
    }

    /// R8's theme without the colors of base types.
    fn rtemis_base() -> Theme {
        let teal = Style {
            color: Some(TEAL),
            ..Style::default()
        };
        let bold = Style {
            bold: true,
            ..Style::default()
        };
        let gray = Style {
            color: Some(GRAY),
            ..Style::default()
        };
        let hex = |h: &str| Style {
            color: Some(Color::from_hex(h).expect("a message color is a hex code")),
            ..Style::default()
        };
        Theme {
            styles: vec![
                (Role::Bracket, teal),
                (Role::Variant, teal),
                (Role::Highlight, Style { bold: true, ..teal }),
                (
                    Role::Missing,
                    Style {
                        color: Some(ORANGE),
                        ..Style::default()
                    },
                ),
                (Role::TypeName, bold),
                (Role::Strong, bold),
                (Role::ColumnName, bold),
                (Role::Summary, gray),
                (Role::Muted, gray),
                (Role::Name, teal),
                (
                    Role::Suggestion,
                    Style {
                        color: Some(ORANGE),
                        bold: true,
                        ..Style::default()
                    },
                ),
                (Role::ErrorCode, hex(RED)),
                (Role::WarningCode, hex(LIGHT_ORANGE)),
                (Role::InfoCode, hex(BLUE)),
                (
                    Role::Emphasis,
                    Style {
                        italic: true,
                        ..Style::default()
                    },
                ),
            ],
        }
    }

    /// R8's theme for light pages: rtemis green in place of teal, a darker orange for a
    /// missing value, and rtemislive's colors of column types on light pages.
    pub fn rtemis_light() -> Theme {
        let mut t = Theme::rtemis_base();
        for (_, style) in &mut t.styles {
            if style.color == Some(TEAL) {
                style.color = Some(GREEN);
            }
        }
        let missing = StyleChange {
            color: Some(Color::from_hex(ORANGE_LIGHT)),
            ..StyleChange::default()
        };
        t.with_type_colors(&TYPE_COLORS_LIGHT)
            .with_dispatch(DISPATCH_LIGHT)
            .with_changes(Role::Missing, missing)
    }

    /// R8's theme for dark pages: rtemislive's colors of column types on
    /// dark pages.
    pub fn rtemis_dark() -> Theme {
        Theme::rtemis_base()
            .with_type_colors(&TYPE_COLORS_DARK)
            .with_dispatch(DISPATCH_DARK)
    }

    /// The style of a role; unstyled for a role the theme leaves out.
    pub fn style(&self, role: Role) -> Style {
        self.styles
            .iter()
            .find(|(r, _)| *r == role)
            .map(|(_, s)| *s)
            .unwrap_or_default()
    }

    /// The theme with the style of `role` replaced.
    pub fn with(mut self, role: Role, style: Style) -> Theme {
        match self.styles.iter_mut().find(|(r, _)| *r == role) {
            Some(entry) => entry.1 = style,
            None => self.styles.push((role, style)),
        }
        self
    }

    /// The theme with the parts of the style of `role` that `c` gives in place
    /// of its own.
    pub fn with_changes(self, role: Role, c: StyleChange) -> Theme {
        let own = self.style(role);
        let style = Style {
            color: c.color.unwrap_or(own.color),
            bold: c.bold.unwrap_or(own.bold),
            italic: c.italic.unwrap_or(own.italic),
        };
        self.with(role, style)
    }
}

/// Text with ANSI escape sequences: each styled span between its select
/// graphic rendition sequence and a reset; colors as 256-color indices or
/// 24-bit.
pub fn encode_ansi(text: &Text, theme: &Theme, depth: ColorDepth) -> String {
    let mut out = Vec::with_capacity(text.lines.len());
    for line in &text.lines {
        let mut l = line.indent();
        for span in &line.spans {
            let t = plain_text(&span.text);
            let style = theme.style(span.role);
            if (style.is_plain() && !span.is_faint) || t.is_empty() {
                l.push_str(&t);
                continue;
            }
            let mut codes: Vec<String> = Vec::new();
            if span.is_faint {
                codes.push("2".into());
            }
            if style.bold {
                codes.push("1".into());
            }
            if style.italic {
                codes.push("3".into());
            }
            if let Some(c) = style.color {
                codes.push(match depth {
                    ColorDepth::Colors256 => format!("38;5;{}", c.index),
                    ColorDepth::TrueColor => {
                        format!("38;2;{};{};{}", c.rgb[0], c.rgb[1], c.rgb[2])
                    }
                });
            }
            l.push_str(&format!("\u{1b}[{}m{}\u{1b}[0m", codes.join(";"), t));
        }
        out.push(l);
    }
    out.join("\n")
}

/// How the html encoder marks a span's style.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HtmlStyle {
    /// A class per role and an inline style through the CSS variable of the
    /// role, `style="color:#6CA3A0;color:var(--r8-bracket,#6CA3A0)"`, styled
    /// without a stylesheet. The page takes the second color. JupyterLab removes
    /// it from a notebook that is not trusted, where the first one stays.
    Inline,
    /// A class per role only, styled by the stylesheet of [`css`].
    Classes,
}

/// Text with HTML's `&`, `<`, `>`, and `"` escaped.
fn escape_html(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '"' => out.push_str("&quot;"),
            _ => out.push(c),
        }
    }
    out
}

/// The CSS declarations of a role's style, through its variable.
fn css_declarations(role: Role, style: Style) -> String {
    declarations(style, |c| format!("var(--r8-{},{})", role.name(), c.hex()))
}

/// Each styled role with its CSS declarations on a light and on a dark page, such as
/// `color:#006BB9`, those of [`Theme::rtemis_light`] and [`Theme::rtemis_dark`], for a page
/// that chooses between them itself and has no use for the sheet of [`css`].
pub fn role_styles() -> impl Iterator<Item = (Role, [String; 2])> {
    let themes = [Theme::rtemis_light(), Theme::rtemis_dark()];
    let of = move |role| {
        let of = |t: &Theme| declarations(t.style(role), Color::hex);
        (role, themes.each_ref().map(of))
    };
    let styles = ALL_ROLES.into_iter().map(of);
    styles.filter(|(_, of)| of.iter().any(|d| !d.is_empty()))
}

fn declarations(style: Style, color: impl Fn(Color) -> String) -> String {
    let mut d = Vec::new();
    if let Some(c) = style.color {
        d.push(format!("color:{}", color(c)));
    }
    if style.bold {
        d.push("font-weight:bold".to_string());
    }
    if style.italic {
        d.push("font-style:italic".to_string());
    }
    d.join(";")
}

/// The CSS declarations of the `pre` element of R8's HTML, which keep a table's
/// box whole where the page has styles of its own for `pre`. The line height of
/// the font, which box-drawing characters fill, joins the vertical lines from one
/// line to the next, where Bootstrap's 1.5 leaves a gap between them. A line
/// longer than the page stays one line, to which the element scrolls, where
/// JupyterLab's `pre-wrap` breaks it.
const PRE_DECLARATION: &str = "line-height:normal;white-space:pre;overflow-x:auto";

/// A span as HTML: its text escaped, in a `span` element of class `r8-<role>` where
/// its role has a style.
pub(crate) fn span_html(span: &Span, theme: &Theme, mode: HtmlStyle) -> String {
    let t = escape_html(&plain_text(&span.text));
    if span.role == Role::Plain {
        return t;
    }
    // The page's rules style a role; its faintness is the span's own.
    let t = match span.is_faint {
        true => format!("<span style=\"opacity:0.6\">{t}</span>"),
        false => t,
    };
    let style = theme.style(span.role);
    let attr = match mode {
        HtmlStyle::Inline if !style.is_plain() => {
            let plain = style.color.map(|c| format!("color:{};", c.hex()));
            let plain = plain.unwrap_or_default();
            format!(" style=\"{plain}{}\"", css_declarations(span.role, style))
        }
        _ => String::new(),
    };
    format!("<span class=\"r8-{}\"{attr}>{t}</span>", span.role.name())
}

/// Text as HTML: a `pre` element of class `r8` holding a `span` element of
/// class `r8-line` per line, whose attribute `data-depth` is the line's
/// depth, and whose styled spans are `span` elements of class `r8-<role>`,
/// with inline styles or classes only; every text is escaped. In
/// [`HtmlStyle::Inline`], the `pre` element carries the
/// declarations that keep a table's box whole, and in [`HtmlStyle::Classes`] the
/// stylesheet of [`css`] gives it them.
pub fn encode_html(text: &Text, theme: &Theme, mode: HtmlStyle) -> String {
    let mut lines = Vec::with_capacity(text.lines.len());
    for line in &text.lines {
        let mut l = format!(
            "<span class=\"r8-line\" data-depth=\"{}\">{}",
            line.depth,
            line.indent()
        );
        for span in &line.spans {
            l.push_str(&span_html(span, theme, mode));
        }
        l.push_str("</span>");
        lines.push(l);
    }
    let pre = match mode {
        HtmlStyle::Inline => format!("<pre class=\"r8\" style=\"{PRE_DECLARATION}\">"),
        HtmlStyle::Classes => "<pre class=\"r8\">".to_string(),
    };
    format!("{pre}{}</pre>", lines.join("\n"))
}

/// Text as the HTML that a notebook shows ([`encode_html()`]), in the colors of rtemis
/// and with inline styles, since the page is the notebook's. Every host with notebooks
/// sends it as `text/html`.
pub fn notebook_html(text: &Text) -> String {
    encode_html(text, &Theme::rtemis(), HtmlStyle::Inline)
}

/// The stylesheet of the html encoder's `classes` mode: the rule of the `pre`
/// element, which keeps the lines of a table's box whole, then a rule per
/// styled role of `theme`, then the rules of `light` that differ from it under
/// `@media (prefers-color-scheme: light)`, and those of `dark` under
/// `@media (prefers-color-scheme: dark)`.
pub fn css(theme: &Theme, light: &Theme, dark: &Theme) -> String {
    let rule = |t: &Theme, r: Role| -> Option<String> {
        let style = t.style(r);
        (!style.is_plain())
            .then(|| format!(".r8 .r8-{} {{ {} }}", r.name(), css_declarations(r, style)))
    };
    let mut out = vec![format!("pre.r8 {{ {PRE_DECLARATION} }}")];
    out.extend(ALL_ROLES.iter().filter_map(|r| rule(theme, *r)));
    for (scheme, t) in [("light", light), ("dark", dark)] {
        let differing: Vec<String> = ALL_ROLES
            .iter()
            .filter(|r| rule(t, **r) != rule(theme, **r))
            .filter_map(|r| rule(t, *r))
            .collect();
        if !differing.is_empty() {
            out.push(format!("@media (prefers-color-scheme: {scheme}) {{"));
            out.extend(differing.into_iter().map(|r| format!("  {r}")));
            out.push("}".to_string());
        }
    }
    out.join("\n")
}

/// The text of `text` in the role `role`: one line for each line of `text`,
/// which `\n`, `\r\n`, and `\r` each end in every role, each line one span in
/// the role, and an empty line without a span. A span keeps the other control
/// characters of its line, which every encoding writes escaped
/// ([`escape_controls`]).
pub fn span_text(text: &str, role: Role) -> Text {
    let mut lines = Vec::new();
    let mut rest = text;
    loop {
        let (line, next) = match rest.find(['\n', '\r']) {
            Some(i) => {
                let after = if rest[i..].starts_with("\r\n") {
                    i + 2
                } else {
                    i + 1
                };
                (&rest[..i], Some(&rest[after..]))
            }
            None => (rest, None),
        };
        lines.push(Line::new(
            0,
            if line.is_empty() {
                Vec::new()
            } else {
                vec![Span::new(line, role)]
            },
        ));
        match next {
            Some(r) => rest = r,
            None => break,
        }
    }
    Text { lines }
}

/// The text of a theme: the header `<r8 theme>` and a line for each role, in
/// the order of [`ALL_ROLES`], its name aligned and written in its own style,
/// then its color as a hex code with its index in the 256-color palette, `bold`,
/// and `italic`, or `default` for an unstyled role.
pub fn theme_text(theme: &Theme) -> Text {
    let width = ALL_ROLES
        .iter()
        .map(|r| r.name().chars().count())
        .max()
        .unwrap_or(0);
    let mut lines = vec![Line::new(
        0,
        vec![
            Span::new("<", Role::Bracket),
            Span::new("r8 theme", Role::Muted),
            Span::new(">", Role::Bracket),
        ],
    )];
    for r in ALL_ROLES {
        let style = theme.style(r);
        let mut words = Vec::new();
        if let Some(c) = style.color {
            words.push(format!("{} ({})", c.hex(), c.index));
        }
        if style.bold {
            words.push("bold".to_string());
        }
        if style.italic {
            words.push("italic".to_string());
        }
        let shown = if words.is_empty() {
            "default".to_string()
        } else {
            words.join(" ")
        };
        let name = r.name();
        lines.push(Line::new(
            0,
            vec![
                Span::new(name, r),
                Span::new(
                    format!("{} {shown}", " ".repeat(width - name.chars().count())),
                    Role::Plain,
                ),
            ],
        ));
    }
    Text { lines }
}

/// Every role, in declaration order.
pub const ALL_ROLES: [Role; 27] = [
    Role::Bracket,
    Role::TypeName,
    Role::Variant,
    Role::FieldName,
    Role::ColumnName,
    Role::Scalar,
    Role::Summary,
    Role::TypeNumber,
    Role::TypeInteger,
    Role::TypeCategorical,
    Role::TypeString,
    Role::TypeBoolean,
    Role::TypeDatetime,
    Role::TypeOther,
    Role::UserText,
    Role::Strong,
    Role::Emphasis,
    Role::Muted,
    Role::Highlight,
    Role::Missing,
    Role::Dispatch,
    Role::Name,
    Role::Suggestion,
    Role::ErrorCode,
    Role::WarningCode,
    Role::InfoCode,
    Role::Plain,
];

/// Text with markdown's special characters escaped.
fn escape_markdown(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        if matches!(
            c,
            '\\' | '`' | '*' | '_' | '[' | ']' | '<' | '>' | '#' | '|' | '{' | '}'
        ) {
            out.push('\\');
        }
        out.push(c);
    }
    out
}

/// Whether text holds a value's layout: a span of a role of the layout.
fn has_layout(text: &Text) -> bool {
    text.lines.iter().flat_map(|l| &l.spans).any(|s| {
        matches!(
            s.role,
            Role::Bracket
                | Role::TypeName
                | Role::Variant
                | Role::FieldName
                | Role::ColumnName
                | Role::Scalar
                | Role::Summary
                | Role::TypeNumber
                | Role::TypeInteger
                | Role::TypeCategorical
                | Role::TypeString
                | Role::TypeBoolean
                | Role::TypeDatetime
                | Role::TypeOther
        )
    })
}

/// A line -> one markdown code span: the line with its control characters
/// escaped, between more backticks than it holds in a row, and padded by a
/// space where it begins or ends with a backtick. It writes the one-line text
/// of a value in inline code (`knit_print()` in R).
pub fn markdown_code_span(line: &str) -> String {
    let body = escape_controls(line);
    let longest = body.split(|c| c != '`').map(str::len).max().unwrap_or(0);
    let ticks = "`".repeat(longest + 1);
    let pad = if body.starts_with('`') || body.ends_with('`') {
        " "
    } else {
        ""
    };
    format!("{ticks}{pad}{body}{pad}{ticks}")
}

/// Text as markdown. A value's layout is its plain text in a code block,
/// fenced by more backticks than it holds in a row, or, when `inline`, in
/// one code span whose lines are trimmed and joined by `; `; an impl's text
/// keeps `strong` as `**` and `emphasis` as
/// `*`, with every other character that markdown reads escaped; `inline`
/// joins the lines with spaces.
pub fn encode_markdown(text: &Text, inline: bool) -> String {
    if has_layout(text) {
        let plain = text.plain_lines();
        let body = if inline {
            plain
                .iter()
                .map(|l| l.trim())
                .collect::<Vec<_>>()
                .join("; ")
        } else {
            plain.join("\n")
        };
        if inline {
            return markdown_code_span(&body);
        }
        let longest = body.split(|c| c != '`').map(str::len).max().unwrap_or(0);
        let fence = "`".repeat((longest + 1).max(3));
        return format!("{fence}\n{body}\n{fence}");
    }
    let lines: Vec<String> = text
        .lines
        .iter()
        .map(|line| {
            let mut l = line.indent();
            for s in &line.spans {
                let t = escape_markdown(&plain_text(&s.text));
                l.push_str(&match s.role {
                    _ if t.trim().is_empty() => t,
                    Role::Strong => format!("**{t}**"),
                    Role::Emphasis => format!("*{t}*"),
                    _ => t,
                });
            }
            l
        })
        .collect();
    if inline {
        lines.join(" ")
    } else {
        lines.join("  \n")
    }
}

/// A size in bytes in IEC binary units, `B`, `KiB`, `MiB`, `GiB`, and
/// `TiB`: the exact count below 1 KiB (`120 B`), and otherwise the size in
/// the largest unit it reaches, to three significant digits (`7.63 MiB`,
/// `76.3 MiB`, `763 MiB`, `1020 KiB`).
pub fn format_size(bytes: u64) -> String {
    const UNITS: [&str; 4] = ["KiB", "MiB", "GiB", "TiB"];
    if bytes < 1024 {
        return format!("{bytes} B");
    }
    let mut value = bytes as f64 / 1024.0;
    let mut unit = 0;
    while value >= 1024.0 && unit < UNITS.len() - 1 {
        value /= 1024.0;
        unit += 1;
    }
    // Three significant digits: round at the third digit, then show as many
    // decimals as the rounded value leaves to it.
    let magnitude = value.log10().floor() as i32;
    let scale = 10f64.powi(magnitude - 2);
    let rounded = (value / scale).round() * scale;
    let decimals = (2 - rounded.log10().floor() as i32).max(0) as usize;
    format!("{rounded:.decimals$} {}", UNITS[unit])
}

/// A size in bytes as [`format_size`] writes it, followed by the exact bytes
/// in parentheses with a comma between each group of three digits from 1 KiB:
/// `120 B`, `7.07 KiB (7,240 B)`. The print of R's `r8size()`.
pub fn format_size_with_bytes(bytes: u64) -> String {
    if bytes < 1024 {
        return format_size(bytes);
    }
    format!(
        "{} ({} B)",
        format_size(bytes),
        crate::message::group_digits(bytes)
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A change of a style keeps each part that it leaves out, and clears the
    /// color where it gives none.
    #[test]
    fn a_change_of_a_style_keeps_the_parts_that_it_leaves_out() {
        let theme = Theme::rtemis();
        let own = theme.style(Role::Muted);
        assert!(own.color.is_some());
        let bold = StyleChange {
            bold: Some(true),
            ..StyleChange::default()
        };
        let changed = theme.clone().with_changes(Role::Muted, bold);
        assert_eq!(changed.style(Role::Muted), Style { bold: true, ..own });
        assert_eq!(changed.style(Role::Strong), theme.style(Role::Strong));
        let cleared = StyleChange {
            color: Some(None),
            ..StyleChange::default()
        };
        let changed = changed.with_changes(Role::Muted, cleared);
        let expected = Style {
            color: None,
            bold: true,
            ..own
        };
        assert_eq!(changed.style(Role::Muted), expected);
        let same = theme
            .clone()
            .with_changes(Role::Muted, StyleChange::default());
        assert_eq!(same, theme);
    }

    #[test]
    fn a_size_with_bytes_states_the_exact_count_from_one_kib() {
        assert_eq!(format_size_with_bytes(120), "120 B");
        assert_eq!(format_size_with_bytes(1023), "1023 B");
        assert_eq!(format_size_with_bytes(7240), "7.07 KiB (7,240 B)");
        assert_eq!(format_size_with_bytes(8_000_048), "7.63 MiB (8,000,048 B)");
    }

    /// A span's text of several lines is a line for each, which `\n`,
    /// `\r\n`, and `\r` each end, in every role, and an empty line holds no
    /// span.
    #[test]
    fn a_span_of_several_lines_is_a_line_for_each() {
        let t = span_text("GBM\r\n\n500 trees", Role::Highlight);
        assert_eq!(t.plain_lines(), vec!["GBM", "", "500 trees"]);
        assert_eq!(t.lines[1].spans.len(), 0);
        assert_eq!(t.lines[2].spans[0].role, Role::Highlight);
        let t = span_text("Ward A\rICU", Role::UserText);
        assert_eq!(t.plain_lines(), vec!["Ward A", "ICU"]);
        assert_eq!(t.lines[1].spans[0].role, Role::UserText);
        assert_eq!(span_text("a\n", Role::Plain).plain_lines(), vec!["a", ""]);
        assert_eq!(
            span_text("\r\r\n", Role::Plain).plain_lines(),
            vec!["", "", ""]
        );
        assert_eq!(span_text("", Role::Plain).plain_lines(), vec![""]);
    }

    /// A theme writes a line for each role, its color with its index.
    #[test]
    fn a_theme_writes_each_role() {
        let t = theme_text(&Theme::rtemis());
        assert_eq!(t.lines.len(), 1 + ALL_ROLES.len());
        assert_eq!(t.plain_lines()[0], "<r8 theme>");
    }

    #[test]
    fn roles_round_trip_through_their_names() {
        for r in [
            Role::Bracket,
            Role::TypeName,
            Role::Variant,
            Role::FieldName,
            Role::ColumnName,
            Role::Scalar,
            Role::Summary,
            Role::UserText,
            Role::Strong,
            Role::Emphasis,
            Role::Muted,
            Role::Highlight,
            Role::Missing,
            Role::Dispatch,
            Role::Plain,
        ] {
            assert_eq!(Role::from_name(r.name()), Some(r));
        }
        assert_eq!(Role::from_name("color"), None);
    }

    /// Every other control character, of C0, DEL, and C1, is written as
    /// `char::escape_default` writes it, in every role and every encoding;
    /// the span keeps the caller's text.
    #[test]
    fn control_characters_are_written_escaped_in_every_role_and_encoding() {
        assert_eq!(escape_controls("plain"), "plain");
        assert!(matches!(
            escape_controls("plain"),
            std::borrow::Cow::Borrowed(_)
        ));
        assert_eq!(
            escape_controls("a\tb\u{1b}[31mc\u{7f}\u{85}\u{0}\n\r"),
            "a\\tb\\u{1b}[31mc\\u{7f}\\u{85}\\u{0}\\n\\r"
        );
        // Quotes, backslashes, and other characters outside ASCII are text.
        assert_eq!(escape_controls("\"\\é\u{200b}"), "\"\\é\u{200b}");
        // The characters that reorder the text after them, and not the marks
        // beside them.
        assert_eq!(
            escape_controls("a\u{202a}\u{202e}b\u{2066}\u{2069}"),
            "a\\u{202a}\\u{202e}b\\u{2066}\\u{2069}"
        );
        let marks = "\u{200e}\u{200f}\u{61c}\u{2029}\u{202f}\u{2065}\u{206a}";
        assert_eq!(escape_controls(marks), marks);
        let t = Text {
            lines: vec![
                vec![
                    Span::new("<", Role::Bracket),
                    Span::new("GBM\t", Role::TypeName),
                    Span::new(">", Role::Bracket),
                ]
                .into(),
                vec![Span::new("a\u{1b}[31mb", Role::UserText)].into(),
                vec![Span::new("c\u{9b}d", Role::Strong)].into(),
            ],
        };
        assert_eq!(t.lines[1].spans[0].text, "a\u{1b}[31mb");
        assert_eq!(encode_plain(&t), "<GBM\\t>\na\\u{1b}[31mb\nc\\u{9b}d");
        let ansi = encode_ansi(&t, &Theme::rtemis(), ColorDepth::Colors256);
        assert!(ansi.contains("a\\u{1b}[31mb"));
        assert!(!ansi.contains("\u{9b}") && !ansi.contains('\t'));
        let html = encode_html(&t, &Theme::rtemis(), HtmlStyle::Inline);
        assert!(html.contains("GBM\\t") && html.contains("a\\u{1b}[31mb"));
        assert!(!html.contains('\t') && !html.contains("\u{9b}"));
        // A layout is plain text in a code block; other text escapes
        // markdown's characters, the backslash of an escape included.
        assert!(encode_markdown(&t, false).contains("a\\u{1b}[31mb"));
        let user = span_text("a\u{1b}[31mb", Role::UserText);
        assert_eq!(encode_markdown(&user, false), "a\\\\u\\{1b\\}\\[31mb");
    }

    fn header() -> Text {
        Text {
            lines: vec![
                vec![
                    Span::new("<", Role::Bracket),
                    Span::new("pkgr::", Role::Muted),
                    Span::new("Resampler", Role::TypeName),
                    Span::new("@", Role::Bracket),
                    Span::new("KFold", Role::Variant),
                    Span::new(">", Role::Bracket),
                ]
                .into(),
            ],
        }
    }

    #[test]
    fn colors_take_their_nearest_256_index() {
        assert_eq!(Color::from_hex("#6CA3A0").map(|c| c.index), Some(73));
        assert_eq!(Color::from_hex("#808080").map(|c| c.index), Some(244));
        assert_eq!(Color::from_hex("#0F6A66").map(|c| c.index), Some(23));
        assert_eq!(
            Color::from_hex("#0f6a66").map(|c| c.hex()),
            Some("#0F6A66".to_string())
        );
        assert_eq!(Color::from_hex("teal"), None);
    }

    #[test]
    fn base_types_take_rtemislive_colors_by_kind() {
        let t = Theme::rtemis();
        let index = |r: Role| t.style(r).color.map(|c| c.index);
        assert_eq!(
            TYPE_ROLES.map(index),
            [Some(32), Some(30), Some(29), Some(167), Some(98), Some(133)]
        );
        assert_eq!(t.style(Role::TypeOther), Style::default());
        assert!(
            TYPE_ROLES
                .iter()
                .all(|r| !t.style(*r).bold && !t.style(*r).italic)
        );
        let sheet = css(&t, &Theme::rtemis_light(), &Theme::rtemis_dark());
        assert!(sheet.contains("@media (prefers-color-scheme: dark) {"));
        let dark_block = &sheet[sheet
            .find("(prefers-color-scheme: dark)")
            .expect("a dark block")..];
        assert!(!dark_block.contains("r8-bracket"));
        assert!(sheet.contains("  .r8 .r8-type_number { color:var(--r8-type_number,#69AAEA) }"));
        assert!(sheet.contains("  .r8 .r8-type_number { color:var(--r8-type_number,#006BB9) }"));
        assert!(sheet.contains(".r8 .r8-type_number { color:var(--r8-type_number,#2E81CC) }"));
    }

    #[test]
    fn a_page_gets_the_style_of_each_role_on_light_and_on_dark() {
        let of = |role| {
            let mut all = role_styles();
            all.find(|(r, _)| *r == role).map(|(_, styles)| styles)
        };
        let pair = |light: &str, dark: &str| Some([light.to_string(), dark.to_string()]);
        let number = pair("color:#006BB9", "color:#69AAEA");
        assert_eq!(of(Role::TypeNumber), number);
        assert_eq!(of(Role::Missing), pair("color:#9C5400", "color:#F08904"));
        assert_eq!(
            of(Role::Strong),
            pair("font-weight:bold", "font-weight:bold")
        );
        assert_eq!(of(Role::Plain), None);
    }

    #[test]
    fn ansi_wraps_each_styled_span_and_reduces_to_plain() {
        let t = header();
        let a = encode_ansi(&t, &Theme::rtemis(), ColorDepth::Colors256);
        assert!(a.starts_with(
            "\u{1b}[38;5;73m<\u{1b}[0m\u{1b}[38;5;244mpkgr::\u{1b}[0m\u{1b}[1mResampler\u{1b}[0m"
        ));
        let true_color = encode_ansi(&t, &Theme::rtemis(), ColorDepth::TrueColor);
        assert!(true_color.contains("\u{1b}[38;2;108;163;160m<"));
        let stripped: String = {
            let mut out = String::new();
            let mut it = a.chars().peekable();
            while let Some(c) = it.next() {
                if c == '\u{1b}' {
                    for d in it.by_ref() {
                        if d == 'm' {
                            break;
                        }
                    }
                } else {
                    out.push(c);
                }
            }
            out
        };
        assert_eq!(stripped, encode_plain(&t));
    }

    #[test]
    fn html_escapes_text_and_styles_through_variables() {
        let t = Text {
            lines: vec![
                vec![
                    Span::new("<", Role::Bracket),
                    Span::new("a<b&\"c", Role::UserText),
                ]
                .into(),
            ],
        };
        let inline = encode_html(&t, &Theme::rtemis(), HtmlStyle::Inline);
        assert_eq!(
            inline,
            "<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\"><span class=\"r8-line\" data-depth=\"0\"><span class=\"r8-bracket\" style=\"color:#6CA3A0;color:var(--r8-bracket,#6CA3A0)\">&lt;</span><span class=\"r8-user_text\">a&lt;b&amp;&quot;c</span></span></pre>"
        );
        let classes = encode_html(&t, &Theme::rtemis(), HtmlStyle::Classes);
        assert!(classes.starts_with("<pre class=\"r8\"><span"));
        assert!(classes.contains("<span class=\"r8-bracket\">&lt;</span>"));
        let sheet = css(
            &Theme::rtemis(),
            &Theme::rtemis_light(),
            &Theme::rtemis_dark(),
        );
        assert!(
            sheet.starts_with("pre.r8 { line-height:normal;white-space:pre;overflow-x:auto }\n")
        );
        assert!(sheet.contains(".r8 .r8-bracket { color:var(--r8-bracket,#6CA3A0) }"));
        assert!(sheet.contains("@media (prefers-color-scheme: light) {"));
        assert!(sheet.contains("  .r8 .r8-bracket { color:var(--r8-bracket,#0F6A66) }"));
    }

    #[test]
    fn markdown_fences_layouts_and_marks_impl_text() {
        let t = Text {
            lines: vec![
                header().lines[0].clone(),
                Line::new(1, vec![Span::new("k: 5", Role::Scalar)]),
            ],
        };
        assert_eq!(
            encode_markdown(&t, false),
            "```\n<pkgr::Resampler@KFold>\n  k: 5\n```"
        );
        assert_eq!(encode_markdown(&t, true), "`<pkgr::Resampler@KFold>; k: 5`");
        assert_eq!(markdown_code_span("a `b` c"), "``a `b` c``");
        assert_eq!(markdown_code_span("`a`"), "`` `a` ``");
        assert_eq!(markdown_code_span("a\u{1b}b"), "`a\\u{1b}b`");
        let own = Text {
            lines: vec![
                vec![
                    Span::new("cost", Role::Strong),
                    Span::new(" is *high*", Role::UserText),
                ]
                .into(),
            ],
        };
        assert_eq!(encode_markdown(&own, false), "**cost** is \\*high\\*");
    }

    fn facts() -> Facts {
        Facts {
            no_color: false,
            knitr: false,
            host: HostKind::Other,
            terminal: false,
            truecolor: false,
        }
    }

    #[test]
    fn the_session_shows_its_output_type() {
        use ColorDepth::*;
        use OutputType::*;
        assert_eq!(determine(&facts()), (Plain, Colors256));
        let terminal = Facts {
            terminal: true,
            ..facts()
        };
        assert_eq!(determine(&terminal), (Ansi, Colors256));
        assert_eq!(
            determine(&Facts {
                truecolor: true,
                ..terminal.clone()
            }),
            (Ansi, TrueColor)
        );
        assert_eq!(
            determine(&Facts {
                no_color: true,
                ..terminal.clone()
            }),
            (Plain, Colors256)
        );
        assert_eq!(
            determine(&Facts {
                knitr: true,
                ..terminal.clone()
            }),
            (Plain, Colors256)
        );
        assert_eq!(
            determine(&Facts {
                host: HostKind::Positron,
                ..facts()
            }),
            (Ansi, TrueColor)
        );
        assert_eq!(
            determine(&Facts {
                host: HostKind::RStudio {
                    console_color: true
                },
                ..facts()
            }),
            (Ansi, Colors256)
        );
        assert_eq!(
            determine(&Facts {
                host: HostKind::RStudio {
                    console_color: false
                },
                ..facts()
            }),
            (Plain, Colors256)
        );
        assert_eq!(
            determine(&Facts {
                host: HostKind::NoAnsiGui,
                terminal: true,
                ..facts()
            }),
            (Plain, Colors256)
        );
        assert_eq!(
            color_depth(&Facts {
                truecolor: true,
                ..facts()
            }),
            TrueColor
        );
    }

    #[test]
    fn sizes_take_iec_units_and_three_significant_digits() {
        assert_eq!(format_size(0), "0 B");
        assert_eq!(format_size(120), "120 B");
        assert_eq!(format_size(1023), "1023 B");
        assert_eq!(format_size(1024), "1.00 KiB");
        assert_eq!(format_size(1536), "1.50 KiB");
        assert_eq!(format_size(8_000_048), "7.63 MiB");
        assert_eq!(format_size(80_000_048), "76.3 MiB");
        assert_eq!(format_size(800_000_048), "763 MiB");
        assert_eq!(format_size(1023 * 1024 + 900), "1020 KiB");
        assert_eq!(format_size(10_239), "10.0 KiB");
        assert_eq!(format_size(5 * 1024u64.pow(4)), "5.00 TiB");
        assert_eq!(format_size(2000 * 1024u64.pow(4)), "2000 TiB");
    }
}
