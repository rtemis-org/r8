"""A sensitive field: what withholds its content, and `expose()`, which reads it."""

import copy
from pathlib import Path
from typing import Any, final

import pytest

from rtemis import r8

SECRET = "t-hunter2"


class Key(r8.Struct, namespace="sensitive_test"):
    text: str = r8.field(r8.type_character(pattern="^t"), sensitive=True)
    size: int = r8.field(r8.type_integer(), default=1)


class Login(r8.Struct, namespace="sensitive_test"):
    user: str = r8.type_character()
    key: Key
    held: Key | None = r8.field(default=None, sensitive=True)
    codes: r8.Vec[int] = r8.field(
        r8.type_vec(r8.type_integer()), default=[7319], sensitive=True
    )


class Access(r8.Enum, namespace="sensitive_test"):
    @final
    class Open(r8.Variant): ...

    @final
    class Token(r8.Variant):
        text: str = r8.field(r8.type_character(), sensitive=True)

    type Value = Open | Token


def login() -> Login:
    return Login(user="ann", key=Key(text=SECRET))


def refused(kind: type[Exception], code: str, x: Any, name: Any) -> str:
    with pytest.raises(kind, match=code) as e:
        r8.expose(x, name)
    return str(e.value)


def test_expose_gives_the_content_of_a_sensitive_field() -> None:
    x = login()
    assert r8.expose(x.key, "text") == SECRET
    assert r8.expose(x, "held") is None
    assert list(r8.expose(x, "codes")) == [7319]
    held = r8.expose(copy.replace(x, held=x.key), "held")
    assert held == x.key and SECRET not in repr(held)
    assert r8.expose(Access.Token(text=SECRET), "text") == SECRET


@pytest.mark.parametrize("x", [Key(text=SECRET), Access.Token(text=SECRET)])
def test_a_plain_read_is_refused(x: Any) -> None:
    with pytest.raises(TypeError, match="field_sensitive") as e:
        _ = x.text
    assert SECRET not in str(e.value) and '`r8.expose(x, "text")`' in str(e.value)
    # An `AttributeError` would pass in silence here.
    with pytest.raises(TypeError, match="field_sensitive"):
        getattr(x, "text", None)
    with pytest.raises(TypeError, match="field_sensitive"):
        match x:
            case Key(text=_) | Access.Token(text=_):
                pass


def test_expose_takes_a_sensitive_field_alone() -> None:
    x = Key(text=SECRET)
    text = refused(ValueError, "field_not_sensitive", x, "size")
    assert "write `x.size`" in text
    text = refused(ValueError, "unknown_field", x, "txt")
    assert "`text`" in text
    refused(TypeError, "type_mismatch", x, 1)
    refused(TypeError, "not_", {"text": 1}, "text")
    refused(TypeError, "not_", Key, "text")


def test_no_text_holds_the_content(tmp_path: Path) -> None:
    x = login()
    for y in (x, x.key, Access.Token(text=SECRET)):
        assert SECRET not in repr(y) + str(y) + y._repr_html_()
        assert "sensitive" in repr(y) and "7319" not in repr(y) + y._repr_html_()
    for call in (
        lambda: Key(text="hunter2"),
        lambda: copy.replace(x.key, text="hunter2"),
        lambda: Login(user="ann", key=x.key, codes=["hunter2"]),  # type: ignore
        lambda: Login(user="ann", key={"text": "hunter2"}),  # type: ignore
    ):
        with pytest.raises(r8.ValidationError) as e:
            call()
        assert "hunter2" not in str(e.value)
    r8.write(x, tmp_path / "x.r8d")
    back = r8.read(tmp_path / "x.r8d")
    assert back == x and r8.expose(back.key, "text") == SECRET
    assert x.key == Key(text=SECRET) and x.key != Key(text="t")
