//! The connection file, which Jupyter writes for each kernel that it starts: the address
//! and the ports that the kernel listens at, and the key of its signatures.

use std::net::{IpAddr, SocketAddr};

use serde_json::Value as Json;

use super::message::Key;

/// The addresses of the kernel's five sockets, and the key.
#[derive(Debug)]
pub struct Connection {
    pub shell: SocketAddr,
    pub control: SocketAddr,
    pub stdin: SocketAddr,
    pub iopub: SocketAddr,
    pub heartbeat: SocketAddr,
    pub key: Key,
}

impl Connection {
    /// `text -> connection`: reads the text of a connection file, and gives a message for a
    /// file that this kernel does not serve, which names the setting of Jupyter that made it
    /// so.
    ///
    /// A file without a key is refused: any program of the computer could then run
    /// statements in the kernel.
    pub fn read(text: &str) -> Result<Connection, String> {
        let file: Json = serde_json::from_str(text).map_err(|_| unwritten("text"))?;
        let member = |name: &str| file[name].as_str().unwrap_or_default();
        let shown = |name: &str| member(name).escape_debug().to_string();
        if member("transport") != "tcp" {
            let told = format!(
                "use the transport `tcp` for r8, not `{}`.",
                shown("transport")
            );
            return Err(refused(&told, "KernelManager.transport"));
        }
        if member("signature_scheme") != "hmac-sha256" {
            let given = shown("signature_scheme");
            let told = format!("sign its messages to r8 by `hmac-sha256`, not `{given}`.");
            return Err(refused(&told, "Session.signature_scheme"));
        }
        let ip: IpAddr = member("ip").parse().map_err(|_| {
            let told = format!(
                "give r8 an address such as `127.0.0.1`, not `{}`.",
                shown("ip")
            );
            refused(&told, "KernelManager.ip")
        })?;
        let key = Key::new(member("key").as_bytes()).ok_or_else(|| {
            let told = "give r8 a key, not an empty one: without it, any program on this computer could run \
                        statements in r8.";
            refused(told, "Session.key")
        })?;
        let at = |name: &str| -> Result<SocketAddr, String> {
            let port = file[name].as_u64().and_then(|p| u16::try_from(p).ok());
            let port = port.filter(|p| *p != 0).ok_or_else(|| unwritten(name))?;
            Ok(SocketAddr::new(ip, port))
        };
        Ok(Connection {
            shell: at("shell_port")?,
            control: at("control_port")?,
            stdin: at("stdin_port")?,
            iopub: at("iopub_port")?,
            heartbeat: at("hb_port")?,
            key,
        })
    }
}

/// The message for a setting of Jupyter that r8 does not serve.
fn refused(must: &str, setting: &str) -> String {
    format!(
        "Jupyter must {must}\n  Suggestion: remove the line `c.{setting} = ...` from the file \
         `jupyter_server_config.py`, and start Jupyter again"
    )
}

/// The message for a file that Jupyter did not write, whose `part` is wrong.
fn unwritten(part: &str) -> String {
    format!(
        "`r8 kernel` must be given the file that Jupyter writes for it, and the {part} of this \
         one is not Jupyter's.\n  Suggestion: open a notebook with the kernel r8, which starts it"
    )
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;

    fn file() -> Json {
        json!({
            "shell_port": 5001, "iopub_port": 5002, "stdin_port": 5003, "control_port": 5004,
            "hb_port": 5005, "ip": "127.0.0.1", "key": "a-key", "transport": "tcp",
            "signature_scheme": "hmac-sha256", "kernel_name": "r8",
        })
    }

    #[test]
    fn a_file_gives_the_addresses() {
        let read = Connection::read(&file().to_string()).expect("a connection");
        assert_eq!(read.shell, "127.0.0.1:5001".parse().unwrap());
        assert_eq!(read.heartbeat, "127.0.0.1:5005".parse().unwrap());
    }

    #[test]
    fn a_file_that_the_kernel_does_not_serve_is_refused() {
        for (name, given, message) in [
            ("transport", json!("ipc"), "`tcp` for r8, not `ipc`."),
            (
                "transport",
                json!("ipc"),
                "`c.KernelManager.transport = ...`",
            ),
            ("signature_scheme", json!("hmac-md5"), "not `hmac-md5`."),
            ("key", json!(""), "must give r8 a key"),
            ("key", Json::Null, "`c.Session.key = ...`"),
            ("ip", json!("*"), "such as `127.0.0.1`, not `*`."),
            ("shell_port", json!(0), "the shell_port of this one"),
            ("hb_port", json!(70000), "open a notebook"),
        ] {
            let mut file = file();
            file[name] = given;
            let refused = Connection::read(&file.to_string()).expect_err(name);
            assert!(refused.contains(message), "{refused}");
        }
        assert!(Connection::read("{").is_err());
    }
}
