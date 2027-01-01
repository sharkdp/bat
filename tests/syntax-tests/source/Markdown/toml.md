# TOML fenced code blocks

```toml
# Package metadata
[package]
name = "bat"
version = "0.27.0"
edition = '2021'
publish = true
deprecated = false
port = 8080
ratio = 3.14
released = 2026-11-28T07:21:06Z

[dependencies]
syntect = { version = "5.3", default-features = false }
keywords = ["cat", "syntax", "highlighting"]

[[bin]]
name = "bat"
path = "src/bin/bat/main.rs"
description = """
A cat(1) clone with
syntax highlighting and Git integration.
"""
```

Paragraph with **bold**, *italic*, and `inline code` after toml.

~~~TOML
# Uppercase alias with tilde fence
[server]
host = "localhost"
ports = [8080, 8443]
enabled = true
~~~

## After uppercase TOML

Final paragraph with [a link](https://example.com) after closing fence.
