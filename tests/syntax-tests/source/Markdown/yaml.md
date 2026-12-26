# YAML fenced code blocks

```yaml
---
# Comment line
name: "bat"
single: 'value'
enabled: true
disabled: false
count: 42
ratio: 3.14
server:
  host: localhost
  ports:
    - 8080
    - 8443
literal: |
  first line
  second line
folded: >
  folded text
  continues here
...
```

Paragraph with **bold**, *italic*, and `inline code` after yaml.

```yml
# Short alias
debug: no
retries: 3
items:
  - one
  - two
```

Paragraph with [a link](https://example.com) after yml.

~~~YAML
# Uppercase alias with tilde fence
app:
  name: demo
  active: yes
  version: 2
  notes: |
    tilde fence block
~~~

## After uppercase YAML

```YML
# Uppercase short alias
flag: true
tags:
  - alpha
  - beta
summary: >
  multiline scalar
  in YML block
```

Final paragraph with **bold** and *italic* text after closing fence.
