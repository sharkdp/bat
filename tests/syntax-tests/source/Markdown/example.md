# H1
## H2
### H3
#### H4
##### H5
###### H6

* *bold** *italic* ~~strike~~ [~~***link***~~](https://guides.github.com/features/mastering-markdown/)
__bold__ _italic_

* Unordered
* List
  * With Indents
  
1. Ordered
2. List
  3. With Indents
  
![Markdown Logo](https://upload.wikimedia.org/wikipedia/commons/4/48/Markdown-mark.svg)

> quotes
> and more

`fn inline_code() -> String { "inline code".to_string() }`

```rust
    fn syntax_highlighted<T: AsRef<&str>>(thing: T) {
        println!("The best code has syntax highlighting: {}", thing);
    }
```

- [x] Task
- [] Unfinished Task
- [] Another unfinished task

First Header | Second Header
- ----------- | -------------
Content from cell 1 | Content from cell 2
Content in the first column | Content in the second column

| [ref1][] | [ref1][]
| [*italic*cell][] | [__bold__ cell][]
| table | followed by
paragraph

| [no|cell][] | [not|cell][]

| Style | Description | Another Column |
|-------|-------------|----------------|
| `default` | Enables the recommended style components listed above. | *Test* |
| `full` | Enables all available components. | __Foo__ |
| `auto` | Same as `default`, unless the output is piped. | `bat | cat` |
| `plain` | Disables all available components. | |
