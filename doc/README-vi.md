<p align="center">
  <img src="logo-header.svg" alt="bat - một bản sao của cat với đôi cánh"><br>
  <a href="https://github.com/sharkdp/bat/actions?query=workflow%3ACICD"><img src="https://github.com/sharkdp/bat/workflows/CICD/badge.svg" alt="Trạng thái build"></a>
  <img src="https://img.shields.io/crates/l/bat.svg" alt="giấy phép">
  <a href="https://crates.io/crates/bat"><img src="https://img.shields.io/crates/v/bat.svg?colorB=319e8c" alt="Thông tin phiên bản"></a>
  <a href="https://score.getplumber.io/github.com/sharkdp/bat"><img src="https://score.getplumber.io/github.com/sharkdp/bat.svg" alt="Điểm plumber"></a><br>
  Một bản sao của <i>cat(1)</i> với khả năng tô màu cú pháp và tích hợp Git.
</p>

<p align="center">
  <a href="#syntax-highlighting">Tính năng chính</a> •
  <a href="#how-to-use">Cách dùng</a> •
  <a href="#installation">Cài đặt</a> •
  <a href="#customization">Tùy chỉnh</a> •
  <a href="#project-goals-and-alternatives">Mục tiêu dự án, các lựa chọn thay thế</a><br>
  [<a href="../README.md">English</a>]
  [<a href="README-zh.md">中文</a>]
  [<a href="README-ja.md">日本語</a>]
  [<a href="README-ko.md">한국어</a>]
  [<a href="README-ru.md">Русский</a>]
  [Tiếng Việt]
</p>

<a id="syntax-highlighting"></a>
### Tô màu cú pháp

`bat` hỗ trợ tô màu cú pháp cho rất nhiều ngôn ngữ lập trình và ngôn ngữ đánh dấu:

![Ví dụ tô màu cú pháp](https://imgur.com/rGsdnDe.png)

### Tích hợp Git

`bat` giao tiếp với `git` để hiển thị những thay đổi so với index
(xem cột bên trái):

![Ví dụ tích hợp Git](https://i.imgur.com/2lSW4RE.png)

### Hiển thị ký tự không in được

Bạn có thể dùng tùy chọn `-A`/`--show-all` để hiện và tô màu các ký tự
không in được:

![Ví dụ ký tự không in được](https://i.imgur.com/WndGp9H.png)

### Tự động phân trang

Mặc định, nếu đầu ra quá dài so với một màn hình, `bat` sẽ chuyển đầu ra của nó qua
chương trình phân trang (ví dụ `less`).
Nếu bạn muốn `bat` luôn hoạt động giống `cat` (không bao giờ phân trang), hãy đặt tùy chọn
`--paging=never`, trên dòng lệnh hoặc trong tệp cấu hình.
Nếu bạn định đặt bí danh `cat` trỏ tới `bat` trong cấu hình shell, bạn có thể dùng
`alias cat='bat --paging=never'` để giữ hành vi mặc định.

#### Nối nhiều tệp

Ngay cả khi đã bật phân trang, bạn vẫn có thể dùng `bat` để nối các tệp :wink:.
Mỗi khi `bat` phát hiện terminal không tương tác (tức là khi bạn đưa đầu ra qua đường ống
sang tiến trình khác hoặc vào tệp), `bat` sẽ hoạt động như một bản thay thế trực tiếp cho
`cat` và in nguyên nội dung tệp, bất kể giá trị của tùy chọn `--pager`.

<a id="how-to-use"></a>
## Cách dùng

Hiển thị một tệp trên terminal

```bash
bat README.md
```

Hiển thị nhiều tệp cùng lúc

```bash
bat src/*.rs
```

Đọc từ stdin, tự động nhận diện cú pháp (lưu ý: việc tô màu chỉ hoạt động nếu
có thể xác định cú pháp từ dòng đầu tiên của tệp, thường là qua shebang như
`#!/bin/sh`)

```bash
curl -s https://sh.rustup.rs | bat
```

Đọc từ stdin, chỉ định ngôn ngữ rõ ràng

```bash
yaml2json .travis.yml | json_pp | bat -l json
```

Hiển thị và tô màu các ký tự không in được:
```bash
bat -A /etc/hosts
```

Dùng như một bản thay thế cho `cat`:

```bash
bat > note.md  # nhanh chóng tạo một tệp mới

bat header.md content.md footer.md > document.md

bat -n main.rs  # chỉ hiển thị số dòng

bat f - g  # in ra 'f', rồi đến stdin, rồi đến 'g'.
```

### Kết hợp với các công cụ khác

#### `fzf`

Bạn có thể dùng `bat` làm trình xem trước cho [`fzf`](https://github.com/junegunn/fzf).
Để làm vậy, dùng tùy chọn `--color=always` của `bat` để buộc đầu ra có màu. Bạn cũng có
thể dùng tùy chọn `--line-range` để giới hạn thời gian tải với các tệp dài:

```bash
fzf --preview "bat --color=always --number --line-range=:500 {}"
```

Để biết thêm, xem [`README` của `fzf`](https://github.com/junegunn/fzf#preview-window).

#### `find` hoặc `fd`

Bạn có thể dùng tùy chọn `-exec` của `find` để xem trước mọi kết quả tìm kiếm bằng `bat`:

```bash
find … -exec bat {} +
```

Nếu bạn đang dùng [`fd`](https://github.com/sharkdp/fd), có thể dùng tùy chọn
`-X`/`--exec-batch` để làm điều tương tự:

```bash
fd … -X bat
```

#### `ripgrep`

Với [`batgrep`](https://github.com/eth-p/bat-extras/blob/master/doc/batgrep.md), `bat` có thể
được dùng làm trình in kết quả tìm kiếm của [`ripgrep`](https://github.com/BurntSushi/ripgrep).

```bash
batgrep needle src/
```

#### `tail -f`

`bat` có thể kết hợp với `tail -f` để theo dõi liên tục một tệp với tô màu cú pháp.

```bash
tail -f /var/log/pacman.log | bat --paging=never -l log
```

Lưu ý rằng ta phải tắt phân trang thì cách này mới hoạt động. Ta cũng đã chỉ định cú pháp
một cách rõ ràng (`-l log`), vì trong trường hợp này không thể tự động nhận diện được.

#### `git`

Bạn có thể kết hợp `bat` với `git show` để xem phiên bản cũ của một tệp với tô màu cú pháp
đúng chuẩn:

```bash
git show v0.6.0:src/main.rs | bat -l rs
```

#### `git diff`

Bạn có thể kết hợp `bat` với `git diff` để xem các dòng quanh chỗ thay đổi mã với tô màu cú
pháp đúng chuẩn:
```bash
batdiff() {
    git diff --name-only --relative --diff-filter=d -z | xargs -0 bat --diff
}
```
Nếu bạn muốn dùng cái này như một công cụ riêng, hãy xem `batdiff` trong
[`bat-extras`](https://github.com/eth-p/bat-extras).

Nếu bạn cần hỗ trợ nhiều hơn cho các thao tác git và diff, hãy xem
[`delta`](https://github.com/dandavison/delta).

#### `xclip`

Số dòng và các dấu hiệu thay đổi của Git trong đầu ra của `bat` có thể khiến việc sao chép
nội dung tệp trở nên khó khăn. Để tránh điều này, bạn có thể gọi `bat` với tùy chọn
`-p`/`--plain`, hoặc đơn giản là đưa đầu ra qua đường ống vào `xclip`:
```bash
bat main.cpp | xclip
```
`bat` sẽ phát hiện đầu ra đang bị chuyển hướng và in nguyên nội dung tệp.

#### `man`

`bat` có thể được dùng làm chương trình phân trang có màu cho `man`, bằng cách đặt biến môi
trường `MANPAGER`:

```bash
export MANPAGER="bat -plman"
man 2 select
```
(trên một số bản Debian hoặc Ubuntu cũ, tệp thực thi được đặt tên là `batcat` thay vì `bat`)

Nếu bạn muốn gộp sẵn thành một lệnh mới, bạn cũng có thể dùng
[`batman`](https://github.com/eth-p/bat-extras/blob/master/doc/batman.md).

Lưu ý rằng cú pháp [Manpage](../assets/syntaxes/02_Extra/Manpage.sublime-syntax) được phát triển
trong kho này và vẫn cần cải thiện thêm.

#### `prettier` / `shfmt` / `rustfmt`

Script [`prettybat`](https://github.com/eth-p/bat-extras/blob/master/doc/prettybat.md) là một
lớp bọc sẽ định dạng mã rồi in ra bằng `bat`.

#### Tô màu thông điệp `--help`

Bạn có thể dùng `bat` để tô màu văn bản trợ giúp: `$ cp --help | bat -plhelp`

Bạn cũng có thể dùng một lớp bọc quanh nó:

```bash
# trong .bashrc/.zshrc/*rc của bạn
alias bathelp='bat --plain --language=help'
help() {
    "$@" --help 2>&1 | bathelp
}
```

Sau đó bạn có thể chạy `$ help cp` hoặc `$ help git commit`.

Khi dùng `zsh`, bạn còn có thể dùng bí danh toàn cục để ghi đè hẳn `-h` và `--help`:

```bash
alias -g -- -h='-h 2>&1 | bat --language=help --style=plain'
alias -g -- --help='--help 2>&1 | bat --language=help --style=plain'
```

Với `fish`, bạn có thể dùng tính năng viết tắt (abbreviation):

```fish
abbr -a --position anywhere -- --help '--help | bat -plhelp'
abbr -a --position anywhere -- -h '-h | bat -plhelp'
```

Như vậy, bạn vẫn dùng `cp --help` như bình thường nhưng nhận được trang trợ giúp có màu.

> [!TIP]
> Để bỏ các viết tắt này sau đó, chạy:
> ```fish
> abbr -e -- --help
> abbr -e -- -h
> ```
> Phần `--` trước tên viết tắt là bắt buộc, vì `--help` và `-h` bắt đầu bằng dấu gạch nối;
> nếu không có `--` thì chúng sẽ bị hiểu là cờ của chính lệnh `abbr`.

Lưu ý rằng trong một số trường hợp, `-h` có thể không phải bản viết tắt của `--help`
(ví dụ với `ls`). Khi bạn cần dùng `-h` như một đối số của lệnh, bạn có thể đặt trước đối số
đó dấu `\` (ví dụ `ls \-h`) để thoát khỏi bí danh đã định nghĩa ở trên.

Vui lòng báo lỗi liên quan đến cú pháp help trong
[kho này](https://github.com/victor-gp/cmd-help-sublime-syntax).

<a id="installation"></a>
## Cài đặt

<!--

Hướng dẫn cài đặt cần:
* dành cho các hệ thống được dùng phổ biến
* không quá hiển nhiên
* đến từ nguồn tương đối chính thức

-->

[![Trạng thái đóng gói](https://repology.org/badge/vertical-allrepos/bat-cat.svg?columns=3&exclude_unsupported=1)](https://repology.org/project/bat-cat/versions)

### Trên Ubuntu (dùng `apt`)
*... và các bản phân phối Linux dựa trên Debian khác.*

`bat` có sẵn trên [Ubuntu từ 20.04 ("Focal")](https://packages.ubuntu.com/search?keywords=bat&exact=1) và [Debian từ tháng 8/2021 (Debian 11 - "Bullseye")](https://packages.debian.org/bullseye/bat).

Nếu bản Ubuntu/Debian của bạn đủ mới, bạn chỉ cần chạy:

```bash
sudo apt install bat
```

**Quan trọng**: Trên một số bản Ubuntu/Debian cũ hơn, tệp thực thi được cài với tên `batcat`
thay vì `bat` (do [trùng tên với một gói khác](https://github.com/sharkdp/bat/issues/982)).
Trên các bản mới hơn, tệp thực thi có sẵn với tên `bat`. Nếu sau khi cài mà `bat --version`
không chạy được, hãy thử `batcat --version`. Bạn có thể tạo liên kết tượng trưng hoặc bí danh
`bat -> batcat` để tránh các rắc rối có thể gặp và để đồng nhất với các bản phân phối khác:
``` bash
mkdir -p ~/.local/bin
ln -s /usr/bin/batcat ~/.local/bin/bat
```

một ví dụ về bí danh cho `batcat` là `bat`:
```bash
alias bat="batcat"
```

### Trên Ubuntu (dùng gói `.deb` mới nhất)
*... và các bản phân phối Linux dựa trên Debian khác.*

Nếu gói chưa được đưa vào bản Ubuntu/Debian của bạn, hoặc bạn muốn bản phát hành `bat` mới
nhất, hãy tải gói `.deb` mới nhất từ [trang phát hành](https://github.com/sharkdp/bat/releases)
rồi cài bằng:

```bash
sudo dpkg -i bat_0.18.3_amd64.deb  # điều chỉnh số phiên bản và kiến trúc cho phù hợp
```

### Trên Alpine Linux

Bạn có thể cài [gói `bat`](https://pkgs.alpinelinux.org/packages?name=bat)
từ các kho chính thức, miễn là kho tương ứng đã được bật:

```bash
apk add bat
```

### Trên Arch Linux

Bạn có thể cài [gói `bat`](https://www.archlinux.org/packages/extra/x86_64/bat/)
từ các kho chính thức:

```bash
pacman -S bat
```

### Trên Fedora

Bạn có thể cài [gói `bat`](https://packages.fedoraproject.org/pkgs/rust-bat/bat/) từ các kho
chính thức:

```bash
dnf install bat
```

### Trên Gentoo Linux

Bạn có thể cài [gói `bat`](https://packages.gentoo.org/packages/sys-apps/bat)
từ các kho chính thức:

```bash
emerge sys-apps/bat
```

### Trên FreeBSD

Bạn có thể cài [gói `bat` đã biên dịch sẵn](https://www.freshports.org/textproc/bat) bằng pkg:

```bash
pkg install bat
```

hoặc tự biên dịch từ ports của FreeBSD:

```bash
cd /usr/ports/textproc/bat
make install
```

### Trên OpenBSD

Bạn có thể cài gói `bat` bằng [`pkg_add(1)`](https://man.openbsd.org/pkg_add.1):

```bash
pkg_add bat
```

### Qua nix

Bạn có thể cài `bat` bằng [trình quản lý gói nix](https://nixos.org/nix):

```bash
nix-env -i bat
```

### Trên openSUSE

Bạn có thể cài `bat` bằng zypper:

```bash
zypper install bat
```

### Qua gói snap

Hiện chưa có gói snap nào được khuyến nghị.
Có thể có một số gói đã tồn tại, nhưng chúng không được hỗ trợ chính thức và có thể gặp
[lỗi](https://github.com/sharkdp/bat/issues/1519).

### Trên macOS (hoặc Linux) qua Homebrew

Bạn có thể cài `bat` bằng [Homebrew](https://formulae.brew.sh/formula/bat):

```bash
brew install bat
```

### Trên macOS qua MacPorts

Hoặc cài `bat` bằng [MacPorts](https://ports.macports.org/port/bat/summary):

```bash
port install bat
```

### Trên Windows

Có một vài cách để cài `bat` trên Windows. Sau khi đã cài `bat`,
hãy xem phần ["Dùng `bat` trên Windows"](#using-bat-on-windows).

#### Yêu cầu trước

Bạn sẽ cần cài [Visual C++ Redistributable](https://learn.microsoft.com/en-us/cpp/windows/latest-supported-vc-redist#latest-microsoft-visual-c-redistributable-version)

#### Với WinGet

Bạn có thể cài `bat` qua [WinGet](https://learn.microsoft.com/en-us/windows/package-manager/winget):

```bash
winget install sharkdp.bat
```

#### Với Chocolatey

Bạn có thể cài `bat` qua [Chocolatey](https://chocolatey.org/packages/Bat):
```bash
choco install bat
```

#### Với Scoop

Bạn có thể cài `bat` qua [scoop](https://scoop.sh/):
```bash
scoop install bat
```

#### Từ bản biên dịch sẵn:

Bạn có thể tải các bản biên dịch sẵn từ [trang phát hành](https://github.com/sharkdp/bat/releases),

Bạn sẽ cần cài gói [Visual C++ Redistributable](https://learn.microsoft.com/en-us/cpp/windows/latest-supported-vc-redist).

### Từ bản biên dịch sẵn

Hãy xem [trang phát hành](https://github.com/sharkdp/bat/releases) để có các phiên bản `bat`
biên dịch sẵn cho nhiều kiến trúc khác nhau. Cũng có sẵn các bản biên dịch liên kết tĩnh:
hãy tìm các tệp nén có chữ `musl` trong tên tệp.

### Từ mã nguồn

Nếu bạn muốn biên dịch `bat` từ mã nguồn, bạn cần Rust 1.88.0 hoặc
mới hơn. Sau đó bạn có thể dùng `cargo` để biên dịch toàn bộ:

#### Từ mã nguồn cục bộ

Bản sao mã nguồn đã kèm sẵn tài nguyên cú pháp và giao diện màu. Nếu bạn muốn tạo lại chúng
từ nguồn gốc, trước tiên hãy khởi tạo các submodule Git bằng
`git submodule update --init --recursive`, rồi làm theo hướng dẫn trong phần
[Phát triển](#development). Phần này bao gồm cả cú pháp `help` dùng để tô màu trợ giúp dòng lệnh.

```bash
cargo install --path . --locked
```
> [!NOTE]
> Phần `--path .` ở trên chỉ định thư mục chứa mã nguồn, KHÔNG phải nơi `bat` sẽ được cài.
> Để biết thêm, xem tài liệu của [`cargo install`](https://doc.rust-lang.org/cargo/commands/cargo-install.html).

#### Từ `crates.io`
```bash
cargo install --locked bat
```

Lưu ý rằng các tệp bổ sung như trang man hay tệp hoàn thiện shell (completion)
không thể được cài tự động theo cả hai cách trên.
Nếu cài từ mã nguồn cục bộ, chúng sẽ được `cargo` tạo ra
và nằm trong thư mục `build` của cargo target.

Ngoài ra, phần hoàn thiện shell cũng có thể lấy bằng cách chạy:
```bash
bat --completion <shell>
# xem --help để biết các shell được hỗ trợ
```

<a id="customization"></a>
## Tùy chỉnh

### Giao diện màu tô cú pháp

Dùng `bat --list-themes` để lấy danh sách mọi giao diện màu hiện có cho việc tô màu cú pháp.
Mặc định, `bat` dùng `Monokai Extended` hoặc `Monokai Extended Light` cho giao diện nền tối và
nền sáng. Để chọn giao diện `TwoDark`, gọi `bat` với tùy chọn `--theme=TwoDark` hoặc đặt biến
môi trường `BAT_THEME` thành `TwoDark`. Dùng `export BAT_THEME="TwoDark"` trong tệp khởi động
của shell để thay đổi có hiệu lực lâu dài. Ngoài ra, bạn có thể dùng
[tệp cấu hình](#configuration-file) của `bat`.

Nếu bạn muốn xem trước các giao diện màu khác nhau trên một tệp tùy chọn, bạn có thể dùng
lệnh sau (cần có [`fzf`](https://github.com/junegunn/fzf)):
```bash
bat --list-themes | fzf --preview="bat --theme={} --color=always /path/to/file"
```

`bat` tự động chọn giao diện màu phù hợp dựa trên màu nền của terminal.
Bạn có thể dùng tùy chọn `--theme-dark` / `--theme-light` hoặc biến môi trường
`BAT_THEME_DARK` / `BAT_THEME_LIGHT` để tùy chỉnh giao diện màu được dùng. Điều này đặc biệt
hữu ích nếu bạn thường xuyên chuyển giữa chế độ tối và sáng.

Bạn cũng có thể dùng giao diện màu tùy chỉnh bằng cách làm theo
[phần 'Thêm giao diện màu mới' bên dưới](#adding-new-themes).

<a id="8-bit-themes"></a>
### Giao diện màu 8-bit

`bat` có ba giao diện màu luôn dùng [màu 8-bit](https://en.wikipedia.org/wiki/ANSI_escape_code#Colors),
kể cả khi terminal có hỗ trợ truecolor:

- `ansi` trông khá ổn trên mọi terminal. Nó dùng màu 3-bit: đen, đỏ, xanh lá,
  vàng, xanh dương, hồng cánh sen, xanh lơ và trắng.
- `base16` được thiết kế cho các giao diện terminal [base16](https://github.com/tinted-theming/home). Nó dùng
  màu 4-bit (màu 3-bit cộng thêm các biến thể sáng) theo
  [hướng dẫn tạo kiểu base16](https://github.com/tinted-theming/home/blob/main/styling.md).
- `base16-256` được thiết kế cho [tinted-shell](https://github.com/tinted-theming/tinted-shell).
  Nó thay một số màu sáng bằng màu 8-bit từ 16 đến 21. **Đừng** dùng cái này chỉ
  vì bạn có terminal 256 màu nhưng không dùng tinted-shell.

Tuy bị hạn chế hơn, các giao diện này có ba lợi thế so với giao diện truecolor. Chúng:

- Có độ tương thích tối đa. Một số tiện ích terminal không hỗ trợ màu nhiều hơn 3-bit.
- Thích ứng với thay đổi giao diện terminal. Kể cả với phần đã in ra trước đó.
- Hài hòa về mặt thị giác hơn với các phần mềm terminal khác.

### Kiểu đầu ra

Bạn có thể dùng tùy chọn `--style` để điều khiển hình thức đầu ra của `bat`.
Ví dụ, bạn có thể dùng `--style=numbers,changes` để chỉ hiển thị thay đổi của Git
và số dòng, không có lưới và không có phần đầu tệp. Đặt biến môi trường `BAT_STYLE`
để thay đổi có hiệu lực lâu dài, hoặc dùng
[tệp cấu hình](#configuration-file) của `bat`.

Mặc định, `bat` bật `changes`, `grid`, `header-filename`, `numbers` và `snip`.

Các kiểu định sẵn có sẵn:

| Kiểu | Mô tả |
|-------|-------------|
| `default` | Bật các thành phần được khuyến nghị như liệt kê ở trên. |
| `full` | Bật tất cả các thành phần có sẵn. |
| `auto` | Giống `default`, trừ khi đầu ra bị đưa qua đường ống. |
| `plain` | Tắt tất cả các thành phần có sẵn. |

Các thành phần riêng lẻ có sẵn:

| Thành phần | Mô tả |
|-----------|-------------|
| `changes` | Hiển thị dấu hiệu thay đổi của Git. |
| `header` | Bí danh của `header-filename`. |
| `header-filename` | Hiển thị tên tệp trước nội dung. |
| `header-filesize` | Hiển thị kích thước tệp trước nội dung. |
| `grid` | Các đường dọc/ngang để ngăn cột bên và phần đầu khỏi nội dung. |
| `rule` | Các đường ngang để phân tách các tệp. |
| `numbers` | Hiển thị số dòng ở cột bên. |
| `snip` | Vẽ các đường phân tách giữa những khoảng dòng rời nhau. |

>[!tip]
> Nếu bạn khai báo một kiểu mặc định trong tệp cấu hình của `bat`, bạn có thể thay đổi những
> thành phần nào được hiển thị trong một lần chạy `bat` bằng đối số dòng lệnh `--style`.
> Bằng cách thêm `+` hoặc `-` trước một thành phần, nó có thể được thêm vào hoặc bỏ khỏi kiểu
> hiện tại.
>
> Ví dụ, nếu cấu hình của bạn chứa `--style=full,-snip`, bạn có thể chạy bat với
> `--style=-grid,+snip` để bỏ lưới và thêm lại thành phần `snip`.
> Hoặc, nếu bạn muốn ghi đè hoàn toàn kiểu, bạn dùng `--style=numbers` để
> chỉ hiển thị số dòng.

### Trang trí

Mặc định, `bat` chỉ hiển thị phần trang trí (như số dòng, phần đầu tệp, đường viền lưới, v.v.)
khi xuất ra terminal tương tác. Bạn có thể điều khiển hành vi này bằng tùy chọn `--decorations`.
Dùng `--decorations=always` để hiển thị trang trí ngay cả khi đưa đầu ra qua đường ống sang
lệnh khác, hoặc `--decorations=never` để tắt hoàn toàn. Các giá trị có thể là `auto` (mặc định),
`never` và `always`.

Ngoài ra còn có tùy chọn `--force-colorization`, là bí danh của
`--decorations=always --color=always`. Tùy chọn này hữu ích khi bạn muốn giữ màu và trang trí
khi đưa đầu ra của `bat` qua đường ống sang chương trình khác.

### Thêm cú pháp / định nghĩa ngôn ngữ mới

Nếu bạn thấy một cú pháp nào đó chưa có trong `bat`, bạn có thể làm theo các
hướng dẫn sau để dễ dàng thêm cú pháp mới vào bản cài `bat` hiện tại của bạn.

`bat` dùng thư viện tuyệt vời [`syntect`](https://github.com/trishume/syntect/)
để tô màu cú pháp. `syntect` có thể đọc bất kỳ
[tệp `.sublime-syntax` của Sublime Text](https://www.sublimetext.com/docs/3/syntax.html)
và giao diện màu nào.

Một nguồn tốt để tìm các gói Sublime Syntax là [Package Control](https://packagecontrol.io/). Khi đã tìm được một
cú pháp:

1. Tạo một thư mục chứa các tệp định nghĩa cú pháp:

   ```bash
   mkdir -p "$(bat --config-dir)/syntaxes"
   cd "$(bat --config-dir)/syntaxes"

   # Đặt các tệp định nghĩa ngôn ngữ '.sublime-syntax' mới
   # vào thư mục này (hoặc thư mục con của nó), ví dụ:
   git clone https://github.com/tellnobody1/sublime-purescript-syntax
   ```

2. Giờ dùng lệnh sau để phân tích các tệp này thành bộ đệm nhị phân:

   ```bash
   bat cache --build
   ```

3. Cuối cùng, dùng `bat --list-languages` để kiểm tra xem ngôn ngữ mới đã có chưa.

   Nếu sau này bạn muốn quay lại thiết lập mặc định, hãy gọi:

   ```bash
   bat cache --clear
   ```

4. Nếu bạn cho rằng một cú pháp cụ thể nên được đưa vào `bat` mặc định, vui lòng
   cân nhắc mở một yêu cầu "syntax request" sau khi đọc chính sách và hướng dẫn
   [tại đây](assets.md): [Mở yêu cầu cú pháp](https://github.com/sharkdp/bat/issues/new?labels=syntax-request&template=syntax_request.md).

<a id="adding-new-themes"></a>
### Thêm giao diện màu mới

Cách làm rất giống với cách thêm định nghĩa cú pháp mới.
> [!NOTE]
> Giao diện màu tùy chỉnh phải được lưu trong [tệp `.tmTheme`](https://www.sublimetext.com/docs/color_schemes_tmtheme.html).
> Các tệp `.sublime-color-scheme` mới hơn hiện chưa được hỗ trợ.

Đầu tiên, tạo một thư mục chứa các giao diện tô màu cú pháp mới:
```bash
mkdir -p "$(bat --config-dir)/themes"
cd "$(bat --config-dir)/themes"

# Tải một giao diện màu ở định dạng '.tmTheme', ví dụ:
git clone https://github.com/greggb/sublime-snazzy

# Cập nhật bộ đệm nhị phân
bat cache --build
```

Cuối cùng, dùng `bat --list-themes` để kiểm tra xem giao diện màu mới đã có chưa.
> [!NOTE]
> `bat` dùng tên của tệp `.tmTheme` làm tên giao diện màu.

### Thêm hoặc thay đổi liên kết loại tệp

Bạn có thể thêm mới (hoặc thay đổi) các mẫu tên tệp bằng tùy chọn dòng lệnh
`--map-syntax`. Tùy chọn này nhận một đối số có dạng `pattern:syntax`, trong đó
`pattern` là một mẫu glob được đối chiếu với tên tệp và
đường dẫn tuyệt đối của tệp. Phần `syntax` là tên đầy đủ của một ngôn ngữ được hỗ trợ
(dùng `bat --list-languages` để xem tổng quan).

**Lưu ý:** Bạn có lẽ muốn dùng tùy chọn này như [một mục trong tệp cấu hình của `bat`](#configuration-file)
để giữ lâu dài, thay vì truyền trên dòng lệnh cho một lần dùng. Nói chung, bạn chỉ cần dùng `-l`
nếu muốn chỉ định ngôn ngữ thủ công cho một tệp.

Ví dụ: Để dùng tô màu cú pháp "INI" cho mọi tệp có phần mở rộng `.conf`, hãy dùng
```bash
--map-syntax='*.conf:INI'
```

Ví dụ: Để mở mọi tệp tên là `.ignore` (khớp chính xác) với cú pháp "Git Ignore", hãy dùng:
```bash
--map-syntax='.ignore:Git Ignore'
```

Ví dụ: Để mở mọi tệp `.conf` trong các thư mục con của `/etc/apache2` với cú pháp
"Apache Conf", hãy dùng (liên kết này đã được tích hợp sẵn):
```bash
--map-syntax='/etc/apache2/**/*.conf:Apache Conf'
```

<a id="using-a-different-pager"></a>
### Dùng chương trình phân trang khác

`bat` dùng chương trình phân trang được chỉ định trong biến môi trường `PAGER`. Nếu biến này không được
đặt, mặc định `less` sẽ được dùng. Bạn cũng có thể dùng chương trình phân trang tích hợp sẵn của bat
bằng `--pager=builtin` hoặc bằng cách đặt biến môi trường `BAT_PAGER` thành "builtin".

Nếu bạn muốn dùng chương trình phân trang khác, bạn có thể sửa biến `PAGER` hoặc đặt biến
`BAT_PAGER` để ghi đè giá trị trong `PAGER`.

>[!NOTE]
> Nếu `PAGER` là `more` hoặc `most`, `bat` sẽ lặng lẽ dùng `less` thay thế để đảm bảo hỗ trợ màu.

Nếu bạn muốn truyền đối số dòng lệnh cho chương trình phân trang, bạn cũng có thể đặt chúng qua
các biến `PAGER`/`BAT_PAGER`:

```bash
export BAT_PAGER="less -RFK"
```

Thay vì dùng biến môi trường, bạn cũng có thể dùng [tệp cấu hình](#configuration-file) của `bat`
để cấu hình chương trình phân trang (tùy chọn `--pager`).


### Dùng `less` làm chương trình phân trang

Khi dùng `less` làm chương trình phân trang, `bat` sẽ tự động truyền thêm các tùy chọn cho `less`
để cải thiện trải nghiệm. Cụ thể là `-R`/`--RAW-CONTROL-CHARS`, `-F`/`--quit-if-one-screen`,
`-K`/`--quit-on-intr` và trong một số điều kiện, `-X`/`--no-init` và/hoặc `-S`/`--chop-long-lines`.

>[!IMPORTANT]
> Các tùy chọn này sẽ không được thêm nếu:
> - Chương trình phân trang không tên là `less`.
> - Đối số `--pager` chứa bất kỳ đối số dòng lệnh nào (ví dụ `--pager="less -R"`).
> - Biến môi trường `BAT_PAGER` chứa bất kỳ đối số dòng lệnh nào (ví dụ `export BAT_PAGER="less -R"`)
>
> Tùy chọn `--quit-if-one-screen` sẽ không được thêm khi:
> - Đối số `--paging=always` được dùng.
> - Biến môi trường `BAT_PAGING` được đặt thành `always`.

Tùy chọn `-R`/`--RAW-CONTROL-CHARS` là cần thiết để hiểu đúng các màu ANSI.

Tùy chọn `-F`/`--quit-if-one-screen` bảo `less` thoát ngay nếu kích thước đầu ra nhỏ hơn
chiều cao terminal. Điều này tiện cho các tệp nhỏ vì bạn không
phải nhấn `q` để thoát chương trình phân trang.

Tùy chọn `-K`/`--quit-on-intr` bảo `less` thoát ngay khi nhận tín hiệu ngắt.
Điều này hữu ích để đảm bảo `less` thoát cùng với `bat` khi có SIGINT.

Tùy chọn `-X`/`--no-init` được thêm cho các phiên bản `less` cũ hơn phiên bản 530 (cũ hơn 558 trên Windows) để
sửa một lỗi với tính năng `-F`/`--quit-if-one-screen`. Đáng tiếc là nó cũng làm hỏng hỗ trợ cuộn bằng con lăn chuột trong `less`.
Nếu bạn muốn bật cuộn bằng con lăn chuột trên các phiên bản `less` cũ và không ngại mất
tính năng thoát-khi-vừa-một-màn-hình, bạn có thể đặt chương trình phân trang (qua `--pager` hoặc `BAT_PAGER`) thành `less -R`.
Với `less` 530 hoặc mới hơn, mọi thứ sẽ hoạt động ngay mà không cần cấu hình gì.

Tùy chọn `-S`/`--chop-long-lines` được thêm khi tùy chọn `-S`/`--chop-long-lines` của `bat` được dùng. Nó bảo `less`
cắt ngắn các dòng dài hơn chiều rộng terminal.

### Thụt lề

`bat` tự mở rộng tab thành 4 dấu cách, không phụ thuộc vào chương trình phân trang. Để thay đổi điều này, chỉ cần thêm
đối số `--tabs` kèm số dấu cách bạn muốn hiển thị.

**Lưu ý**: Việc đặt vị trí tab cho chương trình phân trang (qua đối số `--pager` của `bat`, hoặc qua biến môi trường `LESS`
cho `less`) sẽ không được tính đến, vì chương trình phân trang sẽ nhận được dấu cách đã mở rộng thay vì tab.
Hành vi này được thêm vào để tránh các vấn đề thụt lề gây ra bởi cột bên. Gọi `bat` với `--tabs=0` sẽ ghi đè điều này và để tab do chương trình phân trang xử lý.

### Chế độ tối

Nếu bạn dùng tính năng chế độ tối trên **macOS**, bạn có thể muốn cấu hình `bat` dùng một giao diện màu khác
tùy theo giao diện của hệ điều hành. Đoạn lệnh sau dùng giao diện `default` khi ở _chế độ tối_
và giao diện `GitHub` khi ở _chế độ sáng_.

```bash
alias cat="bat --theme auto:system --theme-dark default --theme-light GitHub"
```

Tính năng chế độ tối tương tự hiện đã có trên **GNOME** và liên quan đến thiết lập `org.gnome.desktop.interface color-scheme`. Đoạn mã sau chuyển ví dụ trên sang dùng thiết lập đó.

```bash
# .bashrc
sys_color_scheme_is_dark() {
    condition=$(gsettings get org.gnome.desktop.interface color-scheme)
    condition=$(echo "$condition" | tr -d "[:space:]'")
    if [ $condition == "prefer-dark" ]; then
        return 0
    else
        return 1
    fi
}

bat_alias_wrapper() {
    #lấy lược đồ màu
    sys_color_scheme_is_dark
    if [[ $? -eq 0 ]]; then
        # lệnh bat với lược đồ màu tối
        bat --theme=default "$@"
    else
        # lệnh bat với lược đồ màu sáng
        bat --theme=GitHub "$@"
    fi
}
alias cat='bat_alias_wrapper'
```


<a id="configuration-file"></a>
## Tệp cấu hình

`bat` cũng có thể được tùy chỉnh bằng một tệp cấu hình. Vị trí của tệp phụ thuộc
vào hệ điều hành của bạn. Để lấy đường dẫn mặc định trên hệ thống của bạn, hãy gọi
```bash
bat --config-file
```

Ngoài ra, bạn có thể dùng biến môi trường `BAT_CONFIG_PATH` hoặc `BAT_CONFIG_DIR` để chỉ cho `bat`
một vị trí không mặc định của tệp cấu hình hoặc thư mục cấu hình:
```bash
export BAT_CONFIG_PATH="/path/to/bat/bat.conf"
export BAT_CONFIG_DIR="/path/to/bat"
```

Một tệp cấu hình mặc định có thể được tạo bằng tùy chọn `--generate-config-file`.
```bash
bat --generate-config-file
```

Ngoài ra còn có tệp cấu hình toàn hệ thống, nằm ở `/etc/bat/config` trên
Linux và macOS, và `C:\ProgramData\bat\config` trên Windows. Nếu tệp cấu hình toàn hệ thống
tồn tại, nội dung cấu hình của người dùng sẽ được nối thêm vào đó.

### Định dạng

Tệp cấu hình là một danh sách đơn giản các đối số dòng lệnh. Dùng `bat --help` để xem danh sách đầy đủ các tùy chọn và giá trị có thể. Ngoài ra, bạn có thể thêm chú thích bằng cách đặt ký tự `#` ở đầu dòng.

Ví dụ tệp cấu hình:
```bash
# Đặt giao diện màu thành "TwoDark"
--theme="TwoDark"

# Hiển thị số dòng, thay đổi của Git và phần đầu tệp (không có lưới)
--style="numbers,changes,header"

# Dùng chữ nghiêng trên terminal (không được hỗ trợ trên mọi terminal)
--italic-text=always

# Dùng cú pháp C++ cho tệp .ino của Arduino
--map-syntax "*.ino:C++"
```

<a id="using-bat-on-windows"></a>
## Dùng `bat` trên Windows

`bat` hoạt động tốt trên Windows ngay khi cài, nhưng một vài tính năng có thể cần cấu hình thêm.

### Yêu cầu trước

Bạn sẽ cần cài gói [Visual C++ Redistributable](https://learn.microsoft.com/en-us/cpp/windows/latest-supported-vc-redist).

### Phân trang

Windows chỉ có sẵn một chương trình phân trang rất hạn chế là `more`. Bạn có thể tải bản Windows của `less`
[trên trang chủ của nó](http://www.greenwoodsoftware.com/less/download.html) hoặc [qua
Chocolatey](https://chocolatey.org/packages/Less). Để dùng nó, hãy đặt tệp thực thi vào một thư mục trong
`PATH` của bạn hoặc [định nghĩa một biến môi trường](#using-a-different-pager). [Gói Chocolatey](#on-windows) sẽ tự động cài `less`.

### Màu sắc

Windows 10 hỗ trợ màu sắc gốc trong cả `conhost.exe` (Command Prompt) và PowerShell từ
[v1511](https://en.wikipedia.org/wiki/Windows_10_version_history#Version_1511_(November_Update)), cũng như
trong các phiên bản bash mới hơn. Trên các phiên bản Windows cũ hơn, bạn có thể dùng
[Cmder](http://cmder.app/), vốn đi kèm [ConEmu](https://conemu.github.io/).

**Lưu ý:** Các phiên bản `less` cũ không hiểu màu đúng cách trên Windows. Để khắc phục, bạn có thể thêm các công cụ Unix tùy chọn vào PATH khi cài Git. Nếu bạn không cài chương trình phân trang nào khác, bạn có thể tắt hẳn phân trang bằng cách truyền `--paging=never` hoặc đặt `BAT_PAGER` thành chuỗi rỗng.

### Cygwin

`bat` trên Windows không hỗ trợ gốc các đường dẫn kiểu Unix của Cygwin (`/cygdrive/*`). Khi được truyền một đường dẫn tuyệt đối kiểu Cygwin làm đối số, `bat` sẽ gặp lỗi sau: `The system cannot find the path specified. (os error 3)`

Có thể giải quyết bằng cách tạo một lớp bọc hoặc thêm hàm sau vào tệp `.bash_profile` của bạn:

```bash
bat() {
    local index
    local args=("$@")
    for index in $(seq 0 ${#args[@]}) ; do
        case "${args[index]}" in
        -*) continue;;
        *)  [ -e "${args[index]}" ] && args[index]="$(cygpath --windows "${args[index]}")";;
        esac
    done
    command bat "${args[@]}"
}
```

## Xử lý sự cố

### Đầu ra bị lỗi ký tự

Nếu tệp đầu vào chứa mã màu hoặc các chuỗi thoát ANSI hay ký tự điều khiển khác, `bat` sẽ gặp vấn đề
khi tô màu cú pháp và ngắt dòng văn bản, nên đầu ra có thể bị lỗi ký tự.

Nếu phiên bản `bat` của bạn hỗ trợ tùy chọn `--strip-ansi=auto`, bạn có thể dùng nó để loại bỏ các chuỗi đó
trước khi tô màu cú pháp. Cách khác, bạn có thể tắt cả tô màu cú pháp và ngắt dòng bằng cách
truyền các tùy chọn `--color=never --wrap=never` cho `bat`.

Với đầu vào không đáng tin cậy, tùy chọn `--sanitize=auto|always|never` thay thế các byte điều khiển tác động lên terminal,
kể cả ký tự thoát, và các ký tự định dạng hai chiều / độ rộng bằng không của Unicode bằng
ký tự thay thế Unicode. Các chuỗi thoát không bị xóa, nên chúng không thể ẩn văn bản.
Chế độ `auto` chỉ làm sạch đầu ra gửi tới terminal. Dùng `always` để làm sạch cả đầu ra qua đường ống,
ví dụ trong khung xem trước của trình quản lý tệp.

> [!NOTE]
> Tùy chọn `auto` của `--strip-ansi` tránh việc xóa các chuỗi thoát khi cú pháp là văn bản thuần.

### Terminal và màu sắc

`bat` xử lý được các terminal *có* và *không* hỗ trợ truecolor. Tuy nhiên, màu trong hầu hết
các giao diện tô màu cú pháp không được tối ưu cho màu 8-bit. Vì vậy rất khuyến nghị
bạn dùng terminal hỗ trợ truecolor 24-bit (`terminator`, `konsole`, `iTerm2`, ...),
hoặc dùng một trong các [giao diện màu 8-bit](#8-bit-themes) cơ bản được thiết kế cho tập màu hạn chế.
Xem [bài viết này](https://gist.github.com/XVilka/8346728) để biết thêm chi tiết và danh sách đầy đủ
các terminal hỗ trợ truecolor.

Hãy chắc chắn rằng terminal truecolor của bạn đặt biến `COLORTERM` thành `truecolor` hoặc
`24bit`. Nếu không, `bat` sẽ không xác định được liệu các chuỗi thoát 24-bit có được hỗ trợ hay không
(và sẽ quay về màu 8-bit).

### Số dòng và lưới gần như không thấy

Hãy thử một giao diện màu khác (xem `bat --list-themes` để có danh sách). Các giao diện `OneHalfDark` và
`OneHalfLight` có màu lưới và màu số dòng sáng hơn.

### Mã hoá tệp

`bat` hỗ trợ gốc UTF-8 cũng như UTF-16. Với mọi mã hoá tệp khác, bạn có thể cần
chuyển sang UTF-8 trước, vì thông thường không thể tự động nhận diện các mã hoá đó. Bạn có thể dùng `iconv`
để làm việc này.
Ví dụ: nếu bạn có một tệp PHP mã hoá Latin-1 (ISO-8859-1), bạn có thể gọi:
``` bash
iconv -f ISO-8859-1 -t UTF-8 my-file.php | bat
```
Lưu ý: bạn có thể phải dùng tùy chọn `-l`/`--language` nếu `bat` không thể tự động nhận diện
cú pháp.

<a id="development"></a>
## Phát triển

```bash
# Sao chép đệ quy để lấy tất cả submodule
git clone --recursive https://github.com/sharkdp/bat

# Biên dịch (bản debug)
cd bat
cargo build --bins

# Chạy unit test và integration test
cargo test

# Cài đặt (bản phát hành)
cargo install --path . --locked

# Biên dịch bản bat với cú pháp và giao diện màu đã chỉnh sửa
bash assets/create.sh
cargo install --path . --locked --force
```

Nếu bạn muốn xây dựng một ứng dụng dùng các tính năng in đẹp của `bat`
như một thư viện, hãy xem [tài liệu API](https://docs.rs/bat/).
Lưu ý rằng bạn phải dùng `regex-onig` hoặc `regex-fancy` làm tính năng (feature)
khi phụ thuộc vào `bat` như một thư viện.

## Đóng góp

Hãy xem hướng dẫn trong [`CONTRIBUTING.md`](../CONTRIBUTING.md).

## Người bảo trì

- [sharkdp](https://github.com/sharkdp)
- [eth-p](https://github.com/eth-p)
- [keith-hall](https://github.com/keith-hall)
- [Enselic](https://github.com/Enselic)

## Lỗ hổng bảo mật

Xem [`SECURITY.md`](../SECURITY.md).

<a id="project-goals-and-alternatives"></a>
## Mục tiêu dự án và các lựa chọn thay thế

`bat` cố gắng đạt được các mục tiêu sau:

- Cung cấp khả năng tô màu cú pháp đẹp và nâng cao
- Tích hợp với Git để hiển thị các thay đổi của tệp
- Là bản thay thế trực tiếp cho `cat` (POSIX)
- Cung cấp giao diện dòng lệnh thân thiện với người dùng

Có rất nhiều lựa chọn thay thế nếu bạn đang tìm các chương trình tương tự. Xem
[tài liệu này](alternatives.md) để có bảng so sánh.

## Giấy phép
Bản quyền (c) 2018-2025 [bat-developers](https://github.com/sharkdp/bat).

`bat` được phát hành theo các điều khoản của Giấy phép MIT hoặc Giấy phép Apache 2.0, tùy bạn chọn.

Xem các tệp [LICENSE-APACHE](../LICENSE-APACHE) và [LICENSE-MIT](../LICENSE-MIT) để biết chi tiết giấy phép.
