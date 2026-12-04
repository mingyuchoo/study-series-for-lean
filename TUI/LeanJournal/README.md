# LeanJournal

Lean 4로 구현한 **Logseq 방식의 아웃라이너 · 일일 저널 TUI**입니다.

저널과 페이지는 **Org 형식**으로 쓰고, **Logseq와 같은 디렉터리 구조의 `*.org` 파일**로 저장합니다. 같은 폴더를 Logseq나 Emacs Org-mode로 열 수 있습니다. **순수 함수형 코어 + 최소 POSIX C FFI(`termios`, `localtime`)** 로 이루어진 Clean Architecture 워크스페이스이며, **Helix**와 **Emacs** 두 가지 키바인딩 프로파일을 지원합니다.

## 목차

- [주요 기능](#주요-기능)
- [요구 사항](#요구-사항)
- [빠른 시작](#빠른-시작)
- [사용법](#사용법)
- [단축키](#단축키)
- [화면 구성](#화면-구성)
- [파일 형식 (Logseq 호환)](#파일-형식-logseq-호환)
- [제한 사항](#제한-사항)
- [개발](#개발)
- [릴리스](#릴리스)
- [아키텍처](#아키텍처)
- [라이선스](#라이선스)

## 주요 기능

- **아웃라이너**: 블록(= Org 헤딩)을 제자리에서 편집하고, 들여쓰기/내어쓰기, 서브트리 이동·삭제·복사·붙여넣기, 접기, 실행 취소/다시 실행을 합니다.
- **일일 저널**: 시작하면 오늘 날짜의 저널이 열리고, 이전/다음 날로 이동합니다. Logseq처럼 **저널 피드**로 열려서 날짜들이 최신순으로 이어져 보이고, 커서가 하루의 끝을 넘으면 이웃한 날로 넘어갑니다.
- **페이지와 링크**: `[[페이지]]`, `[[페이지][라벨]]`, `#태그`를 따라가고, 없는 페이지는 새로 만듭니다. 현재 페이지를 가리키는 **백링크**를 봅니다.
- **블록 참조**: `((uuid))`로 다른 블록을 가리킵니다. 화면에는 가리키는 블록의 글이 보이고, 따라가면 그 블록으로 이동합니다. 블록의 참조를 복사해 붙여넣고, 그 블록을 참조하는 블록 목록을 봅니다.
- **할 일**: `TODO → DOING → DONE` 순환, `SCHEDULED:` / `DEADLINE:` 지정, 그래프 전체의 열린 할 일을 날짜순으로 모은 **아젠다**.
- **검색**: 그래프 전체의 블록과 페이지 이름을 찾습니다.
- **Org 구문 강조**: 레벨별 불릿(`◉ ○ ✸ ✿`)과 헤딩 색, 인라인 마크업, 소스 블록·인용·목록·표를 구분해 그립니다. 화면 표시만 바뀌고 파일은 그대로입니다.
- **명시적 저장**: `:w` / `C-x C-s`를 누를 때만 파일을 씁니다. 저장하지 않은 변경이 있으면 종료를 거절합니다.
- **한글 입력·표시**: UTF-8 입력을 디코딩하고, 전각 문자의 폭(2칸)을 계산해 화면을 맞춥니다.
- **언어와 테마**: 화면 문구를 영어/한국어로, 색을 시스템/라이트/다크 테마로 고릅니다. 고른 값은 `config.toml`에 저장되어 다음 실행에도 이어집니다([설정](#설정)).

## 요구 사항

- **Lean 4** `v4.36.0` — [`lean-toolchain`](lean-toolchain)에 고정되어 있고, [elan](https://github.com/leanprover/elan)이 있으면 자동으로 받습니다.
- **C 컴파일러**(`cc`) — 터미널·시계 FFI([`native/tty.c`](packages/infrastructure/native/tty.c), [`native/clock.c`](packages/infrastructure/native/clock.c))를 빌드합니다.
- **POSIX 터미널** — 원시 모드 입력에 `termios`를 씁니다. UTF-8과 ANSI 색을 지원하는 터미널이 필요합니다.
- Lake 의존성은 포매터·린터인 [`lean-fmt`](https://github.com/jcreinhold/lean-fmt) 하나입니다(`lake build`가 받습니다).

## 빠른 시작

```bash
git clone https://github.com/mingyuchoo/study-series-for-lean.git
cd study-series-for-lean/TUI/LeanJournal

lake build
lake exe leanjournal          # 그래프 = 기본 위치(아래 참고), Helix 키바인딩
```

시작하면 오늘 날짜의 저널이 열립니다. `o`(Emacs: `C-o`)로 첫 블록을 쓰고, `:w`(`C-x C-s`)로 저장하고, `?`(`C-h`)로 키 도움말을 봅니다.

## 사용법

```text
leanjournal [OPTIONS] [GRAPH_DIR]
```

| 옵션 | 설명 |
| :--- | :--- |
| `GRAPH_DIR`, `--graph <dir>` | `journals/*.org`와 `pages/*.org`가 있는 그래프 디렉터리 |
| `--keymap <helix\|emacs>` | 시작할 때의 키바인딩 프로파일 (기본: `helix`) |
| `--helix` / `--emacs` | `--keymap helix` / `--keymap emacs`와 같음 |
| `--lang <en\|ko>` | 이번 실행의 화면 언어 (설정 파일보다 우선) |
| `--theme <system\|light\|dark>` | 이번 실행의 테마 (설정 파일보다 우선) |
| `--snapshot` | 화면 한 장을 그려 출력하고 종료 |
| `-h`, `--help` | 사용법 출력 |

```bash
lake exe leanjournal ~/notes                       # 그래프 디렉터리 지정
lake exe leanjournal --graph ~/notes --emacs       # Emacs 키바인딩으로 시작
LEANJOURNAL_GRAPH=~/notes lake exe leanjournal     # 환경 변수로 지정
lake exe leanjournal --snapshot ~/notes            # 비대화형 정적 스냅샷
```

- 그래프 디렉터리는 `--graph`(또는 위치 인자), 환경 변수 `LEANJOURNAL_GRAPH`, 기본 위치 순으로 정합니다.
- 기본 위치는 OneDrive 동기화 폴더가 있으면 `<OneDrive>/Documents/.lean-journal`, 없으면 `~/.lean-journal`입니다. 홈 디렉터리를 알 수 없을 때만 현재 디렉터리를 씁니다.
  - OneDrive 폴더는 Windows의 `%OneDrive%`(`%OneDriveConsumer%`, `%OneDriveCommercial%`), macOS의 `~/Library/CloudStorage/OneDrive-*`(개인 계정 우선), `~/OneDrive` 순으로 찾습니다.
  - `~/.lean-journal`에 이미 저널이나 페이지가 있고 OneDrive 쪽에는 아직 없으면 `~/.lean-journal`을 계속 씁니다. 데이터를 자동으로 옮기지 않으며, 종료할 때 옮기는 방법을 표준 오류로 안내합니다. `cp -R ~/.lean-journal <OneDrive>/Documents/.lean-journal`처럼 복사해 두면 그다음부터 OneDrive 쪽을 씁니다.
  - 양쪽에 다 있으면 OneDrive 쪽을 쓰고 `~/.lean-journal`은 건드리지 않습니다.
  - 여러 기기에서 같은 파일을 동시에 고치면 OneDrive가 충돌 사본을 만들 수 있습니다.
- OneDrive 쪽 그래프를 기본 위치로 쓸 때는 `~/.lean-journal`이 로컬 백업이 됩니다(단방향: OneDrive → 로컬).
  - 저장할 때마다 같은 파일을 `~/.lean-journal`에도 씁니다. 백업 쓰기가 실패해도 저장은 성공으로 처리하고, 종료할 때 실패한 파일을 표준 오류로 알립니다.
  - 대화형으로 시작할 때 OneDrive 쪽에서 새로 생기거나 바뀐 파일(다른 기기에서 고친 것 포함)을 백업에 반영합니다. 백업에서 파일을 지우지는 않으며, 백업을 읽어 OneDrive 쪽을 바꾸는 일도 없습니다.
  - OneDrive 쪽 그래프가 사라지면 다음 실행부터 `~/.lean-journal`을 그래프로 씁니다.
  - `--graph`나 `LEANJOURNAL_GRAPH`로 지정한 그래프에는 백업을 만들지 않습니다.
  - 오프라인에서도 쓰려면 OneDrive에서 `Documents/.lean-journal` 폴더를 "이 기기에 항상 유지"로 설정해 두세요. 클라우드 전용으로 바뀐 파일은 오프라인에서 읽을 수 없습니다.
- `journals/`와 `pages/`는 처음 저장할 때 만들어집니다.
- 표준 입출력이 터미널이 아니면(파이프 등) `--snapshot`처럼 화면 한 장만 출력하고 끝납니다.

### 설정

언어와 테마는 앱 안에서 고르고, 고르는 즉시 `config.toml`에 저장됩니다.

| 설정 | 값 | 고르는 방법 |
| :--- | :--- | :--- |
| 언어 (`language`) | `en`(기본), `ko` | `:lang ko` / `:lang en`, 인자 없이 `:lang`이면 전환. Helix `Space l`, Emacs `C-c L` |
| 테마 (`theme`) | `system`(기본), `light`, `dark` | `:theme dark` 등, 인자 없이 `:theme`이면 다음 테마. Helix `Space t`, Emacs `C-c T` |

```toml
language = "ko"
theme = "system"
```

- 저장 위치는 `<OneDrive>/Documents/.lean-journal/config.toml`과 `~/.lean-journal/config.toml` **두 곳 모두**입니다(OneDrive 폴더가 없으면 뒤쪽만). 그래프를 `--graph`나 `LEANJOURNAL_GRAPH`로 다른 곳에 두어도 설정 위치는 같습니다.
- 읽을 때는 OneDrive 쪽이 먼저이고, 없거나 읽을 수 없으면 `~/.lean-journal` 쪽을 씁니다. 둘 다 없으면 기본값입니다.
- 파일은 손으로 고쳐도 됩니다. 모르는 키와 알 수 없는 값은 무시하고 기본값을 씁니다. 앱에서 설정을 바꾸면 파일 전체를 새로 쓰므로 직접 적어 둔 주석이나 다른 키는 남지 않습니다.
- `--lang` / `--theme` 옵션은 그 실행에만 적용되고 그 자체로는 저장되지 않습니다. 다만 그 실행 중에 앱에서 설정을 바꾸면 그때 쓰이던 언어와 테마가 함께 저장됩니다.
- 저장에 실패하면 상태줄에 이유를 알리고, 고른 값은 이번 실행에는 그대로 적용됩니다.
- 테마 `system`은 배경을 칠하지 않고 터미널의 배경색·글자색을 그대로 씁니다(OS의 다크 모드를 따로 감지하지는 않습니다). `light`는 흰 배경에 어두운 글자, `dark`는 검은 배경에 밝은 글자를 터미널 설정과 상관없이 칠합니다. 색은 ANSI 16색만 씁니다.
- 언어를 바꿔도 그래프의 글, Org 키워드(`TODO` 등), 커맨드 이름, 저널 페이지 제목(`Dec 3rd, 2026`)은 그대로입니다. 명령줄 도움말(`--help`)과 종료 후 안내문은 영어입니다.

## 단축키

앱 안에서 `?`(Helix) 또는 `C-h`(Emacs)를 누르면 같은 내용을 볼 수 있습니다([도움말](#도움말)).

### Helix 키바인딩 (기본)

| 모드 | 키 | 동작 |
| :--- | :--- | :--- |
| Normal | `j` / `k` / `↓` / `↑` | 블록 이동 (접힌 블록의 자식은 건너뜀) |
| Normal | `gg` / `ge` (`Home` / `End`) | 처음 / 마지막 블록 |
| Normal | `C-d` / `C-u` (`PgDn` / `PgUp`), `C-f` / `C-b` | 반 페이지, 한 페이지 |
| Normal | `o` / `O` | 아래 / 위에 새 블록을 만들고 편집 |
| Normal | `a` / `i` / `c` | 블록 편집 (끝에서 / 앞에서 / 내용을 지우고) |
| Normal | `Tab` 또는 `>` / `Shift+Tab` 또는 `<` | 서브트리 들여쓰기 / 내어쓰기 |
| Normal | `z` | 접기 / 펴기 |
| Normal | `x` 또는 `t` | `TODO → DOING → DONE → 없음` 순환 |
| Normal | `d` / `Alt+d` / `y` / `p` / `P` | 서브트리 삭제(복사) / 복사 없이 삭제 / 복사 / 아래에 / 위에 붙여넣기 |
| Normal | `Alt+k` / `Alt+j` (`Alt+↑`/`↓`) | 서브트리를 형제 위 / 아래로 이동 |
| Normal | `u` / `U` | 실행 취소 / 다시 실행 |
| Normal | `Enter` 또는 `gd` / `C-o` | 블록의 링크·태그·블록 참조 따라가기 / 이전 페이지로 |
| Normal | `Y` / `gR` | 블록 참조 `((uuid))` 복사 (편집 중 `C-r`로 붙여넣기) / 이 블록을 참조하는 블록 목록 |
| Normal | `[` / `]` / `gt` / `gp` | 이전 날 / 다음 날 / 오늘 / 이름으로 페이지 열기 |
| Normal | `/` 또는 `Space f` / `gr` 또는 `Space b` | 그래프 검색 / 백링크 |
| Normal | `Space a` / `Space p` / `Space j` / `Space c` | 아젠다 / 페이지 목록 / 저널 피드 / 달력 켜기·끄기 |
| Normal | `Space s` / `Space d` | `SCHEDULED` / `DEADLINE` 지정 |
| Normal | `Space w` / `Space W` / `Space k` / `Space q` | 저장 / 전체 저장 / 키맵 전환 / 종료 |
| Normal | `Space l` / `Space t` | 언어 전환 / 다음 테마 |
| Normal | `:` / `?` 또는 `Space h` / `C-c` | 커맨드 / 도움말 / 종료 |
| Insert | `Enter` / `Esc` / `C-c` | 저장하고 아래에 새 블록 이어 쓰기 / 저장하고 끝내기 / 취소 |
| Insert | `Tab` / `Shift+Tab` | 편집 중인 블록 들여쓰기 / 내어쓰기 |
| Insert / Command | `←`/`→`, `C-a`/`C-e`, `C-w`, `C-u`/`C-k`, `C-r` | 커서 이동, 단어/줄 삭제, 삭제한 글 다시 넣기 |

빈 새 블록에서 `Enter`나 `Esc`를 누르면 그 블록은 버리고 편집을 끝냅니다. 헤딩을 `TODO `로 시작하게 쓰면 할 일이 됩니다.

### Emacs 키바인딩 (`--emacs`)

> macOS 터미널에서 Option 키가 Meta로 동작하지 않는 경우, `ESC`를 누른 뒤 다음 키를 입력하면(`ESC x` = `M-x`) 동일하게 동작합니다.

| 모드 | 키 | 동작 |
| :--- | :--- | :--- |
| Outline | `C-n` / `C-p` / `↓` / `↑` | 블록 이동 |
| Outline | `M-<` / `M->` (`Home` / `End`) | 처음 / 마지막 블록 |
| Outline | `C-v` / `M-v` (`PgDn` / `PgUp`) | 다음 / 이전 페이지 |
| Outline | `C-o` / `C-c C-a` (`C-x a`) | 위 / 아래에 새 블록을 만들고 편집 |
| Outline | `C-c C-e` / `M-e` / `C-x e` | 블록 편집 |
| Outline | `M-→` / `M-←` (`M-f` / `M-b`), `Shift+Tab` | 서브트리 들여쓰기 / 내어쓰기, 내어쓰기 |
| Outline | `Tab` | 접기 / 펴기 (`org-cycle`) |
| Outline | `C-c C-t` / `Space` | `TODO → DOING → DONE → 없음` 순환 (`org-todo`) |
| Outline | `C-k` (`C-c C-k`, `C-x k`) / `M-w` / `C-y` | 서브트리 kill / 복사 / 아래에 yank |
| Outline | `M-p` / `M-n` (`Alt+↑`/`↓`) | 서브트리를 형제 위 / 아래로 이동 |
| Outline | `C-/` / `C-x u` | 실행 취소 (다시 실행은 `M-x redo`) |
| Outline | `Enter` 또는 `C-c C-o` / `M-,` | 링크·태그·블록 참조 따라가기 / 이전 페이지로 |
| Outline | `C-c l` / `C-c r` | 블록 참조 `((uuid))` 복사 (편집 중 `C-y`로 붙여넣기) / 이 블록을 참조하는 블록 목록 |
| Outline | `C-c C-p` / `C-c C-n` / `C-c j` | 이전 날 / 다음 날 / 오늘 |
| Outline | `C-s` / `C-c b` / `C-c a` | 그래프 검색 / 백링크 / 아젠다 |
| Outline | `C-x C-f` / `C-x b` | 이름으로 페이지 열기 / 페이지 목록 |
| Outline | `C-c f` / `C-c c` | 저널 피드 / 달력 켜기·끄기 |
| Outline | `C-c C-s` / `C-c C-d` | `SCHEDULED` / `DEADLINE` 지정 |
| Outline | `C-x C-s` / `C-x s` / `C-x C-c` | 저장 / 전체 저장 / 종료 |
| Outline | `M-x` / `C-h` (`C-c ?`, `C-x h`) / `C-c m` | 커맨드 / 도움말 / 키맵 전환 |
| Outline | `C-c L` / `C-c T` | 언어 전환 / 다음 테마 |
| 편집 | `Enter` / `ESC ESC` / `C-g` | 저장하고 이어 쓰기 / 저장하고 끝내기 / 취소 |
| 편집 | `Tab` / `Shift+Tab` | 편집 중인 블록 들여쓰기 / 내어쓰기 |
| 편집 / M-x | `C-a`/`C-e`, `C-b`/`C-f`, `M-b`/`M-f`, `C-d`, `C-k`, `C-u`, `C-w`, `M-d`, `C-y` | 커서 이동, 삭제(kill), yank |

### 결과 목록 (검색 · 백링크 · 아젠다 · 페이지 목록)

두 키맵에서 같습니다.

| 키 | 동작 |
| :--- | :--- |
| `↑`/`↓`, `j`/`k`, `C-n`/`C-p` | 한 줄 이동 |
| `PgDn`/`PgUp`, `C-d`/`C-u`, `C-f`/`C-b`, `C-v`/`M-v` | 반 페이지 이동 |
| `Home`/`End`, `M-<`/`M->` | 처음 / 끝 |
| `Enter` | 열기 |
| `q` / `Esc` / `C-g` | 닫기 |
| `:` / `M-x` | 커맨드 |

### 도움말

`?` / `Space h` / `:help`(Helix), `C-h` / `C-c ?` / `M-x help`(Emacs)로 엽니다. 키맵을 섹션(이동, 작성, 편집 중, 구조, 복사·실행 취소, 링크, 페이지와 저널, 검색과 할 일, 파일, 도움말과 키맵)으로 나누어 **한 줄에 키 하나씩** 보여 주고, 아래 줄에 지금 보이는 범위(`1-17/82`)를 표시합니다.

| 키 | 동작 |
| :--- | :--- |
| `j`/`k`, `↑`/`↓`, `C-n`/`C-p` | 한 줄 스크롤 |
| `C-d`/`C-u`, `PgDn`/`PgUp`, `C-f`/`C-b`, `C-v`/`M-v` | 반 화면 스크롤 |
| `g`/`G`, `Home`/`End`, `M-<`/`M->` | 처음 / 끝 |
| `Tab` | 다른 키맵의 도움말 보기 (키맵도 함께 전환) |
| `Esc` / `q` / `?` / `C-g` / `C-c` / `Enter` / `Space` | 닫기 |

### 커맨드 (`:` 또는 `M-x`)

| 커맨드 | 동작 |
| :--- | :--- |
| `w` / `wa` / `wq` (`x`) | 현재 페이지 저장 / 전체 저장 / 전체 저장 후 종료 |
| `q` / `q!` | 종료 (미저장 변경이 있으면 거절) / 변경을 버리고 종료 |
| `page <이름>` / `pages` | 페이지 열기(없으면 생성) / 페이지 목록 |
| `today` / `prev` / `next` / `back` | 오늘 / 이전 날 / 다음 날 / 이전 페이지 |
| `feed` / `calendar` | 저널 피드 / 달력 켜기·끄기 |
| `search <글>` / `backlinks` / `agenda` / `follow` | 검색 / 백링크 / 아젠다 / 링크 따라가기 |
| `ref` / `block-refs` | 블록 참조 복사 / 이 블록을 참조하는 블록 목록 |
| `schedule <날짜>` / `deadline <날짜>` | 날짜는 `2026-12-24`, `today`, `tomorrow`, `yesterday`, `+3`, 지울 때는 `none` |
| `add <글>` / `edit` / `todo` / `indent` / `outdent` / `fold` | 블록 추가와 편집 동작 |
| `delete` / `paste` / `undo` / `redo` | 서브트리 삭제 / 붙여넣기 / 실행 취소 / 다시 실행 |
| `reload` | 디스크에서 그래프를 다시 읽기 (미저장 페이지는 유지) |
| `keymap helix\|emacs` (`helix`, `emacs`) / `help` | 키맵 전환 / 도움말 |
| `lang [en\|ko]` (`language`) / `theme [system\|light\|dark]` | 언어 / 테마 선택 (인자가 없으면 다음 것으로). [설정](#설정)에 저장 |

커맨드는 Emacs식 이름도 받습니다(`save-buffer`, `find-file`, `org-todo`, `org-agenda`, `org-schedule` 등). 전체 목록은 [Machine/Command.lean](packages/application/JournalApplication/Machine/Command.lean)의 `Command.parse`에 있습니다.

## 화면 구성

### 저널 피드

시작할 때부터 켜져 있고, `Space j`(Helix), `C-c f`(Emacs), `feed` 커맨드로 끄고 켭니다. 켜져 있으면 보고 있는 날을 맨 위에 두고 그보다 오래된 저널이 날짜 제목과 함께 아래로 이어집니다. 내용이 있는 저널과 오늘만 피드에 들어갑니다.

- 마지막 블록에서 아래로 가면 더 오래된 날의 첫 블록으로, 첫 블록에서 위로 가면 더 최근 날의 마지막 블록으로 넘어갑니다.
- 커서가 있는 날이 편집 대상입니다. 편집·저장·실행 취소는 평소처럼 그날의 페이지에 적용되고, 실행 취소 기록은 다른 날로 넘어가면 비워집니다.
- 이름 있는 페이지를 여는 동안에는 피드가 보이지 않고, 저널로 돌아오면 다시 보입니다.

### 달력

본문 오른쪽에 한 달짜리 달력이 보입니다. 보고 있는 저널의 달을 따라가고, 이름 있는 페이지를 여는 동안에는 오늘이 속한 달을 보여줍니다. `Space c`(Helix), `C-c c`(Emacs), `calendar` 커맨드로 끄고 켭니다.

| 표시 | 뜻 |
| --- | --- |
| 밝고 굵은 날짜 | 저널이 있는 날 |
| 흐린 날짜 | 저널이 없는 날 |
| 노란 날짜 | 저장하지 않은 변경이 있는 날 |
| 밑줄 | 오늘 |
| 반전 | 지금 보고 있는 날 |

- 내용이 있는 저널만 "있는 날"로 칩니다(피드와 같은 기준). 아직 저장하지 않았어도 블록을 쓰면 바로 표시됩니다.
- 터미널이 72칸보다 좁거나 15줄보다 낮으면, 그리고 도움말을 여는 동안에는 달력을 그리지 않습니다.
- 달력은 보기 전용입니다. 날짜 이동은 `[` / `]`, `C-c C-p` / `C-c C-n`으로 합니다.

### 구문 강조

`org-bullets`처럼 읽기 좋게 그리되, 마커는 화면에서만 숨깁니다. 블록을 편집하는 동안에는 원문이 그대로 보입니다.

| 원문 | 화면 |
| --- | --- |
| `*`, `**`, `***`, `****` 헤딩 | `◉`, `○`, `✸`, `✿` 불릿이 레벨마다 순환하고 레벨별 색으로 표시. 접힌 블록은 `▸` |
| `*굵게*` `/기울임/` `_밑줄_` `+취소선+` | 마커를 숨기고 해당 글꼴 속성으로 표시 |
| `=verbatim=` `~code~` | 마커를 숨기고 색으로 표시 |
| `[[페이지]]` `[[페이지][라벨]]` `#태그` | 대괄호를 숨기고 라벨(없으면 대상)만 밑줄로 표시 |
| `[[https://…][라벨]]` | 라벨만 외부 링크 색으로 표시 |
| `((uuid))` | 가리키는 블록의 헤딩 글을 기울임·밑줄로 표시. 그래프에 없는 id는 원문을 흐린 색으로 |
| `<2026-12-05 Sat>` `[#A]` 헤딩 끝 `:tag:` | 각각 타임스탬프·우선순위·태그 색 |
| `#+BEGIN_SRC` … `#+END_SRC` | 코드 색 한 가지로 표시하고 들여쓰기와 빈 줄을 보존 (언어별 강조는 없음) |
| `#+BEGIN_QUOTE` … `#+END_QUOTE` | 기울임과 여백의 `┃` |
| `- 항목` `1. 항목` `- [ ]` `- [X]` | `•` 불릿, 체크박스 색 |
| `\| a \| b \|`, `\|---+---\|` | 상자 문자로 그린 표 테두리 |
| `SCHEDULED:` `DEADLINE:` `#+KEY:` `# 주석` | 흐린 색 |

- 강조 마커는 Org와 같이 앞이 공백·줄 시작·`-({'"`일 때만 열리므로 `2 * 3 * 4`, `a/b/c`, `snake_case`는 그대로 보입니다. 닫는 마커 뒤에는 한글 조사가 바로 올 수 있습니다(`*굵게*는`).
- 기울임·취소선은 터미널이 지원해야 보입니다.

## 파일 형식 (Logseq 호환)

```text
<그래프 디렉터리>/
├── journals/2026_12_03.org      일일 저널 (yyyy_MM_dd)
└── pages/페이지 이름.org         이름 있는 페이지 (`/`는 `___`로 저장)
```

```org
* TODO 우유 사기 [[장보기]]
SCHEDULED: <2026-12-05 Sat>
* Lean 공부 #lean
:PROPERTIES:
:collapsed: true
:END:
** DONE 증명 하나 완성
```

- 블록은 `*` 헤딩이고, 별의 개수가 깊이입니다.
- 워크플로 키워드는 `TODO`, `DOING`, `NOW`, `LATER`, `WAITING`, `DONE`, `CANCELED`를 읽습니다.
- 접힌 상태는 Logseq처럼 `:collapsed: true` 속성으로 저장합니다.
- 블록 참조 `((uuid))`는 속성 서랍에 `:id: <uuid>`를 가진 블록을 가리킵니다(Logseq와 같은 형식, 대소문자 무시). 참조를 복사할 때 블록에 id가 없으면 UUID v4를 만들어 써 넣습니다.
- 저널 페이지의 이름은 Logseq 기본값인 `Dec 3rd, 2026` 형식입니다. `[[Dec 3rd, 2026]]`와 `[[2026-12-03]]` 모두 그날의 저널을 가리킵니다.
- 헤딩이 아닌 줄(본문, 서랍, 소스 블록, `#+TITLE:` 등)은 해석하지 않고 **원문 그대로 보존**하므로, 이 앱이 모르는 문법도 읽고 다시 써도 바뀌지 않습니다.
- Logseq에서 새 파일도 Org로 만들게 하려면 Logseq의 `config.edn`에서 `:preferred-format "Org"`로 설정합니다.

## 제한 사항

- 편집할 수 있는 것은 블록의 헤딩 한 줄입니다. 헤딩 아래 본문 줄은 화면에 보이고 보존되지만 이 앱에서 고칠 수는 없습니다(`SCHEDULED:` / `DEADLINE:` 줄과 접기 속성은 명령으로 바꿉니다).
- 그래프는 시작할 때 한 번 읽습니다. 다른 프로그램이 바꾼 파일은 `:reload`로 다시 읽습니다.
- `journals/`에 있어도 파일 이름이 `yyyy_MM_dd.org`가 아니면 읽지 않습니다. `.md` 파일도 읽지 않습니다.
- Org 헤딩 끝의 `:tag:`는 색으로만 표시하고 태그로 따라가지는 않습니다. 쿼리, 그래프 뷰, 동기화는 지원하지 않습니다.

## 개발

```bash
lake build                      # 빌드
lake test                       # 테스트 (계층별 스펙)
lake exe coverage               # 순수 함수의 정의 단위 커버리지 검사 (--list: 함수별 상태)
lake exe lean-fmt format        # 포맷
lake exe lean-fmt check --fix   # 포맷·스타일 검사 (고칠 수 있는 것은 고침)
lake lint                       # 린트

./scripts/run.sh [옵션]         # 포맷 → 린트 → 빌드 → 테스트 → 커버리지 → 실행 (Windows: scripts/run.ps1)
```

- 테스트는 [Tests/](Tests)에 계층별로 있습니다: `DomainSpec`, `ApplicationSpec`, `PresentationSpec`, `TerminalSpec`, `PersistenceSpec`, `CliSpec`, `InfrastructureSpec`(임시 디렉터리에 실제로 읽고 쓰는 유일한 스펙). 전이 함수와 뷰가 순수 함수이므로 키 입력부터 화면 줄까지 IO 없이 검사합니다.
- 순수 계층(`domain`, `application`, `presentation`, `terminal`, `persistence`, `LeanJournal.Cli`)의 공개 함수는 모두 테스트가 직접 부르거나 같은 계층의 정리가 다뤄야 합니다. Lean에는 줄·분기 커버리지 도구가 없어서, [Coverage.lean](Coverage.lean)이 컴파일된 환경을 읽어 이 규칙을 정의 단위로 검사합니다(`lake exe coverage`). 키 입력을 거쳐 간접적으로만 실행되는 함수는 세지 않습니다. 예외는 `Coverage.lean`의 `exemptModules`에 이유와 함께 적습니다: 언어별 문구 표(`Wording.English`, `Wording.Korean`)와 키 처리기(`Transitions/*`, `press`로 화면까지 검사). 인자가 없는 상수, `private` 정의, IO를 하는 정의는 대상이 아닙니다.
- 도움말 줄 수는 표현 계층이 글에서 세어(`View.helpExtent`) 세션에 알려 주므로, 도움말에 줄을 더하거나 빼도 따로 맞출 숫자가 없습니다. 언어마다 줄 수가 같아야 한다는 것만 `PresentationSpec`이 확인합니다.
- CI 워크플로([.github/workflows/lean_action_ci.yml](.github/workflows/lean_action_ci.yml))는 `leanprover/lean-action`으로 빌드·테스트·린트를 돌리고, 이어서 커버리지 검사를 돌립니다.

## 릴리스

의존성 설치 → 포맷 → 린트 → 빌드 → 테스트 → 번들 → 설치 파일 생성을 한 번에 실행합니다. 결과물은 `dist/`에 생깁니다.

```bash
# macOS: .tar.gz + .pkg (/usr/local/bin/leanjournal)
# Linux: .tar.gz + .deb + .rpm (/usr/bin/leanjournal)
./scripts/release.sh

# Windows 11: .zip + Inno Setup 설치 파일(-setup.exe)
pwsh ./scripts/release.ps1
```

- 없는 도구는 스크립트가 설치합니다: elan과 `lean-toolchain`에 고정된 Lean, Linux에서는 `dpkg-deb`/`rpmbuild`(apt·dnf·yum·zypper, `sudo` 필요), Windows에서는 Inno Setup(winget). 이 단계를 건너뛰려면 `--skip-deps` / `-SkipDeps`를 붙입니다.
- 버전은 `lakefile.lean`의 `version`(현재 `0.1.0`)에서 읽습니다.
- 설치 파일은 서명하지 않습니다. 빌드한 운영체제·아키텍처용 결과물만 만듭니다.

## 아키텍처

Lake **워크스페이스(모노레포)** 로 구성된 Clean Architecture입니다. 계층마다 독립된 Lake 패키지이며, 의존성은 항상 안쪽(도메인)을 향합니다. 부수효과(`IO`, FFI)는 가장 바깥 패키지 한 곳에만 존재하고, 그 패키지에는 부수효과 코드만 있습니다.

```text
LeanJournal/                      워크스페이스 루트 = 컴포지션 루트
├── lakefile.lean                 계층 패키지 require, 실행 파일·테스트 타깃
├── Main.lean                     순수 계층과 어댑터를 조립, 실행 계획(`Cli.Launch`)을 수행 (effect)
├── LeanJournal/Cli.lean          CLI 옵션 파싱, 그래프·설정 디렉터리 결정, 실행 계획 (pure)
├── Coverage.lean                 순수 함수의 정의 단위 커버리지 검사 (lake exe coverage)
├── Tests.lean, Tests/            계층별 스펙 (Domain/Application/Presentation/Terminal/Persistence/Cli/Infrastructure)
├── scripts/                      run · release 스크립트 (sh, ps1)
└── packages/
    ├── domain/          JournalDomain          pure   의존성 없음
    ├── application/     JournalApplication     pure   → domain
    ├── presentation/    JournalPresentation    pure   → application
    ├── terminal/        JournalTerminal        pure   → application, presentation
    ├── persistence/     JournalPersistence     pure   → application
    └── infrastructure/  JournalInfrastructure  effect → application, presentation, terminal, persistence
```

| 패키지 | 순수성 | 역할 |
| :--- | :--- | :--- |
| `JournalDomain` | 순수 | 값 객체 `Date`, 엔티티 `Block`/`Marker`, 애그리거트 `Page`(아웃라인 연산), `Org`(파서·직렬화기), `Link`(페이지·블록 참조 추출), `Uuid`(블록 id), `PageId`(페이지 ↔ 파일 경로), `Folder`·`PageFile`(그래프 디렉터리 레이아웃: 폴더 이름과 `.org` 확장자를 아는 유일한 곳) |
| `JournalApplication` | 순수 | 유스케이스. DCI의 Data·Role·Context, ADT 상태 머신과 전이 함수 `step`, 이펙트 요청(`Effect`), 장치별로 나눈 포트(`Console`·`Oracle`·`Vault`·`Settings`를 묶은 `Ports m`), 포트 위에서 도는 루프 `Program`, 사용자 설정 `Preferences`(언어·테마; 파일에 어떻게 적는지는 모릅니다) |
| `JournalPresentation` | 순수 | 뷰. `Session → Frame` (장치 독립적인 스타일 있는 줄 목록), 전각 문자 폭 계산, UI 문구(`Wording`: `Notice`·`Report` → 글, 언어별 모듈 `Wording.English`·`Wording.Korean`), 테마(`Theming`: 뷰의 색 → 테마의 색) |
| `JournalTerminal` | 순수 | 터미널 와이어 프로토콜. 바이트 → `Key` 디코더(상태 머신 `KeyDecoder.step`, UTF-8 포함), `Frame → ANSI` 인코더 |
| `JournalPersistence` | 순수 | 저장소 와이어 프로토콜. `GraphPath`(파일 시스템에 넘겨도 안전한 경로인지 검사해서 만든 값; 레이아웃은 도메인의 `PageFile`을 씁니다), `SettingsFile`(`Preferences` ↔ `config.toml` 글), `Mirror.plan`(백업에 아직 없는 파일 목록) |
| `JournalInfrastructure` | 부수효과 | 포트마다 어댑터 하나: `Terminal`(`Console IO`, `native/tty.c` termios FFI인 `Tty` 위에서), `Host`(`Oracle IO`, `native/clock.c` 날짜 FFI와 난수), `Storage`(`Vault IO`, 그래프 디렉터리 읽기·쓰기), `Config`(`Settings IO`, `config.toml` 읽기·쓰기), 그리고 시작할 때 기기를 살피는 `Probe`(환경 변수, 디렉터리 존재 여부). 어댑터끼리는 서로 모르고 `Main`이 `Ports IO`로 묶습니다. 어느 경로에 써도 되는지, 설정 파일의 글이 무엇인지, 백업에 무엇을 복사할지는 `JournalPersistence`가, OneDrive 폴더가 어느 것인지는 `Cli`가 정하고, 어댑터는 읽고 쓰기만 합니다 |

### 설계 원칙과 코드 대응

- **도메인 주도 설계**: [packages/domain](packages/domain) 은 키맵·터미널·파일 시스템을 전혀 모릅니다. `Page`는 블록을 파일에 적힌 순서대로 평평하게 담고 깊이는 `level`로 나타냅니다(Org 파일과 같은 표현). 서브트리는 "뒤따르는, 더 깊은 블록들"이며 모든 연산은 전함수이고, 적용할 수 없으면 `Option`으로 거절합니다.
- **DCI (Data · Context · Interaction)**
  - *Data* ([Data/](packages/application/JournalApplication/Data)): `Board`(페이지 + 커서), `Library`(메모리에 올린 그래프 전체), `Results`, `History`, `KillRing`, `LineBuffer`
  - *Role* ([Roles/](packages/application/JournalApplication/Roles)): `Outliner`(커서가 있는 아웃라인), `Timeline`(undo/redo), `Register`(한 칸짜리 레지스터; 블록 클립보드와 kill-ring이 같은 역할을 수행), `Archive`(페이지 보관소; `Library`가 수행), `Trail`(지나온 페이지; `List PageId`가 수행)
  - *Context* ([Contexts/](packages/application/JournalApplication/Contexts)): `Curation`(아웃라인 편집), `Composition`(한 줄 텍스트 편집), `Inquiry`(백링크·검색·아젠다 조회), `Navigation`(페이지 사이 이동; 결과는 `Arrival` ADT), `Publication`(무엇을 파일에 써야 하는지). 컨텍스트는 세션·키맵·상태 머신 없이 단독으로 테스트합니다
- **함수형 코어, 명령형 셸**: 그래프는 시작할 때 모두 읽어 `Library`에 담으므로 페이지 이동·검색·백링크는 순수 함수입니다. 파일 쓰기는 전이 함수가 세션의 `outbox`에 `Effect.write`를 넣어 **요청**하고, `Program.loop`가 포트로 수행한 뒤 결과를 `Event.written`으로 되돌려 줍니다. 그래서 저장·종료 흐름까지 IO 없이 테스트합니다.
- **ADT 상태 머신 + 순수 전이 함수** ([Machine/](packages/application/JournalApplication/Machine), [Transitions/](packages/application/JournalApplication/Transitions))

  ```lean
  inductive AppState | running (session : Session) | closing (session : Session) | halted
  inductive Dialogue | helix (mode : HelixMode) | emacs (mode : EmacsMode)
  inductive HelixMode | normal (pending : HelixPending) | prompt (prompt : Prompt) | help (scroll : Nat)
  inductive EmacsMode | list (pending : EmacsPrefix)
                      | minibuffer (prompt : Prompt) (pending : MinibufferPrefix) | help (scroll : Nat)
  inductive PromptPurpose | block (origin : Board) (edit : BlockEdit) | command
  inductive BlockEdit | fresh | existing
  inductive Event | key (key : Key) | resized (viewport : Viewport) | inputClosed
                  | written (id : PageId) (page : Page) (error : Option String)
                  | scanned (files : List (String × String))
  inductive Effect | write (id : PageId) (page : Page) | rescan
  inductive Notice | ready | report (report : Report) | opened (page : PageId)
                   | saveFailed (page : PageId) (error : String) | unsaved (count : Nat) | …
  inductive JournalLayout | feed | single      -- Session.journals
  inductive CalendarPane | shown | hidden      -- Session.calendar
  inductive Program.Display | stale | current  -- 다시 그려야 하는지

  def step : AppState → Event → AppState

  -- 터미널 입력도 같은 방식입니다 (JournalTerminal)
  inductive KeyDecoder.Input | byte (b : UInt8) | timeout | eof
  inductive KeyDecoder.State | ground | escape | csi (seq : List UInt8) | ss3
                             | utf8 (seq : List UInt8) (missing : Nat)

  def KeyDecoder.step : State → Input → State × Option Signal

  -- 실행 파일이 무엇을 할지도 같은 방식입니다 (LeanJournal.Cli)
  inductive Cli.Mode | run | snapshot | help
  inductive Cli.Device | terminal | pipe
  inductive Cli.Launch | usage | interactive (setup : Setup)
                       | preview (setup : Setup) (epilogue : List String)

  def Cli.launch : Options → Environment → Device → Launch
  ```

  전이 함수는 유스케이스별 모듈로 나뉩니다: `Editing`(블록 제자리 편집), `Navigation`(이동), `Lookup`(조회·링크 따라가기), `Saving`(저장·종료·다시 읽기)이 서로 독립이고, `Commands`가 파싱된 커맨드와 공통 키를 이들에 연결하며, `Helix`/`Emacs`는 키맵 상태별 전이 함수만 가집니다.

  전이 함수와 컨텍스트의 선택지는 `Bool`이 아니라 이름 있는 ADT로 받습니다: `Side`(`before | after`), `Date.Course`(`earlier | later`), `Direction`(`up | down`), `Disposal`(`keep | discard`), `Departure`(`remembered | unremembered`), `EditEntry`(`append | insert | change`), `Footer`(`bar | prompt`), `Nudge`, `Followup`. 세션이 기억하는 선택도 같습니다: 저널 피드는 `JournalLayout`, 달력은 `CalendarPane`입니다. 그래서 호출부가 `s.startEdit .change`, `s.move .down 1`, `Curation.delete .keep`처럼 읽히고, `startEdit`의 "커서 위치 × 내용 지우기"처럼 뜻 없는 조합은 만들 수 없습니다.

  전이 함수는 사용자에게 알릴 내용을 문자열이 아니라 `Notice` 값으로 세션에 남깁니다([Machine/Notice.lean](packages/application/JournalApplication/Machine/Notice.lean)). 어떤 글로, 어느 키맵의 키 이름으로 보여 줄지는 표현 계층의 `Wording.notice : Language → Keymap → Notice → String`이 정하므로, 애플리케이션 계층에는 상태줄 문구가 없습니다. 결과 목록도 같습니다. `Inquiry`는 목록의 종류를 `Listing`(`backlinks target | search query | agenda | pages | …`)으로, 각 줄을 `HitLabel`(`page | block head | task plan overdue head | entry dirty | link name`)로 돌려주고, 제목과 줄의 글은 `Wording.listing` / `Wording.hit`이 만듭니다. `Report`는 대상 블록의 헤딩 글을 적힌 그대로 싣고, 줄이거나 빈 블록을 "(empty block)"로 바꾸는 일은 `Wording`이 합니다. 언어와 테마도 같은 길을 갑니다. 전이 함수는 `Session.preferences`를 바꾸고 `Effect.persist`를 요청할 뿐이고, 문구는 `Wording`의 언어별 모듈이, 색은 `Theming.paint`가, 파일은 `Config` 어댑터가 맡습니다.

  `:wq`는 플래그가 아니라 `closing` 상태입니다. 남은 쓰기가 모두 성공하면 `halted`로, 하나라도 실패하면 `running`으로 돌아가고, 그동안의 키 입력은 무시합니다. 키 디코더는 `ESC [ 1 ; 3 A` 같은 여러 바이트짜리 키를 상태로 기억하므로, 셸(`Terminal.readSignal`)은 바이트를 하나씩 읽어 `step`에 넘기기만 합니다.

  도움말의 스크롤 위치도 플래그나 세션 필드가 아니라 `help (scroll : Nat)` 상태의 값이라서, 도움말이 닫혀 있는데 스크롤 위치만 남는 일은 없습니다. 도움말의 글은 표현 계층(`View`)에 있고, 애플리케이션 계층은 스크롤이 멈출 줄 수만 `Session.helpExtent`로 전달받습니다(뷰포트 크기를 전달받는 것과 같은 방식).

  블록 편집은 제자리에서 이루어지고, 편집을 시작할 때의 `Board`를 프롬프트가 들고 있다가 취소하면 되돌리고 저장하면 undo 지점으로 남깁니다. "저장하지 않은 변경"은 플래그가 아니라 `page != disk` 비교이므로, 변경을 모두 실행 취소하면 다시 깨끗한 상태가 됩니다.

- **부수효과의 경계**: `IO`가 나오는 곳은 `JournalInfrastructure`와 컴포지션 루트 `Main`뿐이고, 둘 다 판단하지 않습니다. `Main`은 `Probe`가 읽은 사실(환경 변수, 디렉터리 목록)을 `Cli.oneDriveCandidates`·`Cli.launch`에 넘기고, 돌려받은 `Launch` 값을 그대로 수행합니다. 그래서 "터미널이 아니면 미리보기", "`--help`는 무엇보다 먼저" 같은 규칙과 OneDrive 계정 선택이 모두 IO 없이 테스트됩니다.

### 증명된 것과 테스트로 확인한 것

- **증명**: 모든 전이가 선택 커서를 범위 안에 둔다(`step_valid`), `halted`는 흡수 상태다(`step_halted`), 입력 커서는 텍스트를 벗어날 수 없다(`LineBuffer`는 zipper), 입력 줄에서 커서를 옮겨도 글은 그대로이고 글자를 넣으면 꼭 한 글자 늘며 지워서 길어지지는 않는다(`LineBuffer.toString_moveLeft` 등), 키 디코더는 타임아웃이 오면 어느 상태에서든 신호를 낸다(`KeyDecoder.step_timeout_emits`).
- **테스트**: Org 읽기 → 쓰기 왕복이 바이트 단위로 같다는 것, 아웃라인 연산, 두 키맵의 동작, 저장·종료 흐름, 화면 폭 계산, 키 디코딩, 그래프 경로 검사와 설정 파일 왕복, 백업 계획, CLI 옵션·그래프 디렉터리 결정·실행 계획은 `lake test`의 스펙으로 확인합니다. Org 왕복은 정리로 증명하지 않았습니다.

### 실행 흐름

```text
argv, 환경 ──Probe──▶ Cli.launch (pure) ──Launch──▶ Main.execute
                                                        │
tty.c ──Input──▶ KeyDecoder.step ─Signal─▶ Program.loop ──Event──▶ step (pure)
                                          │  ▲                     │
journals/*.org ◀── Storage ◀──Effect──────┘  └──Event.written──────┤
stdout ◀──ANSI── Ansi.interactive ◀──Frame── View.frame ◀──Session─┘
```

## 라이선스

저장소에 라이선스 파일이 아직 없습니다. 라이선스가 명시되기 전에는 재사용·재배포 조건이 정해지지 않은 상태입니다.
