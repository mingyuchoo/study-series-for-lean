# LeanTodoList

Lean 4로 구현한 **순수 함수형(TEA) + 최소 POSIX C FFI (`termios`)** 기반 TUI(Terminal User Interface) 프로젝트입니다.  
**Helix Editor**와 **Emacs** 두 가지 키바인딩 프로파일을 지원하며, 실행 시 CLI 옵션 또는 실행 중 `Tab` / 커맨드(`:keymap`, `M-x`)로 실시간 전환할 수 있습니다.

## 아키텍처

- [native/tty.c](native/tty.c): POSIX `termios` Raw mode 전환/복구(`atexit` 포함), `TIOCGWINSZ` 터미널 크기 조회, `SIGWINCH` 리사이즈 감지, non-blocking 바이트 입력을 제공하는 최소 C FFI
- [LeanTodoList/Ansi.lean](LeanTodoList/Ansi.lean): ANSI 이스케이프 시퀀스(Alternate Screen, 커서 이동, 색상/스타일) 및 문자열 폭 계산 유틸리티
- [LeanTodoList/Terminal.lean](LeanTodoList/Terminal.lean): `@[extern]` FFI 바인딩, 키 이벤트 디코더(`Key`, CSI/SS3/Meta·Alt 시퀀스 지원), 안전 종료 브래킷(`withRawTerminal`)
- [LeanTodoList/App.lean](LeanTodoList/App.lean): Elm 아키텍처(`AppState`, `update`, `renderLines`) 기반 태스크 매니저 TUI, Helix/Emacs 듀얼 키맵, Undo/Redo, Yank/Kill-ring, 커서 기반 입력 편집, 커서/입력 범위 불변식(`AppState.Valid`, `update_valid`) 형식 증명
- [Main.lean](Main.lean): CLI 옵션 파싱(`--keymap`, `--helix`, `--emacs`, `--snapshot`, `--help`), TTY 인터랙티브 실행 및 비대화형 정적 프리뷰 출력
- [Tests.lean](Tests.lean): 컴파일 타임 증명 테스트 및 Helix/Emacs 상태 전이·키 디코딩·렌더링 단위 테스트

## 실행 방법

```bash
# 포맷 → 린트 → 빌드 → 테스트 → 실행 전체 파이프라인
./scripts/run.sh

# 빌드 후 직접 인터랙티브 TUI 실행 (기본: Helix 키바인딩)
lake build
lake exe leantodolist

# Emacs 키바인딩으로 시작
lake exe leantodolist --emacs
# 또는
lake exe leantodolist --keymap emacs

# Helix Editor 키바인딩으로 시작
lake exe leantodolist --helix
# 또는
lake exe leantodolist --keymap helix

# 비대화형 정적 스냅샷 출력
lake exe leantodolist --snapshot --helix
lake exe leantodolist --snapshot --emacs
```

## 키바인딩 전환

- **실행 중 빠른 전환**: `Tab` (Helix ↔ Emacs 즉시 전환, 도움말 화면에서도 동작)
- **Helix 방식**: `Space` → `k`, 또는 `:keymap emacs` / `:emacs` / `:keymap helix` / `:helix`
- **Emacs 방식**: `C-c m`, 또는 `M-x helix-mode` / `M-x emacs-mode` / `M-x toggle-keymap`

## 단축키

### Helix Editor 키바인딩 (`--helix`)

| 모드 | 키 | 동작 |
| :--- | :--- | :--- |
| Normal | `j` / `k` / `↓` / `↑` | 항목 이동 |
| Normal | `gg` / `ge` / `gt` / `gb` | 처음 / 마지막 / 화면 상단 / 화면 하단 이동 (Goto 모드) |
| Normal | `C-d` / `C-u` / `C-f` / `C-b` | 반 페이지 / 한 페이지 스크롤 (`PageDown`/`PageUp`) |
| Normal | `Enter` / `x` / `t` | 완료 상태 토글 |
| Normal | `o` / `O` | 선택 항목 아래 / 위에 새 항목 추가 |
| Normal | `a` / `i` / `c` | 선택 항목 편집 (끝에서 추가 / 앞에서 삽입 / 전체 변경) |
| Normal | `d` / `Alt+d` | 삭제 및 레지스터 복사 / 복사 없이 삭제 |
| Normal | `y` / `p` / `P` | 복사(Yank) / 아래에 붙여넣기 / 위에 붙여넣기 |
| Normal | `u` / `U` | 실행 취소(Undo) / 다시 실행(Redo) |
| Normal | `Alt+k` / `Alt+j` (`Alt+↑`/`↓`) | 선택 항목 위로 / 아래로 순서 이동 |
| Normal | `Space` | Space 리더 메뉴 (`SPC`/`c`: 토글, `a`: 추가, `k`: 키맵 전환, `?`: 도움말, `q`: 종료) |
| Normal | `:` | 커맨드 모드 (`:q`, `:keymap emacs`, `:add <제목>`, `:clear-done`, `:help`) |
| Normal | `?` / `Tab` / `C-c` | 도움말 오버레이 / 키맵 전환 / 종료 |
| Insert / Command | `←`/`→`, `C-a`/`C-e`, `C-w`, `C-u`/`C-k`, `C-r` | 커서 이동, 단어/줄 삭제, 레지스터 삽입 |
| Insert / Command | `Enter` / `Esc` | 저장·실행 / Normal 모드 복귀 |

### Emacs 키바인딩 (`--emacs`)

> macOS 터미널에서 Option 키가 Meta로 동작하지 않는 경우, `ESC`를 누른 뒤 다음 키를 입력하면(`ESC x` = `M-x`, `ESC <` = `M-<` 등) 동일하게 동작합니다.

| 모드 | 키 | 동작 |
| :--- | :--- | :--- |
| List | `C-n` / `C-p` / `↓` / `↑` | 다음 / 이전 항목 이동 (`next-line` / `previous-line`) |
| List | `M-<` / `M->` (`Home`/`End`) | 목록 처음 / 끝으로 이동 (`beginning/end-of-buffer`) |
| List | `C-v` / `M-v` (`PageDown`/`PageUp`) | 다음 / 이전 페이지 스크롤 |
| List | `C-c C-t` / `Enter` / `Space` | 완료 상태 토글 (`org-todo`) |
| List | `C-o` / `C-c C-a` / `C-x a` | 새 항목 추가 (`open-line`) |
| List | `C-c C-e` / `M-e` / `C-x e` | 선택 항목 편집 |
| List | `C-k` / `C-c C-k` / `C-x k` | 선택 항목 삭제 및 kill-ring 저장 (`kill-line`) |
| List | `M-w` / `C-y` | kill-ring 복사 (`kill-ring-save`) / 붙여넣기 (`yank`) |
| List | `C-/` / `C-x u` | 실행 취소 (`undo`) |
| List | `M-p` / `M-n` (`Alt+↑`/`↓`) | 선택 항목 위로 / 아래로 순서 이동 |
| List | `M-x` (또는 `ESC x`) | 미니버퍼 커맨드 (`helix-mode`, `emacs-mode`, `add-task`, `clear-done`, `help`, `quit`) |
| List | `C-x C-c` | 종료 (`save-buffers-kill-terminal`) |
| List | `C-g` / `C-h` / `C-c m` / `Tab` | 프리픽스 취소 / 도움말 / 키맵 전환 |
| Minibuffer | `C-a`/`C-e`, `C-b`/`C-f`, `M-b`/`M-f` | 줄 처음/끝, 문자/단어 단위 커서 이동 |
| Minibuffer | `C-d`, `Backspace`, `C-k`, `C-u`, `C-w`, `M-d`, `C-y` | 문자/줄/단어 삭제(kill) 및 붙여넣기(`yank`) |
| Minibuffer | `Enter` / `C-g` | 저장·실행 / 취소 (`keyboard-quit`) |
