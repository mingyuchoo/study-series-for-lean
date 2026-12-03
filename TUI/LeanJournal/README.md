# LeanJournal

Lean 4로 구현한 **순수 함수형 코어 + 최소 POSIX C FFI (`termios`)** 기반, Clean Architecture 워크스페이스 구조의 TUI(Terminal User Interface) 프로젝트입니다.
**Helix Editor**와 **Emacs** 두 가지 키바인딩 프로파일을 지원하며, 실행 시 CLI 옵션 또는 실행 중 `Tab` / 커맨드(`:keymap`, `M-x`)로 실시간 전환할 수 있습니다.

## 아키텍처

Lake **워크스페이스(모노레포)** 로 구성된 Clean Architecture입니다. 계층마다 독립된 Lake 패키지이며, 의존성은 항상 안쪽(도메인)을 향합니다. 부수효과(`IO`, FFI)는 가장 바깥 패키지 한 곳에만 존재합니다.

```text
LeanJournal/                      워크스페이스 루트 = 컴포지션 루트
├── lakefile.lean                 계층 패키지 require, 실행 파일·테스트 타깃
├── Main.lean                     순수 계층과 터미널 어댑터를 조립 (effect)
├── LeanJournal/Cli.lean          CLI 옵션 파싱 (pure)
├── Tests.lean, Tests/            계층별 스펙 (Domain/Application/Presentation/Infrastructure)
└── packages/
    ├── domain/          JournalDomain          pure   의존성 없음
    ├── application/     JournalApplication     pure   → domain
    ├── presentation/    JournalPresentation    pure   → application
    └── infrastructure/  JournalInfrastructure  effect → application, presentation
```

| 패키지 | 순수성 | 역할 |
| :--- | :--- | :--- |
| `JournalDomain` | 순수 | 도메인 모델. 값 객체 `TaskTitle`(공백 제거·빈 제목 불가, 스마트 생성자), 엔티티 `TaskItem`/`TaskStatus`, 애그리거트 `TaskList` |
| `JournalApplication` | 순수 | 유스케이스. DCI의 Data·Role·Context, ADT 상태 머신과 전이 함수 `step`, 포트(`Ports m`), 포트 위에서 도는 루프 `Program` |
| `JournalPresentation` | 순수 | 뷰. `Session → Frame` (장치 독립적인 스타일 있는 줄 목록) |
| `JournalInfrastructure` | 부수효과 | `native/tty.c` termios FFI, 키 바이트 디코더, `Frame → ANSI` 인코더, `Ports IO` 구현 |

### 설계 원칙과 코드 대응

- **도메인 주도 설계**: [packages/domain](packages/domain) 은 키맵·터미널·렌더링을 전혀 모릅니다. `TaskList`의 모든 연산은 전함수이며, 잘못된 인덱스는 `Option`으로 거절합니다.
- **DCI (Data · Context · Interaction)**
  - *Data* ([Data/](packages/application/JournalApplication/Data)): `Board`, `History`, `KillRing`, `LineBuffer` — 유스케이스를 모르는 단순 데이터
  - *Role* ([Roles/](packages/application/JournalApplication/Roles)): 타입클래스로 표현한 역할 계약 — `Worklist`(커서가 있는 체크리스트), `Timeline`(undo/redo), `Register`(한 칸짜리 레지스터; 태스크 클립보드와 kill-ring이 같은 역할을 수행)
  - *Context* ([Contexts/](packages/application/JournalApplication/Contexts)): `Curation`(태스크 편집), `Composition`(프롬프트 텍스트 편집). 역할 수행자를 묶고, 상호작용은 `Curation → Curation × Report` 형태의 순수 함수
- **함수형 프로그래밍**: 상태는 불변 값, 전이는 순수 함수, 효과는 `Ports m` 레코드로 추상화됩니다. `Program.loop`는 임의의 모나드 위에서 동작하므로 테스트에서는 `StateM`으로 IO 없이 실행합니다.
- **ADT 상태 머신 + 순수 전이 함수** ([Machine/](packages/application/JournalApplication/Machine), [Transitions/](packages/application/JournalApplication/Transitions))

  ```lean
  inductive AppState | running (session : Session) | halted
  inductive Dialogue | helix (mode : HelixMode) | emacs (mode : EmacsMode)
  inductive HelixMode | normal (pending : HelixPending) | prompt (prompt : Prompt) | help
  inductive EmacsMode | list (pending : EmacsPrefix) | minibuffer (prompt : Prompt) (metaArmed : Bool) | help
  inductive Event | key (key : Key) | resized (viewport : Viewport) | inputClosed

  def step : AppState → Event → AppState
  ```

  "Emacs 키맵에서 Helix goto 대기", "프롬프트 밖에 남아 있는 입력 버퍼", "텍스트 범위를 벗어난 입력 커서"(`LineBuffer`는 zipper) 같은 잘못된 상태는 타입으로 표현할 수 없습니다. 선택 커서 불변식은 `step_valid`로, `halted`가 흡수 상태임은 `step_halted`로 증명되어 있습니다.

### 실행 흐름

```text
tty.c ──bytes──▶ KeyDecoder ──Signal──▶ Program.loop ──Event──▶ step (pure)
                                             │                      │
stdout ◀──ANSI── Ansi.interactive ◀──Frame── View.frame ◀──Session──┘
```

## 실행 방법

```bash
# 포맷 → 린트 → 빌드 → 테스트 → 실행 전체 파이프라인
./scripts/run.sh

# 빌드 후 직접 인터랙티브 TUI 실행 (기본: Helix 키바인딩)
lake build
lake exe leanjournal

# Emacs 키바인딩으로 시작
lake exe leanjournal --emacs
# 또는
lake exe leanjournal --keymap emacs

# Helix Editor 키바인딩으로 시작
lake exe leanjournal --helix
# 또는
lake exe leanjournal --keymap helix

# 비대화형 정적 스냅샷 출력
lake exe leanjournal --snapshot --helix
lake exe leanjournal --snapshot --emacs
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
