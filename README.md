# study-series-for-lean

Lean 4 학습 및 실습 프로젝트 모음입니다. 기본 CLI 프로젝트와 Mathlib 환경 템플릿부터, 순수 함수형 아키텍처(TEA)와 최소 POSIX C FFI를 결합한 터미널 UI(TUI) 애플리케이션까지 단계적으로 구성되어 있습니다.

## 프로젝트 개요

| 카테고리 | 프로젝트 | 설명 | 실행 타깃 | 상세 문서 |
| :--- | :--- | :--- | :--- | :--- |
| **CLI** | [`CLI/MyLeanProject`](CLI/MyLeanProject) | Lean 4 기본 라이브러리·실행 파일·테스트·포맷/린트 구성 템플릿 | `myleanproject` | [README](CLI/MyLeanProject/README.md) |
| **CLI** | [`CLI/MyMathlibProject`](CLI/MyMathlibProject) | `mathlib` 의존성, Mathlib 표준 옵션 및 `batteries` 린터가 포함된 템플릿 | `mymathlibproject` | [README](CLI/MyMathlibProject/README.md) |
| **TUI** | [`TUI/MyLeanTUIProject`](TUI/MyLeanTUIProject) | Elm 아키텍처(TEA) + POSIX `termios` C FFI 기반 기본 태스크 매니저 TUI | `myleantuiproject` | [README](TUI/MyLeanTUIProject/README.md) |
| **TUI** | [`TUI/LeanTodoList`](TUI/LeanTodoList) | Helix / Emacs 듀얼 키바인딩, Undo/Redo, Yank/Kill-ring 등을 지원하는 확장 TUI Todo 앱 | `leantodolist` | [README](TUI/LeanTodoList/README.md) |

## 디렉토리 구조

```text
study-series-for-lean/
├── CLI/
│   ├── MyLeanProject/               # Lean 4 기본 CLI 템플릿
│   │   ├── MyLeanProject/Basic.lean
│   │   ├── Main.lean
│   │   ├── Tests.lean
│   │   ├── lakefile.toml
│   │   ├── lean-toolchain
│   │   └── scripts/ (run.sh, run.ps1)
│   └── MyMathlibProject/            # Mathlib 기반 CLI / 증명 템플릿
│       ├── MyMathlibProject/Basic.lean
│       ├── Main.lean
│       ├── Tests.lean
│       ├── lakefile.toml
│       ├── lean-toolchain
│       └── scripts/ (run.sh, run.ps1)
└── TUI/
    ├── MyLeanTUIProject/            # TEA + POSIX C FFI 기반 기본 TUI
    │   ├── MyLeanTUIProject/ (Ansi.lean, Terminal.lean, App.lean)
    │   ├── native/tty.c
    │   ├── Main.lean
    │   ├── Tests.lean
    │   ├── lakefile.lean
    │   ├── lean-toolchain
    │   └── scripts/ (run.sh, run.ps1)
    └── LeanTodoList/                # Helix / Emacs 듀얼 키바인딩 TUI Todo 앱
        ├── LeanTodoList/ (Ansi.lean, Terminal.lean, App.lean)
        ├── native/tty.c
        ├── Main.lean
        ├── Tests.lean
        ├── lakefile.lean
        ├── lean-toolchain
        └── scripts/ (run.sh, run.ps1)
```

## 공통 기술 스택 및 특징

- **Lean Toolchain**: `leanprover/lean4:v4.36.0` (전체 프로젝트 공통)
- **빌드 시스템**: Lake
  - `CLI/` 프로젝트는 선언형 `lakefile.toml` 사용
  - `TUI/` 프로젝트는 C FFI 정적 라이브러리(`libtty`) 빌드를 위해 `lakefile.lean` 사용
- **코드 품질 파이프라인**: 모든 프로젝트에 [`lean-fmt`](https://github.com/jcreinhold/lean-fmt) (`v4.36.0-fmt.2`)와 `builtinLint`가 설정되어 있으며 `lake lint` 드라이버로 연동됨
- **검증 및 테스트**: `Tests.lean`에 컴파일 타임 형식 증명(`example` 및 불변식 정리)과 런타임 단위 테스트(`lake test`)를 함께 구성
- **일괄 실행 스크립트**: 각 프로젝트의 `scripts/run.sh`(macOS/Linux) 및 `scripts/run.ps1`(PowerShell)로 **포맷 → 린트 → 빌드 → 테스트 → 실행**을 한 번에 수행 가능

## 프로젝트별 상세 설명

### 1. `CLI/MyLeanProject`
Lean 4 프로젝트의 최소 표준 구성을 다룹니다.
- `MyLeanProject/Basic.lean`의 정의를 `Main.lean`에서 호출해 출력
- `Tests.lean`에서 `rfl`을 이용한 컴파일 타임 검증과 런타임 단언(assertion) 테스트 수행

### 2. `CLI/MyMathlibProject`
`leanprover-community/mathlib` (`v4.36.0`)를 바로 사용할 수 있도록 구성된 템플릿입니다.
- Mathlib 표준 Lean 옵션 적용 (`pp.unicode.fun = true`, `relaxedAutoImplicit = false`, `weak.linter.mathlibStandardSet = true`, `maxSynthPendingDepth = 3`)
- `scripts/run.sh` / `scripts/run.ps1` 실행 시 로컬에 `Mathlib.olean`이 없으면 `lake exe cache get`으로 사전 빌드 캐시를 자동 다운로드
- `lake lint` 외에 `lake exe batteries/runLinter MyMathlibProject` 추가 실행

### 3. `TUI/MyLeanTUIProject`
외부 TUI 라이브러리 없이 Lean 4만으로 구축한 순수 함수형 TUI 프로젝트입니다.
- **최소 POSIX C FFI (`native/tty.c`)**: `termios` Raw 모드 전환/복구(`atexit` 안전 복구 포함), `TIOCGWINSZ` 창 크기 조회, `SIGWINCH` 리사이즈 감지, non-blocking 입력 처리
- **계층화된 Lean 모듈**:
  - `Ansi.lean`: ANSI 이스케이프 시퀀스, 스타일링 및 문자열 폭 계산
  - `Terminal.lean`: `@[extern]` FFI 바인딩, ANSI 키 디코더(`Key`), 안전 종료 브래킷(`withRawTerminal`)
  - `App.lean`: Elm 아키텍처(`AppState`, `update`, `renderLines`) 및 커서 범위 불변식(`AppState.Valid`, `update_valid`, `clampIndex_zero`) 형식 증명
- **비대화형 프리뷰**: TTY가 아닌 환경이나 `--snapshot` 옵션으로 정적 렌더링 결과 출력 지원

### 4. `TUI/LeanTodoList`
`MyLeanTUIProject`의 아키텍처를 확장한 실용적인 TUI Todo 애플리케이션입니다.
- **듀얼 키바인딩 프로파일**: **Helix Editor**(`--helix`, 기본값)와 **Emacs**(`--emacs`) 키바인딩을 모두 지원하며 실행 중 `Tab`, `:keymap`, `M-x` 등으로 즉시 전환 가능
- **풍부한 편집 기능**: Undo/Redo, Yank/Kill-ring, 항목 순서 이동, 커서 기반 인라인 입력 편집, 커맨드 모드(`:` / `M-x`), 도움말 오버레이
- **확장된 형식 검증**: Helix/Emacs 양쪽 키맵 상태 전이에 대한 리스트 및 입력 커서 불변식(`AppState.Valid`, `update_valid`) 증명과 CSI/SS3/Meta·Alt 시퀀스 디코딩 컴파일 타임 검증 포함

## 사전 요구사항

- [elan](https://github.com/leanprover/elan)을 통해 설치된 **Lean 4 / Lake** (`lean-toolchain`에 따라 `v4.36.0`이 자동 선택됩니다.)
- **C 컴파일러** (`TUI/` 프로젝트의 `native/tty.c` 컴파일용)
- **운영체제 안내**:
  - `CLI/` 프로젝트: macOS, Linux, Windows 지원
  - `TUI/` 프로젝트: POSIX `termios` / `ioctl` / `SIGWINCH` 기반이므로 **macOS / Linux** (또는 Windows WSL) 환경에서 빌드 및 실행 권장

## 시작하기

원하는 프로젝트 디렉토리로 이동한 뒤 `scripts/run.sh` (또는 Windows PowerShell에서 `scripts/run.ps1`)를 실행하면 포맷팅, 린트, 빌드, 테스트, 실행까지 한 번에 진행됩니다.

```bash
# 1. 기본 CLI 프로젝트
cd CLI/MyLeanProject
./scripts/run.sh

# 2. Mathlib 프로젝트 (최초 실행 시 Mathlib 캐시 자동 다운로드)
cd CLI/MyMathlibProject
./scripts/run.sh

# 3. 기본 TUI 프로젝트
cd TUI/MyLeanTUIProject
./scripts/run.sh
# 또는 비대화형 스냅샷 출력
lake exe myleantuiproject --snapshot

# 4. Helix / Emacs TUI Todo 앱
cd TUI/LeanTodoList
./scripts/run.sh
# 키바인딩 지정 실행
lake exe leantodolist --helix
lake exe leantodolist --emacs
lake exe leantodolist --snapshot --emacs
```

### 개별 Lake 명령어

각 프로젝트 디렉토리 내부에서 단계별로 실행할 수도 있습니다.

```bash
lake exe lean-fmt format   # 코드 포맷팅
lake lint                  # 포맷/린트 검사
lake build                 # 프로젝트 빌드
lake test                  # 컴파일 타임 증명 검증 및 단위 테스트 실행
```
