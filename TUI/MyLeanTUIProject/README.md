# MyLeanTUIProject

Lean 4로 구현한 **순수 함수형(TEA) + 최소 POSIX C FFI (`termios`)** 기반 TUI(Terminal User Interface) 프로젝트입니다.

## 아키텍처

- [native/tty.c](native/tty.c): POSIX `termios` Raw mode 전환/복구(`atexit` 포함), `TIOCGWINSZ` 터미널 크기 조회, `SIGWINCH` 리사이즈 감지, non-blocking 바이트 입력을 제공하는 최소 C FFI
- [MyLeanTUIProject/Ansi.lean](MyLeanTUIProject/Ansi.lean): ANSI 이스케이프 시퀀스(Alternate Screen, 커서 이동, 색상/스타일) 및 문자열 폭 계산 유틸리티
- [MyLeanTUIProject/Terminal.lean](MyLeanTUIProject/Terminal.lean): `@[extern]` FFI 바인딩, 키 이벤트 디코더(`Key`), 안전 종료 브래킷(`withRawTerminal`)
- [MyLeanTUIProject/App.lean](MyLeanTUIProject/App.lean): Elm 아키텍처(`AppState`, `update`, `renderLines`) 기반 태스크 매니저 TUI 및 커서 범위 불변식(`AppState.Valid`, `update_valid`) 형식 증명
- [Main.lean](Main.lean): TTY 환경에서는 인터랙티브 TUI 실행, 비대화형 환경(또는 `--snapshot`)에서는 정적 프리뷰 출력
- [Tests.lean](Tests.lean): 컴파일 타임 증명 테스트 및 상태 전이/키 디코딩/렌더링 단위 테스트

## 실행 방법

```bash
# 포맷 → 린트 → 빌드 → 테스트 → 실행 전체 파이프라인
./scripts/run.sh

# 빌드 후 직접 인터랙티브 TUI 실행
lake build
lake exe myleantuiproject

# 비대화형 정적 스냅샷 출력
lake exe myleantuiproject --snapshot
```

## 단축키

| 모드 | 키 | 동작 |
| :--- | :--- | :--- |
| Normal | `↑` / `↓` 또는 `k` / `j` | 항목 이동 |
| Normal | `Space` 또는 `Enter` | 완료 상태 토글 |
| Normal | `a` | 새 항목 추가 모드 진입 |
| Normal | `d` 또는 `x` | 선택한 항목 삭제 |
| Normal | `q` / `Esc` / `Ctrl+C` | 종료 |
| Add | 문자 입력 / `Backspace` | 제목 입력 / 삭제 |
| Add | `Enter` / `Esc` | 저장 / 취소 |
