# MyLeanWebProject

Lean 4로 구현한 **순수 함수형(TEA) 상태 모델 + 표준 라이브러리 HTTP 서버(`Std.Http`)** 기반 Web 서비스 프로젝트입니다. C FFI나 외부 웹 프레임워크 없이 서버에서 HTML을 렌더링하는 태스크 매니저를 제공합니다.

## 아키텍처

- [MyLeanWebProject/App.lean](MyLeanWebProject/App.lean): 순수 상태 모델(`AppState`, `Msg`, `update`), 검증된 제목 타입(`Title`), 불변식을 포함한 상태 타입(`ValidState`) 및 형식 증명
- [MyLeanWebProject/Html.lean](MyLeanWebProject/Html.lean): HTML 이스케이프 및 페이지 렌더링(`renderPage`)
- [MyLeanWebProject/Server.lean](MyLeanWebProject/Server.lean): 순수 라우터(`route`), 폼 디코딩, `Std.Http` 요청 핸들러 및 서버 실행(`run`)
- [Main.lean](Main.lean): 명령행 옵션(`--host`, `--port`)을 읽어 Web 서버 시작
- [Tests.lean](Tests.lean): 컴파일 타임 증명 테스트, 상태 전이/라우팅/렌더링 단위 테스트, 모의 연결 기반 HTTP 요청 테스트

## 증명된 성질

| 대상 | 정리 | 보장하는 내용 |
| :--- | :--- | :--- |
| 이스케이프 | `escape_safe` | 출력에 `<`, `>`, `"`, `'`가 나타나지 않음 |
| 제목 | `Title`, `normalizeTitle?_eq_some_iff` | 제목은 항상 1~60자이고, 앞뒤 ASCII 공백을 제거한 결과가 유효할 때만 허용됨 |
| 상태 불변식 | `update_valid`, `ValidState` | 서버가 저장하는 상태의 id는 항상 서로 다르고 `nextId`보다 작음 |
| 추가 | `update_add_items` | 기존 태스크를 유지하고 새 태스크 하나를 끝에 추가함 |
| 토글 | `update_toggle_ids`, `update_toggle_titles`, `update_toggle_done`, `update_toggle_toggle` | 대상의 완료 상태만 바뀌고, 두 번 토글하면 원래 상태로 돌아옴 |
| 삭제 | `mem_update_delete`, `nextId_le_update` | 대상만 삭제되고 `nextId`는 감소하지 않음 |
| 라우터 | `route_mutating_post`, `route_toggle`, `route_delete` | 상태 변경은 `POST`로만 가능하고, 태스크 URL은 같은 id의 동작으로 연결됨 |
| 존재 검사 | `AppState.contains_iff` | `contains`가 `true`인 것과 해당 id의 태스크가 있는 것이 동치임 |

폼 디코딩(`formField?`), 비동기 핸들러, `Std.Http` 자체는 증명 대상이 아니며 테스트로 확인합니다.

## 실행 방법

```bash
# 포맷 → 린트 → 빌드 → 테스트 → 서버 실행 전체 파이프라인
./scripts/run.sh

# 빌드 후 직접 Web 서버 실행 (기본값: http://127.0.0.1:8080)
lake build
lake exe myleanwebproject

# 주소와 포트 지정
lake exe myleanwebproject --host 0.0.0.0 --port 3000
```

서버를 실행한 뒤 브라우저에서 <http://127.0.0.1:8080>에 접속합니다. 종료하려면 `Ctrl+C`를 누릅니다.

## 엔드포인트

| 메서드 | 경로 | 동작 |
| :--- | :--- | :--- |
| `GET` | `/` | 태스크 목록 HTML 페이지 |
| `POST` | `/tasks` | 태스크 추가 (폼 필드 `title`, 1~60자) |
| `POST` | `/tasks/{id}/toggle` | 완료 상태 토글 |
| `POST` | `/tasks/{id}/delete` | 태스크 삭제 |

`POST` 요청이 성공하면 `303 See Other`로 `/`에 리다이렉트합니다.

## 제한 사항

- 상태는 메모리에만 저장되므로 서버를 재시작하면 초기 태스크로 돌아갑니다.
- 인증과 HTTPS가 없는 학습용 서비스이므로 기본적으로 로컬(`127.0.0.1`)에서만 접속할 수 있습니다.
