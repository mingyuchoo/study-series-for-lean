import JournalPresentation.Wording.Basics

/-! The words of the user interface in Korean: the same vocabulary as `Wording.English`,
definition by definition. Key names, Org keywords and command names stay as they are typed. -/

namespace JournalPresentation.Wording.Korean

open JournalApplication JournalDomain

/-- What stands in for a block that has no text. -/
def emptyBlock : String :=
  "(빈 블록)"

/-- A short name for the block with heading text `head`. -/
private def blockLabel (head : String) : String :=
  if head.isEmpty then emptyBlock else shorten head

/-- The day of the week in one syllable: `목`. -/
private def weekdayName (date : Date) : String :=
  ["일", "월", "화", "수", "목", "금", "토"].getD date.weekday "일"

/-- The outcome of an outline edit, in words. -/
def report : Report → String
  | .marked head (some marker) => s!"{marker.label}: {blockLabel head}"
  | .marked head none => s!"키워드 지움: {blockLabel head}"
  | .deleted head count .keep => s!"블록 {count}개 삭제(복사됨): {blockLabel head}"
  | .deleted head count .discard => s!"블록 {count}개 삭제: {blockLabel head}"
  | .yanked head count => s!"블록 {count}개 복사: {blockLabel head}"
  | .pasted count => s!"블록 {count}개 붙여넣음"
  | .movedUp head => s!"위로 이동: {blockLabel head}"
  | .movedDown head => s!"아래로 이동: {blockLabel head}"
  | .indented head => s!"들여쓰기: {blockLabel head}"
  | .outdented head => s!"내어쓰기: {blockLabel head}"
  | .folded head => s!"접음: {blockLabel head}"
  | .unfolded head => s!"펼침: {blockLabel head}"
  | .planned kind (some date) => s!"{kind.keyword}: {date.stamp}"
  | .planned kind none => s!"{kind.keyword} 제거"
  | .identified head => s!"id 부여: {blockLabel head}"
  | .added head => s!"추가: {blockLabel head}"
  | .updated head => s!"수정: {blockLabel head}"
  | .undone => "실행 취소"
  | .redone => "다시 실행"
  | .nothingSelected => "선택된 블록이 없습니다"
  | .registerEmpty => "복사해 둔 블록이 없습니다"
  | .alreadyAtTop => "위에 형제 블록이 없습니다"
  | .alreadyAtBottom => "아래에 형제 블록이 없습니다"
  | .cannotIndent => "들여쓸 수 없습니다: 앞에 형제 블록이 없습니다"
  | .cannotOutdent => "내어쓸 수 없습니다: 이미 최상위입니다"
  | .nothingToFold => "접을 것이 없습니다: 하위 블록이 없습니다"
  | .nothingToUndo => "취소할 작업이 없습니다"
  | .nothingToRedo => "다시 실행할 작업이 없습니다"

/-- The hint shown while a Helix leader key waits for its second key. -/
private def helixPending : HelixPending → String
  | .idle => "일반 모드"
  | .goto => "g-  [g:처음  e:끝  t:오늘  p:페이지  d:따라가기  r:백링크  R:블록 참조  Esc:취소]"
  | .space => "SPC-  [w:저장 W:모두 f:검색 b:백링크 a:할 일 p:페이지 j:피드 c:달력 s:예정 d:마감 k:키맵 l:언어 t:테마 q:종료]"

/-- The hint shown while an Emacs prefix key waits for the rest of its chord. -/
private def emacsPending : EmacsPrefix → String
  | .idle => "준비"
  | .ctrlX => "C-x-  [C-s:저장  s:모두 저장  C-f:페이지 열기  b:페이지  u:취소  a:추가  e:편집  C-c:종료]"
  | .ctrlC => "C-c-  [C-t:todo C-a:추가 C-e:편집 C-s:예정 C-o:따라가기 b:백링크 a:할 일 l:참조 복사 r:참조 L:언어 T:테마]"
  | .esc => "ESC-  [x:M-x  <:처음  >:끝  v:위로  w:복사  e:편집  p/n:이동  f/b:들여쓰기  ,:뒤로]"

private def emacsPrefixName : EmacsPrefix → String
  | .idle => "키"
  | .ctrlX => "C-x"
  | .ctrlC => "C-c"
  | .esc => "ESC"

/-- The title of a result list. -/
def listing : Listing → String
  | .backlinks target => s!"{target.title}의 백링크"
  | .search query => s!"검색: {query}"
  | .agenda => "할 일"
  | .pages => "페이지"
  | .blockRefs => "블록 참조"
  | .links => "블록의 링크"

/-- One line of a result list. -/
def hit (hit : Hit) : String :=
  match hit.label, hit.page with
  | .page, page => s!"페이지: {page.title}"
  | .block head, page => s!"{page.title} › {head}"
  | .task plan overdue head, page =>
    let whenText := (plan.map fun (_, date) => date.iso).getD "          "
    let tag :=
      match plan with
      | some (.deadline, _) => "D"
      | some (.scheduled, _) => "S"
      | none => " "
    let flag := if overdue then "!" else " "
    s!"{whenText} {tag}{flag} {head}  · {page.title}"
  | .entry dirty, page =>
    let flag := if dirty then " [+]" else ""
    match page with
    | .journal date => s!"저널    {date.iso} {weekdayName date}{flag}"
    | .named _ => s!"페이지  {page.title}{flag}"
  | .link name, _ => name

/-- A notice in words, as shown on the status line under `keymap`. -/
def notice (keymap : Keymap) : Notice → String
  | .ready => "준비"
  | .welcome today =>
    let hint :=
      match keymap with
      | .helix => "o: 새 블록  :w 저장  ? 도움말"
      | .emacs => "C-o: 새 블록  C-x C-s 저장  C-h 도움말"
    s!"저널 {today.iso} ({weekdayName today}) — {hint}"
  | .report outcome => report outcome
  | .continued outcome => s!"{report outcome} — 빈 블록에서 Enter를 누르면 끝납니다"
  | .newBlock =>
    match keymap with
    | .helix => "새 블록 — Enter: 저장하고 계속, Esc: 완료"
    | .emacs => "새 블록 — Enter: 저장하고 계속, C-g: 취소"
  | .newBlockBelow => "새 블록 — Enter: 저장하고 아래에 계속"
  | .editingBlock => "블록 편집 — Enter: 저장하고 아래에 계속"
  | .cannotIndentHere => "여기서는 들여쓸 수 없습니다"
  | .cannotOutdentHere => "여기서는 내어쓸 수 없습니다"
  | .editDiscarded => "완료"
  | .noChanges => "변경 사항 없음"
  | .cancelled => "취소됨"
  | .noBlockSelected => "선택된 블록이 없습니다"
  | .idNotUuid id => s!"이 블록은 참조할 수 없습니다: id({id})가 UUID가 아닙니다"
  | .refCopied id =>
    let paste :=
      match keymap with
      | .helix => "C-r"
      | .emacs => "C-y"
    s!"(({id})) 복사됨 — 블록을 편집하는 중에 {paste}로 붙여넣습니다"
  | .lengthLimit limit => s!"최대 길이({limit})에 도달했습니다"
  | .helixPending pending => helixPending pending
  | .helixCancelled .goto => "이동 취소"
  | .helixCancelled .space => "Space 모드 취소"
  | .helixCancelled .idle => "취소됨"
  | .helixUnbound .goto => "알 수 없는 이동 대상"
  | .helixUnbound .space => "알 수 없는 Space 명령"
  | .helixUnbound .idle => "알 수 없는 키"
  | .normalMode =>
    match keymap with
    | .helix => "일반 모드로 돌아왔습니다"
    | .emacs => "개요로 돌아왔습니다"
  | .emacsPending pending => emacsPending pending
  | .emacsUnbound pending => s!"{emacsPrefixName pending} 조합이 정의되어 있지 않습니다"
  | .minibufferPending => "ESC-  [b:단어 뒤로  f:단어 앞으로  d:단어 삭제  Bksp:앞 단어 삭제  ESC:완료  C-g:취소]"
  | .metaUndefined c => s!"M-{c}는 정의되어 있지 않습니다"
  | .keyboardQuit => "중단 (C-g)"
  | .prefixQuit => "중단"
  | .escapeQuit => "중단 (ESC ESC)"
  | .recentered => "가운데로 맞춤 (C-l)"
  | .firstBlock => "첫 블록"
  | .lastBlock => "마지막 블록"
  | .alreadyOn page => s!"이미 {page.title}에 있습니다"
  | .opened page => s!"{page.title} 열림"
  | .created page => s!"새 페이지: {page.title}"
  | .noPreviousPage => "이전 페이지가 없습니다"
  | .feedOn => "저널 피드 켬 — 하루의 끝을 지나면 다음 날로 넘어갑니다"
  | .feedOff => "저널 피드 끔"
  | .calendarOn => "달력 켬 — 저널이 있는 날은 밝게 표시됩니다 (터미널 너비 72칸 이상 필요)"
  | .calendarOff => "달력 끔"
  | .found list count => s!"{listing list}: 결과 {count}개 — Enter 열기, q 닫기"
  | .nothingFound list => s!"{listing list}: 결과 없음"
  | .searchNeedsQuery => "무엇을 검색할까요? (search <검색어>)"
  | .noLinks => "이 블록에는 [[링크]], #태그, ((블록 참조))가 없습니다"
  | .refMissing => "참조한 블록이 그래프에 없습니다"
  | .blockHasNoId => "블록 참조: 결과 없음 (이 블록에는 아직 id가 없습니다)"
  | .resultsClosed => "결과 닫음"
  | .resultsHint => "결과 목록 — ↑/↓: 이동  Enter: 열기  q: 닫기"
  | .saving page => s!"{page.path} 저장 중…"
  | .savingAll count => s!"파일 {count}개 저장 중…"
  | .nothingToSave => "저장할 변경 사항이 없습니다"
  | .unsaved count =>
    let advice :=
      match keymap with
      | .helix => ":w 저장, :wq 저장 후 종료, :q! 버리고 종료"
      | .emacs => "C-x C-s 저장, M-x wq 저장 후 종료, M-x quit! 버리고 종료"
    s!"저장하지 않은 페이지 {count}개 — {advice}"
  | .saveFailed page error => s!"저장 실패 ({page.path}): {error}"
  | .wrote page => s!"{page.path} 저장됨"
  | .reloading => "그래프를 다시 읽는 중…"
  | .reloaded files => s!"파일 {files}개를 다시 읽었습니다"
  | .reloadedChanged files page => s!"파일 {files}개를 다시 읽었습니다. {page.title}이(가) 디스크에서 바뀌었습니다"
  | .loadedWithSkipped count => s!"읽지 못한 파일 {count}개를 건너뛰었습니다 — 덮어쓰기에서 보호됩니다"
  | .saveBlocked page => s!"{page.title} 저장 거부: 디스크의 기존 파일을 읽지 못했습니다"
  | .commandPrompt =>
    match keymap with
    | .helix => "명령 (:w :q :page <이름> :search <검색어> :agenda :backlinks :help)"
    | .emacs => "M-x 명령 (save, quit, page <이름>, search <검색어>, agenda, backlinks, help)"
  | .commandCancelled => "명령 취소"
  | .unknownCommand raw => s!"알 수 없는 명령: {raw}"
  | .unrecognisedDate raw => s!"알 수 없는 날짜: {raw} (예: 2026-12-24, today, +3, none)"
  | .keymapSwitched target => s!"키맵을 {target.label}(으)로 바꿨습니다"
  | .languageSwitched language => s!"언어: {language.label}"
  | .themeSwitched theme =>
    let name :=
      match theme with
      | .system => "시스템"
      | .light => "라이트"
      | .dark => "다크"
    s!"테마: {name}"
  | .unknownLanguage raw => s!"알 수 없는 언어: {raw} (en 또는 ko)"
  | .unknownTheme raw => s!"알 수 없는 테마: {raw} (system, light, dark 중 하나)"
  | .settingsNotSaved error => s!"설정을 저장하지 못했습니다: {error}"
  | .helpShown =>
    match keymap with
    | .helix => "Helix 키 바인딩 도움말"
    | .emacs => "Emacs 키 바인딩 도움말"
  | .helpClosed => "도움말 닫음"

/-! ### The key reference -/

def helpSections : Keymap → List HelpSection
  | .helix =>
    [{  title := "이동"
        bindings :=
          [("j / ↓", "다음 블록"), ("k / ↑", "이전 블록"), ("gg / Home", "첫 블록"), ("ge / End", "마지막 블록"),
            ("C-d / PgDn", "반 페이지 아래로"), ("C-u / PgUp", "반 페이지 위로"), ("C-f", "한 페이지 아래로"),
            ("C-b", "한 페이지 위로")] },
      { title := "쓰기"
        bindings :=
          [("o", "아래에 새 블록"), ("O", "위에 새 블록"), ("a", "블록 편집 (끝에 이어 쓰기)"),
            ("i", "블록 편집 (앞에 끼워 쓰기)"), ("c", "블록 편집 (비우고 새로 쓰기)")] },
      { title := "편집 중"
        bindings :=
          [("Enter", "저장하고 다음 블록 시작"), ("Esc", "저장하고 마침"), ("C-c", "취소"), ("Tab", "블록 들여쓰기"),
            ("S-Tab", "블록 내어쓰기"), ("C-w", "커서 앞 단어 지우기"), ("C-u", "줄 처음까지 지우기"),
            ("C-k", "줄 끝까지 지우기"), ("C-r", "지운 글이나 복사한 ((참조)) 붙여넣기")] },
      { title := "구조"
        bindings :=
          [("Tab / >", "하위 트리 들여쓰기"), ("S-Tab / <", "하위 트리 내어쓰기"), ("z", "접기 / 펼치기"),
            ("Alt+k / Alt+↑", "하위 트리를 위로 이동"), ("Alt+j / Alt+↓", "하위 트리를 아래로 이동"),
            ("x / t", "TODO → DOING → DONE → 없음 순환")] },
      { title := "잘라내기, 복사, 실행 취소"
        bindings :=
          [("d", "삭제 (복사해 둠)"), ("Alt+d", "복사하지 않고 삭제"), ("y", "복사"), ("p", "아래에 붙여넣기"),
            ("P", "위에 붙여넣기"), ("u", "실행 취소"), ("U", "다시 실행")] },
      { title := "링크"
        bindings :=
          [("Enter / gd", "[[링크]], #태그, ((블록 참조)) 따라가기"), ("C-o", "뒤로 가기"),
            ("Y", "이 블록의 ((참조)) 복사"), ("gR", "이 블록을 참조하는 블록"), ("gr / SPC b", "이 페이지의 백링크")] },
      { title := "페이지와 저널"
        bindings :=
          [("[", "이전 날"), ("]", "다음 날"), ("gt", "오늘"), ("gp", "이름으로 페이지 열기"), ("SPC p", "페이지 목록"),
            ("SPC j", "저널 피드"), ("SPC c", "달력 보이기 / 숨기기")] },
      { title := "검색과 할 일"
        bindings :=
          [("/ or SPC f", "그래프 검색"), ("SPC a", "할 일 목록 (열린 작업)"),
            ("SPC s", "SCHEDULED (2026-12-24, today, +3, none)"),
            ("SPC d", "DEADLINE (같은 날짜 형식)")] },
      { title := "파일"
        bindings :=
          [(":w / SPC w", "페이지 저장"), (":wa / SPC W", "모든 페이지 저장"), (":wq", "저장하고 종료"),
            (":q / SPC q / C-c", "종료"), (":q!", "변경을 버리고 종료"), (":page <name>", "페이지 열기 또는 만들기"),
            (":reload", "디스크에서 파일 다시 읽기")] },
      { title := "도움말과 설정"
        bindings :=
          [("? / SPC h", "이 도움말"), ("SPC k", "Emacs 키맵으로 전환 (:keymap emacs)"),
            ("SPC l", "언어 전환 (:lang en, :lang ko)"),
            ("SPC t", "다음 테마 (:theme system, light, dark)"), (":", "명령 줄")] }]
  | .emacs =>
    [{  title := "이동"
        bindings :=
          [("C-n / ↓", "다음 블록"), ("C-p / ↑", "이전 블록"), ("M-< / Home", "첫 블록"),
            ("M-> / End", "마지막 블록"), ("C-v / PgDn", "한 페이지 아래로"), ("M-v / PgUp", "한 페이지 위로")] },
      { title := "쓰기"
        bindings := [("C-o", "위에 새 블록"), ("C-c C-a", "아래에 새 블록"), ("C-c C-e / M-e", "블록 편집")] },
      { title := "편집 중"
        bindings :=
          [("Enter", "저장하고 다음 블록 시작"), ("ESC ESC", "저장하고 마침"), ("C-g", "취소"), ("Tab", "블록 들여쓰기"),
            ("S-Tab", "블록 내어쓰기"), ("C-w", "커서 앞 단어 지우기"), ("C-u", "줄 처음까지 지우기"),
            ("C-k", "줄 끝까지 지우기"), ("C-y", "지운 글이나 복사한 ((참조)) 붙여넣기")] },
      { title := "구조"
        bindings :=
          [("M-→ / M-f", "하위 트리 들여쓰기"), ("M-← / M-b", "하위 트리 내어쓰기"),
            ("Tab", "접기 / 펼치기 (org-cycle)"), ("M-p / M-↑", "하위 트리를 위로 이동"),
            ("M-n / M-↓", "하위 트리를 아래로 이동"), ("C-c C-t / Space", "TODO → DOING → DONE → 없음 순환")] },
      { title := "잘라내기, 복사, 실행 취소"
        bindings :=
          [("C-k", "하위 트리 잘라내기"), ("M-w", "하위 트리 복사"), ("C-y", "아래에 붙여넣기"),
            ("C-/ or C-x u", "실행 취소"), ("M-x redo", "다시 실행")] },
      { title := "링크"
        bindings :=
          [("Enter / C-c C-o", "[[링크]], #태그, ((블록 참조)) 따라가기"), ("M-,", "뒤로 가기"),
            ("C-c l", "이 블록의 ((참조)) 복사"), ("C-c r", "이 블록을 참조하는 블록"), ("C-c b", "이 페이지의 백링크")] },
      { title := "페이지와 저널"
        bindings :=
          [("C-c C-p", "이전 날"), ("C-c C-n", "다음 날"), ("C-c j", "오늘"), ("C-x C-f", "이름으로 페이지 열기"),
            ("C-x b", "페이지 목록"), ("C-c f", "저널 피드"), ("C-c c", "달력 보이기 / 숨기기")] },
      { title := "검색과 할 일"
        bindings :=
          [("C-s", "그래프 검색"), ("C-c a", "할 일 목록 (열린 작업)"),
            ("C-c C-s", "SCHEDULED (2026-12-24, today, +3, none)"),
            ("C-c C-d", "DEADLINE (같은 날짜 형식)")] },
      { title := "파일"
        bindings :=
          [("C-x C-s", "페이지 저장"), ("C-x s", "모든 페이지 저장"), ("C-x C-c", "종료"),
            ("M-x quit!", "변경을 버리고 종료"), ("M-x reload", "디스크에서 파일 다시 읽기")] },
      { title := "도움말과 설정"
        bindings :=
          [("C-h / C-c ?", "이 도움말"), ("C-c m", "Helix 키맵으로 전환 (M-x helix-mode)"),
            ("C-c L", "언어 전환 (M-x lang en, lang ko)"),
            ("C-c T", "다음 테마 (M-x theme system, light, dark)"), ("M-x", "명령 줄")] }]

/-- The first row of a keymap's reference. -/
def helpTitle (keymap : Keymap) : String :=
  s!"{keymap.label} 키맵 (Tab: {keymap.toggle.label} 키맵 보기)"

/-! ### The labels of the screen -/

/-- What an empty page shows in place of its blocks. -/
def emptyHint : Keymap → String
  | .helix => "(빈 페이지 — 'o'를 눌러 첫 블록을 쓰세요)"
  | .emacs => "(빈 페이지 — 'C-o'를 눌러 첫 블록을 쓰세요)"

/-- What a day of the journal feed without blocks shows. -/
def noBlocks : String :=
  "(블록 없음)"

/-- The keys listed at the bottom of the screen. -/
def bar : Bar → String
  | .help position => s!"j/k ↑/↓ C-d/C-u g/G: 스크롤{position}  Tab: 다른 키맵  Esc/q/?: 닫기"
  | .command .helix => ":w  :wq  :q  :page <이름>  :search <검색어>  :agenda  :help  (Enter/Esc)"
  | .command .emacs => "M-x save | quit | page <이름> | search <검색어> | agenda | help (C-g)"
  | .editing .helix => "Enter:저장+다음 Esc:완료 C-c:취소 Tab/S-Tab:들여쓰기 C-w/C-u/C-k:지우기"
  | .editing .emacs => "Enter:저장+다음 ESC ESC:완료 C-g:취소 Tab:들여쓰기 C-k/C-y:지우기/붙이기"
  | .results => "↑/↓ j/k C-n/C-p: 이동   Enter: 열기   q/Esc/C-g: 닫기"
  | .outline .helix => "j/k o:추가 a:편집 x:TODO Tab:들여쓰기 z:접기 /:검색 [ ]:날짜 :w 저장 ?:도움말"
  | .outline .emacs => "C-n/p C-o:추가 C-c C-e:편집 C-c C-t:TODO C-s:검색 C-x C-s:저장 C-h:도움말"

/-- A day as the journal names it: `2026년 12월 3일 (목)`. -/
def day (date : Date) : String :=
  s!"{date.year}년 {date.month}월 {date.day}일 ({weekdayName date})"

/-- The month a calendar shows: `2026년 12월`. -/
def month (date : Date) : String :=
  s!"{date.year}년 {date.month}월"

/-- The weekdays above the calendar's columns, three cells each, from Sunday. -/
def weekdays : String :=
  " 일 월 화 수 목 금 토"

/-- What is on the board, for the summary bar. -/
def heading (layout : JournalLayout) : PageId → String
  | .journal date =>
    let kind :=
      match layout with
      | .feed => "저널 피드"
      | .single => "저널"
    s!"{kind}: {day date}"
  | .named name => s!"페이지: {name}"

/-- The size of the page on the board and the number of pages with unsaved changes. -/
def counts (blocks openTasks unsaved : Nat) : String :=
  let pending := if unsaved > 0 then s!", 미저장 {unsaved}" else ""
  s!"블록 {blocks}개, 열린 작업 {openTasks}개{pending}"

/-- What the status line begins with. -/
def statusLabel : String :=
  "상태: "

end JournalPresentation.Wording.Korean
