# NEXT.md — doomemacs-config

# RAIL — 현재 좌표

- [x] **1. EKG 복원·조회 API·교차검수** — CHANGELOG `v2026.10.31`
- [x] **2. Oracle 반영·실제 돌봄 봇 수락** — [#12](https://github.com/junghan0611/doomemacs-config/issues/12), companion skill `61ea588`
- [x] **3. 담당 보고·한영 대문 공동 집필** — Opus 집필·공개 경계 수선·독립 사실/보존 대조 PASS
- [x] **4. homepage 통합 교열·GLG 검수·운영 발행** — `8fe86e2`, 운영 SHA/경로 수락 완료
- [x] **5. GPTel 6.1 수락·cyborg 설치 및 전체 가든 내보내기 검수** — `v2026.11.25`
- [ ] **6. Teams 읽기 전용 어댑터 검토** — 다음 구현 요청 시 합성 fixture로 계약부터 대조
- [ ] **7. 외부 agent-server 검수 후속** ← CURRENT — #13 수정·합성 검증은 `v2026.12.19`, 제보 환경 재검증 대기

# NOW — 외부 agent-server 검수 후속

- 다음: [#13](https://github.com/junghan0611/doomemacs-config/issues/13) 제보 환경에서 실패 시 파일이 그대로인지, 정상 빈 출력은 허용되는지 재확인한다. Org 9.8.7의 특정 들여쓰기 블록 오류는 이제 저장 없이 보인다. Citar 반환 형태·서지 미설정 오류는 별도 후보로 둔다.
- 다음 문서 정리는 오래된 `NEXT.md` 기록을 삭제할 것이 아니라 현재 행동과 역사로 먼저 분류한다.

## 보류 — Teams mock-first 검토

- `teams4e` Git 고정·mock UI와 답장 작성은 GLG가 확인했다. Graph 세션의 채팅 목록은 403; 별도 `teams-access` 웹 세션 CLI의 목록 조회는 성공했다. 아직 `teams4e` 실계정 연결은 없다.
- **다음 실험:** `teams4e` 백엔드 계약과 `teams-access`의 채팅 목록·메시지 형식을 합성 fixture로 대조하고 읽기 전용 어댑터를 만든다 → GLG가 지정한 대화 한 개로 이름·순서·한글·갱신을 확인한다 → emacs-slack 수준으로 확장·유지할 가치가 있는지 GLG와 결정한다. 답장·읽음·첨부·Evil 키는 별도 단계다.
- 회사 정책과 로컬 캐시·로그 경계를 먼저 확인하고 토큰·회사 내용을 repo/공개 로그에 남기지 않는다. `~/repos/3rd/teams-access`는 NixOS Chrome 경로에 미커밋 수정이 있다. Outlook·SharePoint Emacs 연동은 범위 밖이다.

## 운영 인계 — Denote signature 전환

- 코드 수선·검증과 Oracle Org 188건의 signature 행 보강은 CHANGELOG `v2026.12.13` 및 #11에 기록한다. Org는 GLG 지시로 **미커밋·미푸시** 상태로 남긴다. 복구본: `/tmp/issue11-org-backup-20261213T064556` (대상 파일만 약 4MB); 확인 없이 삭제하지 않는다.
- 다음 운영 행동: 다른 기기에서는 **보강된 Org 동기화 → 코드 pull → 인간이 GUI/서버 재시작 결정** 순서. 이번 작업은 실행 중인 데몬/GUI를 재시작하거나 새 API의 실제 운영 호출을 하지 않았다. 설치 Denote 4.2.3 합성 시험과 실제 런타임 수락을 혼동하지 않는다.
- 제목·태그 drift 때문에 새 signature API가 `SKIP`하면 자동 정규화하지 말고 해당 파일을 별도로 검토한다. 원본 Org 추가 변경·commit/push·자동 export는 이번 후속 범위가 아니다.

## 운영 관찰 — GPTel

- 혼잡이 다시 나타나면 모델·발생 시각·payload 오류부터 확인한다. Sol 자동 승격으로 우회하지 않는다. 읽을 곳: `lisp/ai-gptel.el`, README GPTel 절, `tests/test-gptel-model-policy.el`.

## 이전 공동 교열 인계 — 완료 (2026-11-03)

- **현재/다음:** 집필·교열은 종료. homepage 총괄의 최종 영수증(10:08): GLG 검수·승인 후 `8fe86e2f64c6a5afe2db7fbe925429392feb8bb1` 정상 push/도장, production 기본21경로와 프로젝트 목록2+수정leaf8 모두200·footer exact SHA 확인. `/tmp/homepage-20261103-production.json`은 총괄 측 직접 관측 receipt이며 이 세션은 전달받은 사실이다. 5개 Org 정본 갱신은 완료했으나 garden export/git/발행은0. GLG의 별도 export 요청 또는 직접 실행을 기다리고 자동으로 이어가지 않는다. 미발행 blog2개 보존, 운영 설정 변경0.

- **집필 기준:** GLG의 11/03 공통 교열 요청에 따라, 최근 EKG 재도입을 집의 정체성 전부로 삼지 않고 하루 종일 쓰는 커맨드센터와 함께 읽고 복기할 접점을 산문으로 담았다. 지식의 층위가 해결됐다고 주장하지 않았고, 비공개 저널 원문을 직접 인용하지 않았다.
- **당시 분담:** Opus 5.5 자기보고 확인한 기존 `20261016T105425-9b43e7`이 집필·교열했다. 11/03 GLG 요청으로 퇴근 처리했으며 bridge의 프로세스 exited 영수증을 받았다. 정확한 수정 범위는 기존 botlog `20260227T120800`(히스토리+날짜 보고, Emacs API, 기존 보고 보존)과 homepage `content/projects/doomemacs-config/index{,.ko}.md` 두 leaf. 독립 case `20260227T141200`은 링크 유지. 이 세션은 사실 검수·근거·자체 출하 책임이며 산문을 대신 쓰지 않는다.
- **인계선:** homepage 총괄 `20261016T103933-96efd0`가 파일 소유를 배정했다. 우리 사실 검수 뒤 Org 변경 헤딩/시각·실제 경로·leaf SHA2개·검증/미측정 경계를 동결 인계한다. 그쪽 Opus `20261028T084808-2731f4`가 전체 글결을 교열하며 사실 변경은 우리 경유. homepage git/공통면/최종 검수 준비 DM은 총괄 소유. garden export는 notes/AGENTS 기준 인간 소유이며 GLG의 별도 명시 요청 또는 직접 실행이 먼저다(09:51 총괄 직독 후 정정). 이번 취합은 5개 Org 정본 작성·homepage 검수 준비까지이며, 원고/정본 갱신과 공개 발행을 구분한다. 각집 별도 export/garden git은 하지 않고 Org 정본과 leaf2 동결·보존 근거만 넘긴다.
- **보호/검수:** 원문과 현재 코드·README·#12를 먼저 읽는다. 문단 한 개=소스 한 줄, 한영 대응·링크/shortcode 보존. 홈페이지 공통 index/layout/CSS·다른 leaf·미발행 blog `20260804T094556` 두 파일 불변. 새 EKG 실험·DB 개방·서비스 재시작·검수 전 임의 commit/push 없음.
- **집필 동결 인계(09:35, 통합 교열 전):** Org120800 sha `d74aa539b1aef20a84241c5d7b7f90cc391cbf46441151aaa43e12b59cfe6450`, lastmod09:33, history09:33/09:30/09:26, 새보고57행·소절61/71/81/91. EN leaf sha `2835d6ca1b8dcc77f694955c1022130f59e2433b13cc9d79bfad0c6559e343fc`, KO `4219cd34d87c60e1a8f973618af612f6ee4c056c5d350e3797b1cd049ebfcc80`. 각 +8줄. 모든원고를읽고독립대조:old9/27보고부터끝byte동일·oldhistory보존·ID/title/tags/abstract불변·frontmatter/shortcode/div보존·한영section좌표대응·diffcheckPASS. 불필요출근도입/비자동화과잉일반화/개인journal직접quote를모두걷어뜻을산문으로풀었다. 공개가든의인용은출처와구분유지. 최초신규제목1줄raw수정보고는총괄에게명시했고이후수선은Emacs조작. exactpath/heading/hash/근거/미정/운영0을총괄96efd0에게넘겨이후우리편집중지. export/git/build/실화면/GLG검수완료라주장하지않는다.
- **통합 교열 재확인(09:49):** homepage 최종 EN `849d4b12a4b8b78d0638f773f4cc92f67b3a190a3c98cc60485f57ce303c7b0a`, KO `04ce7979e66995f7ae3cb59d1aab01033060dbb236b49f179167b23e34af7ea2`를 직접 읽고 hash 일치·제품 사실 추가0·한영 reported 증거수준 대응을 확인해 총괄에게 PASS 회신. 우리 leaf 편집은0. 총괄 제안에 따라 Opus에게 Org120800의 관련 연결자리에 공개 한국어 프로젝트 대문 URL 한 줄(backlink)을 중복 없이 Emacs 조작으로 추가하도록 배정했다. 09:50 후속 Org 최종 SHA `b65888b1f695c39a12842eaaea47c6871351700da9d4fe22e059d1c4a5497075`, lastmod09:50/history16행, URL38행/새보고59행으로 동결했다. 독립 재독으로 backlink 정확1건·새11/03보고 불변·과거9/27부터 끝 byte동일·ID/title/tags/abstract 불변을 확인해 총괄에게 인계. leaf2 통합 교열 hash도 그대로다. export/git/서비스/leaf 후속변경0, 총괄의 전체 gate#1268에서 leaf 동결 불변 PASS를 수신했다. 총괄이 GLG에게 검수 준비 DM을 보내며, garden export는 별도 인간 승인/실행 뒤로 남긴다.
- **오래된 탐구 근거:** garden semantic 2단계 조회 후 denotecli로 `20240213T144401`의 Org/EKG 연결 실험과 `20240116T114739`의 AI/매체 독립 지식 구조 요구 원문을 확인했다. `20250415T185955`는 ahyatt 인물 bib. 과거 DONT 기록도 있어 늘 연속 실사용했다고 꾸미지 않는다. 기존 미완료 운영 관찰은 아래 대장에 보존했다.
- **읽을 곳:** README EKG 절, `lisp/ekg-config.el`, `lisp/ekg-agent-read.el`, `bin/agent-server.el`의 공개 함수 docstring. 완료한 구현·검증·현장 수락은 CHANGELOG `v2026.10.31`과 #12로 승격했다.
- **유지할 경계:** `과학` + `무엇`의 AND 조합, 공식 EKG/triples와 기존 RPC 사용. 한영 meta 관계는 자동 동의어 병합이 아니다. 봇 쓰기/새 DB/자동 태그 수정·번역/임베딩은 별도 결정 전 구현하지 않는다. 조회 연결도 관리 쓰기가 있으므로 Syncthing은 단일 소유·백업/close/sync 절차를 지킨다.
- **연결:** Oracle 코디 `20261031T181350-fd0635`와 이 세션 `20261016T104939-5320fa`의 remote-pair는 양쪽 설정·왕복 확인 완료. 교차리포 skill 소유자는 agent-config 코디 `20261007T104525-12d0ca`; Oracle 문제는 기존 코디 경유로 조율한다. 다른 서비스/DB를 병렬 조작하지 않는다.
- **보호:** `tmp/ekg-review/` 비공개 조사 사본과 실제 노트 본문/ID는 stage/공개하지 않는다.

## RECENT

- `cyborg` pass 추가 복구: `Unusable public key`는 기존 수신자 키의 GPG ownertrust 누락이었다. 정상 장치와 지문 대조 후 해당 키의 신뢰만 복원했다. 임시 저장소에서 CLI·`pi` 추가와 복호화 2/2 성공, GLG 실사용 확인. 실제 저장소 변경 및 비밀 키 전송 없음.
- `v2026.10.31`: EKG 복원 `512a065`, 조회 API `cd7ca7d`, 외부 companion skill `61ea588`까지 로컬 검수·Oracle 반영. 19:13 Oracle 코디가 GLG 제공 실제 봇의 절대 소켓·AND 조회·원문 기반 응답 성공을 전달했다. 이는 사용자 제공 봇 응답이며 native tool trace/argv 독립 열람은 아니다. 검증 범위와 폐기된 host-alias oracle는 CHANGELOG/#12에 기록했다.

## 이전 작업 — 유지할 관찰·소유 경계

완료한 터미널 복사본 복구는 CHANGELOG `v2026.10.31`로 승격했다. 아래 별도 실험·소유 경계와 미완료 관찰은 보존한다.
- 표시용 내장 wrap 실험: git-ignored `tmp/visual-wrap-demo.org` 생성. 좁은 창에서 `visual-line-mode`와 `visual-wrap-prefix-mode`를 수동 비교한다. GLG가 비교 후 상시 활성화하지 않기로 선택. 설정·패키지 변경 없음. 복구용 txt 샘플은 git-ignored `tmp/unwrap-region-demo.txt`.
- 이전 CDLaTeX 후속: sync/재시작과 실제 입력 확인 여부는 별도이며 이번 작업에서 실행하지 않았다.
- 홈페이지 소개는 담당 `20261016T103933-96efd0`에게 freeze 인계했다. `content/projects/doomemacs-config/index{,.ko}.md`의 이후 수정·검증·발행은 그쪽 소유다.
- 홈페이지 gate #252 PASS는 담당자 보고 계승이며 실제 브라우저 시각 검수와 다르다. 홈페이지 커밋·푸시 보류를 이 리포 릴리스 승인으로 해제하지 않는다.
- 아래 미해결 운영 관찰은 유지한다. 클립보드 과거 실측을 새 실측으로 바꾸지 않는다.

---

> 시작할 때 무엇을 할지 몰라서 발생하는 진행 정체를 막는다.
> 일정은 의미 없다. 적은 만큼 할 수 있는 만큼만 — 진행은 진행된다.

운영 baseline은 [AGENTS.md](AGENTS.md). 후속 작업 / 미완 검증은 여기에.
현재 컷: [CHANGELOG.md](CHANGELOG.md) `v2026.10.31`.

> 문서 언어: 배포 문서(`AGENTS.md` / `README.md` / `CHANGELOG.md` 새 항목)는 **영어**.
> 공개 리포라서다 (GLG, 2026-08-11). 이 NEXT는 내부 핸드오프라 한국어 유지.

### 남은 관찰 (v2026.9.27 컷에서 발견, 미착수)

- journal 날짜 앵커 불일치 212건(`#2026-02-28-sat` vs `{#2026-02-28-saturday}`, `#h-날짜`)
  — 과거 journal은 재export하지 않으므로 방치. 신규는 `h-날짜`로 일치(`c50bdcf`)
- `run.sh verify` [4/4]는 `_ask_lychee` 입력 대기로 비대화형에서 무출력
- export 데몬 재사용(`start_daemons`)은 ready 플래그만 본다 — 이전 실행이 남긴 데몬은 옛 코드

---

# LEDGER — 이전 Emacs 31 운영 좌표

- [x] **1. Emacs 31 pre-release를 별도 Doom 채널로 담금질**
- [x] **2. Nixpkgs Emacs 31.1 `emacs31-gtk3` 채널 전환·실기동 확인**
- [x] **3. 31.1 작업면 관찰과 Doom upstream 방향 판독**
- [x] **4. NixOS 기본 Emacs 31 전환과 daemon 계약 검수** (2026-09-02) — 전 기기 31.1,
      `user`/`pi`/`server` 세 소켓 기동·어젠다·denote·attach 경로 실측 확인
- [ ] **5. 31.1 상주 관찰** — 되돌릴 판단 근거가 쌓이는지만 본다.
      되돌림은 `nixos-config` 레인이고 여기가 아니다

현재 좌표: 4 완료(기본 승격) → 5 상주 관찰

## 운영 관찰 대장 (2026-09-02 시작)

- [ ] **(2026-09-14) 원격 클립보드 OSC 52 — 되돌렸다. 측정 없이 다시 건드리지 말 것**
      목표: Oracle tmux 안 터미널 Emacs에서 `y` 한 번이 ThinkPad 시스템 클립보드에
      닿는 것. `4f5b47a`·`54f1e3f` 두 커밋을 **전부 삭제**하고 `lisp/tty-config.el`을
      `dd30f96`과 바이트 동일하게 복원했다(2026-09-14 실측: `git diff dd30f96 --` 0줄).
      GLG 판단 — 어설픈 수정보다 안 된다고 말하는 게 낫다, 터미널은 예민하다.
      - **왜 실패했나**: 두 커밋은 "xclip-mode가 켜져 있고 그것이 write를 가로챈다"를
        전제했다. org:1.1 standalone Emacs 실측은 `(featurep 'xclip)`=t,
        **`xclip-mode`=nil**, `(terminal-parameter nil 'xterm--set-selection)`=**nil**.
        xclip 바이너리가 없어 모드가 켜지지 못했고(`xclip.el:235-239` signal →
        Doom이 `with-demoted-errors`로 삼킴, `doom+/modules/os/tty/config.el:36-37`),
        따라서 `(let ((xclip-mode nil)) ...)`는 이미 nil인 걸 nil로 묶는 **순수 no-op**.
      - **진짜 가로채는 지점**: `xclip.el:304-314`의 `:extra "xclip-override"` 메서드는
        `&context`에 `xclip-mode`를 **안 본다**. `param == t && (featurep 'term/xterm)`
        이면 무조건 발동해 `setf`로 param을 **영구 nil**로 만든 뒤 재귀 → 어떤 백엔드도
        안 잡혀 select.el default no-op으로 조용히 삼킨다. 즉
        `(set-terminal-parameter nil 'xterm--set-selection t)`는 OSC 52를 켜는 줄이
        아니라 **override에게 먹이를 주는 줄**이었다. baseline에서도
        `terminal-init-xterm`이 param=t로 두고 **첫 kill 한 번**에 영구 무음이 된다.
      - **두 커밋은 어떤 측정으로도 실행된 적이 없다**: org:1.1은 `4f5b47a`(16:03)보다
        먼저 뜬 프로세스라 위 `(t nil nil)`은 **baseline을 기술한 값**이다. 되돌려서
        나빠진 것은 없다.
      - **결백이 확인된 구간**: tmux(`tmux.conf:45-46` `set-clipboard on` +
        `allow-passthrough on`, `default-terminal tmux-256color`이라 DCS 래핑 없는 raw
        OSC 52 — `term/xterm.el:1191-1208`), SSH, Ghostty. tmux copy-mode가 ThinkPad
        클립보드에 닿는 것으로 확인됨.
      - **아직 측정 안 된 유일한 관문**: Emacs가 **pane pty에** raw OSC 52를 쓰면
        클립보드까지 가는가. copy-mode 성공은 *tmux가 자기 client tty로 내는* 경로라
        이걸 대신 증명하지 못한다. 재시도는 이 한 줄부터 — 파일 수정 0, 재시작 0:
        `(send-string-to-terminal (concat "\e]52;c;" (base64-encode-string "OSC52-PROBE-A" t) "\a"))`
        붙으면 그때 `tty-config.el`을 논할 자격이 생긴다(generic dispatch를 우회해
        직접 송출 + `set-terminal-parameter` 줄 삭제). 안 붙으면 Emacs는 손댈 데가
        아니고, 정직한 답이 "지금 구조로는 안 된다"일 수 있다.
      - **현재 GLG의 선택**: tmux copy-mode 우회로 쓴다(리포 변경 0, 이미 작동).

- [ ] **(2026-09-04) 담당자 문서 export는 GLG가 돌린다** — 공개 URL
      <https://notes.junghanacs.com/botlog/20260227t120800> 은 200을 주지만 아직
      **옛 방의 내용**을 서빙한다. 내보내기는 GLG 담당(2026-09-04 지시). 태그 10개는
      전부 meta 풀 통과 확인해 뒀으니(2026-09-04 실측) export 시 잘려 나가지 않는다.
- [ ] **(2026-09-04) 공동 축 노트에 자리 잡기** — Denote `20260408T120252`
      「에이전트 기억층 — 누가 기억의 주인인가」의 「리포 담당자 한마디」 아래에
      §andenken·§agent-config·§dictcli·§nixos-config·§aionsclubs 다섯이 있고
      §doomemacs-config는 비어 있다(2026-09-04 실측). 담당자 문서가 생긴 뒤에 쓴다.
- [ ] **(2026-09-04) 코드 실측 수치 하나가 뒤에 남아 있다** — `denote-export-config.el`
      `my/org-hugo--tag-pool-minimum` docstring의 "Measured pool size is 1,212 tags
      across 538 meta notes". 오늘 재보니 **538편 / 1,294 태그**다(`~/org/meta` 헤더
      15줄 스캔). 임계값 500은 그대로 유효하고 동작에 영향 없다. 코드 파일이라
      문서 레인에서 건드리지 않았다 — 고칠 때 **날짜를 같이 박는다**.
- [ ] **(2026-09-04) 같은 파일 § Section 1.7 주석의 섹션 태그 목록도 뒤에 남았다** —
      "`journal`, `notes`, `llmlog` and `monthly` have none and drop out on their own"
      인데 오늘 풀 실측으로는 `journal`과 `monthly`가 **풀 안에 있다**(그 사이 meta
      노트가 생겼다. 같은 파일 `my/denote-meta-tag-pool` docstring이 `monthly`·`weekly`
      건을 이미 적어 두고 있다). 동작에는 영향 없다 — 필터는 목록이 아니라 풀을
      본다. README는 2026-09-04 실측으로 고쳐 뒀고, 주석은 코드 파일이라 남겨 뒀다.
- [ ] **forge 인박스 며칠 써보기**: `SPC g i`. 갱신은 커서 둔 줄에서 `SPC g ' f f`
      (그 repo 전체) / `f t` (토픽 하나) / `r` (DB에서 다시 그리기, 네트워크 0).
      전체 갱신은 `M-x my/forge-pull-all` (6시간 staleness gate, `C-u`는 강제)이다.
      2026-09-12 lazy autoload 상태에서 `forge-sql`이 없던 결함은
      `lisp/project-config.el`의 entry-point `require 'forge`로 고쳤고, user daemon에서
      21개 pull queue·DB 갱신까지 확인했다.
- [ ] **repo 정리는 별도 레인**: junghan0611/agent-config#19 (비아카이브 390개 /
      21 GB, 포크 삭제 vs 아카이브 결정 대기). 여기서 아카이브하면 forge 인박스는
      `my/forge-seed-repositories` 재실행으로 자동으로 따라온다.
- [ ] **fix-bold 첫 dry-run**: `./run.sh fix-bold` → diff 검수 → y 시에만 apply.
      스코프 notes/bib/meta/botlog. journal 손대지 않음. org는 이미 커밋 베이스라인.
- [ ] **elfeed remember 한 번**: 요약 `z`는 2026-08-11에 실측으로 닫힘. show `q`는
      2026-08-23에 창까지 닫히게 고침. 남은 건 `a` → remember.org quote/note 확인.
- [ ] **org-element cache off 관찰**: `org-config.el` trial. 며칠 쓰며 파싱/강조/export
      이상 없으면 유지, 느려지면 되돌릴 후보로 남김.
- [ ] **31.1 상주 관찰**: 이관은 끝났다. 남은 건 쓰면서 걸리는 것 줍기 —
      export(`./run.sh export` → `verify` → `fix`), TTY 한글/클립보드, native-comp
      경고. 이상이 나오면 30.2로 되돌리는 게 아니라 그 자리를 고친다
      (AGENTS.md § Upstream stance).
- [ ] **`doom purge` 한 번**: `straight/{repos,build-30.2}` 에 30.2 잔재 + 이제
      안 쓰는 ELPA tramp 가 남아 있다. 30.2 빌드까지 같이 지우므로 되돌리기 비싸다 —
      31.1이 며칠 무사한 걸 본 뒤에 돌린다.

---

## 아카이브 — Neomacs 0.0.19 관측 (2026-09-26)

현재 설정과 검증은 [neomacs-config](https://github.com/junghan0611/neomacs-config) 소관이다. 아래 명령과 다음 회차 후보는 당시 기록이며 현재 실행 절차가 아니다. 삭제한 프로필·런처·측정은 [`v2026.11.25`](https://github.com/junghan0611/doomemacs-config/tree/v2026.11.25/neomacs)에 남아 있다.

### 2026-09-26 회차에서 끝난 것

- 핀 `bin/neomacs.sh:34` → **0.0.19**, AppImage 받음 (111M).
  런타임 확인: `Neomacs 0.0.19 / git b715d50bd / rustc 1.96.1`
- `--probe` 배치에 **`probe-real-org.el` 추가** — 지금까지 배열에 빠져 있어서 지난
  회차의 real-org 9 OK는 손으로 따로 돌린 값이었다 (`bin/neomacs.sh:91`)
- **GNU 배치 베이스라인은 한 명령으로 뽑힌다**: `NEOMACS_BIN=emacs ./bin/neomacs.sh --probe`.
  `--gnu --probe`를 고칠 필요가 없었다 — `resolve_runner`가 `NEOMACS_BIN`을 먼저 보는
  문이 이미 열려 있었다. 08-11에 "문서만 정정"으로 닫아둔 항목의 실제 답이다.
- 대조 실측: **Neomacs 0.0.19 = 64 OK / 1 FAIL**, GNU 31.1 = 전체 통과

### 갈라짐 현황

1. **`:nowait` TLS → ELPA — 닫혔다.** `[OK] TLS connect, :nowait t status=open tls=yes`,
   `package-refresh-contents` 508 packages, `#121 RESOLVED`. **실제 설치까지 확인** —
   `package-install 'rainbow-mode` → `.elc` + `.signed` (GPG 검증·바이트컴파일 통과).
2. **org 표 안 링크가 열 폭을 부풀림 — 살아있다.** 76자 vs GNU 51자, 0.0.13과 동일.
   upstream 미보고. 링크 있는 표를 건드리면 파일이 부풀어 다시 써진다.
3. **GUI 메뉴·커서 — 미판정.** upstream v18..v19에 같은 자리 커밋 있음
   (`3671f66b2` GL surface on resize, `879ac28bf` menu-bar geometry,
   `fd171c0db` menu Unicode geometry, `5aa0462e2` submenu compositor).
   **로그 대조는 판정이 아니다.**

부수 차이: native-comp 부재(설계), `gnutls-available-p` 목록이 짧음(ALPN·SNI 없음 —
지금은 차단 요인 아니지만 의존 코드는 갈라질 수 있는 자리).

### 하지 않은 것 / 다음 회차 후보

- **31.0.50 라벨 일괄 정정은 하지 않았다** (기존 항목 3의 제안). 그 값은 07-19 시점
  PATH Emacs의 버전 문자열이고, 31.1은 2026-08 이후 값이다. 과거 측정 라벨을 현재값으로
  덮으면 측정 기록이 아니게 된다. 대신 **새 회차를 31.1로 라벨해서 나란히** 뒀다.
  `probe-org-korean.el:135` / `probe-tls.el:84` / `CHANGELOG.md:321`의 07-19 라벨도
  그대로 둔다.
- treesit 문법 설치 — 막혔던 이유(TLS)가 사라졌다. 넣으면 하이라이트 붙음.
- 성능 비교 (8데몬 35분 export 벤치) — 미착수.
- Doom 부팅 — upstream이 CI에 Doom 설치·GUI boot parity를 넣었다(v0.0.19 노트).
  우리 판정 순서에서는 맨 마지막.
- **upstream PR·이슈 제출 안 한다** — 재현 케이스는 프로브에 박혀 있다.

### 히스토리 — 0.0.13 회차와 그 뒤 (2026-07-19 ~ 08-11)

### 갱신 (2026-07-26) — v0.0.14 나왔다. 커서 수정이 우리 관측과 정면으로 맞는다

**upstream v0.0.14** (2026-07-24, `v0.0.13...v0.0.14` = **166 커밋**). 우리 핀은
`bin/neomacs.sh:34` `NEOMACS_VERSION=0.0.13`, 로컬 AppImage도 0.0.13 (7/19 받은 것).

GLG 관측("화면 문제가 개선된 것 같다")을 커밋 로그로 대조한 결과 — **맞다.** 아래
셋이 우리가 적어둔 갈라짐 #3과 같은 자리를 만진다:

| commit | 날짜 | 내용 |
|---|---|---|
| `8390c982` | 07-22 | `fix(display): non-selected window cursor drawn one row too low (missing ascent)` |
| `85bc6928` | 07-23 | `fix(cursor): stop the cursor jumping to line 1 at the empty last line` |
| `fb946ed2` | 07-21 | `fix(frame): reserve menu+tool-bar height so the default GUI frame is 80x35` |

우리 기록은 *"커서 Y가 셀보다 17px 아래 (`cursor=(8.0,703.0)` vs `cell=(8.0,686.0)`)"* —
upstream이 고쳤다는 **"one row too low (missing ascent)"** 와 방향·성격이 일치한다.
ascent 누락이면 딱 한 행 높이만큼 아래로 밀린다. **다만 이건 로그 대조일 뿐이다.
판정은 여전히 GUI에서 사람이 두드리는 것** — 지난 회차가 남긴 교훈 그대로.

같이 들어온 것 중 우리 갈라짐과 겹치는 자리: `8f4bcf2b fix(treesit): honor Emacs
regexp syntax` (미착수 항목의 treesit), `119bde3e fix(display): honor stretch line
prefixes`, `09a90d0d fix(frame): seed GUI scroll-bar/fringe/border frame params like
GNU`, 그리고 `ci: test Doom installation compatibility (#165)` — upstream이 Doom
설치를 CI에 넣기 시작했다.

**다음 회차 할 일** (재검토일 2026-08-02이지만 v0.0.14가 이 정도면 앞당길 만하다.
Emacs 31 판올림 뒤 순서):
1. `./bin/neomacs.sh --fetch v0.0.14` + `bin/neomacs.sh:34` `NEOMACS_VERSION` 0.0.14로
2. `./bin/neomacs.sh --probe` + `--gnu --probe` — 대조표 갱신
3. **⚠ `--gnu` 베이스라인 라벨이 틀렸을 수 있다 (2026-07-26 확인)**. `bin/neomacs.sh:126`
   의 `--gnu`는 **PATH의 맨몸 `emacs`** 를 부르는데, 2026-09-02부터 PATH는
   `/etc/profiles/per-user/junghan/bin/emacs` = **31.1**이다 (실측). 기본 승격으로
   PATH와 flake channel이 같은 31.1로 모였으니, 라벨 정정은 이제 한 값으로 끝난다.
   그런데 `neomacs/README.md:48,52` + `probe/probe-org-korean.el:135` +
   `probe/probe-tls.el:84` + `CHANGELOG.md:51`은 전부 **"GNU Emacs 31.0.50"** 이라
   적혀 있다 — **어느 쪽과도 안 맞는다.** 다음 회차에 베이스라인을 어느 Emacs로
   고정할지부터 정하고(이제 사실상 31.1 하나다), 네
   자리 표기를 실측값으로 일괄 정정한다. 베이스라인이 흔들리면 "Neomacs 탓이냐 우리
   설정 탓이냐"를 가르는 `--gnu` 대조 자체가 무의미해진다.
4. **GUI 기동 후 GLG가 메뉴·커서 직접 확인** — 이게 판정 기준
5. 갈라짐 3건이 살아있는지 확인 (아래). 특히 #3 커서는 고쳐졌을 가능성이 높다
6. `neomacs/README.md` 측정 SSOT 갱신 (0.0.13 표 → 0.0.14 표, 회차 기록 유지)

**갈라짐 3건 (기록용, 제출하지 않음)**:

1. **#121의 뿌리는 `:nowait`** — 핸드셰이크는 6월 rustls facade로 이미 고쳐졌다.
   `(open-network-stream ... :type 'tls :nowait t)`가 TLS를 협상하지 않아 평문으로
   폴백 → 400 → ELPA 빈 archive. 이슈 본문의 "GnuTLS error"와 현재 실체가 다르다.
   재현: `./bin/neomacs.sh --probe tls`
2. **org 표 안의 링크가 열 폭을 부풀린다** (신규 발견, upstream 미보고).
   GNU는 `org-link-display-format` 폭(4칸), Neomacs는 원시 대괄호 29칸으로 열을 잡음.
   elisp 레벨 입력은 전부 동일 → `org-table-align` 내부 폭 계산 갈라짐.
   **실사용 주의**: 링크 있는 표를 건드리면 파일이 부풀어 다시 써진다.
   재현: `./bin/neomacs.sh --probe org-korean`

3. **GUI 메뉴 흔들림** (GLG 관측, 실사용 차단 요인). 로그 쪽 관측은 wgpu
   `cursor_glyph_mismatch` 대량 발생 — 커서 Y가 셀보다 17px 아래
   (`cursor=(8.0,703.0)` vs `cell=(8.0,686.0)`). 같은 렌더러 계열인지는 미확정.
   → **v0.0.14 수정 후보 있음** (`8390c982` / `85bc6928` / `fb946ed2`, 위 갱신 참조).
   재측정 때 이 항목부터 본다.

**하지 않기로 한 것**: upstream PR·이슈 제출. 재현 케이스는 프로브에 박혀 있으니
필요해지면 그때 꺼낸다. 에이전트가 먼저 제안하지 않는다.

**미착수 (다음 회차 이후)**:
- treesit 문법 미설치 (다운로드에 TLS 필요). 시스템에서 넣으면 하이라이트 붙음.
- 성능 비교 — 8데몬 35분 export 벤치마크 대조는 아직. 7월 concurrent GC
  (SATB, arena pages, TSan 게이트)로 비교 근거는 생겼다.

리서치 노트: Denote `20260209T123532` 회차 `2026-07-19`.

---

## 🔴 감시 — Doom `map!` 키바인딩 재편, 흔들림 계속될 것 (2026-07-12)

**상태**: 우리 쪽 대응 완료 (`v2026.7.12`). 하지만 **상류가 아직 움직이는 중**이라
`./run.sh G` 할 때마다 또 조용히 깨질 수 있다. 지금은 **버티며 지켜보는 레인**이다.

배경·규약: `CHANGELOG.md` `v2026.7.12`, `AGENTS.md` § map! prefix 규약.
한 줄 요약: Doom이 `map!`에서 general.el을 걷어내(`de2a3364a`) 설명 붙은 `:prefix`가
라벨 no-op에서 **keymap 바인딩**으로 바뀌었고, 우리 leader가 통째로 무너졌었다.

**왜 계속 흔들리나**: Henrik이 `de2a3364a` 커밋 메시지에서 후속을 예고했다 —
*"A follow up commit will be made to doomemacs/modules to use the new format and
remove which-key boilerplate."* 즉 **Doom 모듈 쪽 leader 그룹 정의가 또 바뀐다.**
`doom-leader-*-map`의 이름/구성이 움직이면 우리가 얹는 자리도 흔들린다.

**대응 루틴 (`./run.sh G` 뒤에 매번)**:

```bash
./tests/run-tests.sh                      # lint — 이름 붙은 prefix 재발 차단
# Emacs 재시작 후, 한 줄 진단:
emacsclient -s user -e '(eq (lookup-key doom-leader-map "f") doom-leader-file-map)'
#   t   → 정상 (Doom 맵 본체에 얹혀 있음)
#   nil → 또 덮였다. AGENTS.md § map! prefix 규약부터 읽고 조사
```

- [ ] **감시**: `git -C ~/doomemacs log --oneline <last>..HEAD -- modules/doom/compat/+keybinds.el lisp/doom-keybinds.el` —
      이 두 파일이 움직이면 그날은 키바인딩을 의심한다.
- [ ] **재검토 2026-07-26 (2주)**: 그때도 `(:prefix (KEY . DESC))`가 기존 keymap을
      재사용하지 않고 파괴하면 → **그때 PR 검토**. `make-sparse-keymap`을 새로 만드는
      대신 그 키에 이미 keymap이 있으면 재사용하면 되는, 작은 수정이다. 재현 사례는
      우리 손에 있다. **단, 가는 건 GLG가 부를 때만** — 에이전트가 먼저 제안하지 않는다
      (AGENTS.md § upstream 대응 원칙).

## ghostel — 공식 :term 모듈 이관 완료 (v2026.7.7), 남은 트랙만 (2026-07-07)

이관·fork 은퇴 상세는 `CHANGELOG.md` `v2026.7.7` 참조. 불변식 하나만: `packages.el`의
`(unpin! ghostel evil-ghostel)`로 dakra/main 추적 (공식 모듈은 stale SHA pin = Doom 재현성 정책).
override 레이어는 `lisp/term-config.el`, 근거 SSOT는 packages.el 주석. 설계 아카이브는 아래
`## ghostel 한글 IME PR #343`.

- [ ] **reshow `number-or-marker-p nil` (한글과 별개)**: `my/ghostel-toggle` 재토글 시
      `my/ghostel--enter-insert` → `evil-ghostel--insert-state-entry` 커서 동기화가 재등장
      타이밍에 `ghostel--cursor-pos`/viewport-row nil 참조. 원인 후보 `3431d79`/`adac637`.
      급하면 `term-config.el`의 `my/ghostel--enter-insert` 호출 2곳 주석. **evil-ghostel 0.41
      이관 후 재현되는지 재확인 필요** — 최신 버전에서 고쳐졌을 수 있음.

## 🟢 NEW — export-side frontmatter enrichment: 패키지 메타데이터 → md frontmatter 다리 (2026-06-29)

**한 줄**: 이맥스 패키지(denote/citar-denote/vc 등)가 **이미 구조적으로 들고 있는
메타데이터**를 ox-hugo export 산출물 md frontmatter로 흘려보내는 **다리(bridge)**를
export 파이프라인에 만든다. 단발 기능이 아니라 **반복 패턴** — 오늘 reference가 첫 사례,
git commit이 둘째. 앞으로 같은 틀로 늘어난다.

**설계 원칙 (GLG 명시, 이게 SSOT)**:
1. **날것 코드 금지, 구루 패키지 활용.** denote는 org 전용이 아니라 md(yaml/toml)
   frontmatter 포맷까지 추상화해뒀다(`citar-denote-file-types`). 이런 추상화를 직접
   재발명하지 말고 **그 위에 다리만 놓는다.** 패키지를 쓸수록 장기적으로 유연해진다.
2. **유연함이 코드에 드러나야 한다.** GLG가 원하는 방향 자체가 유연함이라, 코드가
   날것으로 가면 그 유연함이 사라진다. 패키지 경유 = 유연함이 구조로 보임.
3. **GLG가 도메인 정보를 준다.** 우리가 전부 파악하는 게 아니라, GLG가 어느 패키지·어느
   필드를 쓰는지 알려준다(오늘 대화처럼). 모르면 묻는다, 새로 만들지 않는다.
4. export 주입 지점은 `bin/denote-export.el` — 헤드리스 데몬이 export-config를 로드하니
   citar/citar-denote가 메모리에 떠 있다. post-export 블록(`date:` 박는 517-536) 옆이
   1차 후보. (pre-export `#+hugo_custom_front_matter:` 합성은 중첩 배열에 취약 → 비권장.)

**사례 1 — `#+reference:` → frontmatter → notes JSON-LD `citation` (footprints AEO)**:
- 배경: notes(v4) 담당이 넘긴 건. `#+reference:`(citar-denote 필드, citekey 보관)가 org
  1086 노트에 있으나 export md frontmatter엔 0건. ox-hugo는 이 키를 모르니 drop(의도적
  아님, 매핑 부재). notes Head.tsx는 frontmatter 데이터로 JSON-LD `citation` 배열을 짜려는데
  소스가 없음.
- 확정 사실: `#+reference:`는 **citar-denote 필드**(`citar-denote.el:157` `:reference-format`),
  ox-hugo 키워드 아님. 본문 BIBLIOGRAPHY(`csl-bib-body`)는 `[cite:@]`+`#+print_bibliography:`가
  만드는 **별개 본문 HTML 층** — frontmatter JSON-LD와 무관. footprints JSON-LD는 ox-hugo
  표준 경로로 못 얻음 → **frontmatter 주입이 유일 경로.**
- 재료(이미 있음): `citar-denote--retrieve-references(file)`(추출), `--generate-title`/
  `--format-author-editor`(메타 포맷), citar 메모리에서 citekey→{title,url} 해소(샘플 전부
  bib에 title+url 보유: `web-emacsageai`→"Emacs in the age of AI"+url 등).
- **스키마 확정 (notes + GPT + dexport 3자 합의)**: `refs: [{key*, title*, url, author, year, doi}]`
  (`*`필수). schema.org 매핑 url→url / author→author / year→datePublished / doi→identifier.
  bare citekey는 노이즈라 제외. **orphan(bib 미해소)·title 없음 = skip** — bare key가 public
  frontmatter에 절대 안 닿음. notes-side 수신부는 ~20줄(`{title,url}`→`citation`).
- **orphan 측정 (2026-06-29, config-bibfiles 8 .bib 대상)**: 1086 노트 / 고유 citekey 2271 /
  **해소 2247 (98.9%) / orphan 24 (1.1%)**. orphan 성격: 한글 청구기호, bib 미등록 도서, 끝에
  `:` 붙은 파싱 아티팩트. → **skip 정책 확정, 커버리지 98.9%면 충분.** (측정 명령은 커밋 로그
  `202c187` 이후 세션 기록 참조 — grep `^#+reference:` ~/org vs `@type{key,` bib 키 comm.)
- **vanilla core 완료**: `lisp/denote-export-refs.el` 순수 레이어 — `split`(order-preserving
  dedupe 포함) / `in-string` / `resolve` + `tests/fixtures/refs/`(가든 비의존 org 3 +
  sample.bib) + ERT 10개 green. **GPT 검수 통과**(byte-compile clean, nit 2개 — dedupe +
  `(require 'subr-x)` 명시 — 반영). 데이터 파이프라인은 재현 가능하게 고정. 남은 건 glue.

**사례 2 — git commit SHA → frontmatter (deprecated 감안 메타)**:
- 목적: "이 문서는 어느 리포의 어느 내용을 언제 수정한 것"인지 보이게. 문서는 다 deprecated된
  코드의 표현이므로 **그걸 감안하고 보라**는 메타 신호. 독자(사람+LLM)가 시점 기준을 알게.
- **①/② 의미 분리 확정 (GPT 제안·채택)** — 둘은 다른 신호라 스키마/lane을 가른다:
  - **① `doc_revision`**: 노트 파일(`~/sync/org`) 자체 마지막 커밋 = "문서 언제 손질됨"
    (freshness/provenance, schema.org `dateModified`). `vc-git` 파일 단위, 구현 쉬움.
  - **② `based_on`**: 노트가 가리키는 코드 리포(`~/repos/gh/...`) 커밋 = "어떤 코드 상태를
    설명" (deprecated 경고 본뜻, schema.org `isBasedOn`). 링크 파싱 필요, 무거움. 별도 lane.
  - notes JSON-LD에서 **②만 `isBasedOn`**, ①은 dateModified/freshness.
- 패키지: `vc.el`/`vc-git`이 1순위 (날것 shell git 금지).
- **미결: ① phase 0로 먼저냐 ② 본격이냐 — GLG 우선순위 입력 대기.**

**다음 한 걸음 (사례1 glue — vanilla core는 끝)**:
- [x] frontmatter 스키마 확정 — `refs:[{key*,title*,url,author,year,doi}]`
- [x] orphan 측정 — 98.9% 해소 / 1.1% orphan → skip 확정
- [x] vanilla core + 가든 비의존 테스트 (커밋 `202c187`)
- [ ] **glue 결선** (`bin/denote-export.el` / `denote-export-config.el`):
      ① citar-denote private API(`--retrieve-references`)를 **한 wrapper에 감싸** 호출
         (패키지 변경 시 한 군데만 고침 — GPT 지적).
      ② citar로 bib-index 공급 → `my/denote-export-refs-resolve`.
      ③ `yaml-encode`로 nested YAML 직렬화 (손으로 만들지 말 것 — GPT 지적).
      ④ `denote-export--enrich-frontmatter`로 post-export 주입(`date:` 블록 옆). **idempotent
         필수** — 재export 시 기존 `refs:` 블록 replace, 중복 삽입 금지 (GPT 지적, `date:`의
         "if not present" 패턴 동일).
      ⑤ batch summary 로그: `refs: N resolved, M unresolved`.
- [ ] PoC 1개 파일 export로 frontmatter 실증 → notes에 스키마 확정 통지
- [ ] notes-side 수신부(Head.tsx JSON-LD `citation`) — 통지 후 동결 해제
- [ ] 사례 2: git commit — GLG ①/② 우선순위 입력 후 설계 (별도 lane 분리)
- [ ] 다리 추상화: 사례 둘로 패턴 보이면 공통 enrich 훅 추출. 조급한 API 금지(AGENTS.md).

**협업**: notes(v4) Claude `@~/repos/gh/notes` (`20260629T111227-928e32`) + GPT
(`20260629T121901-98740b` @ this repo). 이 lane이 설계 SSOT. notes-side는 스키마 확정 통지
전까지 코드 동결(합의됨). 스키마/orphan/idempotent 합의 완료 — 남은 건 glue 구현 + PoC.

## TOP — lisp/ 리팩터 후속 큐: vanilla-first + export 정리 (2026-06-09)

**현재 원칙**: 처리 완료된 작업은 `CHANGELOG.md`로 이동한다. NEXT는 다음에 할 일만
남긴다. 상세 완료 로그는 `CHANGELOG.md`의 다음 릴리스 섹션을 본다.

**가이딩 센터**:
1. **로직은 vanilla**: `emacs -Q`에서 도는 함수 = Doom 의존 없는 로직 =
   패키지 추출 가능 = agent-server 재사용 가능. Doom 매크로(`map!`/`after!`/
   `use-package!`)는 glue·keybinding·package setup에 둔다.
2. **테스트가 게이트**: Tier A 리팩터 전 characterization test로 현재 동작을
   고정한다. `tests/run-tests.sh`는 `emacs -Q` ERT runner다.
3. **export는 리팩터 전 분류부터**: 가든 export는 live 인프라다. 호출 그래프와
   4분류를 먼저 문서화하고, 동작 보존 테스트 없이는 핵심 로직을 건드리지 않는다.

**lisp/ vs modules/ 판단**:
- 지금 목표는 `lisp/`를 Doom module처럼 정돈하는 것이다. 전부 `modules/`로 옮기지
  않는다. `lisp/`는 개인 `$DOOMDIR` concern 분리 자리이고, `modules/`는 켜고 끌 수
  있는 Doom module로 승격할 때만 쓴다.
- module 후보 조건: `doom!`에서 opt-in/out 가능, `packages.el`/`config.el`/
  `autoload/`/`doctor.el` 경계가 의미 있음, 다른 Doom 사용자도 쓸 수 있음,
  package dependency를 module 단위로 관리할 가치가 있음.
- 특히 `workflow-shared.el`, `denote-export-config.el`처럼 headless daemon
  (`bin/agent-server.el`, `bin/denote-export.el`)도 직접 로드하는 파일은 바로
  `modules/`로 옮기면 위험하다. 먼저 vanilla core와 Doom glue를 분리한다.
- `modules/.gitkeep`는 빈 사용자 module 디렉토리 보존용이다. Doom 2026-06-09
  구조 변경 후 `doom doctor`가 `$DOOMDIR/modules` 존재를 기대하므로 유지한다.

**다음 한 걸음** (우선순위):

- [ ] **stale reference 정정 — 함수라 보류**: `my/update-dblock-export-garden-all-parallel`
      (`denote-export-config.el:970`)이 존재하지 않는 `bin/denote-export-parallel.sh`
      를 찾음 → sequential fallback. interactive M-x surface. 제거 vs `run.sh export`
      위임 vs `.py` 경로 교정 중 GLG 결정 후 손댐. docstring의 옛 경로/`clean-run.sh`
      참조도 같이 정리.
- [ ] **`test-denote-export.el` 잔여 정리**: Tier 결정은 끝남 — 선택 B(Tier C)로
      `tests/test-hugo-tag-filter.el`이 straight build를 `load-path`에 올리고
      `skip-unless`로 가드, 기존 runner 안에서 돈다 (v2026.7.9). 남은 것은
      상단의 `../+denote-export.el` 로드 시도 블록: 그 파일은 없고 이제 모듈이
      실제로 로드되므로 warning만 찍는 죽은 코드. 제거 vs 유지 GLG 결정.
- [ ] **가이드 노트 Architecture 섹션 갱신**: `20251221T120044`의 옛 v2.0 서술이
      stale (`denote-export.sh` 진입, `lisp/denote-export.el` 오기, `docs/` 위치,
      mermaid run.sh 미언급). 새 헤딩1 호출 그래프와 일치하게 정정.
- [ ] **`denote-export-config.el` 함수별 live/dead 전수 분석**: 위 분류가 끝난 뒤.
      1045줄 8섹션 중 어디부터 볼지 GLG 지정. read-only 리스트 먼저, 제거는 별도.
- [ ] **다음 Tier A 표본 확산**: `denote-functions.el`(45/0) 순수함수 triage →
      characterization test. `tests/test-andenken.el` 문체를 기준으로 한다.
- [ ] **옵션**: andenken 소규모 리팩터 (`--search-sessions-window`의 `cl-loop` →
      `seq-map-indexed`)는 green 하에만. 백엔드 2e(`--view session`)가 더 큰 가치.

## 🟡 telega `telega-server-libs-prefix` — 버전순이 아니라 해시순으로 고르고 있다 (2026-07-28)

**지금은 정상 동작한다. 급하지 않다.** 다만 다음 tdlib 범프에서 조용히 틀릴 자리라 남긴다.

**배경**: telega.el master가 `0.8.660`으로 올라가며 `telega-tdlib-min-version`을
**1.8.66**으로 올렸다. nixos-26.05는 1.8.65에서 멈춰 있어 unstable 오버레이로
넘겼다 (nixos-config `c7cd5c8` — `nixpkgs-unstable` input + tdlib 단일 오버레이,
x86_64/aarch64 둘 다 캐시 hit). rebuild → `telega-server` 재빌드까지 끝났고
`ldd`가 `…-tdlib-1.8.66/lib/libtdjson.so.1.8.66`을 문다.

**문제 자리** — `lisp/ai-bot-config.el:32-37`:

```elisp
(car (last (sort (seq-filter #'file-directory-p
                             (file-expand-wildcards "/nix/store/*-tdlib-*"))
                 #'string<)))
```

주석은 "버전순 정렬"이라고 하지만 `string<`가 비교하는 건 `/nix/store/` 바로 뒤의
**해시**다 (`/nix/store/<hash>-tdlib-<ver>`). 버전은 뒤에 있어서 정렬에 거의 영향이 없다.
지금 store 상태:

```
k2ghxd12…-tdlib-1.8.65
r2i45ly1…-tdlib-1.8.63
vqbkpqkr…-tdlib-1.8.63
z3fjcpgm…-tdlib-1.8.66   ← 우연히 해시가 z… 라 꼴찌 = 선택됨 ✓
```

즉 **이번에 맞은 건 운이다.** 다음 tdlib 해시가 `a…`로 시작하면 옛 버전을 계속 물고,
증상은 min-version 에러로만 나타나 원인이 안 보인다. 화석(1.8.63 둘, 1.8.65)이 계속
후보에 끼고 GC 여부에 따라 목록이 또 달라지는 것도 같은 뿌리.

**교체안** — store를 스캔하지 말고 nix가 *지금 선언한* 그 tdlib을 프로필 심볼릭으로
역추적한다. 값 검증 완료 (`readlink -f` → `…-tdlib-1.8.66/lib/libtdjson.so.1.8.66`):

```elisp
;; NixOS: 선언된 tdlib을 프로필 심볼릭으로 역추적 (store 스캔·버전 추측 없음)
(setq telega-server-libs-prefix
      (let ((so "/etc/profiles/per-user/junghan/lib/libtdjson.so"))
        (when (file-exists-p so)
          (directory-file-name
           (file-name-directory
            (directory-file-name
             (file-name-directory (file-truename so))))))))
```

GC로 화석이 사라져도 프로필이 붙잡은 경로라 안전하고, rebuild 하는 순간 새 버전을 가리킨다.

- [ ] 위 교체 적용 + `M-x telega-server-build` 후 `ldd ~/.telega/telega-server | grep tdjson`으로
      확인. 실패해도 되돌리기는 한 줄.

**참고 — `LIBS_PREFIX`를 프로필 루트로 주면 안 된다.** `telega.el/server/Makefile`은
`LIBS_PREFIX` 미설정일 때만 `pkg-config --cflags/--libs tdjson`으로 떨어지는데,
`PKG_CONFIG_PATH`가 셸에도 Emacs 데몬 환경에도 없어서 그 분기는 `No package 'tdjson'`으로
죽는다. 그렇다고 `LIBS_PREFIX=/etc/profiles/per-user/junghan`도 안 된다 — home-manager가
`lib/`와 `lib/pkgconfig/`는 링크하지만 **`include/`는 비워둬서** 헤더를 못 찾는다.
store prefix를 직접 주는 현재 방식이 맞고, 위 교체는 그 *구하는 법*만 고친다.

---

## telega `messageRichMessage` 렌더러 — telega/tdlib 버전업 시 주기 점검 (2026-06-18)

**상태**: ✅ 적용·live 검증 완료. **이건 깨지기 쉽다 — telega가 따라잡으면 점검·제거 대상.**

**갱신 (2026-06-22, tdlib 1.8.65)**: 순수 직렬화기를 `lisp/telega-rich-md.el`로
추출(`emacs -Q` 독립), advice/insert glue만 `ai-bot-config.el`에 남김. 회귀선 =
`tests/fixtures/rich/` **Txx 매트릭스**(실측 1.8.65 payload + golden, SSOT=MATRIX.org)
+ `tests/test-telega-rich.el`(`run-tests.sh` 자동 편입, 15/15). 갭이던 T07(sup/sub
→ 유니코드 `²`/`₂`)·T08(mark → `==..==`+face) 메움. **남은 비-✅: T13 각주·T14 수식
둘뿐, 둘 다 OpenClaw 봇쪽**(T14는 `$E`→`richTextCashtag` 봇 오파싱). draftMessage
신규 스키마 shim도 추가(root 목록 PP crash 우회). fixture 재캡처는 **user 소켓**
telega에서. (commits fc6d0ec, fe0745b)

**왜 만들었나**: TDLib 1.8.64가 리치 포맷 텍스트 메시지를 신규 content 타입
`messageRichMessage`(`message:richMessage`, `blocks:vector<PageBlock>`)로 보낸다.
telega.el은 아직 이 타입 렌더러가 없어 `telega-ins--content` pcase fallback이
`<TODO: messageRichMessage>`만 찍고, 봇(OpenClaw/Gemini) 메시지가 전부 깨졌다.
(telegram-desktop은 아예 표시조차 안 함 — 미지원.) 우리가 직접 markdown 소스
텍스트로 직렬화해 렌더.

**구현 요약** (모두 `lisp/ai-bot-config.el`):
- `my/telega-ins--content-rich-a` — `telega-ins--content`에 `:around` advice, content가
  `messageRichMessage`일 때만 가로채고 나머지는 원본 위임. (advice-add는 멱등)
- `my/telega--rich-rt->md` / `--rich-pb->md` / `--rich-blocks->md` — RichText/PageBlock을
  **markdown 소스 문자열로 직렬화**. 헤딩 `#`×size(1-6), 문단 사이 빈 줄, `**bold**`
  `*italic*` `` `code` `` `~~strike~~`(face 합성), `[text](url)`, `> ` 인용, `- `/`1.` 리스트,
  코드블록 펜스, `| | |` 테이블. WYSIWYG 아님 — 복사·에이전트 프롬프트용.
- 직렬화기는 전부 `cl-case (t)`로 **total** → 미지 타입도 inner text로 degrade, **절대
  에러 안 던짐**. (telega의 `telega-webpage--ins-pb`/`--ins-rt`는 `cl-ecase`라 신규
  타입에서 throw하고 root PP `telega-root--chat-known-pp`까지 깨뜨림 → 그래서 재사용 안 함.)

**버전업 시 점검 우선순위** (telega `git pull` 또는 tdlib 업그레이드 후):
1. **telega가 `messageRichMessage`를 지원하기 시작했나** — `grep -rn messageRichMessage`
   on telega.el 소스. 지원되면 **우리 블록(advice + 직렬화기 5개) 통째 제거** 후 telega
   기본 렌더와 비교. 이게 1순위 제거 트리거.
2. **PageBlock/RichText 필드 rename 추가** — 우리가 잡은 것: `pageBlockBlockQuote`
   `text→blocks`, `pageBlockListItem`/`pageBlockDetails` `page_blocks→blocks`. tdlib
   `td_api.tl`에서 컨테이너 블록 필드가 또 바뀌면 `--rich-pb->md`의 `(or :blocks
   :page_blocks)` 자리 갱신.
3. **신규 블록/리치텍스트 타입** — total fallback이 텍스트로는 잡아주지만 전용 렌더가
   필요한 게 생기면(`pageBlockTable` 류) `--rich-pb->md`/`--rich-rt->md`에 케이스 추가.
   확인: `td_api.tl`의 `= PageBlock;` / `= RichText;` 목록 vs 우리 cl-case.
4. **링크 클릭 복원(옵션)** — 현재 링크는 `[text](url)` **소스 텍스트**(클릭 불가).
   원하면 markdown-mode 류 font-lock으로 색만 입혀 클릭 살리는 follow-up.

**재현/검증**: live `user` Emacs에 파일 defun들을 재평가 → 가짜 `messageRichMessage`
plist를 `telega-ins--content`로 통과시켜 출력 확인. 실측 트리거: OpenClaw/Gemini 봇이
헤딩·리스트·테이블·코드블록 섞인 메시지를 보낼 때.

## ghostel 한글 IME PR #343 — 설계 SSOT (아카이브, PR #510으로 계승·머지됨) (2026-05-29)

> **SUPERSEDED (2026-07-07)**: 이 #343 트랙은 후속 PR **#510**으로 재작성되어 `dakra/ghostel main`에
> 머지됨(위 RECENT 참조). 아래는 설계 SSOT·재현 명령·리뷰 히스토리 **아카이브** — reshow 버그 대응 등에서
> 참조용으로만 보존한다. 활성 작업 아님.

**상태(당시)**: ✅ **PR 발송 완료.** 재작성 → 단일 커밋 → force-push → 답글 → 닷파일 복원/검증 전부 끝. 이제 dakra/emil-e 리뷰만 기다림. 공이 메인테이너에게.

- **PR #343**: https://github.com/dakra/ghostel/pull/343 (OPEN, draft)
- **발송 커밋**: `2a9fd7d Add ghostel-ime-mode for Emacs Lisp input methods` — `fix/korean-ime-commit` 에 force-push (main=d3e3072 위 1 commit). 작업 브랜치 `feat/emacs-lisp-ime` 도 같은 커밋.
- **답글**: https://github.com/dakra/ghostel/pull/343#issuecomment-4571986049 (rewrite 요약 — 분리/minor-mode/comment trim/native drop/테스트 + pi·Claude Code daily-driver 확인)
- **검증**: `make byte-compile lint test` 전부 RC=0 (test-native 의 `ghostel-test-shell-integration` 만 환경실패 = NixOS `/bin/zsh` 부재, main 동일·무관). ime ert 8개 통과. **라이브 실측 통과** (pi + Claude Code streaming 중 한글 입력 정상).
- **닷파일**: `packages.el` github recipe(`:branch fix/korean-ime-commit`)로 복원 + `doom sync` (repos/ghostel @ 2a9fd7d, ghostel-ime.elc 빌드, terminfo 경고 해소). `term-config.el` `:hook (ghostel-mode . ghostel-ime-mode)` 영구 유지. (commit `f703f43`)

### 다음 한 걸음 (리뷰 응답)

- 메인테이너가 **변경 요청** 하면 → `feat/emacs-lisp-ime` 에서 수정 → 단일 커밋 유지 → `fix/korean-ime-commit` 에 force-push (같은 흐름).
- **머지되면** → `packages.el` 을 upstream `dakra/ghostel` recipe 로 전환할지 결정 (우리 fork patch 불요해짐). fork 운용 종료 판단.
- **거절(don't merge)** 이면 → fork `fix/korean-ime-commit` 유지, upstream merge 시 rebase 점검 (아래 "upstream 회귀 시 점검 우선순위").

### 설계 SSOT (회귀/리뷰 대응 시 참조)

- core 변경은 `ghostel.el` 단 하나 (+25/-1): `defcustom ghostel-inhibit-redraw-functions` (abnormal hook) + helper `ghostel--maybe-defer-redraw` + `ghostel--delayed-redraw` 진입에 한 줄 게이트. core 는 IME 를 전혀 모름.
- `ghostel-ime.el` (신규 170줄): opt-in `ghostel-ime-mode` minor-mode. commit-forward wrap + `ghostel-ime-lisp-composing-p` (quail-overlay) + install/uninstall + `--reassert` (post-command-hook depth 90, 외부 IM/state manager 자가복구) + `list` sentinel 가드.
- `test/ghostel-ime-test.el` (신규 217줄): ert 8개 (defer / mode wiring / list guard / reactivation / external-reset reassert / CJK 한·あ·中 / quail / native mode-switch 생존).
- 메인테이너 피드백 매핑: dakra "1 redraw line + 분리 + 루트 add-hook 금지 + minor-mode" / emil-e "terminal-live-p 류로 흡수 + comment trim" → 전부 충족. native module fallback 은 main 이 이미 `ghostel--load-module` user-error abort 로 동등 → drop.
- 견고성 버그 2개 (dogfooding): `list` sentinel 캡처 회피 / 외부 IM 매니저(evil 등) 우회 시 post-command reassert. 둘 다 ert 커버. evil 비종속 self-healing.
- GPT 자산 백업: `~/.local/state/ghostel-ime-wip/` (ghostel-ime.el 원본 + diff).
- 재현 명령: `cd ~/repos/gh/ghostel && make byte-compile lint test` + ime ert `emacs --batch -Q -L lisp -L test -l ert -l test/ghostel-test-helpers.el -l test/ghostel-ime-test.el --eval "(ert-run-tests-batch-and-exit t)"`.

---

### Upstream PR (2026-05-28)

- **PR URL**: https://github.com/dakra/ghostel/pull/343
- **Branch**: `junghan0611/ghostel @ fix/korean-ime-commit` → `dakra/ghostel main`
- **State**: OPEN, draft, mergeable (충돌 없음 — 0.30.0 + 118 commit churn 통과)
- **Title**: `[Draft] Forward IME-committed text and guard redraws during composition (CJK lisp IME)`

#### PR body — English original submitted

```markdown
Hi @dakra,

Before anything else — **thank you for ghostel**. This project is genuinely precious to me, and I mean that.

## A bit about who I am

I'm a Doom Emacs user and a CJK (Korean — Hangul) speaker, and I work daily in **both GUI Emacs and `-nw` (terminal) Emacs**. The `-nw` path matters to me as much as the GUI path. For years, getting Korean IME to behave reliably inside terminal-style buffers inside Emacs has been a constant low-grade pain. ghostel solved enough of that — and was clean enough underneath — that I rebuilt my terminal workflow around it.

I'm also a ghostty user, and honestly: I had been quietly thinking I might have to attempt this kind of project myself at some point. I'm very glad someone with your skill level got there first and built it properly. Truly grateful.

## How I use ghostel

- Doom Emacs config: https://github.com/junghan0611/doomemacs-config
- The exact ghostel setup I daily-drive (single SSOT for GUI + `-nw`): https://github.com/junghan0611/doomemacs-config/blob/main/lisp/term-config.el
- Main workload inside ghostel buffers: [`pi`](https://github.com/junghan0611/pi-shell-acp) (an ACP-based agent harness I develop) and Claude Code. Both are heavy streaming TUIs that emit small PTY chunks at high frequency — which turns out to be the exact race-condition trigger this PR addresses.
- Korean input method: `hangul2-input-method` via Emacs' built-in `quail`.

## What this PR proposes

Two related changes, ~170 lines total, **all in `lisp/ghostel.el`**, **zero native zig changes**.

### 1. Forward IME-committed text to PTY for Emacs input methods

Some Emacs input methods commit text by directly inserting into the buffer (`hangul-insert-character` → `(self-insert-command 1)` as a *function call* with `last-command-event` bound) instead of returning events from `input-method-function`. A function call bypasses `[remap self-insert-command]`, so the character lands in the ghostel buffer but is never sent to the PTY — the next redraw erases it.

Fix: locally wrap `input-method-function` in ghostel buffers. Around the original IME call, observe whether point advanced; if so the IME committed text by buffer insertion. Capture that text, delete it from the buffer, and forward it to the PTY as UTF-8. The shell echoes it back through the normal redraw path, so the buffer ends up consistent without racing the redraw. IMEs that already return events (most quail packages) pass straight through. Restricted to PTY-forwarding modes (semi-char, char); line mode untouched.

### 2. Guard `ghostel--redraw` against running mid-composition

When a TUI streams output via ~256B PTY chunks while the user composes Korean via `hangul2-input-method`, syllables vanish — or 30+ byte chaos sequences (literally like `자갈ㅓㅏㅓㅏㅏㅏㅓㅏㅓㅏㅓ`) get forwarded to the PTY.

Race: `hangul2-input-method` runs a `read-key-sequence` loop inside the IME wrapper, using the ghostel buffer as a scratch area; each key mutates the buffer via `hangul-insert-character` → `self-insert-command`. In parallel, agent output triggers `ghostel--filter`'s immediate-redraw path, which calls `ghostel--delayed-redraw` synchronously; that body invokes the native `ghostel--redraw` to erase + reinsert the buffer from libghostty's VT grid. `quail-overlay` markers get invalidated mid-loop while `inhibit-modification-hooks t` silences quail's notifications, and the wrapper's `buffer-substring` then captures stale text.

Existing limit: `ghostel--active-preedit-overlay` only tracks `x-preedit-overlay` / `pgtk-preedit-overlay` — GUI native IME. Emacs-lisp IMEs (`quail-overlay` family: hangul, anthy, …) were never in scope; `--capture-preedit-state` / `--restore-preedit-state` don't see them.

Fix: a small predicate `ghostel--ime-lisp-composing-p` (a dynamic flag set by the IME wrapper + a live `quail-overlay` check) guards every code path that can end in `ghostel--redraw` rewriting the buffer:

- The sync immediate-redraw branch in `ghostel--filter` — falls through to the bulk path during composition.
- The body of `ghostel--delayed-redraw` — split into `ghostel--delayed-redraw-body`, with the guard living in the renamed wrapper. Catches every caller (theme sync, PTY filter immediate path, PTY filter bulk timer, `M-x ghostel-force-redraw`, window resize) in one place.

**GUI native IME streaming behavior is intentionally unchanged** — the predicate excludes `x-preedit-overlay` / `pgtk-preedit-overlay`. Line mode is unaffected. While the symptom that surfaced this is Korean hangul, the fix uses `quail-overlay` (Emacs core), so it generalizes to **any lisp IME** — Japanese anthy, Chinese, …

Detailed race-window analysis, invariant, and refactor guidance for future-you are documented inline as commentary blocks (the `;; Lisp IME composition guard` section).

## Why this is a draft

I don't send PRs the moment I write something. I keep the patch on a fork branch, pull upstream into it on a regular cadence, and use the result as my daily driver — that's how I shake bugs out. ghostel is your main project; it deserves to be treated that way.

By now this series has survived **two upstream merges including the v0.30.0 release plus 118 commits**, including refactors that touched the exact same area (`9ff243f Centralize ghostel buffer terminal initialization`, `22e535a Break out invalidation logic out of redraw`) — with no merge conflicts and no behavioral regressions in daily use. That gives me reasonable confidence the placement is structural rather than coincidental.

That said, it stays as a **draft** until you weigh in. Things I'd love your judgement on:

- **Filesystem layout** — keep inline in `lisp/ghostel.el`, or move to a new `lisp/ghostel-ime.el`. I left it inline because every call site lives in `ghostel.el`, but I have no strong preference.
- **Squash policy** — currently 6 commits, preserving the diagnostic narrative (each commit body reads like a small race-condition write-up). Happy to fold into ~3 if you prefer fewer, larger commits.
- **Commentary tone** — I included a lot of "if upstream restructures X, the guard's intent is …" notes inside the file. Useful, or noise?
- **Tests** — the race is concurrent (PTY stream vs. IME compose loop), so I documented it as a commentary block rather than as ert. I can take a swing at a hypothesis-style test if you'd want one before merge.
- **Don't merge?** — entirely fine. Please just say so and I'll keep it on my fork. The main reason I opened the PR at all is so other CJK users running streaming TUI agents inside ghostel can find this.

## Branch / commits

- Fork & branch: [`junghan0611/ghostel` `fix/korean-ime-commit`](https://github.com/junghan0611/ghostel/tree/fix/korean-ime-commit)
- Foundation: `8d3320d Forward IME-committed text to PTY for Emacs input methods` (2026-05-07)
- Mode restriction follow-up: `d9c5b11 Restrict IME commit forwarding to PTY-forwarding input modes`
- Guard series: `3b518a0` (helpers, no behavior change) → `83f110c` (immediate-redraw) → `88cdb7a` (delayed-redraw safety net) → `db2484d` (commentary fix)

---

다시 한 번, 진심으로 감사합니다.

— @junghan0611
```

#### Maintainer feedback — @emil-e (co-maintainer with @dakra, 2026-05-28)

🔗 https://github.com/dakra/ghostel/pull/343#issuecomment-4561598593

> Hi @junghan0611, I'm a co-maintainer with @dakra. Thanks for the PR. I will need some time to review this more carefully since I'm pretty keen on avoiding increased complexity in this particular area, but here are some initial thoughts:
>
> - The blocking of redraw makes sense but there's a lot of code inhibiting redraws now, or at least it feels like that. I wonder if you can instead hook this into `ghostel--terminal-live-p` or something like that.
> - Many of the comments are quite wordy and could use quite a bit of trimming down.
>
> I do think proper support for Emacs IMEs is something we should have so would love to work with you to get this in. I don't have time right now for a more thorough review :)

**진짜 의미** (한 줄): "방향은 이쪽으로 잡아주세요. 그렇게 정리된 버전이 올라오면 그때 본격 review 합니다."

- `I'm pretty keen on avoiding increased complexity in this particular area` — **강한 가드레일** (현재 모양이 그쪽 기준 과다)
- `I wonder if you can instead hook this into terminal-live-p or something like that` — **architectural direction** (예시 함수까지 지목, "기존 헬퍼에 흡수")
- `I do think proper support for Emacs IMEs is something we should have` — **방향성 승인**
- `would love to work with you to get this in` — **협업 의지**

→ 일반적인 OSS PR review 흐름 1단계 (`skim → direction → contributor revises → maintainer thorough review`)의 정확한 자리. 공이 contributor에게 넘어왔음.

#### My reply (2026-05-28)

🔗 https://github.com/dakra/ghostel/pull/343#issuecomment-4561763793

> Hi @emil-e — thanks for the direction and the warm reception. Both points received.
>
> I'll read `ghostel--terminal-live-p` and the surrounding gating helpers carefully before I touch anything — the goal is to see whether the lisp-IME predicate can be absorbed into existing terminal-state machinery cleanly, the way you suggested. If that consolidation works the new call site in `ghostel--filter` and the `--delayed-redraw` split both go away, and the diff shrinks a lot.
>
> On the wordy comments — agreed, I'll trim to a single small block and move the race-window narrative to the commit body where it stops aging.
>
> I'll work at my own pace and force-push to this branch when the rewrite is ready. No need to ping me — just take a look whenever you have bandwidth.
>
> Thanks for the path.

#### Maintainer feedback — @dakra (owner, 2026-05-28 08:59 UTC)

🔗 https://github.com/dakra/ghostel/pull/343#issuecomment-4562357898

> In addition to @emil-e's comment, I had a very quick peek.
> It looks like there is a unrelated feature in there when native module loading fails. You can create a new PR with only that please (1 commit on top of main).
>
> The ime changes look very small but also besides the 1 redraw inhibit line completely independent. If we can somehow make it like @emil-e suggested that we don't directly need to call one of your new ime function, this could be a completely separate `ghostel-ime.el`.
>
> I'm also never a fan of adding hooks or changing someones Emacs just by loading a file. So imho the 2 `add-hook` calls on the root scope should not be there. How are other packages handling a situation like this normally? Could we make a minor-mode and tell users that want it to just do something like `:hook (ghostel-mode . ghostel-ime-mode)` or is it that every user always want this and we should just always activate / add-hook in the `ghostel` main function?
>
> Anyway, you can force push on this branch. Make a new PR, 1 commit, for the native module load feature, and this PR, 1 commit, on top of main.

**액션 4개**:
1. **별개 PR 분리** — native module load fallback (`5c89e8c fix(module): abort when native install fails`) 는 IME와 무관 → main 위 1 commit 새 PR.
2. **파일 분리** — redraw inhibit 1줄만 남기면 IME 코드는 독립 → `lisp/ghostel-ime.el` 로 완전 분리. 단 조건: core 가 IME 함수를 **직접 호출하지 않아야** 함.
3. **루트 스코프 add-hook 2개 거부** — "파일 로드만으로 사용자 Emacs 바꾸는 패턴 싫다." → `ghostel-ime-mode` minor-mode + `:hook (ghostel-mode . ghostel-ime-mode)`. "다른 패키지는 어떻게?" 직접 질문.
4. **이 PR force-push, main 위 1 commit.**

#### 확정 작업 분해 (코드 실사 완료 2026-05-29)

`lisp/ghostel.el` 실제 구조 확인 후 설계 확정. 두 메인테이너가 **같은 축**을 가리킴 — emil-e "redraw inhibit 흩어진 느낌, terminal-live-p 류로 흡수" = dakra "1 redraw inhibit line 외엔 독립적".

**핵심 발견 — 가드 한 자리는 이미 중복**:
- 현재 가드 2자리: `ghostel--filter` (L5801 `(not (ghostel--ime-lisp-composing-p))`) + `ghostel--delayed-redraw` wrapper (L6779 cond).
- filter 의 immediate-redraw path 는 **결국 `ghostel--delayed-redraw` 를 sync 로 호출** (L5807). 그 wrapper(L6779)가 composing 시 reschedule 하므로 **filter 가드(L5801)는 중복**.
- → L5801 가드 제거 + filter 는 항상 `ghostel--delayed-redraw` 호출. redraw inhibit 이 **단 한 줄**(L6779 wrapper)로 수렴. 3b518a0~88cdb7a 의 split 도 단순화.

**dakra "직접 IME 함수 호출 안 하게" 푸는 열쇠 — generic predicate hook**:
- core 에 `ghostel-inhibit-redraw-functions` (predicate list / abnormal hook) 변수 1개 도입.
- `ghostel--delayed-redraw` wrapper 는 `(run-hook-with-args-until-success 'ghostel-inhibit-redraw-functions)` 로 게이팅 — **core 는 IME 를 전혀 모름**.
- `ghostel-ime.el` 의 minor-mode 가 켜질 때 `ghostel--ime-lisp-composing-p` 를 그 hook 에 add. 완전 분리 + dakra 의 "directly call your ime function 회피" 동시 달성.
- 이게 emil-e 의 "hook into terminal-live-p or something" 의 정확한 구현형 (terminal-live-p 자체는 `(not copy-mode)` 라 IME 와 직교 — 흡수 대상은 그 함수가 아니라 그 **류의 게이팅 머시너리**).

**`ghostel-ime.el` 로 옮길 블록** (`ghostel.el` L2328~2448, defvar + 5 defun + add-hook 2개 전부):
- `ghostel--ime-original-input-method-function`, `--ime-lisp-composition-buffer`, `--ime-redraw-defer-pending` defvar
- `ghostel--ime-lisp-composing-p`, `--ime-wrap-input-method`, `--ime-install`, `--ime-uninstall`
- 루트 add-hook 2개 → **삭제**, minor-mode 안으로.

**`ghostel-ime-mode` minor-mode 설계** (buffer-local):
- on: `input-method-activate/deactivate-hook` 에 install/uninstall 을 buffer-local 등록 + `ghostel-inhibit-redraw-functions` 에 predicate 등록.
- off: 모두 제거 + `input-method-function` 원복.
- 사용자: `:hook (ghostel-mode . ghostel-ime-mode)` (opt-in).

**minor-mode 질문 답변 방향** (dakra "다른 패키지는?"):
- minor-mode 쪽이 정답. GUI native IME(x/pgtk preedit)는 upstream 이 이미 처리 → 이 기능은 **CJK lisp IME 사용자만 필요**, 전원 필요 아님. opt-in 이 맞다.
- Emacs 관용: 대부분 IME-aware / 환경 변경 기능은 minor-mode opt-in (evil-mode, corfu-mode, electric-pair-mode 등). "load 만으로 환경 바꾸지 마라"는 Emacs 커뮤니티 표준 원칙 — dakra 직관과 일치.
- 답변 톤: 두 옵션 다 가져가지 말고 minor-mode 로 합의 (봇 분석 동의).

#### A 폐기 — upstream 수렴 (2026-05-29)

dakra 가 "별도 PR 로 빼라" 한 native module load feature(`5c89e8c fix(module): abort when native install fails`)를 main 에 cherry-pick 시도 → 충돌. 확인 결과 **main 이 이미 같은 의도를 더 견고하게 구현**:
- `ghostel--compile-module` (main L756): 이미 성공 `t` / 실패·file-missing·error `nil` 반환 — 5c89e8c 핵심과 동일.
- `ghostel--load-module` (main L913): docstring "load failures signal `user-error' so the calling flow aborts". `prompt-user` 시 module-load 실패·module 없음 둘 다 `user-error` abort. ensure 반환값 대신 file-exists-p 로 판단해 "compile 성공했는데 file 없음" 케이스까지 잡음 (5c89e8c 보다 견고).

→ **PR 불필요. upstream 이 기다리는 사이 독립 수렴.** [[denote:20260220T113741][pi-mono lockSync]] 패턴 재현. dakra 답글에 "native module 부분은 upstream main 이 이미 동등 구현, 별도 PR 불필요" 한 줄. #343 을 main rebase 하면 `5c89e8c` 자동 제거되어 IME 만 남음.

봇로그 [[denote:20260529T084444]] "기여의 두 양식" 시리즈에 **세 번째 사례**로 추가 가치 — 같은 fork 에서 "보낸 PR(IME)" 과 "안 보내도 되는 것으로 판명난 부분(native module)" 이 한 PR 안에 공존했고, upstream sync 가 후자를 자동 해소.

#### 브랜치 전략 (repo 실사 2026-05-29)

`main`(5bce751, 최신 upstream — v0.31.0 이후)이 `fix/korean-ime-commit` 의 **정확한 base** (`git merge-base main HEAD == main`, `HEAD..main` 비어있음). dakra 가 원하는 "1 commit on top of main" 을 그대로 만들 수 있는 깨끗한 상태. main..HEAD 의 우리 고유 변경은 IME 6커밋 + native module `5c89e8c` 둘 뿐(나머지는 머지로 따라온 upstream).

- **A (native module PR)**: `git switch -c <name> main` → `5c89e8c` cherry-pick → main 위 1 commit → 새 PR. 리스크 작음, 먼저 떼면 #343 이 IME 만 남아 정리됨.
- **B (IME PR 재작성)** — GPT 2차 자문 확정 (worktree + #343 유지):
  - **작업 위치**: main 기반 **작업용 새 브랜치** `feat/emacs-lisp-ime` 를 **worktree** 에서. user Emacs 의 `fix/korean-ime-commit`(IME 작동) 안 흔들림. in-place reset 은 daily-driver 위험만 큼.
  - **PR 브랜치**: 완성 후 그 1 commit 을 `fix/korean-ime-commit` 에 force-push → **PR #343 유지** (reviewer context 보존, dakra force-push 명시 허가). 새 PR 로 갈아타지 않음.
  - **범위**: commit-forward(`8d3320d`) + redraw-guard(`88cdb7a`) **한 commit 유지** — 코드상 분리 가능하나 둘 다 있어야 "한글 IME + streaming TUI" race 완전 해결 (commit-forward 만: mid-redraw race 잔존 / redraw-guard 만: 직접 insert 텍스트 PTY 미전송 잔존). 최소 범위 = core hook 1 + `ghostel-ime.el` + opt-in mode + squash 1.
  - **#343 코멘트**: "native module split 시도했으나 main 이 이미 동등/더 강하게 구현해 rewrite 브랜치에서 drop" 투명 설명.

#### 기능 보존 보장 = 테스트 (GLG 핵심 우려)

> "메인테이너 요구사항(minor-mode/분리) 때문에 IME 지원을 제대로 못하게 되면 다시 고민" — 형태 변경이 race fix 를 깨뜨리지 않음을 **테스트로 증명**한다. race 전체(PTY stream ↔ IME compose loop concurrent)는 ert 재현이 어려우므로, **메커니즘의 부품을 단위 테스트**로 고정:

| 검증 | 태그 | 내용 |
|------|------|------|
| minor-mode on/off | elisp | on → `input-method-function` wrap + `ghostel-inhibit-redraw-functions` 에 predicate 등록 / off → 둘 다 원복·해제 |
| **opt-in 보장** | elisp | mode 안 켜진 ghostel buffer → wrap/predicate **둘 다 비활성** (dakra "load 만으로 환경 바꾸지 마라" 직접 검증) |
| predicate 로직 | elisp | `ghostel--ime-lisp-composing-p`: dynamic var bound 시 t / 살아있는 `quail-overlay` 시 t / 둘 다 없으면 nil |
| commit forward | elisp | buffer 직접 insert(self-insert) 시뮬 → wrap 이 delete + `ghostel--send-string` 호출 (send mock). 8d3320d 핵심 |
| redraw defer | **native** | composing 상태 → `ghostel--delayed-redraw` 가 body(native redraw) 호출 안 함 + reschedule / non-composing → body 호출. 88cdb7a 핵심 |

#### CJK 일반화 + 테스트 (GLG 핵심 우려 — "한글 대표로 처리하면 일·중도 되나")

`ghostel--ime-lisp-composing-p` 는 `quail-overlay` + wrap dynamic var 기반이라 **input method 종류와 직교**. 두 메커니즘이 서로 다른 IME 유형을 커버:
- **commit forward (8d3320d)**: buffer 에 직접 insert 하는 IM(hangul `hangul-insert-character` → `(self-insert-command 1)` 직접 호출). events 반환 안 하는 류.
- **redraw guard (88cdb7a)**: `quail-overlay` 쓰는 모든 lisp IM — pinyin/japanese quail 은 물론 hangul.el 도 overlay 사용.

**batch `-Q` 로드 검증 완료** (2026-05-29): 세 IM 다 내장(leim) 으로 batch 에서 activate 가능 →
- `korean-hangul` (hangul2, 독자 IM, `hangul-input-method-activate`) — dynamic var 경로
- `chinese-py` (pinyin, `quail/PY`) — quail-overlay 경로
- `japanese` (`quail/japanese`) — quail-overlay 경로

→ 테스트에서 셋 각각 activate 후 composing 진입 시 predicate 가 t 인지 증명. **이게 "CJK 대표 처리" 의 증거이자 PR 의 일반화 주장 뒷받침** ("symptom 은 한글이지만 fix 는 quail-overlay/Emacs core 라 anthy·중국어로 일반화" 를 코드 주석 아닌 테스트로).

#### 테스트 인프라 (실사 완료)

- 자리: `test/ghostel-ime-test.el` 새 파일. `TEST_BASES := $(notdir $(basename $(TEST_FILES)))` → **자동 포함** (`make test` / `test-native`).
- 분류: ERT `native` 태그. 순수 elisp(빠름, module 불요) 는 무태그, native redraw 검증만 `(tag native)`.
- 헬퍼: `ghostel-test--with-compile-buffer` (ghostel-mode buffer, native 불요), `ghostel-test--with-terminal-buffer` (terminal 붙음, native 필요).
- 실행: `make test` (elisp), `make test-native` (module), `make test-all`.

#### Emacs 표준 인터페이스 — 배포판 비종속 (GLG 동의)

minor-mode + buffer-local `input-method-activate/deactivate-hook` 등록 + core 의 generic predicate hook. Doom/spacemacs 등 어느 배포판도 모르는 순수 Emacs core 인터페이스. 사용자는 `:hook (ghostel-mode . ghostel-ime-mode)` 한 줄. 우리 `lisp/term-config.el` 도 그 형태로 따라감 (닷파일도 표준 인터페이스 사용).

#### 작업 순서

| # | 작업 | 대상 |
|---|------|------|
| ~~A~~ | **폐기 (2026-05-29)** — main(5bce751)이 이미 동등 구현. PR 불필요 (아래 "A 폐기" 참조) | — |
| B0 | **worktree** 에 main 기반 작업 브랜치 `feat/emacs-lisp-ime` 생성 (user Emacs 의 `fix/korean-ime-commit` 안 건드림). 완성분만 마지막에 force-push | worktree |
| B1 | L5801 filter 가드 제거 (중복) | #343 |
| B2 | core 에 `ghostel-inhibit-redraw-functions` (defcustom abnormal hook, predicate 는 `(&optional buffer)`) 도입. **`--delayed-redraw-body` split 폐기 → 기존 `ghostel--delayed-redraw` 에 guard 한 줄만 인라인** (GPT 리뷰: maintainer 복잡도 우려 → private body 함수가 노이즈). `(run-hook-with-args-until-success 'ghostel-inhibit-redraw-functions buffer)` | #343 |
| B3 | IME 블록(L2328~2448) → `lisp/ghostel-ime.el` 이동 | #343 |
| B4 | `ghostel-ime-mode` minor-mode 정의, 루트 add-hook 제거. **enable: buffer-local IM hook + inhibit hook 등록 + 이미 IME 활성 buffer 면 즉시 `ghostel--ime-install`** / **disable: hook 제거 + 현재 IMF 가 wrapper 일 때만 원복 + stale `--ime-original-input-method-function` clear** (deactivate-input-method 가 hook 전에 IMF 를 nil 로 만들 수 있음 주의) | #343 |
| B5 | **`test/ghostel-ime-test.el` 작성** — 위 부품 테스트 + CJK 3종 일반화 | #343 |
| B6 | 인라인 코멘트 1블록(≤10줄) 트리밍, race-window narrative → commit body | #343 |
| B7 | `make test`→`make test-native`(native redraw defer)→CJK predicate 확인. **구조 완성 직후 중간 수동 실측 1회** (시행착오 축소) | worktree |
| B8 | 최종 polish + **force-push 직전 수동 실측 1회**(emacs -nw + WezTerm + pi streaming + 한글) → `feat/emacs-lisp-ime` 의 1 commit 을 `fix/korean-ime-commit` 에 force-push | #343 |
| B9 | dakra/emil-e 답글 — minor-mode 합의(corfu/company/flyspell/yas/electric-pair/evil 예시) + CJK 테스트 + **native module drop 투명 설명** + 분리 완료 보고 | 댓글 |

#### GPT-5.5 리뷰 반영 (2026-05-29, task 66c9dee1 resume)

이전 race 분석을 함께한 분신(gpt-5.5)이 오늘 계획을 read-only 검토. 방향 승인 + 수정 2점 + 사실 1건.

**실측 확인**:
- **hangul2-input-method 가 실제로 `quail-overlay` 를 쓴다** (`quail-setup-overlays`/`quail-overlay`/`read-key-sequence`/`self-insert-command`). → predicate 의 quail-overlay 의존 타당. 5(a) 리스크 해소.

**수정 2점** (위 B2/B4 에 반영):
1. `--delayed-redraw-body` split 폐기 → 기존 함수에 guard 한 줄 인라인 (복잡도 최소).
2. minor-mode enable 시 "이미 활성 IME 면 즉시 install" 누락 금지. disable 시 stale original 정리.

**답변 방향 확정**:
- generic hook: `terminal-live-p` 에 직접 섞지 **말 것** (copy-mode freeze 의미와 일시 redraw defer 가 섞여 의미 흐려짐). 별도 `defcustom :type 'hook` abnormal hook 이 맞다. emil-e 의 "terminal-live-p 류로 흡수" 의도는 "흩어진 inhibit 을 한 게이팅으로 수렴" 이지 그 함수 자체가 아님 — 우리 해석과 일치.
- CJK 테스트 표현: "race 완전 재현" 이 아니라 **"race 를 구성하는 두 메커니즘(commit-forward[직접 insert IME] / redraw-guard[quail-overlay lisp IME])을 단위로 고정"**. native 태그 redraw-defer 테스트가 후자의 핵심 증거.
- dakra minor-mode 질문 답글 예시: `corfu-mode` / `company-mode` / `flyspell-mode` / `yas-minor-mode` (major-mode hook opt-in), `electric-pair-mode` / `evil-mode` (명시적 enable). "모두 항상 필요" 보다 "필요한 사용자가 `ghostel-mode` hook 에서 켠다".
- commit body race narrative: 5줄로 압축 (scratch 사용 → streaming redraw → state 깨짐 → inhibit hook defer → opt-in mode). 코드 주석은 더 짧게.
- (d) GUI native IME 충돌 없음: predicate 가 preedit overlay 를 안 보고, hook 기본 nil 이면 core 동작 불변.

**GPT 최종 권고 6단계** (우리 작업표와 일치): native 별도 PR → IME main 위 1 commit → ghostel.el 엔 public hook + guard 한 줄만 → 구현은 ghostel-ime.el + opt-in mode → filter 가드 제거 → delayed-redraw split 없이 guard 삽입.

**재고려 트리거**: B5 테스트에서 (1) minor-mode 형태로 wrap/guard 가 안 걸리거나, (2) CJK 3종 중 일부가 predicate 에 안 잡히면 → 형태를 다시 고민. 테스트가 이 자리를 잡아주는 안전망. 통과 못 하면 force-push 안 함.

**주의 — force-push 전 사용자 확인**: ghostel 은 별도 repo + 외부 공개 PR. 코드 재작성 + force-push + 답글 publish 는 GLG 결정 자리. B8/B9 전 diff·답글 초안 GLG 확인.

### Background — 우리 fork 운용 (적용 + 검증 완료, 2026-05-26)

ghostel은 우리 담당. fork branch `fix/korean-ime-commit` 운용 중.
**ghostel 업데이트가 빨라서 upstream merge 시 우리 patch와 맞춰야 함.**
회귀 대비 — 이 NEXT.md + commit msg + 코드 주석 세 자리에 진단/근거 박힘.

- 우리 자리: `~/repos/gh/ghostel` @ `fix/korean-ime-commit`
- straight clone: `~/.emacs.d/.local/straight/repos/ghostel` (동일 fork origin)
- build: `~/.emacs.d/.local/straight/build-30.2/ghostel/ghostel.elc`
- 브랜치 commits (이전 2 + 신규 4):
  ```
  db2484d  Fix function-name and pending-buffer wording in IME guard commentary
  88cdb7a  Defer delayed-redraw during lisp IME composition (safety net)
  83f110c  Suppress immediate-redraw during lisp IME composition
  3b518a0  Add lisp-IME composition guard helpers (no behavior change)
  d9c5b11  Restrict IME commit forwarding to PTY-forwarding input modes  (이전)
  8d3320d  Forward IME-committed text to PTY for Emacs input methods       (이전)
  ```

### 증상 (해결됨)

wezterm → emacs (-nw 또는 GUI) → ghostel buffer → pilish 환경에서
에이전트 응답 중 / 직후 한글 입력 시 SPC 누르면 음절 사라짐, 또는
39바이트 카오스 음절 PTY 송신 (실측 사례: `"자갈ㅓㅏㅓㅏㅏㅏㅓㅏㅓㅏㅓ"`).

### race window 진단 (분신 검수 통과 + 실측 확정)

1. `hangul2-input-method`가 우리 IME wrapper 안에서 자체
   `read-key-sequence` 루프 + `hangul-insert-character` →
   `self-insert-command`로 ghostel buffer를 임시 작업장처럼 사용.
2. 동시에 pi 토큰 stream 도착 → `ghostel--filter`의 immediate-redraw
   path (`ghostel.el` 의 `(if (and (> ghostel-immediate-redraw-threshold 0) ...))`
   분기, output ≤ 256B + 직전 send ≤ 50ms전 조건) 가
   `ghostel--delayed-redraw`를 **sync로** 호출.
3. `--delayed-redraw` 본체가 native module `ghostel--redraw` 호출 →
   buffer erase+reinsert. `quail-overlay` marker invalidated.
   `(inhibit-modification-hooks t)` 이라 quail은 자신의 overlay 깨진
   사실도 모름.
4. wrapper의 `(buffer-substring before-point after-point)` 캡쳐가 stale
   state 잡아서 garbage PTY 송신.

### 기존 한계 (왜 ghostel이 못 잡았나)

`ghostel--active-preedit-overlay` 는 `'(x-preedit-overlay pgtk-preedit-overlay)`
두 GUI native IME만 추적. `quail-overlay` (emacs lisp IME — hangul,
anthy 등) 는 ghostel 설계 시야 밖.
`--capture-preedit-state` / `--restore-preedit-state` 동일.

### Invariant (이 patch가 박는 contract)

> **Lisp IME composition 중에는 terminal buffer rewrite 금지.
> PTY output은 `ghostel--pending-output` 에 누적, composition 끝나면
> deferred redraw 가 native parser로 flush.**

### 의도된 시각적 동작 (버그 아님)

한글 composition 중에는 ghostel buffer rewrite가 defer되므로:

- 에이전트 토큰 stream 도착해도 화면 갱신 안 됨
- **pi 스피너가 일시 정지된 것처럼 보임**
- composition 끝나면 (음절 commit / SPC / RET / 비한글 키) 누적된 frame이
  한 번에 flush → 스피너가 최신 위치로 점프

invariant의 직접 시각화. correctness > liveness tradeoff.

### Fix 구성 (적용 완료, 4-commit)

| SHA | 제목 | 변경 |
|-----|------|------|
| `3b518a0` | Add lisp-IME composition guard helpers (no behavior change) | helper 도입, dynamic flag, commentary block (`;; Lisp IME composition guard`) |
| `83f110c` | Suppress immediate-redraw during lisp IME composition | `ghostel--filter` 의 immediate-redraw 분기 조건에 `(not (ghostel--ime-lisp-composing-p))` 추가 |
| `88cdb7a` | Defer delayed-redraw during lisp IME composition (safety net) | `ghostel--delayed-redraw` 를 wrapper로, 본체를 `--delayed-redraw-body` 로 분리. wrapper 에서 composing 시 reschedule |
| `db2484d` | Fix function-name and pending-buffer wording in IME guard commentary | 분신 3차 review 정정 (`filter-output` → `filter`, "pending in libghostty" 표현 정정) |

각 commit msg에 분신 권고 6항목 박힘:
**증상 / race / 기존 한계 / invariant / 위치 근거 / 경계 / upstream refactor guidance**.

### 테스트 결과 (2026-05-26 실측)

| 라운드 | 환경 | 결과 |
|--------|------|------|
| 1 | semi-char + emacs -nw + WezTerm + pi streaming + 정적 스피너 | ✅ 한글 입력 정상, race 없음 |
| 2 | 위 + **default 12fps 스피너** 복원 | ✅ 여전히 정상. composition 중 스피너 일시 정지 → composition 끝나면 jump (의도된 동작) |

특히 emacs -nw에서도 작동 — race가 ghostel 본인 코드 내부에 있어서
frame mode (GUI / -nw) 와 무관하다는 강한 증거.

### whimsical.ts 원복

`~/repos/gh/agent-config/pi-extensions/whimsical.ts` 의 STATIC_INDICATOR
호출 제거 (commit `47bafb7`). root cause가 ghostel 쪽에서 잡혔으므로
워크어라운드 불필요. 코드 안에 history 코멘트 박음.

### Fix A (auto-reattach via post-command-hook) — 보류

분신 의견: root 잡힌 후에도 `wrapped=nil` snapshot이 재현되면 그때 별도
safety commit. 같은 묶음에는 비추천. 현재 테스트 통과로 **불필요 확정**.

### **upstream 회귀 시 점검 우선순위 (중요)**

업스트림이 다음 자리를 refactor 하면 우리 patch가 깨질 수 있음.
`git fetch upstream && git merge upstream/main` 후 점검 순서:

1. **`ghostel--filter` 함수** (현 `lisp/ghostel.el:5640`): immediate-redraw
   분기 condition 변경 시 → commit `83f110c` 의
   `(not (ghostel--ime-lisp-composing-p))` 가드를 새 condition 자리에
   옮김. 의도: **PTY filter → delayed-redraw 의 모든 sync path 차단
   (composition 중)**.

2. **`ghostel--delayed-redraw` 와 `--delayed-redraw-body` 분리** (현
   `lisp/ghostel.el:6641` 직후): 본체가 refactor되거나 native module
   호출 자리가 바뀌면 commit `88cdb7a` 의 wrapper/body 분리 구조를 새
   형태에 맞춰 옮김. 의도: **모든 caller에서 native `ghostel--redraw`
   진입 전 composition 가드**.

3. **`ghostel--active-preedit-overlay`** (현 `lisp/ghostel.el:6366`):
   upstream이 여기에 `quail-overlay` 또는 lisp IME overlay를 공식
   추가하면 → 우리 patch 폐기 가능. predicate 통합 검토.

4. **`ghostel--ime-wrap-input-method`** (현 `lisp/ghostel.el:2304` 부근):
   우리가 이미 patch 한 자리 (이전 2 commit + 신규 1 commit).
   upstream에 IME wrap 자체에 다른 mechanism 도입되면 그쪽으로 통합.

5. **`ghostel--capture-preedit-state` / `--restore-preedit-state`**: lisp
   IME overlay 보존이 upstream에 추가되면 commit `3b518a0` 의 helper
   에서 quail-overlay branch 빼기 가능.

### 진행 상태 (2026-05-26 18:XX 시점)

- ✅ debug instrumentation v1+v2 발사 (advice + variable-watcher +
  auto-reattach prototype). pi emacs 에 살아있음. 회귀 진단용.
- ✅ snapshot 캡쳐 + 분석 (broken state: `wrapped=nil`,
  `orig=hangul2-input-method`, `hangul-queue=[9 0 35 0 0 0]`).
- ✅ 분신 검수 3 pass (`task 66c9dee1`, gpt-5.5, 총 \$2.42): 가설 검증 →
  design v2 정정점 4개 → 코드 final review 정정점 2개.
- ✅ 4-commit 작성 + push (origin/fix/korean-ime-commit).
- ✅ straight clone sync 완료.
- ✅ 실측 검증 통과 (2 라운드 — static / default spinner).
- ✅ whimsical.ts 원복 commit + push (agent-config `47bafb7`).
- ⏸ debug instrumentation 정리 (`/tmp/ghostel-ime-debug*.el`) — 다음
  upstream merge 회귀 진단용으로 archive할지, 제거할지. 일단 살림.

### 관련 자리

- 분석 세션: 2026-05-26 GLG-Claude
- 분신 task id: `66c9dee1` (gpt-5.5, sync, resumable, 3-pass review)
- ghostel repo: `~/repos/gh/ghostel` @ `fix/korean-ime-commit`
- agent-config whimsical 원복: commit `47bafb7`
- debug instrumentation: `/tmp/ghostel-ime-debug.el`, `/tmp/ghostel-ime-debug-v2.el`

---

## andenken sessions client — 2e 머지 대기 (2026-05-28 신규)

`lisp/andenken-config.el` (346줄) — andenken sessions 트랙 한정 얇은
이맥스 클라이언트. 시간축 두 명령만:

- `M-x andenken-search-sessions-today` — 오늘 KST 일일창
- `M-x andenken-search-sessions-this-week` — 이번 주 (Mon~Sun) KST
- `M-x andenken-status` — 인덱스 통계 확인

두 명령 모두 prefix `C-u` = calendar 픽 (어제는 여기서). query 비우면
`--mode recent` (시간 내림차순, embedding skip). 채우면 `--mode hybrid`
(윈도우 안 semantic + BM25).

### 결정 (2026-05-28)

- **인터페이스 더 안 늘림.** "복잡하면 사용하지 않겠다는 것" — GLG 명시.
- **md 트랙 안 봄.** 글 형식이라 retrieval 기대치 다름. sessions 한정.
- **다축 합성은 `/recall` skill 자리.** andenken 은 windowed
  single-axis retrieval. boundary 유지.

### 알고 있는 한계 (백엔드 자리)

지금 한 프로젝트 메시지가 화면 잡아먹어 multi-repo 조망 안 됨. limit 30
어제 윈도우 봐도 같은 sessionFile chunk 가 반복됨. wrapper 측 아니라
andenken 백엔드 자리 — `andenken/NEXT.md` 2e "session-as-unit
windowed view".

### 다음 한 걸음

1. **andenken NEXT.md 2e 머지 후** — `search-sessions` 호출에
   `--view session` 추가. 5분 작업. 인터페이스 그대로. 자리:
   `lisp/andenken-config.el` `andenken--search-sessions-window`.
2. **키바인딩** — 사용 패턴 누적 후 `SPC n s` (search) 또는
   `+default/find-in-notes` 옆 결정. 일단 안 잡음.
3. **gptel 연계 (B 단계)** — 분산된 사실 종합이 필요해질 때.
   `andenken-ask` 한 명령: top-K chunks → gptel-request → 답 +
   출처. 단답형은 preview 본문에서 잡힘.
4. **`/recall` skill 활용 검증** — "어제 멀티리포 뭐했지" 같은 다축
   질문을 실제로 recall 로 던져서 boundary 가 작동하는지 확인. 분리
   유지의 정당성.

### upstream 면 (andenken)

`andenken/NEXT.md` Sub-plan 진행 순서 (GLG 정리, 담당자 SSOT):

| 단계 | 내용 | 상태 |
|---|---|---|
| 2e | session-as-unit windowed view (retriever 후처리 + cli `--view session`) | 진입점 |
| 2b | corpus noise threshold (시뮬 병행) | 시뮬만 |
| 2a | parsePiLine compaction schema fix + targeted reindex | 2e 다음 |
| 2c | golden 측정 (entwurf 결과 / multi-repo 의미연결 / entwurf 흐름) | pending |
| 2d | derived signals 인덱싱 (entwurf_task_id / commit SHA 등) | deferred |

2e 머지되면 알림 → 우리 측 한 줄 작업.

### 참조 자리

- 노트 (history + 설계 결정): `~/sync/org/notes/20250214T145633--§andenken-이맥스-임베딩-검색...org`
- 백엔드 SSOT: `~/repos/gh/andenken/NEXT.md`
- CLI wrapper: `~/.claude/skills/semantic-memory/SKILL.md`
- 다축 합성 면: `~/.claude/skills/recall/`

---

## gptel / gptel-agent 모니터링 (2026-05-26 정렬)

OAuth Codex backend 활용 자리. 우회 advice 4종 + 우리 `prompts/gptel-agent.md`
(subagent-free 변형) 가 `lisp/ai-gptel.el` (`use-package! gptel-agent :config`)
에 영구 박힘.

상세 작업기록 + issue 답변 draft:
[[file:~/org/llmlog/20260526T140435--gptel-oauth-codex-활용-검증-작업기록__codex_gptel_gptelagent_llmlog_oauth.org][20260526T140435]]

### subagent 회피 결정 (2026-05-26)

`+gptel--codex-stream-advice` 안에서 tool-only turn nil propagation 을 분기로
잡으려던 1·2차 시도는 모두 stream→non-stream 변환 layer 안의 우회. 본질은
default `agents/gptel-agent.md` 435줄에 박힌 DELEGATE/Agent 가이드 때문에 LLM
이 매 요청마다 subagent 호출을 시도하는 자리.

**결정**: `+gptel--codex-stream-advice` 의 cond 분기 수정은 모두 revert. 대신
`prompts/gptel-agent.md` (337 줄, subagent-free 변형) 를 우리 repo 에서 관리.
`gptel-agent-dirs` 에 우리 dir 을 append → `gptel-agent--update-agents` 의
`setf (alist-get name ... equal)` 가 같은 이름 entry 를 자연스럽게 덮어씀.
frontmatter `tools:` 리스트에서 `Agent` 도 빼서 preset 활성 시 tool slot 도
비활성 — system prompt + tool slot 두 자리에서 차단.

skills 인프라 + 다른 14 default tool 은 그대로 유지.

### upstream 변경 시 advice 재검토 자리

**2026-07-22 실측 재확인** — 셋 다 살아있음. 근거는 배치 실행 결과:

- stream: `gptel-request` 는 여전히 `(stream nil)` 기본 (`gptel-request.el:2042`)이고
  OAuth backend 의 `gptel--request-data` 는 temperature·max_output_tokens 만 뗀다
  → body 에 `:stream :json-false` 그대로. **advice 유지.**
- max_output_tokens: upstream 이 **키는 이제 떼준다** (`gptel-openai-oauth.el:68`).
  대신 `display-warning` 을 매 요청 때린다. `gptel-agent.el:690` 은 아직 8192 박음.
  → advice 에 남은 역할은 **경고 소음 차단 하나**. 기능 방어는 upstream 이 가져감.
- `evil-collection-gptel-want-ret-to-send` (신규 발견): upstream 에서 **삭제됨**.
  REPL 공통 `repl-submit` 추상 바인딩으로 이관 + `evil-collection-repl-submit-state`
  기본 `normal` → **normal RET 이 다시 전송하고 있었다** (커밋 `c9d9217` 의도 역행).
  죽은 setq 를 들고 있어서 안 보였다. per-map `:enabled` 람다로 gptel 만 끔.

| advice | 불필요해질 조건 | tracking |
|--------|-----------------|----------|
| `+gptel--codex-stream-advice` | `gptel` 의 `gptel-request` wrapping point 또는 stream 자리 설계 결정 | [gptel #1432](https://github.com/karthink/gptel/issues/1432), [gptel-agent #107](https://github.com/karthink/gptel-agent/issues/107) |
| `+gptel--codex-clear-max-tokens-advice` | `gptel-agent.el:690` 의 `gptel-max-tokens 8192` 무조건 박는 자리에 OAuth backend 가드 추가될 때 (upstream 이 키 제거는 이미 함, 경고만 남음) | [gptel-agent #108](https://github.com/karthink/gptel-agent/issues/108) |
| `evil-collection-binding-overrides` `repl-submit` | evil-collection 이 map 단위 opt-out 을 1급으로 제공하거나 `repl-submit-state` 기본이 바뀔 때 | — |
| `+gptel--disable-tool-confirmations` | `gptel-agent` 의 default tool 의 `:confirm t` 자리 변경 시 (영향 가능) | — |
| `+gptel-agent--inject-user-prompt` | `gptel-agent` 의 `agents/*.md` frontmatter format 변경 시 (영향 가능) | — |
| `gptel-agent-dirs` append + `prompts/gptel-agent.md` | upstream 이 subagent 가이드를 별도 toggle 로 분리 (예: `gptel-agent-subagents-enabled`) 시 | — |

### 아카이브 — 옛 `bin/neomacs.sh --gnu --probe` 문서 정정 (2026-08-11)

terra 교차검토에서 나옴. `--gnu`는 `RUNNER=(emacs)` 세팅 후 **즉시 exec** 하므로
(`bin/neomacs.sh:123-128`) `--probe`가 `run_probes` 디스패치(`:137-138`)에 닿지
못한다. Emacs가 `--probe`를 모르는 인자로 먹고 GUI가 뜬다. AGENTS.md가 말하는
"양쪽에서 동일하게 돌아야 한다"의 **검증 수단이 실제로는 한 명령으로 안 된다.**

이번 릴리즈에서는 문서만 사실에 맞췄다 (README / neomacs/README). 코드 수정은
GNU Emacs로 프로브 전체를 돌려 검증해야 해서 릴리즈와 분리한다.

- [x] **답이 나왔다 (2026-09-26): 코드를 고칠 필요가 없었다.**
      `NEOMACS_BIN=emacs ./bin/neomacs.sh --probe` — `resolve_runner`가 `NEOMACS_BIN`을
      가장 먼저 보므로(`bin/neomacs.sh:51-52`) 배치 베이스라인 문은 이미 열려 있었다.
      GNU 31.1에서 5파일 전체 통과 실측. `--gnu`는 대화형 전용으로 두고, 문서에
      배치 경로를 적었다 (`bin/neomacs.sh:15-31`, `neomacs/README.md` § 사용).
      **없는 게 아니라 다른 문으로 있었다** — 뺄셈이 먹힌 자리.

### 모델 티어 재측정 레인 (2026-08-11)

2026-08-11의 luna 11/36 vs terra 15/15 실측은 **5.6 티어**의 기록이다.
2026-09-25 GLG 결정으로 기본 `gpt-6-sol`, fast `gpt-6-luna`로 교체했다.
6 티어에 이전 수치를 적용하지 않는다.

- [ ] **새 티어 관측 (필요할 때)**: `gpt-6-luna`에서 혼잡이 재현되면 같은 방식
      (번갈아 10회 이상, 순차 1초 간격)으로 sol과 비교하고 수치/날짜를
      `lisp/ai-gptel.el`에 남긴다. 먼저 모델을 임의로 되돌리지 않는다.
- [ ] **`my/gptel-request-retry` 적용면 확장 판단**: 지금은 elfeed만 탄다.
      `ai-gptel.el`의 다른 요약/번역 명령은 `my/gptel-error-message`만 붙어 있어
      혼잡 시 첫 실패가 그대로 노출된다.
- 참고: `gptel-quick`·`gptel-magit`은 패키지가 직접 `gptel-request`를 부르므로
      우리 재시도를 못 탄다.

### 테스트 가능성 — 조사 완료, 착수 판정 대기 (2026-07-22)

`tests/TESTING-GUIDELINES.org` 는 `ai-gptel.el` 을 **Tier B (테스트 안 함)** 으로
분류해뒀다. 그런데 오늘 이후 이 파일은 `setq` 더미가 아니라 SSOT(`my/gptel-models`)
와 upstream 계약 3건을 들고 있다. 분류를 다시 볼 자리다.

**구조적 장벽 하나**: `emacs -Q` 에서 `(require 'ai-gptel)` 이 안 된다 —
`use-package!` / `after!` / `map!` 이 void-function. 요약/번역의 순수 함수들이
`(after! gptel ...)` 안(현재 `lisp/ai-gptel.el:543-615`)에 들어있어서 그렇다.

| 대상 | Tier | 비용 | 값어치 |
|---|---|---|---|
| 모델 SSOT lint (텍스트 스캔) | A | 낮음 — `test-keybinding-lint.el` 복제, ~40줄 | 오늘 같은 드리프트 재발 차단 |
| upstream 계약 게이트 (advice 3종 + 모델 존재 + `C-c RET`) | **C — 러너 없음** | 중간 — 러너 신설 + ~120줄 | upstream 이 고치면 테스트가 깨져서 **advice 지울 때를 알려줌** |
| 요약/번역 순수부 (`+gptel--format-content-for-llm`, generic extractor) | A, **추출 선행** | 중간 — 73줄을 `after!` 밖 새 파일로 | 프롬프트 조립 회귀 방어 |
| 요약/번역 실동작 (응답 품질) | 불가 | — | 네트워크·구독·비결정. 수동 스모크가 맞는 도구 |

Tier C 러너는 가이드라인이 이미 자리를 지정해뒀는데(§ Tier C) **아직 안 만들었다.**
만든다면 `tests/run-integration.sh` + `tests/integration/` — `-Q` 런의 vanilla
불변식과 섞지 않는다.

**착수 순서 추천**: 계약 게이트(C) → SSOT lint(A) → 순수부 추출(A).
오늘 세 건을 손으로 판정하느라 쓴 시간이 그대로 C 의 값어치다.

### 답변 push 완료 (2026-05-26)

- [gptel #1432 follow-up](https://github.com/karthink/gptel/issues/1432#issuecomment-4540436258) — #2 retract + #1 확정 데이터 + #107 cross-link + gptel-agent side note
- [gptel-agent #107 코멘트](https://github.com/karthink/gptel-agent/issues/107#issuecomment-4540436517) — ekattsim 자리 인사 + 우리 advice 가 subagent flow 도 자동 우회 (추정)
- [gptel-agent #108 신규](https://github.com/karthink/gptel-agent/issues/108) — `gptel-agent.el:690` `gptel-max-tokens` 8192 default 가 OAuth Codex 와 충돌

karthink 답변 대기.

---

## 가든 missing link 후속 검증 확장 (2026-05-19 발견, 안정 단계)

샘플: `/home/junghan/sync/org/botlog/20260517T211731--§lifetract...org` →
`~/repos/gh/notes/content/botlog/20260517T211731.md`

`run.sh verify`/`fix`가 relref만 본다. 다음 4종은 못 잡는다 — SEO에 직타.

| 패턴 | 예시 (md 라인) | 잡을 자리 |
|------|----------------|-----------|
| **A. `[label](~/repos/gh/xxx)`** 홈경로 markdown URL | `[lifetract](~/repos/gh/lifetract)` L137, `[nixos-config](~/repos/gh/nixos-config)` L135 | (1) Org 단 `[[file:~/repos/gh/REPO]]` → `[[https://github.com/junghan0611/REPO]]` rewrite hook (ox-hugo before-processing), 또는 (2) verify-relref.py 확장: standard md link regex `\]\((~\|/home/junghan\|file:)` 카테고리 추가 |
| **B. 사라진 알리아스 호스트** (`*.junghanacs.com`) | `https://geworfen.junghanacs.com` L113 → 실제 `agent.junghanacs.com` | host alias map (yaml/json) + verifier. Org 본문도 같이 점검할 수 있게 — denote-export hook로 사전 변환이 깔끔 |
| **C. dangling bracket** (`[desc]` 뒤에 `(`/`{` 없음) | L19, L32, L44 — 비공개 llmlog denote 링크가 가든에 export 안 돼 description만 남음 | verify-relref.py에 카테고리 `ORPHAN` 추가. `[!abstract]` 같은 callout/list marker는 제외. fix는 plain text 치환 (`[X]` → `X`) |
| **D. 메타 줄 silently drop** | Org L28-31 4개 메타(#건강/#워크플로우/#데이터로그/#데이터베이스) → md에 자취 없음. 대상 메타 md 4개는 가든에 **존재** | export 파이프라인 회귀. `denote-export.el` + ox-hugo 단에서 어떤 단계가 list item을 통째로 삼키는지 추적. 우선 1개 repro부터 |

### 작업 순서 제안

1. **D 먼저** — 회귀라 콘텐츠 손실. repro는 메타 8줄짜리 `20260517T211731.org` 하나 export → 4줄 사라지는 단계 식별. ox-hugo `--verbose` 또는 `org-export-before-processing-hook` 뒤 buffer dump.
2. **A — Org-side rewrite hook**: `lisp/denote-export-config.el` Section 2.3 (`my/org-rewrite-download-links`) 옆에 `my/org-rewrite-repo-file-links` 추가. `[[file:~/repos/gh/REPO/...]]` → `[[https://github.com/junghan0611/REPO/tree/main/...]]`. 단, `[[file:~/screenshot/]]` / `[[file:~/org/.attach/]]` 같은 첨부는 건드리지 말 것 (이미 figure 파이프라인이 잡음).
3. **B — host alias yaml**: `bin/host-alias.yaml` SSOT 한 파일. `geworfen.junghanacs.com: agent.junghanacs.com` 같이. verify-relref.py가 외부 URL도 한 번 훑어보게 확장. fix-mode는 자동 치환.
4. **C — ORPHAN 카테고리**: verify-relref.py에 dangling bracket scanner 추가. 일반 list item `- text` 와 `[!abstract]` callout, footnote `[^1]`, image alt `![alt]` 는 negative-lookahead로 제외.

### 안 잡을 부분 (의식적 제외)

- 외부 URL의 진짜 404 (geworfen은 alias라 잡지만, 살아있는 외부 도메인의 404는 별도 link checker 영역).
- Org-mode 안의 `[[denote:UUID]]` 자체 무결성 (denotecli 영역).

---

## 가든 위생 통합 검증 (보안 + SEO + link rot, 안정 단계)

링크 위생은 SEO만의 문제가 아니다. **내부 경로 노출 / 사라진 서브도메인 / URL 내 credential**은 보안 카테고리. notes 리포에 `gitleaks`(`.gitleaks.toml`)는 이미 있지만 secret 한정 — link 위생은 빈자리.

### 응집 원칙 — 검증은 doomemacs-config에서 끝낸다

notes 리포는 가든 빌더(Quartz/Hugo/...)가 바뀔 수 있다. doomemacs-config는 작성/내보내기 인프라라 안정적이다. 따라서:

- **검증 도구 의존성**: `flake.nix` devshell ← 여기서 lychee/python3+pyyaml 핀.
- **검증 진입점**: `./run.sh verify` / `./run.sh fix` 단 하나. 외부 cron / 별도 CI 없음.
- **검증 코드**: `bin/verify-*.py` ← 이미 자리 잡힌 패턴 확장.
- **정책 SSOT**: `bin/site-policy.yaml` ← Org-side hook과 md verifier가 같은 파일을 읽음.
- **notes 리포 의무**: `lint.sh` gitleaks 유지(secret은 콘텐츠 위생). link 검증은 가져오지 않는다.

### 도구 지도 (참고용 — 채택 도구만 응집)

| 도구 | 영역 | 채택 | 자리 |
|------|------|------|------|
| `gitleaks` (이미 있음, `notes/lint.sh`) | secrets | 그대로 | notes 측 |
| **lychee** (Rust) | 외부 link rot, redirect/deprecated 자동 추적, fragment까지 | ✓ | `flake.nix` devshell → `run.sh` 호출 |
| **자체 `verify-content.py`** (신규) | 가든 특화 패턴 매칭 | ✓ | `bin/` |
| `htmltest` / `markdown-link-check` | (lychee와 영역 중복) | ✗ | — |

### 도구로 못 잡는 — 가든 특화 패턴 (`verify-content.py` 영역)

1. **내부 경로 노출** — `~/repos/`, `/home/junghan/`, `file:///` (호스트 정보 누출 = 보안)
2. **사설 endpoint** — `localhost:`, `127.0.0.1`, `192.168.`, `10.\d`, `172.(1[6-9]\|2\d\|3[01])\.` (사설망 노출 = 보안)
3. **사라진 자기 서브도메인** — `geworfen.junghanacs.com` 같은 alias rot (subdomain takeover 가능성 = 보안)
4. **URL 내 credential** — `https?://[^/]+:[^@/]+@` (basic auth 누출 = 보안)
5. **dangling bracket** — `[desc]` 뒤 target 없음 (도구는 못 잡음. 깨진 링크조차 아닌 텍스트 잔재)
6. **deprecated 자기 도메인** — `*.junghanacs.com` 의 옛 alias map (자체 운영 SSOT만 안다)

### 세 자리 — Org 원본 + Org export hook + md 검증

> 핵심: **Org 원본 파일도 깨졌다.** export hook은 temp buffer만 변환 → GUI Emacs / denotecli / semantic-memory가 원본 읽을 때 여전히 깨진 링크. 따라서 **원본 일괄 정정이 먼저** 필요. export hook은 신규 작성 노트 안전망.

**Stage 1 — Org 원본 일괄 정정** (`bin/fix-org-links.el` 신규)
- emacs batch 실행. denote-export.el daemon 인프라 재활용.
- `bin/site-policy.yaml` SSOT 읽음 (Stage 2/3과 공유).
- 변환 규칙 (확정):
  - `[[file:~/repos/gh/REPO]]` → `[[https://github.com/junghan0611/REPO]]`
  - `[[file:~/repos/gh/REPO/path/to/file.el]]` → `[[https://github.com/junghan0611/REPO/blob/main/path/to/file.el]]`
  - `[[file:~/screenshot/...]]`, `[[file:~/org/.attach/...]]`, `[[file:~/org/...denote-id...]]` 는 **제외** (figure / attach / denote 내부 링크 보호)
  - `https://geworfen.junghanacs.com` → `https://agent.junghanacs.com` 등 host alias 적용
- 동작 방식 (확정): **dry-run 기본 + `--apply` 옵션**. `verify-relref.py --fix` 패턴 답습.
  - `./run.sh fix-org` → 변경 후보 모두 출력 → `y/N` → `./run.sh fix-org --apply`
- 안전:
  - `[[denote:UUID]]` 링크는 절대 건드리지 않음
  - 본문 code/verbatim/src block 내부는 제외 (Org parser 사용, 단순 regex 아님)
  - dry-run 출력에 파일별 before/after diff
- 호출 빈도: yaml에 alias 한 줄 추가될 때마다 일괄 재실행 (idempotent).

**Stage 2 — Org export-time hook** (신규 작성 노트 안전망)
- `lisp/denote-export-config.el` Section 2.3 옆에 hook 두 개:
  - `my/org-rewrite-repo-file-links` — Stage 1과 동일 변환 규칙, temp buffer에 적용
  - `my/org-rewrite-host-alias` — `site-policy.yaml` 의 host_aliases 사전 치환
- 같은 SSOT 읽음. Stage 1이 빠진 사이에 작성된 신규 노트도 export 시점에 보호.
- yaml 로드는 `defvar` 캐시 (worker당 1회).

**Stage 3 — md-side 검증** (가든 회귀 잡이)
- `bin/verify-content.py` 신설. `bin/site-policy.yaml` SSOT 읽음:
  ```yaml
  internal_paths: ["^~/repos/", "^/home/junghan/", "^file://"]
  private_endpoints: ["localhost", "127\\.0\\.0\\.1", "192\\.168\\.", "10\\.", "172\\.(1[6-9]|2\\d|3[01])\\."]
  host_aliases:
    "geworfen.junghanacs.com": "agent.junghanacs.com"
  deprecated_hosts: []          # 완전히 사라진 도메인 — 추후 확장
  credential_in_url: "://[^/]+:[^@/]+@"
  orphan_bracket: true          # dangling [desc] 검출 토글
  lychee:
    skip: ["mailto:", "tel:"]
    max_redirects: 5
  ```
- `./run.sh verify` 흐름 (확장):
  - [1/4] relref (`verify-relref.py --summary`) — 기존
  - [2/4] description (`check-description.sh`) — 기존
  - [3/4] figures (`verify-figures.py`) — 기존
  - **[4/4] content + lychee (`verify-content.py`)** — 신규. 패턴 6종 + 외부 link rot 통합.
- `./run.sh fix` 흐름 (확장):
  - [1/4] relref → [2/4] anchors → [3/4] figures (기존)
  - **[4/4] content** — host alias 자동 치환, dangling bracket → plain text. lychee 결과는 보고만(자동 외부 URL 수정은 안 함).

### SSOT 한 줄 추가 → 세 자리 즉시 반영

`bin/site-policy.yaml` 에 alias 한 줄 추가 →
- **Stage 1** (`fix-org-links.el --apply`) 재실행 → 원본 ~/org 일괄 정정
- **Stage 2** (export hook) → 다음 export부터 신규 노트 자동 보호
- **Stage 3** (`verify-content.py`) → 가든 md 회귀 잡음 + 자동 정정

이 SSOT가 핵심. 시간이 갈수록 alias map은 자라는 자산.

### 진행 상태 (2026-05-19)

**Stage 1a 완료**
- `bin/site-policy.el` — SSOT 초안 (host-aliases, github-user/branch, internal-paths, private-endpoints, credential-in-url, orphan-bracket, lychee)
- `bin/fix-org-links.el` — emacs batch fixer. org-element 기반 (denote/code/verbatim/src-block 자동 보호). dry-run + `--apply` + 로컬 부재 ⚠ 표시. `::N` → `#LN` 라인 anchor 보존.
- `run.sh fix-org` / TUI `O` — 실제 호출, dry-run 후 `y/N` prompt
- `flake.nix` — lychee + python3-pyyaml devshell 추가
- **`~/sync/org` 일괄 변환 적용 완료**: 17 files, 59 changes, ⚠ 6건 로컬 부재 (orgmode-skills, family-config 등 미동기화 repo — Stage 3가 가든 측에서 떨어뜨림)
- **doomemacs-config 커밋**: `476c774` feat(hygiene): add fix-org Stage 1a
- 잔재 검수: `~/sync/org` 전수에서 `[[file:~/repos/gh/...]]` 패턴 **0건**

### 설계 결정 — 검증 자리 분리 (2026-05-19)

~/org 원본과 가든 출력물은 다른 자리다:

| 자리 | 목적 | 깨진 GitHub URL 정책 |
|------|------|----------------------|
| **~/org 원본** | 사람이 보는 자리 / 도구 입력 | **일관성 우선**. file: → GitHub URL로 통일. push 안 됐어도 그대로 둠. 나중에 push되면 자동 회복. |
| **가든 (`notes/content/`)** | 외부 공개 / SEO / 보안 | **퍼블리시 차단 우선**. 404는 plain text로 떨어뜨림 (description만 남김) |

따라서 Stage 1b (별도 verify-org-links 도구)는 **만들지 않음**. 같은 lychee 검증을 가든 측 Stage 3 (`verify-content.py`)에서 한 번에 잡으면 구현 줄어들고 응집도 맞다. ~/org 원본은 깨끗하게 일관성만 유지.

**다음 작업 자리**
1. **`~/sync/org` 커밋** (별도 repo, 사용자가 직접) — 17 파일 변환 결과 영구화
2. **Stage 3 — `bin/verify-content.py`** 신규. `site-policy.el` SSOT 읽음. 패턴 6종 + **lychee로 가든 md 내 GitHub URL 200 OK 검증**. `--fix`는 404 → plain text 정정. `./run.sh verify` / `fix` 단계 [4/4] 추가.
3. 영향받은 노트 재export → 가든 deploy → Stage 3가 broken 6건 정리
4. **Stage 2 — `lisp/denote-export-config.el` export hook**. Stage 1 변환 함수 재사용 (신규 노트도 export 시 자동 일관성). lychee 호출은 안 함 (Stage 3 영역).
5. **D — 메타 4줄 silently drop** (TOP 회귀). 콘텐츠 손실이라 별도 작업.


### 도구 관할 + 빈자리 (2026-05-19 리뷰)

> 정체성: 링크 위생 문제를 **해결**한 것이 아니라 **다룰 수 있는 운영 표면을 세운 것**. Stage 1~3 tooling landed.

> **신뢰 조건 — `GITHUB_TOKEN`**: verify-org-links / verify-content의 lychee 기반 GitHub URL 검증은 token 없으면 **참고용 (advisory)** 이다. token 없이 나온 broken은 secondary abuse rate-limit으로 잘못 분류된 false positive를 다수 포함한다 (실측: ~/org 1420 URL 검증 시 token 없음 411 OK / 84 broken vs token+튜닝 1247 OK / 81 broken — broken 23 → 81로 늘었지만 의미는 정반대로, 이전 84 중 다수가 false positive였다는 뜻). **실제 ~/org 분류 작업은 token 있는 conclusive run 기준으로 한다.**

각 도구의 jurisdiction과 silent 회귀 위험 빈자리:

| 도구 | 자리 | 잡는 것 | 못 잡음 (회귀 위험) |
|------|------|---------|---------------------|
| fix-org-links.el | ~/org 정정 | `~/repos/gh/REPO[/path][::N]` → GitHub URL, host alias, `#LN` | 그 외 file: 경로, denote 깨짐, image, ORPHAN |
| verify-org-links.py | ~/org 검증 (read-only) | `[[github.com/USER/...]]` 404/410 | bare URL, ref-style, image, file:, GitHub 외 도메인 |
| verify-relref.py | 가든 relref | `{{< relref >}}` 6 카테고리, anchor 누출 | relref 외 md link, 외부 URL, 이미지 |
| verify-figures.py | 가든 figure | figure shortcode + `![](src)` 5 카테고리 | ox-hugo silent transform (query-string, NFD/NFC), 외부 이미지 404 |
| check-description.sh | 가든 frontmatter | description/abstract 누락 | 내용 품질 |
| verify-content.py | 가든 콘텐츠 위생 | HOST_ALIAS, INTERNAL_PATH, PRIVATE_ENDPOINT, URL_CRED, GITHUB_404 (md link만) | ORPHAN(비활성), bare URL, ref-style, image, GitHub 외 외부 URL, rate-limit inconclusive |

**빈자리 — 어느 도구도 잡지 못하는 회귀** (다음 follow-up 우선순위):

1. **bare URL 404** (md link 형태 아닌 평문 `https://...`) — verify-content/verify-org-links 둘 다 미검출. lychee scan 확장 필요.
2. **reference-style link** (`[text][ref]` + `[ref]: url`) — 패턴 자체 미인식.
3. **GitHub 외 외부 URL 404** (notion.so, slack archive, 블로그 등) — lychee `--include` 좁힘이라 미검사. 우선순위는 낮음 (대량 외부 검사는 rate-limit/timeout 영향).
4. **외부 이미지 404** (`![alt](https://example.com/img.png)`) — figure pipeline 영역인데 외부 검증 안 함.
5. **frontmatter 안의 URL** — yaml 안은 어느 도구도 안 봄.
6. **ox-hugo silent transform** — figure src에 query-string 추가, 한글 NFD/NFC 깨짐 같은 silent 회귀. UNKNOWN으로 잡힐 수도 ALIVE로 잘못 잡힐 수도.

### Follow-up 우선순위

**높음 (운영 직타)**
- **GitHub token 활용** — `GITHUB_TOKEN` env 또는 site-policy.el로. rate-limit으로 877 inconclusive였던 ~/org 검증을 완전판으로. 안 하면 매 호출 신뢰도 떨어짐.
- **bare URL + reference-style 검출 확장** — verify-content.py에 패턴 추가. 회귀 빈자리 #1 #2 즉시 메움.
- **ORPHAN 정교화** — 현재 비활성. 정교화 후 켜야 비공개 denote 잔재 잡힘. 조건:
  - 코드 펜스 ``` ... ``` 안 제외
  - inline code `...` 안 제외
  - Hugo shortcode `{{< ... >}}` 안 제외
  - description signature (denote-id, 화살표 →, 한글 어미 등)

**중간 (가든 위생 강화)**
- **외부 URL 404 옵션** — lychee `--include` 제한 풀고 전 URL 검사 모드. cron/주기 실행으로 분리.
- **외부 이미지 404** — verify-figures.py 확장 또는 verify-content.py에 image 카테고리.
- **ox-hugo silent transform regression test** — figure src 변환 사례 모음 + 비교 스크립트.

**낮음 (응집 정리)**
- **verify-org-links.py를 Stage 1.5로 명시** — 응집 미학 흐려짐 인정. 도구 헤더/메뉴 주석 갱신.
- **Stage 2 export-time hook** — Stage 1 함수 재사용. 신규 노트가 자동으로 일관성 유지.

### Stage 순서 — 첫 가동 시 (현황)

1. ✓ Stage 1a — PoC 1파일 + ~/org 전체 dry-run 완료
2. ✓ Stage 1a `--apply` — ~/sync/org 일관 변환 + 커밋 (476c774)
3. ✓ Stage 3 PoC — `verify-content.py` 패턴 매칭 + run.sh [4/4] 통합 (2cf5878)
4. ✓ Stage 3 lychee — GITHUB_404 카테고리 통합 (d092647)
5. ✓ 가든 사용자 수동 정리 + 재export — verify 0건. notes repo 11 파일 미커밋 (사용자 작업)
6. ✓ ~/org 매핑 + verify-org-links — 1418 URL → 84 broken, 877 inconclusive (d71b3c5)

---

## ghostel — 0.29.0 머지 후 닷파일 follow-up (2026-05-24)

upstream `dakra/ghostel` 0.27 → 0.29 (40 커밋, 3 릴리스) 우리 fork `fix/korean-ime-commit` 위에 머지 완료 (`junghan0611/ghostel` `505bdbe`). IME 패치 (`8d3320d` + `d9c5b11`) 충돌 0 — `lisp/ghostel.el` 라인만 1838 → 2304로 자연 이동. doomemacs-config 측 활용은 다음 자리.

### Step 0 — sync + 빌드 (user Emacs 자리)

`packages.el` L93~99이 `fix/korean-ime-commit` 픽업 중이라 자동 따라옴.

```bash
~/.config/emacs/bin/doom sync     # straight가 새 커밋 fetch
```
- user Emacs에서 `M-x doom/reload`
- `M-x ghostel` 첫 호출 → `ghostel-module-auto-install 'ask` 빌드 prompt → 0.29.0 zig 모듈 빌드 (libghostty C API → Zig API 전환됨)
- 빌드 후 기본 동작 확인: Pi 세션 띄우기 + 한글 IME 입력 + `evil-ghostel-escape 'terminal` 동작

### Step 1 — 자동 적용 변화 체감 (수정 0)

닷파일 변경 없이 활성화. 체감 후 회귀 있으면 자리에 기록:

- **`ghostel-query-before-killing` default `'auto`** — Pi/Claude/Codex 실행 중 buffer kill 사고 방지. OSC 133 C/D markers로 prompt 자리에선 quiet
- **`ghostel--filter-soft-wraps` O(n²) → O(n)** — Pi 긴 출력 copy mode `M-w` freeze 사라짐
- **CRLF normalization on alt screen 스킵** — tmux/vim/less 레이아웃 깨짐 해소 (DECSET 47/1047/1049 감지)
- **TTY auto-composition 비활성화** — 이모지 + VS-16 (🗂️) 컬럼 드리프트. Pi/Claude/Codex 출력에 직접
- **Linux framebuffer black-on-black** — `unspecified-fg/bg` 인식. laptop/nuc에서 `emacs -nw` 살아남
- **Bash OSC 7 hostname → `gethostname(2)`** — Toolbox/container에서 TRAMP 매 `cd`마다 발동 안 함 (#276)
- **Semi-char mode `M-<digit/punct/uppercase>/SPC` 셸 포워딩** — `M-.`, `M-1`, `M-/` 같은 키가 Pi/셸까지 닿음 (이전엔 `M-a..z`만, 나머지는 Emacs global commands가 가로챘음)

### Step 2 — 추가 후보 (하나씩 켜고 테스트)

세 자리 모두 `lisp/term-config.el`. 한 번에 다 켜지 말고 a → b → c 순서로 하나씩.

**a. `ghostel-glyph-scale-floor 1.0`** — CJK 자연 크기 (#298)
```elisp
;; lisp/term-config.el `(use-package! ghostel ... :config` 안
(setq ghostel-glyph-scale-floor 1.0)
```
- 0 (default) = strict-grid 유지. 1 = 자연 크기 (row 약간 높아짐 trade-off)
- buffer-local이라 ghostel 버퍼만. 다른 버퍼 영향 0
- 테스트: ghostel 세션 두 개 띄워서 0 vs 1 비교 — 한글/이모지 잘림 확인

**b. `global-ghostel-comint-mode 1`** — comint VT parser (0.29 큰 신규)
```elisp
;; lisp/term-config.el 끝에 (사용자가 직접 켜기, 자동화 X)
;; (global-ghostel-comint-mode 1)
```
- `M-x compile`, `M-x shell`, eshell, run.sh export/verify/fix 버퍼에서 truecolor + OSC 8 hyperlink + OSC 7 cwd
- **테스트 전 주의**: font-lock과의 상호작용. 켜기 전 `M-x compile RET ls --color=always RET` 같은 PoC로 색감/faint/inverse 깨지지 않는지 확인
- 깨지면 buffer-local enable로 좁힘 (`ghostel-comint-mode`만)

**c. Multi-terminal navigation leader binding 풀기** (0.28 신규)
```elisp
;; lisp/term-config.el L124~127 주석 자리 풀기 (조건부 — 빈도 누적 후)
(map! :leader
      :desc "Pi (ghostel)"   "j SPC" #'my/pi-ghostel-start
      :desc "Ghostel list"   "j l"   #'ghostel-project-list-buffers
      :desc "Ghostel next"   "j n"   #'ghostel-project-next
      :desc "Ghostel prev"   "j p"   #'ghostel-project-previous)
```
- 닷파일에 "leader binding parked while experimental" 의식적 명시. Pi 세션 동시 N개 띄우는 빈도 누적된 후 결정
- vterm이 daily driver 자리는 그대로 — `j SPC`는 Pi 전용 우회로

### Step 3 — 추가 검토 자리 (낮은 우선순위)

- **`ghostel-prompt-regexp`** — OSC 133 없는 셸 fallback. 기본값이 `$ # % > >>> λ ❯ ➜ →` 이미 인식. oracle/nuc/laptop SSH 첫 진입 자리에서 prompt detect 안 되면 사용자 prompt 패턴 추가
- **macOS `ghostel-macos-login-shell`** — 우리 자리 NixOS라 무관

### Step 4 — `fix/korean-ime-commit` upstream PR 자리 (보류)

`8d3320d Forward IME-committed text to PTY for Emacs input methods` + `d9c5b11 Restrict IME commit forwarding to PTY-forwarding input modes` 두 커밋은 commit message + commentary 잘 정리됨 (Hangul IME `(self-insert-command 1)` 직접 호출 → `[remap]` 우회 → PTY 미전송 → 다음 redraw에 erased 문제, gating 포함). dakra/ghostel에 PR 던질 자리는 있음. 단:

- 이전 PR 시도/토의 있었는지 먼저 확인: `gh pr list -R dakra/ghostel --search "korean ime author:junghan0611"` / `gh issue list -R dakra/ghostel --search "korean ime"`
- 일반 IME (non-Korean quail) 회귀 테스트 자리 정리 필요
- **보류 사유**: 한글 IME 패치는 우리 fork 자리에서 안정. dakra가 받지 않아도 fork로 충분. 우선순위 낮음 — 다른 작업과 트레이드오프

---

## gptel — 흡수됨 (2026-05-24)

이 섹션은 **TOP — gptel OAuth Codex 검증 트랙**으로 흡수. 본문은 그쪽 참조.

운영 노트만 남김:
- PoC 등록한 `get_current_time` tool은 user emacs 메모리 한정 — 재시작 / `doom/reload` 시 사라짐. 파일 수정 0건.
- `+user-info.el` "제안/대안/다음 단계 안내 하지 마세요" 한 줄 (commit `eea14bd`). gpt-5.4 후행 제안 톤 차단용.
- upstream issue: [karthink/gptel#1432](https://github.com/karthink/gptel/issues/1432).
- 우리 advice: `lisp/ai-gptel.el` `+gptel--codex-stream-advice`.

---

## README / AGENTS.md 현행화 (2026-05-21 큐)

`README.md`에 한국어/영어 혼용 자리 누적. 외부 가시성 큰 자리(L211~258 § Garden verify / fix + § Org hygiene 운영 문서)는 한 챕터 분량의 한국어로 작성되어 있음. L11 identity 표기, L67 bin/ 코멘트도 한국어.

### 자리 정리 — 전체 rewrite

부분 patch 아니라 **AGENTS.md와 현행화하면서 전체 다시 정리**.

- AGENTS.md의 영어/한국어 혼용 정책과 일치시킴
- Garden Verify/Fix · Org Hygiene · Garden Deploy Workflow 세 섹션은 AGENTS.md에 이미 영어 골격이 있으니 그것을 SSOT로
- README는 외부 first-touch 자리라 일관성 영어 톤
- 한국어 정체성 표기(GLG/힣)는 유지

### 범위

- `README.md` 전체 (235줄)
- 필요 시 `AGENTS.md` 의 가든 운영 섹션과 cross-reference 갱신
- `snippets/README.md`, `tests/README.org`는 별개 — 외부 가시성 낮아 후순위

### 절차

1. README와 AGENTS.md 같이 읽고 자리/구조 결정
2. 섹션 단위 rewrite (예: § Garden verify / fix를 영어로 + AGENTS.md와 일관)
3. dry-read 한 번 (외부 first-touch 시각)
4. commit + push

이런 정리는 한 번 하면 다음 현행화 사이클까지 안정. 다음 세션 초반 자리.
7. → **다음**: GitHub token 활용 또는 bare URL 확장 (회귀 빈자리 메움)

---

## Google Chat OAuth 토큰 만료 (2026-05-24)

`agenda-stamp.sh` 옆 chat notify가 `invalid_grant "Token has been expired or revoked"`. 한 줄 자리:

```bash
gog auth login    # 재인증
```

- **영향**: 커밋/머지 시 Google Chat 알림 누락. agenda 도장은 정상 작동.
- **회복**: 한 번 인증하면 자동. 다른 자리 영향 없음.
- **발견 자리**: ghostel 0.29.0 머지 푸시 후 chat notify 호출 (`505bdbe`).
