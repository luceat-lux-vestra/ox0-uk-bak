# ox0.uk Curation — Architecture Redesign Blueprint

PR #11(`feat/haskell-curation-production`)에서 검증된 보안·무결성 계약(fail-closed, 무런타임 JS/Python, 4개 정적 파일 출력, `main` 전용 배포, LiquidHaskell `proof-core`)은 그대로 계승하면서, 유지보수성과 확장성을 떨어뜨리던 구조적 문제를 처음부터 다시 설계한 아키텍처와 스캐폴딩입니다.

## 1. 기존 PR #11의 구조적 한계와 재설계 목표

| 영역 | 기존 PR #11 (`research/haskell-topn`) | 재설계 (`ox0-curation`) |
| --- | --- | --- |
| 모듈 계층 | `app/` 아래 18개 모듈이 평면적으로 혼재, 테스트가 `hs-source-dirs: tests, app`로 `app/` 내부 모듈을 직접 끌어다 씀 | `library proof-core` + `library ox0-curation`(5개 계층) + 얇은 `app/Main.hs`로 분리 |
| 정책/설정 | `config/curation.json` 파싱이 5개 모듈에 분산, 다수 한계값과 `origins`가 코드에 하드코딩, 미사용 키 잔존 | `Ox0.Policy` 단일 모듈에서 `aeson` + `Scientific`으로 1회 파싱·검증 후 전 계층에 주입 (하드코딩·미사용 키 제거) |
| JSON 파싱 | `json == 0.11` + 수동 `ReadP` 파서(`WireJson`) + 6개 모듈에 `field`/`integer`/`nested` 헬퍼 중복 | `aeson` + 엄격 경계 래퍼(`Ox0.Codec.StrictJson`: 깊이 제한, 중복 키 거부, 정수/소수 wire 구분)로 단일화 |
| HTTP 전송 | `curl` 서브프로세스 호출, 임시 파일 2개 생성/삭제, `--config -` 문자열 이스케이프, 수동 헤더 파싱 | `http-client` + `http-client-tls` 기반 네이티브 `Ox0.Net.Http` (리다이렉트 차단, 스트리밍 바이트 상한, 모킹 가능한 인터페이스) |
| FFI 경계 | `PublicArtifact.hs`에 `-100`, `1`, `4` OS 매직 넘버 하드코딩 | `Ox0.FFI.AtomicFs.hsc`, `Ox0.FFI.Pcre2.hsc`, `Ox0.FFI.Expat.hsc`로 일관된 `hsc2hs` C 헤더 상수 참조 |
| 러너·의존성 | `curation-proof.yml`은 `ubuntu-24.04`, `pages.yml`은 `ubuntu-latest`로 불일치; GHC/LiquidHaskell 결합 | 전 워크플로우 `ubuntu-latest` 통일 + 프로덕션(`cabal.project`)과 증명(`cabal.proof.project`) 빌드 분리로 프로덕션 GHC 최신 LTS 자동 추종 |

## 2. 패키지 및 모듈 계층 구조

```text
ox0-curation-redesign/
├── config/
│   └── curation.json                  # 미사용 키 제거, 모든 필드가 런타임에 실제 반영
├── .github/
│   ├── dependabot.yml                 # github-actions + cabal 자동 업데이트
│   └── workflows/
│       ├── pages.yml                  # ubuntu-latest, Cabal store 캐시, SHA/attempt 바인딩 유지
│       └── curation-proof.yml         # ubuntu-latest, cabal.proof.project로 LiquidHaskell 격리
└── curation/
    ├── ox0-curation.cabal             # library proof-core / library ox0-curation / exe / test-suite
    ├── cabal.project                  # 프로덕션 빌드 설정 (최신 GHC LTS 추종)
    ├── cabal.proof.project            # LiquidHaskell 전용 설정 (GHC 플러그인 결합 격리)
    ├── src-proof/
    │   └── Ox0/Core/
    │       ├── TopN.hs                # LiquidHaskell 증명 대상 (외부 의존성: base, containers만)
    │       └── BoundedSelection.hs    # LiquidHaskell 증명 대상 (len v <= n)
    ├── src/
    │   └── Ox0/
    │       ├── Policy.hs              # 단일 진실 원천: 전체 config/curation.json ADT 및 엄격 검증
    │       ├── Codec/
    │       │   └── StrictJson.hs      # 깊이 제한, 중복 키 거부, 정수/소수 wire 엄격 구분
    │       ├── Core/
    │       │   └── Rank.hs            # 순수 랭킹(Focus/Featured/Impact/PublicationDecision)
    │       ├── FFI/
    │       │   ├── AtomicFs.hsc       # renameat2(RENAME_NOREPLACE) / renamex_np(RENAME_EXCL)
    │       │   ├── Pcre2.hsc          # PCRE2 match/depth 리소스 상한 래퍼
    │       │   └── Expat.hsc          # Expat DTD/외부 엔티티 즉시 중단 래퍼
    │       ├── Net/
    │       │   ├── Http.hs            # 바운드 HTTPS 클라이언트 (스트리밍 크기/헤더/리다이렉트/Refresh 차단)
    │       │   └── GitHub.hs          # 읽기 전용 GitHub REST + GraphQL 클라이언트
    │       ├── Evidence/
    │       │   ├── Types.hs           # 수집 증거 공통 타입 및 Failure 모델
    │       │   ├── Focus.hs           # PR/Release 수집 (Policy 주입)
    │       │   ├── Featured.hs        # README/Release/Marketplace 수집 (Policy 주입)
    │       │   ├── Impact.hs          # 외부 이슈/PR/GraphQL closure 수집 (state_reason 정책 명시)
    │       │   └── Publications.hs    # RSS/HTML/Sitemap/BlogCatalogue 수집 (Policy.sources 구동)
    │       ├── Site/
    │       │   ├── Contract.hs        # 4개 정적 파일 계약 및 HTML/Sitemap 검증
    │       │   ├── Render.hs          # 템플릿 슬롯 검증 및 카드 렌더링 (Policy 한계값 사용)
    │       │   ├── Artifact.hs        # AtomicFs 기반 무교체 스테이징 및 SHA-256 매니페스트
    │       │   ├── Observation.hs     # 상태 저장/복원 (Policy 슬롯 한계 공유, 하드코딩 제거)
    │       │   ├── Retention.hs       # 48h 보수적 유지 판단 (Policy.publication.retainMaxAgeHours 사용)
    │       │   └── Verify.hs          # Monotonic deadline 기반 라이브 4파일 바이트 검증
    │       └── Pipeline.hs            # 의존성 주입 기반 파이프라인 오케스트레이션
    ├── app/
    │   └── Main.hs                    # 얇은 CLI 진입점 (모든 서브커맨드 usage 동기화)
    └── test/
        └── Spec.hs                    # Policy / Rank / StrictJson / Observation 단위 테스트 진입점
```

## 3. 핵심 설계 결정

### 3.1 `Policy` 단일 진실 원천 (하드코딩 제거)
- `config/curation.json`의 모든 키를 `Ox0.Policy.Policy` 레코드로 1:1 매핑합니다.
- **알 수 없는 키 거부**: 객체 디코딩 시 허용된 키 집합 외의 필드가 있으면 즉시 실패(`fail-closed`)하여, 더 이상 쓰지 않는 설정이 파일에 남아 오해를 부르는 정책 드리프트를 원천 차단합니다.
- **하드코딩 제거**:
  - `Publications`의 `origins`(Knowledge/Research/Writing)를 코드에서 지우고 `policy.publications.sources`에서 직접 읽습니다.
  - `Observation`의 슬롯/카드 상한(`2`, `4`, `3`, `4`)과 `max_state_bytes`, `state_max_age_days`를 모두 `Policy`에서 전달받습니다.
  - `Http`의 `max_feed_bytes`, `max_page_bytes`, `max_live_file_bytes`, `max_origin_seconds`도 모두 `Policy`에서 전달받습니다.
- **미사용 키 정리**: 기존 설정에 남아 있던 `render_max_age_hours`, `refresh_pre_origin_reserve_seconds`, `refresh_post_origin_reserve_seconds`는 `config/curation.json`에서 제거했습니다.

### 3.2 `http-client-tls` 네이티브 바운드 HTTP 전송 (`Ox0.Net.Http`)
- 기존 `curl` 서브프로세스 방식은 요청마다 임시 파일 2개 생성·삭제, `--config -` 문자열 이스케이프, `curl` stdout/헤더 블록 수동 파싱이 필요했습니다.
- 재설계에서는 `HttpTransport` 레코드(실제 구현은 `http-client-tls`, 테스트에서는 순수 인메모리 stub)를 도입합니다.
  - `redirectCount = 0`으로 리다이렉트를 프로토콜 레벨에서 차단합니다.
  - `https://` 스킴만 허용하고, 응답 본문은 청크 단위로 읽어 `maxBytes + 1`에서 즉시 중단합니다(메모리 폭주 방지).
  - `Content-Range`, 비-`identity` `Content-Encoding`, `Refresh` 헤더, 비-UTF-8 `charset`을 헤더 단계에서 즉시 거부합니다.
  - `GITHUB_TOKEN`은 메모리 내 요청 헤더로만 전달되며 프로세스 argv나 디스크에 남지 않습니다.

### 3.3 `proof-core`와 프로덕션 빌드의 GHC 분리
- 사용자 요청대로 러너(`ubuntu-latest`)와 의존성은 최신/LTS를 자동 추종하도록 설계하되, **LiquidHaskell 플러그인만은 GHC 마이너 버전에 강하게 묶여 있다**는 현실적 제약을 아키텍처로 풀었습니다.
  - `pages.yml`은 `cabal.project`로 빌드하며, GHC 최신 안정/LTS 버전과 최신 Hackage 패키지 상한을 자유롭게 추종합니다.
  - `curation-proof.yml`은 `cabal.proof.project`를 사용해 `lib:proof-core`만 LiquidHaskell 호환 GHC로 검증합니다. `proof-core`는 `base`와 `containers` 외에 의존성이 없으므로 프로덕션 의존성 업그레이드와 충돌하지 않습니다.

### 3.4 `Focus` 및 `Impact` 도메인 경계 명확화
- **Focus (`Ox0.Evidence.Focus`)**: PR 비교 API(`/compare/{base}...{head}`)가 404 또는 `changed_files` 불일치를 반환할 때의 동작을 정책 옵션(`on_compare_mismatch: "fail" | "skip_partial"`)으로 명시해, 기존처럼 단일 포크/삭제 브랜치 PR 하나로 Focus 섹션 전체가 매일 `Degraded`로 떨어지는 상황을 제어할 수 있게 했습니다.
- **Impact (`Ox0.Evidence.Impact`)**: 닫힌 외부 이슈 중 `not_planned`로 거절된 항목을 `Report` 후보에서 제외할지 여부(`exclude_not_planned_reports: true`)를 정책에 명시했습니다.

## 4. PR #11에서 새 아키텍처로의 점진적 마이그레이션 순서

1. **1단계 — 패키지 골격 및 `Policy` 도입**: `curation/` 패키지를 추가하고 `Ox0.Core.TopN`, `Ox0.Core.BoundedSelection`, `Ox0.Policy`, `Ox0.Codec.StrictJson`, `Ox0.FFI.AtomicFs`를 컴파일·테스트 통과시킵니다.
2. **2단계 — `SiteContract` 및 126개 회귀 케이스 이관**: 기존 `tests/site-contract-cases.jsonl`과 `SiteContract.hs`의 HTML/Sitemap 검증 로직을 `Ox0.Site.Contract`로 옮겨 100% 통과를 확인합니다.
3. **3단계 — `Net.Http` / `Evidence` 이관**: `curl` 기반 클라이언트를 `Ox0.Net.Http` + `Ox0.Net.GitHub`로 교체하고, 기존 `FocusSpec`, `ImpactSpec`, `PublicationsSpec`, `GitHubEvidenceSpec`를 `HttpTransport` 인메모리 스텁 기반으로 이관합니다.
4. **4단계 — `Pipeline` 및 워크플로우 전환**: `pages.yml`과 `curation-proof.yml`을 `curation/` 기준으로 전환하고, `research/haskell-topn/` 디렉터리를 제거합니다.
