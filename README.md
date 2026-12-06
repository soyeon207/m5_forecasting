# M5 월마트 재고관리 분석 · 코드 시연

프로젝트를 연 뒤 RStudio 콘솔에서 실행한다.

```r
source("main.R", encoding = "UTF-8")
```

전처리 → 판매 분석 → 기존 5개 재고 실험 → 성능 평가 → **시연용 차트 13개와 핵심 결과표 4개**가 자동 생성된다. 분석 결과는 `results/experiments_실행시각/`, 시연 자료는 그 안의 `demo/`에 저장된다.

원본 PNG와 RStudio 시연 화면에는 제목·부제·해석·한계 문구를 넣지 않는다. 축 이름·단위·수치·상품명·범례는 유지한다. 분리한 기존 문구는 파일명별로 연결한 `chart_notes.html` 문서에 저장한다. 데이터 계산은 바꾸지 않는다. 검증 기록과 중간 데이터는 숨김 폴더 `.cache/`에 보관한다.

## 시연 중 차트와 결과표 보기

RStudio에서는 차트가 Plots 창에 차례로 그려진다. 원하는 그림과 표는 다시 열 수 있다.

```r
demo_result$figures                         # 차트 ID 목록
demo_result$show_chart("C06_experiment_service")  # 전체 성과 비교
demo_result$show_chart("C08_type_performance")    # 상품 유형별 성과
demo_result$show_chart("C10_daily_policy")        # 발표 7-3: 날짜별 ROP·SS
demo_result$show_chart("C11_inventory_path")      # 발표 7-4: 실제 재고·발주·입고
View(demo_result$tables$performance)        # 실험별 성과
View(demo_result$tables$inventory)          # 대표 상품의 EOQ·Q·SS·ROP
View(demo_result$tables$by_type)            # 유형별 성과
View(demo_result$tables$by_normality)        # 4일 합계 정규성별 성과
demo_result$notes                          # 이미지별 제목·설명·한계 문서 경로
```

재고 기준 표는 학습 통계로 선정한 대표 상품 3개 × 기본/최종 모형이다. SS·ROP의 최소/최대는 평가 365일 범위이며 고정 정책값이 아니다. 전체 상품별 원천 결과는 각 실험 폴더에 있다.

발표 자료 7-3·7-4에 대응하는 C10·C11은 7-2의 예시 상품 `FOODS_3_252`를 함께 사용한다. C10은 평가 시작일부터 35일간 실제 적용한 ROP·SS, C11은 평가 365일의 일말 재고와 발주·입고일을 보여준다. 기존 C09의 성과 유형별 56일 사례와 구분한다. 이 상품은 기본·최종 모형 모두 품절 0일이므로 품절 감소 사례로 설명하지 않는다. 제목·근거 수치·한계는 문구 대응 문서에서 확인한다.

## 시뮬레이션을 다시 돌리지 않고 시각화만 시연

```r
source("visualization/run_all.R", encoding = "UTF-8")
```

이 경우 기본 입력은 최초 기준 결과 `results/experiments_20261203_081223/`, 출력은 `reports/demo/`다. 자동으로 최신 결과 폴더를 추측하지 않는다. 다른 실행을 사용할 때는 경로를 직접 지정한다.

```r
source("visualization/pipeline.R", encoding = "UTF-8")
demo_result <- generate_demo(
  results_dir = "results/experiments_원하는실행시각",
  output_dir = "reports/demo_원하는실행시각"
)
```

터미널에서는 `Rscript --vanilla main.R` 또는 `Rscript --vanilla visualization/run_all.R`를 사용한다. 터미널 실행은 PNG를 저장하고 성과표를 출력하며 Plots 창은 열지 않는다.

## 코드 구성

- `main.R`: 분석과 시연 생성 순서 관리. `generate_demo_outputs <- FALSE`이면 분석까지만 실행.
- `scripts/01`–`05`: 기존 전처리·판매 분석·재고모형·시뮬레이션·성과 평가. 계산 변경 없음.
- `visualization/pipeline.R`: 시연 실행 함수. 분석 변수와 분리된 환경에서 실행.
- `visualization/01_prepare_data.R`: 결과 집계와 수치 검증.
- `visualization/02_charts.R`: 기존 차트 11개와 발표 7-3·7-4에 대응하는 차트 2개 생성.
- `visualization/03_demo_results.R`: 재고 기준·실험별·유형별·정규성별 핵심 결과표.
- `visualization/04_chart_notes.R`: 이미지별 기존 제목·설명·한계 문구 대응 문서.

전체 발표 가이드는 생성하지 않으며, 이미지에서 분리한 문구만 별도 문서에 보관한다. `visualization/run_all.R`의 선택 인수 `demo`와 `all`은 모두 시연 자료와 문구 대응 문서를 생성한다. 새 실행 결과와 설치 패키지는 Git에서 제외한다. 이미 추적 중인 원자료·기준 결과는 그대로 사용한다.

현재 시연은 승인된 CA_1·학습 365일/평가 365일·기존 5개 실험을 대상으로 한다. `run_z_experiments <- FALSE`일 때는 시연 생성도 꺼야 한다. 별도 R 라이브러리 `.r-library/`가 있으면 사용하며, 한글 글꼴 기본값은 Apple SD Gothic Neo다. 다른 OS에서는 설치된 글꼴명을 `M5_FONT`로 지정한다.
