## GitHub 협업 가이드

명령어는 VS Code 또는 RStudio의 Terminal에서 실행합니다.
`OWNER`, `REPOSITORY`와 예시 파일·브랜치 이름은 실제 값으로 바꿔주세요.

### 1. 최초 설정 — 처음 한 번만

커밋에 표시될 이름과 이메일을 설정합니다.

```bash
git config --global user.name "본인 이름"
git config --global user.email "GitHub에 등록한 이메일"
```

저장소를 내 컴퓨터에 내려받고 해당 폴더로 이동합니다.

```bash
git clone https://github.com/OWNER/REPOSITORY.git
cd REPOSITORY
```

이미 clone했다면 다시 할 필요가 없습니다.

### 2. 새로운 작업 시작하기

먼저 변경사항이 남아 있는지 확인합니다.
미저장 작업이 있다면 commit한 후 브랜치를 전환합니다.

```bash
git status
```

main으로 이동하여 최신 코드를 받은 뒤, 새 작업 브랜치를 만듭니다.

```bash
git switch main
git pull --ff-only origin main
git switch -c feature/knn
```

- `switch`: 브랜치 이동
- `pull`: GitHub의 변경사항을 현재 로컬 브랜치에 반영
- `switch -c`: 새 브랜치를 만들면서 이동

브랜치 이름 예시:

- `feature/naive-bayes`: Naive Bayes 구현
- `feature/knn`: kNN 구현
- `feature/evaluation`: 평가 코드 구현
- `fix/preprocessing`: 전처리 오류 수정
- `docs/readme`: README 수정

같은 작업을 이어갈 때는 새로 만들지 않고 기존 브랜치로 이동합니다.

```bash
git switch feature/knn
git pull --ff-only
```

마지막 명령은 해당 브랜치를 처음 push하여 원격 연결을 설정한 이후 사용합니다.

### 3. 변경사항 확인하고 저장하기

코드를 수정하고 파일을 저장한 뒤 실행합니다.

```bash
# 변경된 파일 확인
git status

# 코드 변경 내용 확인
git diff

# 커밋에 포함할 파일 선택
git add R/03_knn.R

# 선택한 변경사항을 내 컴퓨터의 Git 기록에 저장
git commit -m "feat: kNN 모델과 검증 예측 구현"
```

여러 파일을 함께 선택할 수도 있습니다.

```bash
git add R/03_knn.R results/validation/knn.csv
```

`commit`은 로컬 기록을 저장합니다.
GitHub에 올리려면 다음 단계의 `push`가 필요합니다.

### 4. GitHub에 업로드하기

브랜치를 처음 업로드할 때:

```bash
git push -u origin feature/knn
```

`-u`는 로컬 브랜치와 GitHub 브랜치를 연결합니다.
이후 같은 브랜치에서는 다음 명령만 사용하면 됩니다.

```bash
git push
```

### 5. Pull Request로 main에 합치기

push만으로 main에 코드가 합쳐지지는 않습니다.

1. GitHub 저장소에서 `Compare & pull request`를 선택합니다.
2. 대상이 `main`, 작업 브랜치가 본인 브랜치인지 확인합니다.
3. 변경 내용과 실행 확인 방법을 작성합니다.
4. 팀원에게 검토를 요청합니다.
5. 검토 후 `Merge pull request`로 합칩니다.

PR 설명 예시:

- 변경 내용: kNN 모델 구현
- 사용 조건: 기본 정보, 원본 학습 데이터
- 확인 방법: 1994년 학습 → 1995년 검증
- 출력 파일: results/validation/knn.csv

병합된 코드를 내 컴퓨터에도 반영합니다.

```bash
git switch main
git pull --ff-only origin main
```

다음 작업은 최신 main에서 새 브랜치를 만들어 진행합니다.

### 6. 작업 도중 최신 main 반영하기

본인 브랜치에서 작업하는 동안 main이 업데이트됐다면,
현재 작업을 먼저 commit한 뒤 실행합니다.

```bash
git fetch origin
git merge origin/main
```

`fetch`는 원격 변경사항을 내려받고,
`merge`는 최신 main을 현재 작업 브랜치에 합칩니다.

충돌이 발생하면 해당 파일에서 유지할 내용을 정리하고 저장한 뒤:

```bash
git add 충돌을해결한파일
git commit -m "merge: 최신 main 반영 및 충돌 해결"
git push
```

충돌 내용이 불확실하면 해당 파일 담당자와 확인합니다.

### 7. Commit message 작성 규칙

형식:

```text
종류: 무엇을 변경했는지
```

| 종류 | 용도 | 예시 |
|---|---|---|
| feat | 기능 추가 | feat: Naive Bayes 모델 구현 |
| fix | 오류 수정 | fix: 양성 클래스 점수 추출 오류 수정 |
| docs | 문서 수정 | docs: 데이터 변수 설명 추가 |
| refactor | 기능 유지하며 코드 정리 | refactor: 공통 평가 함수 분리 |
| chore | 환경·설정 변경 | chore: 패키지 목록 추가 |

- 한글·영어 모두 가능합니다.
- `update`, `수정`, `최종`보다 변경 내용을 구체적으로 적습니다.
- 하나의 commit에는 서로 관련된 변경사항을 묶습니다.

### 8. 팀 작업 규칙

- main에 직접 push하지 않고 작업 브랜치와 PR을 사용합니다.
- 공통 전처리·평가 코드를 변경할 때는 담당자와 공유합니다.
- push 전 추가한 파일과 변경 내용을 확인합니다.
- `.Rhistory`, `.RData` 등 개인 실행 파일은 `.gitignore`로 제외합니다.
- 예측 결과에는 모델명과 정보 조건을 기록합니다.
- 1996년 최종 평가 결과를 보고 모델 설정을 다시 선택하지 않습니다.

### 자주 사용하는 명령어

| 명령어 | 의미 |
|---|---|
| git status | 현재 브랜치와 변경 파일 확인 |
| git branch | 로컬 브랜치 목록 확인 |
| git switch 브랜치명 | 기존 브랜치로 이동 |
| git switch -c 브랜치명 | 새 브랜치 생성 및 이동 |
| git pull --ff-only | 연결된 원격 브랜치의 변경사항 반영 |
| git add 파일명 | 커밋할 변경사항 선택 |
| git commit -m "메시지" | 로컬 기록 저장 |
| git push | GitHub에 커밋 업로드 |
| git log --oneline -5 | 최근 커밋 5개 확인 |

`pull --ff-only`가 실패하면 로컬과 원격 기록이 갈라졌을 수 있습니다.
오류 메시지를 공유하고 확인한 뒤 진행합니다.
