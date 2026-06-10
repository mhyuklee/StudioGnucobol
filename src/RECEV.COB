      *================================================================*
      *  RECEV.COB - 작업내역 입력 모듈                                 *
      *  원본: RECEV.PRG  (OrderWindow, ReadGet, UpdateLine)            *
      *                                                                *
      *  원본 구조 분석:                                                *
      *    - TBrowse 기반 그리드 입력 → COBOL SCREEN SECTION으로 변환  *
      *    - 9개 컬럼: 봉투번호|작업코드|작업명|규격코드|규격명        *
      *                |단가|롤수|수량|금액                            *
      *    - F10: 팝업 목록 선택                                        *
      *    - F8: 현재 줄 삭제                                           *
      *    - ESC: 입력 취소                                             *
      *    - Enter/Down: 다음 줄로 이동                                 *
      *                                                                *
      *  호출 방식:                                                     *
      *    CALL "RECEV" USING WS-ORDER-ARRAY WS-TOTAL WS-RC            *
      *    LS-RC: 0=ESC취소, 1=정상완료                                 *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. RECEV.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 입력 행 배열 (최대 20행)
      *    원본: aInput = ARRAY of ARRAY
      *    컬럼: [봉투번호, 작업코드, 작업명, 규격코드, 규격명,
      *           단가, 롤수, 수량, 금액, 수정가능여부]
       01  WS-ROW-MAX          PIC 9(2)    VALUE 20.
       01  WS-ROW-CNT          PIC 9(2)    VALUE 0.   *> 실제 행 수
       01  WS-CUR-ROW          PIC 9(2)    VALUE 1.   *> 현재 커서 행
       01  WS-CUR-COL          PIC 9(2)    VALUE 2.   *> 현재 커서 열(1-9)
       01  WS-GRID.
           05  WS-GRID-ROW     OCCURS 20 TIMES.
               10  WS-GR-ENVNO     PIC 9(2).     *> Col1: 봉투번호
               10  WS-GR-ORDCODE   PIC X(3).     *> Col2: 작업코드
               10  WS-GR-ORDDESC   PIC X(16).    *> Col3: 작업내용
               10  WS-GR-SIZECODE  PIC X(2).     *> Col4: 규격코드
               10  WS-GR-SIZEDESC  PIC X(9).     *> Col5: 규격내용
               10  WS-GR-UNITPRICE PIC 9(10).    *> Col6: 단가
               10  WS-GR-ROLL      PIC 9(2).     *> Col7: 롤수
               10  WS-GR-QTY       PIC 9(6).     *> Col8: 수량
               10  WS-GR-AMOUNT    PIC 9(12).    *> Col9: 금액
               10  WS-GR-CAN-MODI  PIC 9(1).     *> 수정가능(1=가능)

      *-- 코드 배열 캐시 (원본: MEMVAR Ocode, Descript, SizeCode, etc.)
       01  WS-OC-CNT           PIC 9(3)    VALUE 0.
       01  WS-OC-CACHE.
           05  WS-OC-ITEM      OCCURS 50 TIMES.
               10  WS-OCC-CODE PIC X(3).
               10  WS-OCC-DESC PIC X(16).

       01  WS-SC-CNT           PIC 9(3)    VALUE 0.
       01  WS-SC-CACHE.
           05  WS-SC-ITEM      OCCURS 50 TIMES.
               10  WS-SCC-CODE PIC X(2).
               10  WS-SCC-SIZE PIC X(9).

       01  WS-PC-CNT           PIC 9(3)    VALUE 0.
       01  WS-PC-CACHE.
           05  WS-PC-ITEM      OCCURS 200 TIMES.
               10  WS-PCC-CODE PIC X(5).     *> 작업코드3+규격코드2
               10  WS-PCC-PRC1 PIC 9(10).
               10  WS-PCC-PRC2 PIC 9(10).
               10  WS-PCC-PRC3 PIC 9(10).
               10  WS-PCC-PRC4 PIC 9(10).

       01  WS-DP-CNT           PIC 9(2)    VALUE 0.
       01  WS-DP-CACHE.
           05  WS-DP-ITEM      OCCURS 20 TIMES.
               10  WS-DPC-CODE PIC X(2).
               10  WS-DPC-NAME PIC X(20).

      *-- 입력 상태 관련
       01  WS-TOTAL            PIC 9(12)   VALUE 0.
       01  WS-ENV-NO           PIC 9(2)    VALUE 1.
       01  WS-CUR-ENVNO        PIC 9(2)    VALUE 1.
       01  WS-GRID-ACTIVE      PIC 9(1)    VALUE 1.
       01  WS-INPUT-KEY        PIC X(4)    VALUE SPACES.
       01  WS-FOUND-IDX        PIC 9(3)    VALUE 0.

      *-- 단가 후보 (코드 조회 결과)
       01  WS-PRICE-LIST.
           05  WS-PL-ITEM      OCCURS 4 TIMES.
               10  WS-PL-PRICE PIC 9(10).
               10  WS-PL-DESC  PIC X(20).
       01  WS-PRICE-CNT        PIC 9(1)    VALUE 0.
       01  WS-PRICE-CHOICE     PIC 9(1)    VALUE 1.

      *-- 임시 작업 변수
       01  WS-TEMP-CODE        PIC X(5)    VALUE SPACES.
       01  WS-TEMP-STR         PIC X(20)   VALUE SPACES.
       01  WS-TEMP-NUM         PIC 9(12)   VALUE 0.
       01  WS-TEMP-NUM2        PIC S9(12)  VALUE 0.
       01  WS-IDX              PIC 9(4)    VALUE 0.
       01  WS-SQL              PIC X(1000) VALUE SPACES.

      *-- 표시용 편집 변수
       01  WS-DISP-PRICE       PIC ZZZ,ZZZ,ZZZ.
       01  WS-DISP-QTY         PIC Z,ZZZ.
       01  WS-DISP-AMT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-TOTAL       PIC ZZZ,ZZZ,ZZZ,ZZ9.

      *-- 반환 코드
       01  WS-RESULT           PIC S9(4)   VALUE 99.
           88  RES-CANCEL      VALUE 0.
           88  RES-OK          VALUE 1.
           88  RES-IDLE        VALUE 99.

       LINKAGE SECTION.
      *    LS-RC: 0=취소, 1=정상완료
       01  LS-RC               PIC S9(4).

       PROCEDURE DIVISION USING LS-RC.

       MAIN-PARA.
           PERFORM INIT-GRID.
           PERFORM LOAD-CODE-CACHES.
           PERFORM DISPLAY-GRID-HEADER.
           PERFORM GRID-MAIN-LOOP.
           PERFORM CALC-TOTAL.
           MOVE WS-RESULT TO LS-RC.
           STOP RUN.

      *================================================================*
      * 그리드 초기화
      *================================================================*
       INIT-GRID.
           MOVE 1   TO WS-ROW-CNT WS-CUR-ROW WS-ENV-NO WS-CUR-ENVNO.
           MOVE 2   TO WS-CUR-COL.
           MOVE 0   TO WS-TOTAL.
           PERFORM INIT-ONE-ROW(1).

      *================================================================*
      * 빈 행 초기화 (원본: AddOne())
      *================================================================*
       INIT-ONE-ROW.
      *    파라미터: WS-IDX 를 행 번호로 활용
           MOVE WS-CUR-ENVNO      TO WS-GRID-ROW(WS-IDX).WS-GR-ENVNO.
           MOVE SPACES            TO WS-GRID-ROW(WS-IDX).WS-GR-ORDCODE.
           MOVE SPACES            TO WS-GRID-ROW(WS-IDX).WS-GR-ORDDESC.
           MOVE SPACES            TO WS-GRID-ROW(WS-IDX).WS-GR-SIZECODE.
           MOVE SPACES            TO WS-GRID-ROW(WS-IDX).WS-GR-SIZEDESC.
           MOVE 0                 TO WS-GRID-ROW(WS-IDX).WS-GR-UNITPRICE.
           MOVE 0                 TO WS-GRID-ROW(WS-IDX).WS-GR-ROLL.
           MOVE 0                 TO WS-GRID-ROW(WS-IDX).WS-GR-QTY.
           MOVE 0                 TO WS-GRID-ROW(WS-IDX).WS-GR-AMOUNT.
           MOVE 1                 TO WS-GRID-ROW(WS-IDX).WS-GR-CAN-MODI.

      *================================================================*
      * 코드 캐시 로딩
      *================================================================*
       LOAD-CODE-CACHES.
           MOVE 0 TO WS-OC-CNT WS-SC-CNT WS-PC-CNT WS-DP-CNT.

           MOVE "SELECT code, descript FROM order_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           DISPLAY "  [작업코드캐시] " WS-SQL(1:60).

           MOVE "SELECT code, size_name FROM size_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           DISPLAY "  [규격코드캐시] " WS-SQL(1:60).

           MOVE "SELECT code, cprice1, cprice2, cprice3, cprice4 "
                "FROM price_code WHERE deleted=0"
                TO WS-SQL.
           DISPLAY "  [단가캐시] " WS-SQL(1:60).

           MOVE "SELECT code, name FROM dp_shop WHERE deleted=0"
                TO WS-SQL.
           DISPLAY "  [현상소캐시] " WS-SQL(1:60).

      *================================================================*
      * 그리드 헤더 표시
      *================================================================*
       DISPLAY-GRID-HEADER.
           DISPLAY " ".
           DISPLAY "  봉│ 작업코드 │작  업  내  용  "
                   "│규격│규  격  명│    단   가│롤│수량│금     액".
           DISPLAY "  ──┼──────────┼────────────────"
                   "┼────┼──────────┼───────────┼──┼────┼─────────".

      *================================================================*
      * 그리드 메인 루프 (원본: DO WHILE lMore)
      *================================================================*
       GRID-MAIN-LOOP.
           PERFORM UNTIL NOT RES-IDLE
               PERFORM DISPLAY-CURRENT-GRID
               PERFORM PROCESS-CELL-INPUT
           END-PERFORM.

      *================================================================*
      * 현재 그리드 전체 재표시
      *================================================================*
       DISPLAY-CURRENT-GRID.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-ROW-CNT
               PERFORM DISPLAY-ONE-GRID-ROW
           END-PERFORM.

      *================================================================*
      * 한 행 표시
      *================================================================*
       DISPLAY-ONE-GRID-ROW.
           MOVE WS-GRID-ROW(WS-IDX).WS-GR-UNITPRICE TO WS-DISP-PRICE.
           MOVE WS-GRID-ROW(WS-IDX).WS-GR-QTY       TO WS-DISP-QTY.
           MOVE WS-GRID-ROW(WS-IDX).WS-GR-AMOUNT    TO WS-DISP-AMT.

           IF WS-IDX = WS-CUR-ROW
               DISPLAY ">>  "
           ELSE
               DISPLAY "    "
           END-IF.

           DISPLAY WS-GRID-ROW(WS-IDX).WS-GR-ENVNO  " │ "
                   WS-GRID-ROW(WS-IDX).WS-GR-ORDCODE " "
                   " │ "
                   WS-GRID-ROW(WS-IDX).WS-GR-ORDDESC " │ "
                   WS-GRID-ROW(WS-IDX).WS-GR-SIZECODE " │ "
                   WS-GRID-ROW(WS-IDX).WS-GR-SIZEDESC " │ "
                   WS-DISP-PRICE " │ "
                   WS-GRID-ROW(WS-IDX).WS-GR-ROLL " │ "
                   WS-DISP-QTY " │ "
                   WS-DISP-AMT.

      *================================================================*
      * 셀 입력 처리 (원본: ReadGet() → colPos 기반 분기)
      *================================================================*
       PROCESS-CELL-INPUT.
           EVALUATE WS-CUR-COL
               WHEN 1  PERFORM INPUT-COL1-ENVNO
               WHEN 2  PERFORM INPUT-COL2-ORDCODE
               WHEN 3  MOVE 4 TO WS-CUR-COL         *> 작업내용은 읽기전용
               WHEN 4  PERFORM INPUT-COL4-SIZECODE
               WHEN 5  PERFORM INPUT-COL5-SIZEDESC
               WHEN 6  PERFORM INPUT-COL6-UNITPRICE
               WHEN 7  PERFORM INPUT-COL7-ROLL
               WHEN 8  PERFORM INPUT-COL8-QTY
               WHEN OTHER MOVE 1 TO WS-RESULT
           END-EVALUATE.

      *================================================================*
      * Col1: 봉투번호 입력 (원본: colPos==1 블록)
      *  - 위/아래 번호와 연속성 검사
      *================================================================*
       INPUT-COL1-ENVNO.
           DISPLAY "  봉투번호["
                   WS-GRID-ROW(WS-CUR-ROW).WS-GR-ENVNO "]: "
                   WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.

           EVALUATE TRUE
               WHEN WS-TEMP-STR = "ESC" OR WS-TEMP-STR = "0"
                   PERFORM CONFIRM-CANCEL-INPUT
               WHEN WS-TEMP-STR = SPACES
                   MOVE 2 TO WS-CUR-COL
               WHEN OTHER
                   MOVE FUNCTION NUMVAL(WS-TEMP-STR) TO WS-TEMP-NUM
                   MOVE WS-TEMP-NUM TO
                       WS-GRID-ROW(WS-CUR-ROW).WS-GR-ENVNO
                   MOVE WS-TEMP-NUM TO WS-CUR-ENVNO
                   MOVE 2 TO WS-CUR-COL
           END-EVALUATE.

      *================================================================*
      * Col2: 작업코드 입력 (원본: colPos==2, F10=팝업목록)
      *================================================================*
       INPUT-COL2-ORDCODE.
           DISPLAY "  작업코드(F10=목록/ESC=취소): " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.

           EVALUATE TRUE
               WHEN WS-TEMP-STR = "ESC"
                   PERFORM CONFIRM-CANCEL-INPUT
               WHEN WS-TEMP-STR = "F10" OR WS-TEMP-STR = "?"
                   PERFORM POPUP-ORDER-CODE
               WHEN WS-TEMP-STR = "END" OR WS-TEMP-STR = "F2"
                   MOVE 1 TO WS-RESULT
               WHEN WS-TEMP-STR = SPACES
                   MOVE SPACES TO
                       WS-GRID-ROW(WS-CUR-ROW).WS-GR-ORDCODE
                   MOVE SPACES TO
                       WS-GRID-ROW(WS-CUR-ROW).WS-GR-ORDDESC
                   MOVE 1 TO WS-RESULT
               WHEN OTHER
                   PERFORM VALIDATE-AND-SET-ORDCODE
           END-EVALUATE.

      *================================================================*
      * 작업코드 팝업 선택 (원본: BoxMenu(Descript,...))
      *================================================================*
       POPUP-ORDER-CODE.
           DISPLAY " ".
           DISPLAY "  ┌─────────────────────────┐".
           DISPLAY "  │    작 업 코 드 선 택      │".
           DISPLAY "  ├──────┬──────────────────┤".
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-OC-CNT
               DISPLAY "  │ " WS-OCC-CODE OF WS-OC-ITEM(WS-IDX)
                       "  │ " WS-OCC-DESC OF WS-OC-ITEM(WS-IDX)
                       " │"
           END-PERFORM.
           DISPLAY "  └──────┴──────────────────┘".
           DISPLAY "  선택 번호: " WITH NO ADVANCING.
           ACCEPT WS-IDX.

           IF WS-IDX > 0 AND WS-IDX <= WS-OC-CNT
               MOVE WS-OCC-CODE OF WS-OC-ITEM(WS-IDX) TO WS-TEMP-STR
               PERFORM VALIDATE-AND-SET-ORDCODE
           END-IF.

      *================================================================*
      * 작업코드 유효성 검사 후 설정
      *================================================================*
       VALIDATE-AND-SET-ORDCODE.
           MOVE 0 TO WS-FOUND-IDX.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-OC-CNT
               IF WS-OCC-CODE OF WS-OC-ITEM(WS-IDX) =
                  WS-TEMP-STR(1:3)
                   MOVE WS-IDX TO WS-FOUND-IDX
               END-IF
           END-PERFORM.

           IF WS-FOUND-IDX > 0
               MOVE WS-OCC-CODE OF WS-OC-ITEM(WS-FOUND-IDX)
                    TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-ORDCODE
               MOVE WS-OCC-DESC OF WS-OC-ITEM(WS-FOUND-IDX)
                    TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-ORDDESC
               MOVE 4 TO WS-CUR-COL
           ELSE
               DISPLAY "  ** 없는 작업코드입니다. F10으로 목록 확인."
           END-IF.

      *================================================================*
      * Col4: 규격코드 입력 (원본: colPos==4, F10=필터된 팝업)
      *  - 작업코드에 따라 표시 범위 자동 필터링
      *    촬영(1)/현상(2)/필름(5): 71-90
      *    인화(3): 01-50
      *    듀프(4): 51-70
      *================================================================*
       INPUT-COL4-SIZECODE.
           DISPLAY "  규격코드(F10=목록/99=직접입력): " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.

           EVALUATE TRUE
               WHEN WS-TEMP-STR = "ESC"
                   PERFORM CONFIRM-CANCEL-INPUT
               WHEN WS-TEMP-STR = "F10" OR WS-TEMP-STR = "?"
                   PERFORM POPUP-SIZE-CODE
               WHEN WS-TEMP-STR = "99"
      *            예외 규격 직접 입력
                   MOVE "99" TO
                       WS-GRID-ROW(WS-CUR-ROW).WS-GR-SIZECODE
                   MOVE 5 TO WS-CUR-COL
               WHEN WS-TEMP-STR = SPACES
                   MOVE 2 TO WS-CUR-COL
               WHEN OTHER
                   PERFORM VALIDATE-AND-SET-SIZECODE
           END-EVALUATE.

      *================================================================*
      * 규격코드 팝업 (작업코드 기준 필터)
      *================================================================*
       POPUP-SIZE-CODE.
           MOVE WS-GRID-ROW(WS-CUR-ROW).WS-GR-ORDCODE TO WS-TEMP-CODE.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────┐".
           DISPLAY "  │     규 격 코 드 선 택      │".
           DISPLAY "  ├──────┬─────────────────  ┤".

           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-SC-CNT

      *        원본과 동일한 범위 필터 로직
               EVALUATE TRUE
                   WHEN WS-TEMP-CODE(1:1) = "1" OR
                        WS-TEMP-CODE(1:1) = "2" OR
                        WS-TEMP-CODE(1:1) = "5"
                       IF WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) >= "71"
                          AND WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) <= "90"
                           DISPLAY "  │ "
                               WS-SCC-CODE OF WS-SC-ITEM(WS-IDX)
                               " │ "
                               WS-SCC-SIZE OF WS-SC-ITEM(WS-IDX)
                               " │"
                       END-IF
                   WHEN WS-TEMP-CODE(1:1) = "3"
                       IF WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) >= "01"
                          AND WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) <= "50"
                           DISPLAY "  │ "
                               WS-SCC-CODE OF WS-SC-ITEM(WS-IDX)
                               " │ "
                               WS-SCC-SIZE OF WS-SC-ITEM(WS-IDX)
                               " │"
                       END-IF
                   WHEN WS-TEMP-CODE(1:1) = "4"
                       IF WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) >= "51"
                          AND WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) <= "70"
                           DISPLAY "  │ "
                               WS-SCC-CODE OF WS-SC-ITEM(WS-IDX)
                               " │ "
                               WS-SCC-SIZE OF WS-SC-ITEM(WS-IDX)
                               " │"
                       END-IF
                   WHEN OTHER
                       DISPLAY "  │ "
                           WS-SCC-CODE OF WS-SC-ITEM(WS-IDX)
                           " │ "
                           WS-SCC-SIZE OF WS-SC-ITEM(WS-IDX)
                           " │"
               END-EVALUATE
           END-PERFORM.

           DISPLAY "  └──────┴──────────────────  ┘".
           DISPLAY "  규격코드 입력: " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.
           IF WS-TEMP-STR NOT = SPACES
               PERFORM VALIDATE-AND-SET-SIZECODE
           END-IF.

      *================================================================*
      * 규격코드 유효성 검사 후 설정
      *================================================================*
       VALIDATE-AND-SET-SIZECODE.
           MOVE 0 TO WS-FOUND-IDX.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-SC-CNT
               IF WS-SCC-CODE OF WS-SC-ITEM(WS-IDX) =
                  WS-TEMP-STR(1:2)
                   MOVE WS-IDX TO WS-FOUND-IDX
               END-IF
           END-PERFORM.

           IF WS-FOUND-IDX > 0
               MOVE WS-SCC-CODE OF WS-SC-ITEM(WS-FOUND-IDX)
                    TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-SIZECODE
               MOVE WS-SCC-SIZE OF WS-SC-ITEM(WS-FOUND-IDX)
                    TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-SIZEDESC
      *        단가 자동 조회 (UpdateLine 로직)
               PERFORM LOOKUP-AND-SET-PRICE
               MOVE 7 TO WS-CUR-COL
           ELSE
               DISPLAY "  ** 없는 규격코드입니다."
           END-IF.

      *================================================================*
      * Col5: 예외 규격명 직접 입력 (규격코드="99"일 때)
      *================================================================*
       INPUT-COL5-SIZEDESC.
           DISPLAY "  예외규격명 입력: " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.

           IF WS-TEMP-STR NOT = SPACES
               MOVE WS-TEMP-STR TO
                   WS-GRID-ROW(WS-CUR-ROW).WS-GR-SIZEDESC
           END-IF.
           MOVE 6 TO WS-CUR-COL.

      *================================================================*
      * 단가 자동 조회 (원본: UpdateLine → nFound := ASCAN(Pcode,...))
      *  작업코드 3자리 + 규격코드 2자리 = 5자리 복합키로 조회
      *  단가가 여러 개면 팝업으로 선택 (원본: nChoose3)
      *================================================================*
       LOOKUP-AND-SET-PRICE.
           MOVE 0 TO WS-PRICE-CNT WS-FOUND-IDX.
           STRING
               WS-GRID-ROW(WS-CUR-ROW).WS-GR-ORDCODE
               WS-GRID-ROW(WS-CUR-ROW).WS-GR-SIZECODE
               DELIMITED SIZE INTO WS-TEMP-CODE.

      *    원본: 작업코드 3번째 자리를 0으로 교체 후 조회
      *    (e.g. "1  " → "1 0" + size)
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-PC-CNT
               IF WS-PCC-CODE OF WS-PC-ITEM(WS-IDX) = WS-TEMP-CODE
                   ADD 1 TO WS-PRICE-CNT
                   IF WS-PRICE-CNT <= 4
                       MOVE WS-PCC-PRC1 OF WS-PC-ITEM(WS-IDX)
                            TO WS-PL-PRICE OF WS-PL-ITEM(1)
                       MOVE WS-PCC-PRC2 OF WS-PC-ITEM(WS-IDX)
                            TO WS-PL-PRICE OF WS-PL-ITEM(2)
                       MOVE WS-PCC-PRC3 OF WS-PC-ITEM(WS-IDX)
                            TO WS-PL-PRICE OF WS-PL-ITEM(3)
                       MOVE WS-PCC-PRC4 OF WS-PC-ITEM(WS-IDX)
                            TO WS-PL-PRICE OF WS-PL-ITEM(4)
                       MOVE 4 TO WS-PRICE-CNT
                       MOVE WS-IDX TO WS-FOUND-IDX
                   END-IF
               END-IF
           END-PERFORM.

           IF WS-FOUND-IDX > 0
               IF WS-PRICE-CNT = 1
                   MOVE WS-PL-PRICE OF WS-PL-ITEM(1)
                        TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
               ELSE
      *            복수 단가 → 팝업 선택
                   PERFORM POPUP-SELECT-PRICE
               END-IF
           ELSE
               DISPLAY "  ** 단가코드가 없습니다. 직접 입력하세요."
               MOVE 0 TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
           END-IF.

      *================================================================*
      * 복수 단가 팝업 선택
      *================================================================*
       POPUP-SELECT-PRICE.
           DISPLAY " ".
           DISPLAY "  단가를 선택하세요:".
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 4
               MOVE WS-PL-PRICE OF WS-PL-ITEM(WS-IDX) TO WS-DISP-PRICE
               DISPLAY "  [" WS-IDX "] " WS-DISP-PRICE
           END-PERFORM.
           DISPLAY "  선택(1-4): " WITH NO ADVANCING.
           ACCEPT WS-PRICE-CHOICE.

           IF WS-PRICE-CHOICE >= 1 AND WS-PRICE-CHOICE <= 4
               MOVE WS-PL-PRICE OF WS-PL-ITEM(WS-PRICE-CHOICE)
                    TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
           ELSE
               MOVE 0 TO WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
           END-IF.

      *================================================================*
      * Col6: 단가 입력 (자동 조회된 값 표시, 수정 가능)
      *================================================================*
       INPUT-COL6-UNITPRICE.
           MOVE WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
                TO WS-DISP-PRICE.
           DISPLAY "  단가 [" WS-DISP-PRICE "]: " WITH NO ADVANCING.
           ACCEPT WS-TEMP-NUM.

           IF WS-TEMP-NUM > 0
               MOVE WS-TEMP-NUM TO
                   WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
           END-IF.
           MOVE 7 TO WS-CUR-COL.

      *================================================================*
      * Col7: 롤 수 입력
      *================================================================*
       INPUT-COL7-ROLL.
           DISPLAY "  롤 수: " WITH NO ADVANCING.
           ACCEPT WS-TEMP-NUM.
           IF WS-TEMP-NUM >= 0
               MOVE WS-TEMP-NUM TO
                   WS-GRID-ROW(WS-CUR-ROW).WS-GR-ROLL
           END-IF.
           MOVE 8 TO WS-CUR-COL.

      *================================================================*
      * Col8: 수량 입력 → 금액 자동 계산 → 다음 행으로 이동
      *================================================================*
       INPUT-COL8-QTY.
           DISPLAY "  수 량: " WITH NO ADVANCING.
           ACCEPT WS-TEMP-NUM.

           IF WS-TEMP-NUM > 0
               MOVE WS-TEMP-NUM TO
                   WS-GRID-ROW(WS-CUR-ROW).WS-GR-QTY
               MULTIPLY WS-GRID-ROW(WS-CUR-ROW).WS-GR-UNITPRICE
                     BY WS-GRID-ROW(WS-CUR-ROW).WS-GR-QTY
                 GIVING WS-GRID-ROW(WS-CUR-ROW).WS-GR-AMOUNT
               MOVE WS-GRID-ROW(WS-CUR-ROW).WS-GR-AMOUNT
                    TO WS-DISP-AMT
               DISPLAY "  소계: " WS-DISP-AMT

      *        다음 행 추가 또는 완료 확인
               ADD 1 TO WS-ROW-CNT
               IF WS-ROW-CNT > WS-ROW-MAX
                   DISPLAY "  최대 20줄까지 입력 가능합니다."
                   MOVE 1 TO WS-RESULT
               ELSE
                   MOVE WS-ROW-CNT TO WS-IDX
                   PERFORM INIT-ONE-ROW
                   MOVE WS-ROW-CNT TO WS-CUR-ROW
                   MOVE 1 TO WS-CUR-COL
                   PERFORM ASK-MORE-INPUT
               END-IF
           ELSE
               DISPLAY "  수량이 0입니다. 다시 입력하거나 ESC."
           END-IF.

      *================================================================*
      * 추가 입력 여부 확인 (수량 입력 후)
      *================================================================*
       ASK-MORE-INPUT.
           DISPLAY "  계속 입력? (Y=계속/N=완료/ESC=취소): "
                   WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.
           EVALUATE TRUE
               WHEN WS-TEMP-STR = "N" OR WS-TEMP-STR = "n"
                   MOVE 1 TO WS-RESULT
               WHEN WS-TEMP-STR = "ESC"
                   PERFORM CONFIRM-CANCEL-INPUT
               WHEN OTHER
                   MOVE 2 TO WS-CUR-COL   *> 계속 입력
           END-EVALUATE.

      *================================================================*
      * 취소 확인 (원본: YesOrNo 다이얼로그)
      *================================================================*
       CONFIRM-CANCEL-INPUT.
           DISPLAY "  현재 입력을 취소합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.
           IF WS-TEMP-STR = "Y" OR WS-TEMP-STR = "y"
               MOVE 0 TO WS-RESULT
               MOVE WS-ROW-CNT TO WS-IDX
               PERFORM CLEAR-EMPTY-TRAILING-ROWS
           END-IF.

      *================================================================*
      * 말미 빈 행 제거 (원본: DO WHILE EMPTY(ATail) ... ASIZE)
      *================================================================*
       CLEAR-EMPTY-TRAILING-ROWS.
           PERFORM UNTIL WS-ROW-CNT = 0
               IF WS-GRID-ROW(WS-ROW-CNT).WS-GR-ORDCODE = SPACES
                  AND WS-GRID-ROW(WS-ROW-CNT).WS-GR-SIZECODE = SPACES
                   SUBTRACT 1 FROM WS-ROW-CNT
               ELSE
                   EXIT PERFORM
               END-IF
           END-PERFORM.

      *================================================================*
      * 합계 계산 (원본: AEval(aInput, {|a| nTotal += Val(a[9])}) )
      *================================================================*
       CALC-TOTAL.
           MOVE 0 TO WS-TOTAL.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-ROW-CNT
               ADD WS-GRID-ROW(WS-IDX).WS-GR-AMOUNT TO WS-TOTAL
           END-PERFORM.
           MOVE WS-TOTAL TO WS-DISP-TOTAL.
           DISPLAY "  합  계: " WS-DISP-TOTAL.
