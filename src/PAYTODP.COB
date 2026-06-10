      *================================================================*
      *  PAYTODP.COB - 현상소 대금 계산 모듈                            *
      *  원본: PAYTODP.PRG (PayToDP)                                    *
      *                                                                *
      *  기능:                                                          *
      *    - 현상소별 미수금 현황 조회                                  *
      *    - 출고일 기준 필터링                                         *
      *    - 현상소 대금 지불 처리                                      *
      *    - 재계산 기능                                                *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYTODP.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 조회 조건
       01  WS-DP-CODE          PIC X(2)   VALUE SPACES.
       01  WS-DP-NAME          PIC X(20)  VALUE SPACES.
       01  WS-START-DATE       PIC X(10)  VALUE SPACES.
       01  WS-END-DATE         PIC X(10)  VALUE SPACES.
       01  WS-OUT-DATE         PIC X(10)  VALUE SPACES.

      *-- 현상소 목록
       01  WS-DP-CNT           PIC 9(2)   VALUE 0.
       01  WS-DP-LIST.
           05  WS-DL-ITEM      OCCURS 20 TIMES.
               10  WS-DL-CODE  PIC X(2).
               10  WS-DL-NAME  PIC X(20).

      *-- 미수금 목록
       01  WS-PEND-CNT         PIC 9(4)   VALUE 0.
       01  WS-PEND-LIST.
           05  WS-PD-ITEM      OCCURS 100 TIMES.
               10  WS-PD-DATE      PIC X(10).
               10  WS-PD-REC-NO    PIC X(8).
               10  WS-PD-CUST-NAME PIC X(20).
               10  WS-PD-ORDCODE   PIC X(3).
               10  WS-PD-ORDDESC   PIC X(16).
               10  WS-PD-SIZECODE  PIC X(2).
               10  WS-PD-QTY       PIC 9(6).
               10  WS-PD-PRICE     PIC 9(10). *> 매입단가
               10  WS-PD-AMOUNT    PIC 9(12). *> 소계(매입)
               10  WS-PD-DP-NAME   PIC X(20).
               10  WS-PD-PAID      PIC 9(1).  *> 지불여부

      *-- 집계 변수
       01  WS-TOTAL-AMOUNT     PIC 9(12)  VALUE 0.
       01  WS-PAID-AMOUNT      PIC 9(12)  VALUE 0.
       01  WS-REMAIN-AMOUNT    PIC 9(12)  VALUE 0.
       01  WS-PAY-NOW          PIC 9(12)  VALUE 0.

      *-- 작업 변수
       01  WS-FOUND            PIC 9(1)   VALUE 0.
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-SQL              PIC X(2000) VALUE SPACES.
       01  WS-TODAY-DATE       PIC X(10)  VALUE SPACES.
       01  WS-CHOICE           PIC X(2)   VALUE SPACES.

      *-- 표시용
       01  WS-DISP-TOT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-PAY         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-REM         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-AMT         PIC ZZZ,ZZZ,ZZZ,ZZ9.

       PROCEDURE DIVISION.

       MAIN-PARA.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY-DATE.
           PERFORM LOAD-DP-LIST.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

      *================================================================*
      * 현상소 목록 로딩
      *================================================================*
       LOAD-DP-LIST.
           MOVE 0 TO WS-DP-CNT.
           MOVE "SELECT code, name FROM dp_shop "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           DISPLAY "  [현상소SQL] " WS-SQL(1:60).

      *================================================================*
      * 메인 루프
      *================================================================*
       MAIN-LOOP.
           PERFORM DISPLAY-HEADER-SCREEN.
           PERFORM INPUT-FILTER-CONDITIONS.
           PERFORM LOAD-DP-PEND-LIST.
           PERFORM DISPLAY-PEND-LIST.
           PERFORM PROCESS-MENU.

      *================================================================*
      * 화면 헤더
      *================================================================*
       DISPLAY-HEADER-SCREEN.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 현 상 소 미 수 금 계 산 】".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY "  현상소코드 │ 현상소명".
           DISPLAY "  ─────────────────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-DP-CNT
               DISPLAY "  " WS-DL-ITEM(WS-IDX).WS-DL-CODE
                       "  │ " WS-DL-ITEM(WS-IDX).WS-DL-NAME
           END-PERFORM.
           DISPLAY "  ─────────────────────────────────────────".

      *================================================================*
      * 조회 조건 입력
      *================================================================*
       INPUT-FILTER-CONDITIONS.
           DISPLAY "  현상소 코드 (전체=Enter): " WITH NO ADVANCING.
           ACCEPT WS-DP-CODE.

           IF WS-DP-CODE NOT = SPACES
               PERFORM VALIDATE-DP-CODE
           ELSE
               MOVE "전    체" TO WS-DP-NAME
           END-IF.

           DISPLAY "  출고일 이후 (YYYY-MM-DD, Enter=전체): "
                   WITH NO ADVANCING.
           ACCEPT WS-OUT-DATE.

      *================================================================*
      * 현상소 코드 유효성 확인
      *================================================================*
       VALIDATE-DP-CODE.
           MOVE 0 TO WS-FOUND.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-DP-CNT
               IF WS-DL-ITEM(WS-IDX).WS-DL-CODE = WS-DP-CODE
                   MOVE WS-DL-ITEM(WS-IDX).WS-DL-NAME TO WS-DP-NAME
                   MOVE 1 TO WS-FOUND
               END-IF
           END-PERFORM.

           IF WS-FOUND = 0
               DISPLAY "  해당 현상소가 없습니다."
               MOVE SPACES TO WS-DP-CODE
               MOVE "전    체" TO WS-DP-NAME
           END-IF.

      *================================================================*
      * 현상소 미수금 목록 조회
      *  - pa_quantity.dpcode 기준으로 그룹핑
      *  - 매입단가(dpprice1) 기준으로 계산
      *================================================================*
       LOAD-DP-PEND-LIST.
           MOVE 0 TO WS-PEND-CNT.
           MOVE 0 TO WS-TOTAL-AMOUNT.
           MOVE 0 TO WS-PAID-AMOUNT.

           IF WS-DP-CODE = SPACES
               IF WS-OUT-DATE = SPACES
                   STRING
                     "SELECT q.date_out, q.no, a.name,"
                     "q.ordercode, IFNULL(o.descript,''),"
                     "q.sizecode, q.p_out,"
                     "IFNULL(p.dpprice1,0) as dp_price,"
                     "q.p_out * IFNULL(p.dpprice1,0) as amount,"
                     "d.name as dp_name "
                     "FROM pa_quantity q "
                     "JOIN pa_amount a ON a.no=q.no "
                     "LEFT JOIN order_code o ON o.code=q.ordercode "
                     "LEFT JOIN price_code p "
                     "  ON p.code=CONCAT(q.ordercode,q.sizecode) "
                     "LEFT JOIN dp_shop d ON d.code=q.dpcode "
                     "WHERE q.dpcode<>'  ' AND q.dpcode<>'99' "
                     "AND q.p_out>0 AND q.deleted=0 "
                     "ORDER BY q.dpcode, q.date_out, q.no"
                     DELIMITED SIZE INTO WS-SQL
               ELSE
                   STRING
                     "SELECT q.date_out, q.no, a.name,"
                     "q.ordercode, IFNULL(o.descript,''),"
                     "q.sizecode, q.p_out,"
                     "IFNULL(p.dpprice1,0) as dp_price,"
                     "q.p_out * IFNULL(p.dpprice1,0) as amount,"
                     "d.name as dp_name "
                     "FROM pa_quantity q "
                     "JOIN pa_amount a ON a.no=q.no "
                     "LEFT JOIN order_code o ON o.code=q.ordercode "
                     "LEFT JOIN price_code p "
                     "  ON p.code=CONCAT(q.ordercode,q.sizecode) "
                     "LEFT JOIN dp_shop d ON d.code=q.dpcode "
                     "WHERE q.dpcode<>'  ' AND q.dpcode<>'99' "
                     "AND q.p_out>0 AND q.deleted=0 "
                     "AND q.date_out >= '" WS-OUT-DATE "' "
                     "ORDER BY q.dpcode, q.date_out, q.no"
                     DELIMITED SIZE INTO WS-SQL
               END-IF
           ELSE
               IF WS-OUT-DATE = SPACES
                   STRING
                     "SELECT q.date_out, q.no, a.name,"
                     "q.ordercode, IFNULL(o.descript,''),"
                     "q.sizecode, q.p_out,"
                     "IFNULL(p.dpprice1,0) as dp_price,"
                     "q.p_out * IFNULL(p.dpprice1,0) as amount,"
                     "d.name as dp_name "
                     "FROM pa_quantity q "
                     "JOIN pa_amount a ON a.no=q.no "
                     "LEFT JOIN order_code o ON o.code=q.ordercode "
                     "LEFT JOIN price_code p "
                     "  ON p.code=CONCAT(q.ordercode,q.sizecode) "
                     "LEFT JOIN dp_shop d ON d.code=q.dpcode "
                     "WHERE q.dpcode='" WS-DP-CODE "' "
                     "AND q.p_out>0 AND q.deleted=0 "
                     "ORDER BY q.date_out, q.no"
                     DELIMITED SIZE INTO WS-SQL
               ELSE
                   STRING
                     "SELECT q.date_out, q.no, a.name,"
                     "q.ordercode, IFNULL(o.descript,''),"
                     "q.sizecode, q.p_out,"
                     "IFNULL(p.dpprice1,0) as dp_price,"
                     "q.p_out * IFNULL(p.dpprice1,0) as amount,"
                     "d.name as dp_name "
                     "FROM pa_quantity q "
                     "JOIN pa_amount a ON a.no=q.no "
                     "LEFT JOIN order_code o ON o.code=q.ordercode "
                     "LEFT JOIN price_code p "
                     "  ON p.code=CONCAT(q.ordercode,q.sizecode) "
                     "LEFT JOIN dp_shop d ON d.code=q.dpcode "
                     "WHERE q.dpcode='" WS-DP-CODE "' "
                     "AND q.p_out>0 AND q.deleted=0 "
                     "AND q.date_out >= '" WS-OUT-DATE "' "
                     "ORDER BY q.date_out, q.no"
                     DELIMITED SIZE INTO WS-SQL
               END-IF
           END-IF.

           DISPLAY "  [미수조회SQL] " WS-SQL(1:100).

      *================================================================*
      * 미수금 목록 표시
      *================================================================*
       DISPLAY-PEND-LIST.
           DISPLAY " ".
           DISPLAY "  현상소: " WS-DP-NAME.
           IF WS-OUT-DATE NOT = SPACES
               DISPLAY "  출고일: " WS-OUT-DATE " 이후"
           END-IF.
           DISPLAY " ".
           DISPLAY "  출고일     │ 접수번호 │ 고객명    "
                   " │ 작업  │ 규격 │ 수량 │   금액     │ 현상소명".
           DISPLAY "  ────────────────────────────────────────"
                   "─────────────────────────────────────────".

           MOVE 0 TO WS-TOTAL-AMOUNT.

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-PEND-CNT
               MOVE WS-PD-ITEM(WS-IDX).WS-PD-AMOUNT TO WS-DISP-AMT
               DISPLAY "  "
                   WS-PD-ITEM(WS-IDX).WS-PD-DATE " │ "
                   WS-PD-ITEM(WS-IDX).WS-PD-REC-NO " │ "
                   WS-PD-ITEM(WS-IDX).WS-PD-CUST-NAME(1:10) " │ "
                   WS-PD-ITEM(WS-IDX).WS-PD-ORDDESC(1:8) " │ "
                   WS-PD-ITEM(WS-IDX).WS-PD-SIZECODE " │ "
                   WS-PD-ITEM(WS-IDX).WS-PD-QTY " │ "
                   WS-DISP-AMT " │ "
                   WS-PD-ITEM(WS-IDX).WS-PD-DP-NAME(1:10)
               ADD WS-PD-ITEM(WS-IDX).WS-PD-AMOUNT
                   TO WS-TOTAL-AMOUNT
           END-PERFORM.

           DISPLAY "  ────────────────────────────────────────"
                   "─────────────────────────────────────────".
           MOVE WS-TOTAL-AMOUNT TO WS-DISP-TOT.
           DISPLAY "  합  계: " WS-DISP-TOT.

      *================================================================*
      * 메뉴 처리
      *================================================================*
       PROCESS-MENU.
           DISPLAY " ".
           DISPLAY "  [1]재계산 [2]지불처리 [3]종료: "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           EVALUATE WS-CHOICE
             WHEN "1"
               PERFORM RECALCULATE
             WHEN "2"
               PERFORM PROCESS-PAYMENT
             WHEN "3"
               MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER
               CONTINUE
           END-EVALUATE.

      *================================================================*
      * 재계산 (집계 SQL)
      *================================================================*
       RECALCULATE.
           DISPLAY " ".
           DISPLAY "  === 현상소별 미수금 집계 ===".

           IF WS-DP-CODE = SPACES
               STRING
                 "SELECT d.name as dp_name,"
                 "COUNT(*) as cnt,"
                 "SUM(q.p_out) as total_qty,"
                 "SUM(q.p_out * IFNULL(p.dpprice1,0)) as total_amt "
                 "FROM pa_quantity q "
                 "LEFT JOIN price_code p "
                 "  ON p.code=CONCAT(q.ordercode,q.sizecode) "
                 "LEFT JOIN dp_shop d ON d.code=q.dpcode "
                 "WHERE q.dpcode<>'  ' AND q.dpcode<>'99' "
                 "AND q.p_out>0 AND q.deleted=0 "
                 "GROUP BY q.dpcode, d.name "
                 "ORDER BY q.dpcode"
                 DELIMITED SIZE INTO WS-SQL
           ELSE
               STRING
                 "SELECT d.name as dp_name,"
                 "COUNT(*) as cnt,"
                 "SUM(q.p_out) as total_qty,"
                 "SUM(q.p_out * IFNULL(p.dpprice1,0)) as total_amt "
                 "FROM pa_quantity q "
                 "LEFT JOIN price_code p "
                 "  ON p.code=CONCAT(q.ordercode,q.sizecode) "
                 "LEFT JOIN dp_shop d ON d.code=q.dpcode "
                 "WHERE q.dpcode='" WS-DP-CODE "' "
                 "AND q.p_out>0 AND q.deleted=0 "
                 "GROUP BY q.dpcode, d.name"
                 DELIMITED SIZE INTO WS-SQL
           END-IF.

           DISPLAY "  [집계SQL] " WS-SQL(1:100).

      *================================================================*
      * 지불 처리 (현상소에 대금 지불)
      *================================================================*
       PROCESS-PAYMENT.
           IF WS-DP-CODE = SPACES
               DISPLAY "  지불할 현상소 코드: " WITH NO ADVANCING.
               ACCEPT WS-DP-CODE
           END-IF.

           MOVE WS-TOTAL-AMOUNT TO WS-DISP-TOT.
           DISPLAY "  지불 대상 금액: " WS-DISP-TOT.
           DISPLAY "  실제 지불 금액: " WITH NO ADVANCING.
           ACCEPT WS-PAY-NOW.

           DISPLAY "  지불을 확정합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           IF WS-CHOICE NOT = "Y" AND WS-CHOICE NOT = "y"
               DISPLAY "  지불을 취소합니다."
               EXIT PARAGRAPH
           END-IF.

      *    지불 처리: dp_inout에 지불 표시 (별도 컬럼 필요 시 스키마 추가)
      *    또는 별도 현금출납 테이블에 지출로 기록
           STRING "INSERT INTO credit"
                  "(namecode,name,deal_date,amount,remain,memo)"
                  " VALUES('DP','" WS-DP-NAME "','"
                  WS-TODAY-DATE "','"
                  WS-PAY-NOW "','0','현상소대금지불-"
                  WS-DP-CODE "')"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [지불기록SQL] " WS-SQL(1:100).

           MOVE WS-PAY-NOW TO WS-DISP-PAY.
           DISPLAY "  지불 처리 완료!  금액: " WS-DISP-PAY.

      *-- 로컬 변수
       01  WS-PAY-NOW          PIC 9(12)  VALUE 0.
