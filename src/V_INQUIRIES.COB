      *================================================================*
      *  V_C_IO.COB - 고객별 조회 모듈                                  *
      *  원본: V_C_IO.PRG (ViewCustIO)                                 *
      *                                                                *
      *  기능:                                                          *
      *    - 고객코드/이름/전화번호로 접수이력 조회                     *
      *    - 총거래액, 미수금 확인                                      *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. V-C-IO.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 검색 조건
       01  WS-CUST-CODE        PIC X(4)   VALUE SPACES.
       01  WS-CUST-NAME        PIC X(20)  VALUE SPACES.
       01  WS-CUST-TEL         PIC X(12)  VALUE SPACES.

      *-- 결과 목록
       01  WS-LIST-CNT         PIC 9(4)   VALUE 0.
       01  WS-REC-LIST.
           05  WS-RL-ITEM      OCCURS 100 TIMES.
               10  WS-RL-NO        PIC X(8).
               10  WS-RL-NAME      PIC X(20).
               10  WS-RL-DATE-IN   PIC X(10).
               10  WS-RL-TOTAL     PIC 9(12).
               10  WS-RL-REMAIN    PIC 9(12).
               10  WS-RL-ALL-OUT   PIC 9(1).

      *-- 작업 변수
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-CHOICE           PIC X(10)  VALUE SPACES.
       01  WS-SQL              PIC X(2000) VALUE SPACES.

      *-- 표시용
       01  WS-DISP-TOT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-REM         PIC ZZZ,ZZZ,ZZZ,ZZ9.

       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

       MAIN-LOOP.
           PERFORM DISPLAY-SEARCH-SCREEN.
           PERFORM INPUT-SEARCH-CONDITION.
           IF WS-LIST-CNT > 0
               PERFORM DISPLAY-RESULT-LIST
               PERFORM PROCESS-RESULT-MENU
           END-IF.

       DISPLAY-SEARCH-SCREEN.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 고객별 조회 】".
           DISPLAY "==========================================="
                   "===================================".

       INPUT-SEARCH-CONDITION.
           MOVE SPACES TO WS-CUST-CODE WS-CUST-NAME WS-CUST-TEL.
           DISPLAY "  코  드: " WITH NO ADVANCING.
           ACCEPT WS-CUST-CODE.
           DISPLAY "  고객명: " WITH NO ADVANCING.
           ACCEPT WS-CUST-NAME.
           DISPLAY "  전  화: " WITH NO ADVANCING.
           ACCEPT WS-CUST-TEL.
           PERFORM BUILD-SEARCH-SQL.
           PERFORM EXEC-SEARCH.

       BUILD-SEARCH-SQL.
           MOVE 0 TO WS-LIST-CNT.
           IF WS-CUST-CODE NOT = SPACES
               STRING "SELECT a.no, a.name, a.date_in,"
                      "a.total, (a.total-a.payadvance-a.f_disc) as remain,"
                      "a.all_out "
                      "FROM pa_amount a "
                      "WHERE a.namecode='" WS-CUST-CODE
                      "' AND a.deleted=0 ORDER BY a.no DESC LIMIT 50"
                      DELIMITED SIZE INTO WS-SQL
           ELSE IF WS-CUST-NAME NOT = SPACES
               STRING "SELECT a.no, a.name, a.date_in,"
                      "a.total, (a.total-a.payadvance-a.f_disc) as remain,"
                      "a.all_out "
                      "FROM pa_amount a "
                      "WHERE a.name LIKE '%" WS-CUST-NAME
                      "%' AND a.deleted=0 ORDER BY a.no DESC LIMIT 50"
                      DELIMITED SIZE INTO WS-SQL
           ELSE IF WS-CUST-TEL NOT = SPACES
               STRING "SELECT a.no, a.name, a.date_in,"
                      "a.total, (a.total-a.payadvance-a.f_disc) as remain,"
                      "a.all_out "
                      "FROM pa_amount a "
                      "WHERE a.tel LIKE '%" WS-CUST-TEL
                      "%' AND a.deleted=0 ORDER BY a.no DESC LIMIT 50"
                      DELIMITED SIZE INTO WS-SQL
           ELSE
               DISPLAY "  검색 조건을 입력하세요."
               EXIT PARAGRAPH
           END-IF
           END-IF
           END-IF.
           DISPLAY "  [검색SQL] " WS-SQL(1:100).

       EXEC-SEARCH.
           DISPLAY "  조회 실행 중...".
      *    실제 DB 조회 후 WS-REC-LIST 채움

       DISPLAY-RESULT-LIST.
           DISPLAY " ".
           DISPLAY "  접수번호  │ 고객명              │ 접수일     "
                   " │    총액     │   미수금  │완출".
           DISPLAY "  ──────────────────────────────────────────────"
                   "──────────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               MOVE WS-RL-ITEM(WS-IDX).WS-RL-TOTAL  TO WS-DISP-TOT
               MOVE WS-RL-ITEM(WS-IDX).WS-RL-REMAIN TO WS-DISP-REM
               DISPLAY "  "
                   WS-RL-ITEM(WS-IDX).WS-RL-NO " │ "
                   WS-RL-ITEM(WS-IDX).WS-RL-NAME(1:19) " │ "
                   WS-RL-ITEM(WS-IDX).WS-RL-DATE-IN " │ "
                   WS-DISP-TOT " │ "
                   WS-DISP-REM " │ "
                   WS-RL-ITEM(WS-IDX).WS-RL-ALL-OUT
           END-PERFORM.

       PROCESS-RESULT-MENU.
           DISPLAY "  [Q]종료 [S]재검색: " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           EVALUATE WS-CHOICE
             WHEN "Q" OR "q"  MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER        CONTINUE
           END-EVALUATE.

       END PROGRAM V-C-IO.


      *================================================================*
      *  V_DPIO.COB - 현상소 접수/출고 현황 조회 모듈                   *
      *  원본: V_DPIO.PRG (ViewDP_IO)                                  *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. V-DPIO.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

       01  WS-DP-CODE          PIC X(2)   VALUE SPACES.
       01  WS-DP-NAME          PIC X(20)  VALUE SPACES.
       01  WS-IN-DATE-FROM     PIC X(10)  VALUE SPACES.
       01  WS-ORD-FILTER       PIC X(3)   VALUE SPACES.
       01  WS-SZ-FILTER        PIC X(2)   VALUE SPACES.

       01  WS-LIST-CNT         PIC 9(4)   VALUE 0.
       01  WS-DP-LIST.
           05  WS-DI-ITEM      OCCURS 100 TIMES.
               10  WS-DI-REC-NO    PIC X(8).
               10  WS-DI-ORDCODE   PIC X(3).
               10  WS-DI-ORDDESC   PIC X(16).
               10  WS-DI-ROLL      PIC 9(2).
               10  WS-DI-SIZECODE  PIC X(2).
               10  WS-DI-SIZEDESC  PIC X(8).
               10  WS-DI-DATE-IN   PIC X(10).
               10  WS-DI-DATE-OUT  PIC X(10).

       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-CHOICE           PIC X(10)  VALUE SPACES.
       01  WS-SQL              PIC X(2000) VALUE SPACES.

       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

       MAIN-LOOP.
           PERFORM DISPLAY-DPIO-SCREEN.
           PERFORM INPUT-FILTER.
           PERFORM LOAD-DPIO-LIST.
           PERFORM DISPLAY-DPIO-LIST.
           PERFORM PROCESS-MENU.

       DISPLAY-DPIO-SCREEN.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 현상소 접수/출고 현황 】".
           DISPLAY "==========================================="
                   "===================================".

       INPUT-FILTER.
           DISPLAY "  현상소 코드 (Enter=전체): " WITH NO ADVANCING.
           ACCEPT WS-DP-CODE.
           DISPLAY "  접수일 이후 (YYYY-MM-DD, Enter=전체): "
                   WITH NO ADVANCING.
           ACCEPT WS-IN-DATE-FROM.
           DISPLAY "  작업코드 필터 (Enter=전체): " WITH NO ADVANCING.
           ACCEPT WS-ORD-FILTER.

       LOAD-DPIO-LIST.
           MOVE 0 TO WS-LIST-CNT.
           STRING "SELECT q.no, q.ordercode,"
                  "IFNULL(o.descript,'') as orddesc,"
                  "q.roll, q.sizecode,"
                  "IFNULL(s.size_name,'') as sizedesc,"
                  "q.date_in, q.date_out "
                  "FROM pa_quantity q "
                  "LEFT JOIN order_code o ON o.code=q.ordercode "
                  "LEFT JOIN size_code s ON s.code=q.sizecode "
                  "WHERE q.dpcode='" WS-DP-CODE
                  "' AND q.deleted=0 "
                  "ORDER BY q.date_in, q.no LIMIT 100"
                  DELIMITED SIZE INTO WS-SQL.

           IF WS-DP-CODE = SPACES
               STRING "SELECT q.no, q.ordercode,"
                      "IFNULL(o.descript,'') as orddesc,"
                      "q.roll, q.sizecode,"
                      "IFNULL(s.size_name,'') as sizedesc,"
                      "q.date_in, q.date_out "
                      "FROM pa_quantity q "
                      "LEFT JOIN order_code o ON o.code=q.ordercode "
                      "LEFT JOIN size_code s ON s.code=q.sizecode "
                      "WHERE q.dpcode NOT IN ('  ','99') "
                      "AND q.deleted=0 "
                      "ORDER BY q.dpcode, q.date_in, q.no LIMIT 100"
                      DELIMITED SIZE INTO WS-SQL
           END-IF.
           DISPLAY "  [현황SQL] " WS-SQL(1:100).

       DISPLAY-DPIO-LIST.
           DISPLAY " ".
           DISPLAY "  접수번호  │ 작업구분        │ 롤 │ 규격  "
                   " │ 접수일     │ 출고일".
           DISPLAY "  ──────────────────────────────────────────"
                   "─────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               DISPLAY "  "
                   WS-DI-ITEM(WS-IDX).WS-DI-REC-NO " │ "
                   WS-DI-ITEM(WS-IDX).WS-DI-ORDDESC(1:14) " │ "
                   WS-DI-ITEM(WS-IDX).WS-DI-ROLL " │ "
                   WS-DI-ITEM(WS-IDX).WS-DI-SIZEDESC " │ "
                   WS-DI-ITEM(WS-IDX).WS-DI-DATE-IN " │ "
                   WS-DI-ITEM(WS-IDX).WS-DI-DATE-OUT
           END-PERFORM.

       PROCESS-MENU.
           DISPLAY "  [1]현상소대금 [Q]종료: " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           EVALUATE WS-CHOICE
             WHEN "1"  CALL "PAYTODP"
             WHEN "Q" OR "q"  MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER  CONTINUE
           END-EVALUATE.

       END PROGRAM V-DPIO.


      *================================================================*
      *  V_PEND.COB - 미수금 관리 모듈                                  *
      *  원본: V_PEND.PRG (ViewPendData)                               *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. V-PEND.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

       01  WS-SEARCH-CODE      PIC X(4)   VALUE SPACES.
       01  WS-SEARCH-NAME      PIC X(20)  VALUE SPACES.

       01  WS-LIST-CNT         PIC 9(4)   VALUE 0.
       01  WS-PEND-LIST.
           05  WS-PL-ITEM      OCCURS 100 TIMES.
               10  WS-PL-CODE      PIC X(4).
               10  WS-PL-NAME      PIC X(20).
               10  WS-PL-TOTAL     PIC 9(12).
               10  WS-PL-PAID      PIC 9(12).
               10  WS-PL-REMAIN    PIC 9(12).
               10  WS-PL-LAST-DATE PIC X(10).

       01  WS-GRAND-TOTAL      PIC 9(12)  VALUE 0.
       01  WS-GRAND-REMAIN     PIC 9(12)  VALUE 0.

       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-CHOICE           PIC X(10)  VALUE SPACES.
       01  WS-SQL              PIC X(2000) VALUE SPACES.
       01  WS-SEL-CODE         PIC X(4)   VALUE SPACES.

       01  WS-DISP-TOT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-REM         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-PAY         PIC ZZZ,ZZZ,ZZZ,ZZ9.

       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

       MAIN-LOOP.
           PERFORM LOAD-PEND-LIST.
           PERFORM DISPLAY-PEND-LIST.
           PERFORM PROCESS-MENU.

      *----------------------------------------------------------------
      * 미수금 고객 목록 (고객별 집계)
      *----------------------------------------------------------------
       LOAD-PEND-LIST.
           MOVE 0 TO WS-LIST-CNT WS-GRAND-TOTAL WS-GRAND-REMAIN.
           STRING "SELECT p.code, p.name,"
                  "IFNULL(SUM(a.total),0) as total,"
                  "IFNULL(SUM(a.payadvance+a.f_disc),0) as paid,"
                  "IFNULL(SUM(a.total-a.payadvance-a.f_disc),0) as remain,"
                  "MAX(a.date_in) as last_date "
                  "FROM person p "
                  "JOIN pa_amount a ON a.namecode=p.code "
                  "WHERE p.deleted=0 AND a.deleted=0 "
                  "AND (a.total - a.payadvance - a.f_disc) > 0 "
                  "GROUP BY p.code, p.name "
                  "HAVING remain > 0 "
                  "ORDER BY p.name"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [미수조회SQL] " WS-SQL(1:100).

       DISPLAY-PEND-LIST.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 미 수 금 관 리 】".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY "  코드 │ 고객명              │    총거래액"
                   "  │    선불/할인  │    미수금".
           DISPLAY "  ──────────────────────────────────────────"
                   "──────────────────────────────────".

           MOVE 0 TO WS-GRAND-TOTAL WS-GRAND-REMAIN.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-TOTAL  TO WS-DISP-TOT
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-PAID   TO WS-DISP-PAY
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-REMAIN TO WS-DISP-REM
               DISPLAY "  "
                   WS-PL-ITEM(WS-IDX).WS-PL-CODE " │ "
                   WS-PL-ITEM(WS-IDX).WS-PL-NAME(1:19) " │ "
                   WS-DISP-TOT " │ "
                   WS-DISP-PAY " │ "
                   WS-DISP-REM
               ADD WS-PL-ITEM(WS-IDX).WS-PL-TOTAL
                   TO WS-GRAND-TOTAL
               ADD WS-PL-ITEM(WS-IDX).WS-PL-REMAIN
                   TO WS-GRAND-REMAIN
           END-PERFORM.

           DISPLAY "  ──────────────────────────────────────────"
                   "──────────────────────────────────".
           MOVE WS-GRAND-TOTAL  TO WS-DISP-TOT.
           MOVE WS-GRAND-REMAIN TO WS-DISP-REM.
           DISPLAY "  합  계        총거래: " WS-DISP-TOT
                   "  총미수: " WS-DISP-REM.

       PROCESS-MENU.
           DISPLAY "  [D]상세 [F]찾기 [P]출력 [Q]종료: "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           EVALUATE WS-CHOICE
             WHEN "D" OR "d"
               PERFORM SHOW-DETAIL
             WHEN "F" OR "f"
               PERFORM FIND-CUSTOMER
             WHEN "P" OR "p"
               PERFORM PRINT-PEND
             WHEN "Q" OR "q"
               MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER
               CONTINUE
           END-EVALUATE.

       SHOW-DETAIL.
           DISPLAY "  고객 코드: " WITH NO ADVANCING.
           ACCEPT WS-SEL-CODE.
           STRING "SELECT a.no, a.date_in, a.total,"
                  "a.payadvance+a.f_disc as paid,"
                  "(a.total-a.payadvance-a.f_disc) as remain "
                  "FROM pa_amount a "
                  "WHERE a.namecode='" WS-SEL-CODE
                  "' AND a.deleted=0 "
                  "AND (a.total-a.payadvance-a.f_disc) > 0 "
                  "ORDER BY a.no"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [상세SQL] " WS-SQL(1:100).

       FIND-CUSTOMER.
           DISPLAY "  고객명: " WITH NO ADVANCING.
           ACCEPT WS-SEARCH-NAME.
           STRING "SELECT p.code, p.name,"
                  "IFNULL(SUM(a.total-a.payadvance-a.f_disc),0) as remain "
                  "FROM person p "
                  "JOIN pa_amount a ON a.namecode=p.code "
                  "WHERE p.name LIKE '%" WS-SEARCH-NAME
                  "%' AND p.deleted=0 AND a.deleted=0 "
                  "GROUP BY p.code, p.name HAVING remain > 0"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [검색SQL] " WS-SQL(1:100).

       PRINT-PEND.
           DISPLAY "  미수금 목록 출력 중...".
           DISPLAY "  (실제 프린트는 SET DEVICE TO PRINTER 사용)".

       END PROGRAM V-PEND.


      *================================================================*
      *  V_T_WORK.COB - 총 작업 현황 모듈                               *
      *  원본: V_T_WORK.PRG (ViewTotalWork)                            *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. V-T-WORK.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

       01  WS-IN-DATE-FROM     PIC X(10)  VALUE SPACES.
       01  WS-PROMISE-DATE     PIC X(10)  VALUE SPACES.

       01  WS-LIST-CNT         PIC 9(4)   VALUE 0.
       01  WS-WORK-LIST.
           05  WS-WL-ITEM      OCCURS 100 TIMES.
               10  WS-WL-NO        PIC X(8).
               10  WS-WL-ORDCODE   PIC X(3).
               10  WS-WL-ORDDESC   PIC X(16).
               10  WS-WL-ROLL      PIC 9(2).
               10  WS-WL-SIZECODE  PIC X(2).
               10  WS-WL-SIZEDESC  PIC X(8).
               10  WS-WL-QTY       PIC 9(6).
               10  WS-WL-P-OUT     PIC 9(6).

       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-CHOICE           PIC X(10)  VALUE SPACES.
       01  WS-SQL              PIC X(2000) VALUE SPACES.

       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

       MAIN-LOOP.
           PERFORM DISPLAY-HEADER.
           PERFORM INPUT-FILTER.
           PERFORM LOAD-WORK-LIST.
           PERFORM DISPLAY-WORK-LIST.
           PERFORM PROCESS-MENU.

       DISPLAY-HEADER.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 총 작 업 현 황 】".
           DISPLAY "==========================================="
                   "===================================".

       INPUT-FILTER.
           DISPLAY "  접수일 이후 (YYYY-MM-DD, Enter=전체): "
                   WITH NO ADVANCING.
           ACCEPT WS-IN-DATE-FROM.
           DISPLAY "  약속일 (YYYY-MM-DD, Enter=전체): "
                   WITH NO ADVANCING.
           ACCEPT WS-PROMISE-DATE.

       LOAD-WORK-LIST.
           MOVE 0 TO WS-LIST-CNT.

           IF WS-IN-DATE-FROM = SPACES AND WS-PROMISE-DATE = SPACES
               STRING "SELECT q.no, q.ordercode,"
                      "IFNULL(o.descript,'') as orddesc,"
                      "q.roll, q.sizecode,"
                      "IFNULL(s.size_name,'') as sizedesc,"
                      "q.qty, q.p_out "
                      "FROM pa_quantity q "
                      "LEFT JOIN order_code o ON o.code=q.ordercode "
                      "LEFT JOIN size_code s ON s.code=q.sizecode "
                      "WHERE q.deleted=0 "
                      "ORDER BY q.date_in, q.no LIMIT 100"
                      DELIMITED SIZE INTO WS-SQL
           ELSE IF WS-IN-DATE-FROM NOT = SPACES
                   AND WS-PROMISE-DATE = SPACES
               STRING "SELECT q.no, q.ordercode,"
                      "IFNULL(o.descript,'') as orddesc,"
                      "q.roll, q.sizecode,"
                      "IFNULL(s.size_name,'') as sizedesc,"
                      "q.qty, q.p_out "
                      "FROM pa_quantity q "
                      "JOIN pa_amount a ON a.no=q.no "
                      "LEFT JOIN order_code o ON o.code=q.ordercode "
                      "LEFT JOIN size_code s ON s.code=q.sizecode "
                      "WHERE q.deleted=0 "
                      "AND a.date_in >= '" WS-IN-DATE-FROM "' "
                      "ORDER BY q.date_in, q.no LIMIT 100"
                      DELIMITED SIZE INTO WS-SQL
           ELSE
               STRING "SELECT q.no, q.ordercode,"
                      "IFNULL(o.descript,'') as orddesc,"
                      "q.roll, q.sizecode,"
                      "IFNULL(s.size_name,'') as sizedesc,"
                      "q.qty, q.p_out "
                      "FROM pa_quantity q "
                      "JOIN pa_amount a ON a.no=q.no "
                      "LEFT JOIN order_code o ON o.code=q.ordercode "
                      "LEFT JOIN size_code s ON s.code=q.sizecode "
                      "WHERE q.deleted=0 "
                      "AND a.date_in >= '" WS-IN-DATE-FROM "' "
                      "AND a.promise <= '" WS-PROMISE-DATE "' "
                      "ORDER BY q.date_in, q.no LIMIT 100"
                      DELIMITED SIZE INTO WS-SQL
           END-IF
           END-IF.
           DISPLAY "  [작업현황SQL] " WS-SQL(1:100).

       DISPLAY-WORK-LIST.
           DISPLAY " ".
           DISPLAY "  접수번호  │ 작업구분        │ 롤 │ 규격  "
                   " │ 수  량 │ 찾아간양".
           DISPLAY "  ──────────────────────────────────────────"
                   "──────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               DISPLAY "  "
                   WS-WL-ITEM(WS-IDX).WS-WL-NO " │ "
                   WS-WL-ITEM(WS-IDX).WS-WL-ORDDESC(1:14) " │ "
                   WS-WL-ITEM(WS-IDX).WS-WL-ROLL " │ "
                   WS-WL-ITEM(WS-IDX).WS-WL-SIZEDESC " │ "
                   WS-WL-ITEM(WS-IDX).WS-WL-QTY " │ "
                   WS-WL-ITEM(WS-IDX).WS-WL-P-OUT
           END-PERFORM.

       PROCESS-MENU.
           DISPLAY "  [F]찾기 [Q]종료: " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           EVALUATE WS-CHOICE
             WHEN "Q" OR "q"  MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER        CONTINUE
           END-EVALUATE.

       END PROGRAM V-T-WORK.
