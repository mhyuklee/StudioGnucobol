      *================================================================*
      *  V_CUSTIN.COB - 고객 접수 조회/수정 모듈                        *
      *  원본: V_CUSTIN.PRG (ViewCustIn)                               *
      *                                                                *
      *  기능:                                                          *
      *    - 날짜별 접수 현황 조회                                      *
      *    - 접수 내역 수정 (OrderWindow 재호출)                        *
      *    - 일별 합계 표시 (총거래액, 선불액, 할인액, 미수액)          *
      *    - +/- 키로 날짜 이동                                         *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. V-CUSTIN.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 조회 날짜
       01  WS-INPUT-DATE       PIC X(10)  VALUE SPACES.

      *-- 접수 목록
       01  WS-LIST-CNT         PIC 9(4)   VALUE 0.
       01  WS-LIST-MAX         PIC 9(4)   VALUE 100.
       01  WS-AMT-LIST.
           05  WS-AL-ITEM      OCCURS 100 TIMES.
               10  WS-AL-NO        PIC X(8).
               10  WS-AL-NAME      PIC X(20).
               10  WS-AL-TEL       PIC X(12).
               10  WS-AL-TOTAL     PIC 9(12).
               10  WS-AL-PAY       PIC 9(12).
               10  WS-AL-DISC      PIC 9(12).
               10  WS-AL-REMAIN    PIC 9(12).
               10  WS-AL-ALL-OUT   PIC 9(1).

      *-- 일 합계
       01  WS-SUM-TOTAL        PIC 9(12)  VALUE 0.
       01  WS-SUM-PAY          PIC 9(12)  VALUE 0.
       01  WS-SUM-DISC         PIC 9(12)  VALUE 0.
       01  WS-SUM-REMAIN       PIC 9(12)  VALUE 0.
       01  WS-DAY-CNT          PIC 9(4)   VALUE 0.

      *-- 작업 변수
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-CHOICE           PIC X(10)  VALUE SPACES.
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-TODAY-DATE       PIC X(10)  VALUE SPACES.
       01  WS-SEL-NO           PIC X(8)   VALUE SPACES.

      *-- 표시용
       01  WS-DISP-TOT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-PAY         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-DISC        PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-REM         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-AMT         PIC ZZZ,ZZZ,ZZZ,ZZ9.

       PROCEDURE DIVISION.

       MAIN-PARA.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY-DATE.
           MOVE WS-TODAY-DATE TO WS-INPUT-DATE.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

      *================================================================*
      * 메인 루프
      *================================================================*
       MAIN-LOOP.
           PERFORM LOAD-RECEIPT-LIST.
           PERFORM DISPLAY-RECEIPT-LIST.
           PERFORM PROCESS-COMMAND.

      *================================================================*
      * 날짜별 접수 목록 로딩
      *================================================================*
       LOAD-RECEIPT-LIST.
           MOVE 0 TO WS-LIST-CNT WS-DAY-CNT.
           MOVE 0 TO WS-SUM-TOTAL WS-SUM-PAY
                     WS-SUM-DISC  WS-SUM-REMAIN.

           STRING "SELECT no, name, tel,"
                  "total, payadvance, f_disc,"
                  "(total - payadvance - f_disc) as remain,"
                  "all_out "
                  "FROM pa_amount "
                  "WHERE date_in='" WS-INPUT-DATE
                  "' AND deleted=0 "
                  "ORDER BY no"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [접수조회SQL] " WS-SQL(1:100).

      *    실제 DB 조회 후 WS-AMT-LIST 채움 + 합계 계산

      *================================================================*
      * 접수 목록 표시
      *================================================================*
       DISPLAY-RECEIPT-LIST.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 고객 접수 조회/수정 】     조회일: "
                   WS-INPUT-DATE
                   "  [접수건수: " WS-DAY-CNT "]".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY "  접수번호  │ 고객명        │ 전화번호     "
                   " │    총액     │   미수금".
           DISPLAY "  ──────────────────────────────────────────"
                   "─────────────────────────────────".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               MOVE WS-AL-ITEM(WS-IDX).WS-AL-TOTAL  TO WS-DISP-TOT
               MOVE WS-AL-ITEM(WS-IDX).WS-AL-REMAIN TO WS-DISP-REM
               DISPLAY "  "
                   WS-AL-ITEM(WS-IDX).WS-AL-NO " │ "
                   WS-AL-ITEM(WS-IDX).WS-AL-NAME(1:13) " │ "
                   WS-AL-ITEM(WS-IDX).WS-AL-TEL " │ "
                   WS-DISP-TOT " │ "
                   WS-DISP-REM
               ADD WS-AL-ITEM(WS-IDX).WS-AL-TOTAL  TO WS-SUM-TOTAL
               ADD WS-AL-ITEM(WS-IDX).WS-AL-PAY    TO WS-SUM-PAY
               ADD WS-AL-ITEM(WS-IDX).WS-AL-DISC   TO WS-SUM-DISC
               ADD WS-AL-ITEM(WS-IDX).WS-AL-REMAIN TO WS-SUM-REMAIN
           END-PERFORM.

           DISPLAY "  ──────────────────────────────────────────"
                   "─────────────────────────────────".
           MOVE WS-SUM-TOTAL  TO WS-DISP-TOT.
           MOVE WS-SUM-PAY    TO WS-DISP-PAY.
           MOVE WS-SUM-DISC   TO WS-DISP-DISC.
           MOVE WS-SUM-REMAIN TO WS-DISP-REM.
           DISPLAY "  총거래액: " WS-DISP-TOT
                   "  총선불액: " WS-DISP-PAY.
           DISPLAY "  총할인액: " WS-DISP-DISC
                   "  총미수액: " WS-DISP-REM.

      *================================================================*
      * 명령 처리
      *================================================================*
       PROCESS-COMMAND.
           DISPLAY " ".
           DISPLAY "  명령: [+]다음날 [-]이전날 [D]날짜입력 "
                   "[E]수정 [F]찾기 [Q]종료: "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           EVALUATE WS-CHOICE
             WHEN "+"
               PERFORM NEXT-DAY
             WHEN "-"
               PERFORM PREV-DAY
             WHEN "D" OR "d"
               DISPLAY "  조회 날짜 (YYYY-MM-DD): "
                       WITH NO ADVANCING
               ACCEPT WS-INPUT-DATE
             WHEN "E" OR "e"
               PERFORM MODIFY-RECEIPT
             WHEN "F" OR "f"
               PERFORM FIND-RECEIPT
             WHEN "Q" OR "q"
               MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER
               DISPLAY "  +/-: 날짜이동, D: 날짜지정, "
                       "E: 수정, F: 찾기, Q: 종료"
           END-EVALUATE.

      *================================================================*
      * 다음/이전 날짜 이동
      *================================================================*
       NEXT-DAY.
      *    날짜 +1일 계산 (FUNCTION DATEADD 또는 수동 계산)
           DISPLAY "  다음날로 이동: " WS-INPUT-DATE.
      *    실제 구현에서는 날짜 연산 필요

       PREV-DAY.
           DISPLAY "  이전날로 이동: " WS-INPUT-DATE.

      *================================================================*
      * 접수 수정
      *================================================================*
       MODIFY-RECEIPT.
           DISPLAY "  수정할 접수번호: " WITH NO ADVANCING.
           ACCEPT WS-SEL-NO.

           IF WS-SEL-NO NOT = SPACES
      *        접수 상세 조회 후 수정 모드로 CUST-IN 재호출
               STRING "SELECT * FROM pa_amount WHERE no='"
                      WS-SEL-NO "' AND deleted=0"
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [수정조회SQL] " WS-SQL(1:80)
               DISPLAY "  접수번호 " WS-SEL-NO " 수정 기능 호출"
           END-IF.

      *================================================================*
      * 접수 찾기
      *================================================================*
       FIND-RECEIPT.
           DISPLAY "  찾을 방법: [1]이름 [2]번호: " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           EVALUATE WS-CHOICE
             WHEN "1"
               DISPLAY "  고객명: " WITH NO ADVANCING.
               ACCEPT WS-TODAY-DATE.  *> 임시 재활용
               STRING "SELECT no,name,tel,total,payadvance,f_disc,"
                      "(total-payadvance-f_disc) as remain,all_out "
                      "FROM pa_amount "
                      "WHERE name LIKE '%" WS-TODAY-DATE
                      "%' AND deleted=0 ORDER BY no DESC LIMIT 20"
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [이름찾기SQL] " WS-SQL(1:100)
             WHEN "2"
               DISPLAY "  접수번호: " WITH NO ADVANCING.
               ACCEPT WS-SEL-NO.
               STRING "SELECT no,name,tel,total,payadvance,f_disc,"
                      "(total-payadvance-f_disc) as remain,all_out "
                      "FROM pa_amount WHERE no='"
                      WS-SEL-NO "' AND deleted=0"
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [번호찾기SQL] " WS-SQL(1:100)
             WHEN OTHER
               CONTINUE
           END-EVALUATE.
