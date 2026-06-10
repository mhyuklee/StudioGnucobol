      *================================================================*
      *  DPOUT.COB - 현상소 출고 모듈                                   *
      *  원본: DPOUT.PRG                                                *
      *                                                                *
      *  기능:                                                          *
      *    - 현상소 코드 / 고객접수번호 입력                            *
      *    - 현상소에서 돌아온 수량 입력 (출고량)                      *
      *    - dp_inout.p_out, date_out 갱신                             *
      *    - pa_quantity.p_out, date_out 갱신                          *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DPOUT.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 입력 변수
       01  WS-DP-CODE          PIC X(2)   VALUE SPACES.
       01  WS-DP-NAME          PIC X(20)  VALUE SPACES.
       01  WS-CUST-NO          PIC X(8)   VALUE SPACES.
       01  WS-CUST-NAME        PIC X(20)  VALUE SPACES.
       01  WS-ENVELOPE-NO      PIC 9(2)   VALUE 1.
       01  WS-DP-REC-NO        PIC X(6)   VALUE SPACES.
       01  WS-DP-DATE          PIC X(10)  VALUE SPACES.

      *-- 현상소 코드 배열
       01  WS-DP-CNT           PIC 9(2)   VALUE 0.
       01  WS-DP-LIST.
           05  WS-DL-ITEM      OCCURS 20 TIMES.
               10  WS-DL-CODE  PIC X(2).
               10  WS-DL-NAME  PIC X(20).

      *-- 출고 항목 목록
       01  WS-QTY-CNT          PIC 9(2)   VALUE 0.
       01  WS-QTY-LIST.
           05  WS-QL-ITEM      OCCURS 20 TIMES.
               10  WS-QL-DI-ID     PIC 9(9).
               10  WS-QL-PQ-ID     PIC 9(9).
               10  WS-QL-ENVNO     PIC 9(2).
               10  WS-QL-ORDCODE   PIC X(3).
               10  WS-QL-ORDDESC   PIC X(16).
               10  WS-QL-SIZECODE  PIC X(2).
               10  WS-QL-SIZEDESC  PIC X(8).
               10  WS-QL-QTY       PIC 9(6).   *> 접수량
               10  WS-QL-P-OUT     PIC 9(6).   *> 출고량 (입력)
               10  WS-QL-PREV-OUT  PIC 9(6).   *> 기출고량

      *-- 작업 변수
       01  WS-FOUND            PIC 9(1)   VALUE 0.
       01  WS-CONTINUE         PIC 9(1)   VALUE 1.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-NEW-OUT          PIC 9(6)   VALUE 0.
       01  WS-OLD-OUT          PIC 9(6)   VALUE 0.
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-TODAY-DATE       PIC X(10)  VALUE SPACES.
       01  WS-CHOICE           PIC X(2)   VALUE SPACES.

       PROCEDURE DIVISION.

       MAIN-PARA.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY-DATE.
           PERFORM LOAD-DP-LIST.
           PERFORM MAIN-LOOP UNTIL WS-CONTINUE = 0.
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
           PERFORM DISPLAY-DPOUT-SCREEN.
           PERFORM INPUT-DP-CODE.
           IF WS-FOUND = 1
               PERFORM INPUT-CUST-RECEIPT-NO
               IF WS-FOUND = 1
                   PERFORM DISPLAY-OUT-LIST
                   PERFORM INPUT-OUT-QUANTITIES
                   PERFORM SAVE-DP-OUT
               END-IF
           END-IF.
           PERFORM ASK-CONTINUE.

      *================================================================*
      * 화면 표시
      *================================================================*
       DISPLAY-DPOUT-SCREEN.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 현 상 소 출 고 】     출고일: "
                   WS-TODAY-DATE.
           DISPLAY "==========================================="
                   "===================================".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-DP-CNT
               DISPLAY "  [" WS-DL-ITEM(WS-IDX).WS-DL-CODE "] "
                       WS-DL-ITEM(WS-IDX).WS-DL-NAME
           END-PERFORM.

      *================================================================*
      * 현상소 코드 입력
      *================================================================*
       INPUT-DP-CODE.
           MOVE 0 TO WS-FOUND.
           DISPLAY "  현상소 코드: " WITH NO ADVANCING.
           ACCEPT WS-DP-CODE.

           IF WS-DP-CODE = SPACES OR WS-DP-CODE = "00"
               MOVE 0 TO WS-CONTINUE
               EXIT PARAGRAPH
           END-IF.

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-DP-CNT
               IF WS-DL-ITEM(WS-IDX).WS-DL-CODE = WS-DP-CODE
                   MOVE WS-DL-ITEM(WS-IDX).WS-DL-NAME TO WS-DP-NAME
                   MOVE 1 TO WS-FOUND
               END-IF
           END-PERFORM.

           IF WS-FOUND = 0
               DISPLAY "  해당 코드가 없습니다."
           ELSE
               DISPLAY "  현상소: " WS-DP-NAME
           END-IF.

      *================================================================*
      * 고객 접수번호 입력
      *================================================================*
       INPUT-CUST-RECEIPT-NO.
           MOVE 0 TO WS-FOUND.
           DISPLAY "  고객 접수번호 (####-####): " WITH NO ADVANCING.
           ACCEPT WS-CUST-NO.

           IF WS-CUST-NO = SPACES
               EXIT PARAGRAPH
           END-IF.

           IF WS-CUST-NO(5:1) = "-"
               MOVE WS-CUST-NO(1:4) TO WS-CUST-NO(1:4)
               MOVE WS-CUST-NO(6:4) TO WS-CUST-NO(5:4)
           END-IF.

           STRING "SELECT a.no, a.name FROM pa_amount a "
                  "WHERE a.no='" WS-CUST-NO "' AND a.deleted=0"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [접수확인SQL] " WS-SQL(1:80).
           MOVE 1 TO WS-FOUND.

      *================================================================*
      * 출고 가능 항목 목록 표시
      *================================================================*
       DISPLAY-OUT-LIST.
           MOVE 0 TO WS-QTY-CNT.

           STRING "SELECT d.id, q.id as pq_id,"
                  "d.to_be, d.ordercode,"
                  "IFNULL(o.descript,'') as orddesc,"
                  "d.sizecode,"
                  "IFNULL(s.size_name,'') as sizedesc,"
                  "d.qty, d.p_out as prev_out "
                  "FROM dp_inout d "
                  "JOIN pa_quantity q ON q.no=d.rec_no "
                  "  AND q.sizecode=d.sizecode "
                  "  AND q.ordercode=d.ordercode "
                  "LEFT JOIN order_code o ON o.code=d.ordercode "
                  "LEFT JOIN size_code s ON s.code=d.sizecode "
                  "WHERE d.rec_no='" WS-CUST-NO
                  "' AND d.dp_code='" WS-DP-CODE
                  "' AND d.deleted=0 "
                  "ORDER BY d.id"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [출고항목SQL] " WS-SQL(1:100).

           DISPLAY " ".
           DISPLAY "  No │ 봉투 │ 작업구분        │ 규격  "
                   " │ 접수량 │ 출고량 │ 기출고량".
           DISPLAY "  ─────────────────────────────────────"
                   "──────────────────────────────".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT
               DISPLAY "  " WS-IDX
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-ENVNO
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-ORDDESC
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-SIZEDESC
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-QTY
                       " │ "
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-PREV-OUT
           END-PERFORM.
           DISPLAY "  ─────────────────────────────────────"
                   "──────────────────────────────".

      *================================================================*
      * 출고량 입력
      *================================================================*
       INPUT-OUT-QUANTITIES.
           DISPLAY "  현상소 접수일 (YYYY-MM-DD) [" WS-TODAY-DATE
                   "]: " WITH NO ADVANCING.
           ACCEPT WS-DP-DATE.
           IF WS-DP-DATE = SPACES
               MOVE WS-TODAY-DATE TO WS-DP-DATE
           END-IF.

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT

               DISPLAY "  항목 " WS-IDX " ["
                       WS-QL-ITEM(WS-IDX).WS-QL-ORDDESC
                       " / " WS-QL-ITEM(WS-IDX).WS-QL-SIZEDESC
                       "] 출고량 (접수량: "
                       WS-QL-ITEM(WS-IDX).WS-QL-QTY "): "
                       WITH NO ADVANCING.
               ACCEPT WS-QL-ITEM(WS-IDX).WS-QL-P-OUT

           END-PERFORM.

      *================================================================*
      * 출고 데이터 저장
      *================================================================*
       SAVE-DP-OUT.
           DISPLAY "  출고를 저장합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           IF WS-CHOICE NOT = "Y" AND WS-CHOICE NOT = "y"
               DISPLAY "  저장을 취소합니다."
               EXIT PARAGRAPH
           END-IF.

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT

               MOVE WS-QL-ITEM(WS-IDX).WS-QL-P-OUT  TO WS-NEW-OUT.
               MOVE WS-QL-ITEM(WS-IDX).WS-QL-PREV-OUT TO WS-OLD-OUT.
               ADD WS-NEW-OUT WS-OLD-OUT GIVING WS-QL-ITEM(WS-IDX).WS-QL-PREV-OUT.

      *        dp_inout 갱신
               STRING "UPDATE dp_inout SET "
                      "p_out=p_out+" WS-NEW-OUT
                      ",prev_out=" WS-OLD-OUT
                      ",date_out='" WS-DP-DATE "' "
                      "WHERE id=" WS-QL-ITEM(WS-IDX).WS-QL-DI-ID
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [dp_inout갱신SQL] " WS-SQL(1:100)

      *        pa_quantity 갱신
               STRING "UPDATE pa_quantity SET "
                      "p_out=p_out+" WS-NEW-OUT
                      ",date_out='" WS-DP-DATE "' "
                      "WHERE id=" WS-QL-ITEM(WS-IDX).WS-QL-PQ-ID
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [pa_qty갱신SQL] " WS-SQL(1:100)

           END-PERFORM.

           DISPLAY "  현상소 출고 처리 완료!".

      *================================================================*
      * 계속 여부
      *================================================================*
       ASK-CONTINUE.
           DISPLAY "  계속 출고하시겠습니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           IF WS-CHOICE = "N" OR WS-CHOICE = "n"
               MOVE 0 TO WS-CONTINUE
           END-IF.
