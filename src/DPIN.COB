      *================================================================*
      *  DPIN.COB - 현상소 접수 모듈                                    *
      *  원본: DPIN.PRG                                                 *
      *                                                                *
      *  기능:                                                          *
      *    - 현상소 코드 입력                                           *
      *    - 고객 접수번호 연결                                         *
      *    - 현상소 접수번호 부여                                       *
      *    - dp_inout 테이블에 접수 기록                               *
      *    - pa_quantity.dpcode 갱신                                   *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DPIN.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 현상소 정보
       01  WS-DP-CODE          PIC X(2)   VALUE SPACES.
       01  WS-DP-NAME          PIC X(20)  VALUE SPACES.
       01  WS-DP-REC-NO        PIC X(6)   VALUE SPACES.

      *-- 고객 접수 정보
       01  WS-CUST-NO          PIC X(8)   VALUE SPACES.
       01  WS-CUST-NAME        PIC X(20)  VALUE SPACES.
       01  WS-ENVELOPE-NO      PIC 9(2)   VALUE 1.
       01  WS-EVENT-CNT        PIC 9(4)   VALUE 0.

      *-- 현상소 코드 배열
       01  WS-DP-CNT           PIC 9(2)   VALUE 0.
       01  WS-DP-LIST.
           05  WS-DL-ITEM      OCCURS 20 TIMES.
               10  WS-DL-CODE  PIC X(2).
               10  WS-DL-NAME  PIC X(20).

      *-- 작업 코드 배열
       01  WS-OC-CNT           PIC 9(3)   VALUE 0.
       01  WS-OC-LIST.
           05  WS-OC-ITEM      OCCURS 50 TIMES.
               10  WS-OC-CODE  PIC X(3).
               10  WS-OC-DESC  PIC X(16).

      *-- 접수 항목 목록
       01  WS-QTY-CNT          PIC 9(2)   VALUE 0.
       01  WS-QTY-LIST.
           05  WS-QL-ITEM      OCCURS 20 TIMES.
               10  WS-QL-ID        PIC 9(9).
               10  WS-QL-ENVNO     PIC 9(2).
               10  WS-QL-ORDCODE   PIC X(3).
               10  WS-QL-ORDDESC   PIC X(16).
               10  WS-QL-SIZECODE  PIC X(2).
               10  WS-QL-SIZEDESC  PIC X(8).
               10  WS-QL-QTY       PIC 9(6).
               10  WS-QL-ROLL      PIC 9(2).

      *-- 작업 변수
       01  WS-FOUND            PIC 9(1)   VALUE 0.
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-CONTINUE         PIC 9(1)   VALUE 1.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-TODAY-DATE       PIC X(10)  VALUE SPACES.
       01  WS-CHOICE           PIC X(2)   VALUE SPACES.
       01  WS-INPUT            PIC X(10)  VALUE SPACES.

       PROCEDURE DIVISION.

       MAIN-PARA.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY-DATE.
           PERFORM LOAD-REFERENCE-DATA.
           PERFORM MAIN-LOOP UNTIL WS-CONTINUE = 0.
           STOP RUN.

      *================================================================*
      * 참조 데이터 로딩
      *================================================================*
       LOAD-REFERENCE-DATA.
           MOVE 0 TO WS-DP-CNT.
           MOVE "SELECT code, name FROM dp_shop "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           DISPLAY "  [현상소SQL] " WS-SQL(1:60).

           MOVE 0 TO WS-OC-CNT.
           MOVE "SELECT code, descript FROM order_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           DISPLAY "  [작업코드SQL] " WS-SQL(1:60).

      *================================================================*
      * 메인 루프
      *================================================================*
       MAIN-LOOP.
           PERFORM DISPLAY-DPIN-SCREEN.
           PERFORM INPUT-DP-CODE.
           IF WS-FOUND = 1
               PERFORM INPUT-CUST-RECEIPT-NO
               IF WS-FOUND = 1
                   PERFORM DISPLAY-QTY-LIST
                   PERFORM INPUT-DP-RECEIPT-NO
                   PERFORM SAVE-DP-IN
               END-IF
           END-IF.
           PERFORM ASK-CONTINUE.

      *================================================================*
      * 현상소 접수 화면
      *================================================================*
       DISPLAY-DPIN-SCREEN.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 현 상 소 접 수 】     접수일: "
                   WS-TODAY-DATE.
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY "  현상소코드  │  현상소명".
           DISPLAY "  ─────────────────────────────────────────".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-DP-CNT
               DISPLAY "  " WS-DL-ITEM(WS-IDX).WS-DL-CODE
                       "  │  " WS-DL-ITEM(WS-IDX).WS-DL-NAME
           END-PERFORM.
           DISPLAY "  ─────────────────────────────────────────".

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
               STRING "SELECT name FROM dp_shop WHERE code='"
                      WS-DP-CODE "' AND deleted=0"
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [현상소확인SQL] " WS-SQL(1:60)
               DISPLAY "  해당 현상소 코드가 없습니다."
           ELSE
               DISPLAY "  현상소명: " WS-DP-NAME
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

      *    하이픈 정규화
           IF WS-CUST-NO(5:1) = "-"
               MOVE WS-CUST-NO(1:4) TO WS-CUST-NO(1:4)
               MOVE WS-CUST-NO(6:4) TO WS-CUST-NO(5:4)
           END-IF.

           STRING "SELECT a.no, a.name FROM pa_amount a "
                  "WHERE a.no='" WS-CUST-NO "' AND a.deleted=0"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [접수확인SQL] " WS-SQL(1:80).
      *    DB 조회 후 WS-CUST-NAME 채움
           MOVE WS-CUST-NO TO WS-CA-NO.
           MOVE 1 TO WS-FOUND.
           DISPLAY "  고객명: " WS-CUST-NAME.

      *================================================================*
      * 작업내역 목록 표시 (현상소 접수 가능 항목)
      *================================================================*
       DISPLAY-QTY-LIST.
           MOVE 0 TO WS-QTY-CNT.

      *    현상소 접수 대상: 촬영(1xx), 현상(2xx)
           STRING "SELECT q.id,q.envno,q.ordercode,"
                  "IFNULL(o.descript,'') as orddesc,"
                  "q.sizecode,"
                  "IFNULL(s.size_name,'') as sizedesc,"
                  "q.qty,q.roll "
                  "FROM pa_quantity q "
                  "LEFT JOIN order_code o ON o.code=q.ordercode "
                  "LEFT JOIN size_code s ON s.code=q.sizecode "
                  "WHERE q.no='" WS-CUST-NO
                  "' AND q.deleted=0 "
                  "AND (q.ordercode LIKE '1%' OR q.ordercode LIKE '2%') "
                  "AND q.dpcode='  ' "
                  "ORDER BY q.seq_no"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [접수항목SQL] " WS-SQL(1:100).

           DISPLAY " ".
           DISPLAY "  No │ 봉투 │ 작업구분        │ 규격     │ 롤 │ 수량".
           DISPLAY "  ───────────────────────────────────────────────────".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT
               DISPLAY "  " WS-IDX
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-ENVNO
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-ORDDESC
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-SIZEDESC
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-ROLL
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-QTY
           END-PERFORM.
           DISPLAY "  ───────────────────────────────────────────────────".

      *================================================================*
      * 현상소 접수번호 입력
      *================================================================*
       INPUT-DP-RECEIPT-NO.
           DISPLAY "  현상소 접수번호 (6자리): " WITH NO ADVANCING.
           ACCEPT WS-DP-REC-NO.

           DISPLAY "  접수건수: " WS-QTY-CNT.

      *================================================================*
      * 현상소 접수 저장
      *================================================================*
       SAVE-DP-IN.
           DISPLAY "  현상소 접수를 저장합니까? (Y/N): "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           IF WS-CHOICE NOT = "Y" AND WS-CHOICE NOT = "y"
               DISPLAY "  저장을 취소합니다."
               EXIT PARAGRAPH
           END-IF.

      *    dp_inout 에 접수 기록
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT

               STRING "INSERT INTO dp_inout"
                      "(dp_code,rec_no,to_be,dp_rec_no,"
                      "ordercode,sizecode,qty,date_in) VALUES('"
                      WS-DP-CODE "','"
                      WS-CUST-NO "','"
                      WS-QL-ITEM(WS-IDX).WS-QL-ENVNO "','"
                      WS-DP-REC-NO "','"
                      WS-QL-ITEM(WS-IDX).WS-QL-ORDCODE "','"
                      WS-QL-ITEM(WS-IDX).WS-QL-SIZECODE "','"
                      WS-QL-ITEM(WS-IDX).WS-QL-QTY "','"
                      WS-TODAY-DATE "')"
                      DELIMITED SIZE INTO WS-SQL

               DISPLAY "  [현상소접수SQL] " WS-SQL(1:100)

      *        pa_quantity 의 dpcode 갱신
               STRING "UPDATE pa_quantity SET dpcode='"
                      WS-DP-CODE "' WHERE id="
                      WS-QL-ITEM(WS-IDX).WS-QL-ID
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [dpcode갱신SQL] " WS-SQL(1:80)

           END-PERFORM.

           MOVE WS-QTY-CNT TO WS-EVENT-CNT.
           DISPLAY "  현상소 접수 완료!  접수건수: " WS-EVENT-CNT
                   "  현상소접수번호: " WS-DP-REC-NO.

      *================================================================*
      * 계속 여부
      *================================================================*
       ASK-CONTINUE.
           DISPLAY "  계속 접수하시겠습니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           IF WS-CHOICE = "N" OR WS-CHOICE = "n"
               MOVE 0 TO WS-CONTINUE
           END-IF.

      *-- 로컬 별칭
       01  WS-CA-NO            PIC X(8)   VALUE SPACES.
