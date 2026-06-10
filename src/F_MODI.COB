      *================================================================*
      *  F_MODI.COB - 조회/수정 선택 모듈                               *
      *  원본: F_MODI.PRG (Find_Modi, ChangeDate)                      *
      *                                                                *
      *  역할:                                                          *
      *    - 일반 조회 서브메뉴 (원본: MENU TO nChoice)                 *
      *      1. 고객 접수 현황                                          *
      *      2. 현상소 접수/출고 현황                                   *
      *      3. 총 작업 현황                                            *
      *      4. 고객 조회                                               *
      *      5. 미출/미수 관리                                          *
      *      6. 그만하기                                                *
      *    - ChangeDate(): 달력 팝업으로 날짜 변경                      *
      *                                                                *
      *  원본 nRequest 파라미터:                                        *
      *    NIL → 풀 메뉴 표시                                           *
      *    숫자 → 해당 기능 직접 호출                                   *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. F-MODI.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 메뉴 선택
       01  WS-CHOICE           PIC 9(1)   VALUE 0.
       01  WS-DIRECT-REQ       PIC 9(1)   VALUE 0.  *> 직접 기능번호(0=메뉴)
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.

      *-- 날짜 변경용
       01  WS-OLD-DATE         PIC X(10)  VALUE SPACES.
       01  WS-NEW-DATE         PIC X(10)  VALUE SPACES.
       01  WS-CAL-RC           PIC S9(4)  VALUE 0.

      *-- 코드 배열 (RECEV에 전달용)
       01  WS-OCODE-CNT        PIC 9(3)   VALUE 0.
       01  WS-OCODE-TABLE.
           05  WS-OCODE-ITEM   OCCURS 50 TIMES.
               10  WS-OC-CODE  PIC X(3).
               10  WS-OC-DESC  PIC X(16).

       01  WS-SCODE-CNT        PIC 9(3)   VALUE 0.
       01  WS-SCODE-TABLE.
           05  WS-SCODE-ITEM   OCCURS 50 TIMES.
               10  WS-SC-CODE  PIC X(2).
               10  WS-SC-SIZE  PIC X(9).

       01  WS-PCODE-CNT        PIC 9(3)   VALUE 0.
       01  WS-PCODE-TABLE.
           05  WS-PCODE-ITEM   OCCURS 200 TIMES.
               10  WS-PC-CODE  PIC X(5).
               10  WS-PC-PRC1  PIC 9(10).
               10  WS-PC-PRC2  PIC 9(10).
               10  WS-PC-PRC3  PIC 9(10).
               10  WS-PC-PRC4  PIC 9(10).

       01  WS-DPCODE-CNT       PIC 9(2)   VALUE 0.
       01  WS-DPCODE-TABLE.
           05  WS-DPCODE-ITEM  OCCURS 20 TIMES.
               10  WS-DP-CODE  PIC X(2).
               10  WS-DP-NAME  PIC X(20).

       LINKAGE SECTION.
       01  LS-REQUEST          PIC 9(1).  *> 0=메뉴, 1-5=직접호출

       PROCEDURE DIVISION USING LS-REQUEST.

       MAIN-PARA.
           MOVE LS-REQUEST TO WS-DIRECT-REQ.
           PERFORM LOAD-CODE-ARRAYS.
           PERFORM FIND-MODI-MAIN.
           STOP RUN.

      *================================================================*
      * 코드 배열 로딩 (원본: USE ORDER.DBF ... CLOSE 블록들)
      *  → MySQL 쿼리로 대체
      *================================================================*
       LOAD-CODE-ARRAYS.
           MOVE 0 TO WS-OCODE-CNT.
           DISPLAY "  [SQL] SELECT code,descript FROM order_code "
                   "WHERE deleted=0 ORDER BY code".

           MOVE 0 TO WS-SCODE-CNT.
           DISPLAY "  [SQL] SELECT code,size_name FROM size_code "
                   "WHERE deleted=0 ORDER BY code".

           MOVE 0 TO WS-PCODE-CNT.
           DISPLAY "  [SQL] SELECT code,cprice1,cprice2,cprice3,"
                   "cprice4 FROM price_code WHERE deleted=0".

           MOVE 0 TO WS-DPCODE-CNT.
           DISPLAY "  [SQL] SELECT code,name FROM dp_shop "
                   "WHERE deleted=0 ORDER BY code".

      *================================================================*
      * Find_Modi 메인 (원본: DO WHILE .T. 루프)
      *================================================================*
       FIND-MODI-MAIN.
           PERFORM UNTIL WS-EXIT-FLAG = 1

               IF WS-DIRECT-REQ > 0
      *            직접 호출 모드 (원본: IF VALTYPE(nRequest)=="N")
                   MOVE WS-DIRECT-REQ TO WS-CHOICE
               ELSE
      *            메뉴 표시 후 선택
                   PERFORM DISPLAY-QUERY-MENU
                   DISPLAY "  선택 (1-6): " WITH NO ADVANCING
                   ACCEPT WS-CHOICE
               END-IF

               EVALUATE WS-CHOICE
                   WHEN 1  CALL "V-CUSTIN"    *> 고객 접수 현황
                   WHEN 2  CALL "V-DPIO"      *> 현상소 접수/출고
                   WHEN 3  CALL "V-T-WORK"    *> 총 작업 현황
                   WHEN 4  CALL "V-C-IO"      *> 고객 조회
                   WHEN 5  CALL "V-PEND"      *> 미출/미수 관리
                   WHEN 6  MOVE 1 TO WS-EXIT-FLAG
                   WHEN OTHER
                       IF WS-DIRECT-REQ = 0
                           DISPLAY "  1에서 6 사이 번호를 입력하세요."
                       END-IF
               END-EVALUATE

      *        직접 호출 모드면 한 번만 실행 후 종료
               IF WS-DIRECT-REQ > 0
                   MOVE 1 TO WS-EXIT-FLAG
               END-IF
           END-PERFORM.

      *================================================================*
      * 조회 서브메뉴 표시 (원본: @ ROW,COL PROMPT ... MENU TO)
      *================================================================*
       DISPLAY-QUERY-MENU.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────────────┐".
           DISPLAY "  │         일  반  조  회             │".
           DISPLAY "  ├──────────────────────────────────┤".
           DISPLAY "  │  1. 고 객  접 수  현   황           │".
           DISPLAY "  │  2. 현상소 접수/출고 현황           │".
           DISPLAY "  │  3. 총  작  업    현   황           │".
           DISPLAY "  │  4. 고    객     조    회           │".
           DISPLAY "  │  5. 미 출/미 수  관   리            │".
           DISPLAY "  │  6. 그    만    하     기           │".
           DISPLAY "  └──────────────────────────────────┘".

      *================================================================*
      * ChangeDate() - 달력 팝업으로 날짜 변경
      *  원본: Calendar(dDate, 3, 50) 호출 후 Get에 반영
      *  COBOL: CALL "CALENDAR" USING 방식으로 변환
      *================================================================*
       CHANGE-DATE.
           IF WS-OLD-DATE = SPACES
               MOVE FUNCTION CURRENT-DATE(1:10) TO WS-OLD-DATE
           END-IF.

      *    달력 팝업 호출
           CALL "CALENDAR" USING WS-OLD-DATE WS-NEW-DATE WS-CAL-RC.

           IF WS-CAL-RC = 0
      *        ESC 취소 → 원래 날짜 유지
               MOVE WS-OLD-DATE TO WS-NEW-DATE
               DISPLAY "  날짜 선택이 취소되었습니다."
           ELSE
               DISPLAY "  선택된 날짜: " WS-NEW-DATE
           END-IF.

      *-- 외부에서 CHANGE-DATE를 직접 호출할 수 있도록 진입점 추가
       ENTRY "CHANGE-DATE-ENTRY" USING WS-OLD-DATE WS-NEW-DATE WS-CAL-RC.
           PERFORM CHANGE-DATE.
           STOP RUN.
