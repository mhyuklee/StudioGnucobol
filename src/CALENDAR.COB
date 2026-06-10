      *================================================================*
      *  CALENDAR.COB - 달력 날짜 입력 모듈                             *
      *  원본: CALENDAR.PRG (Calendar, DispCalendar, Cal_Month/Year)   *
      *                                                                *
      *  원본 구조:                                                     *
      *    - 11행 24열 팝업 달력                                        *
      *    - 키 조작: Enter=선택, ESC=취소, ←→=일이동                  *
      *               ↑↓=주이동, PgUp/PgDn=월이동, Home/End=연이동     *
      *    - Static 변수: nFDAY(첫날요일), dDATE, nROW, nCOL           *
      *                                                                *
      *  COBOL 구현:                                                    *
      *    - SCREEN SECTION으로 달력 렌더링                             *
      *    - ACCEPT/DISPLAY 기반 키 입력                               *
      *    - 날짜 계산: FUNCTION INTEGER-PART, 수동 달력 계산           *
      *                                                                *
      *  호출:                                                          *
      *    CALL "CALENDAR" USING WS-DATE-IN WS-DATE-OUT WS-RC         *
      *    WS-DATE-IN  = 초기 날짜 (YYYY-MM-DD, SPACES=오늘)           *
      *    WS-DATE-OUT = 선택 날짜 (YYYY-MM-DD, SPACES=ESC취소)        *
      *    WS-RC       = 0:ESC취소, 1:정상선택                         *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CALENDAR.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 현재 표시 날짜 (Static: dDATE에 해당)
       01  WS-CUR-DATE.
           05  WS-CD-YEAR      PIC 9(4).
           05  WS-CD-MONTH     PIC 9(2).
           05  WS-CD-DAY       PIC 9(2).

      *-- 표시 기준 달의 정보
       01  WS-CAL-INFO.
           05  WS-CI-FIRST-DOW PIC 9(1).   *> 1일의 요일(1=일,7=토)
           05  WS-CI-LAST-DAY  PIC 9(2).   *> 말일
           05  WS-CI-LEAP      PIC 9(1).   *> 윤년여부

      *-- 달력 셀 배열 (6주 x 7일 = 42칸)
       01  WS-CAL-CELLS.
           05  WS-CAL-WEEK     OCCURS 6 TIMES.
               10  WS-CAL-DAY  OCCURS 7 TIMES PIC 9(2).

      *-- 커서 위치 (요일 인덱스 1-7, 주 인덱스 1-6)
       01  WS-CURSOR-DOW       PIC 9(1)   VALUE 1.
       01  WS-CURSOR-WEEK      PIC 9(1)   VALUE 1.

      *-- 날짜 계산 작업 변수
       01  WS-CALC-WORK.
           05  WS-CW-Y         PIC 9(4).
           05  WS-CW-M         PIC 9(2).
           05  WS-CW-D         PIC 9(2).
           05  WS-CW-DAYS      PIC 9(6).   *> 기준일로부터 일수
           05  WS-CW-DOW       PIC 9(1).   *> 요일
           05  WS-CW-TEMP      PIC 9(6).

      *-- 각 월의 말일 (평년)
       01  WS-MONTH-DAYS.
           05  WS-MD           OCCURS 12 TIMES PIC 9(2).

      *-- 입력 키
       01  WS-KEY-INPUT        PIC X(10)  VALUE SPACES.
       01  WS-EXIT-LOOP        PIC 9(1)   VALUE 0.
       01  WS-RESULT-DATE      PIC X(10)  VALUE SPACES.

      *-- 임시 변수
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-IDX2             PIC 9(4)   VALUE 0.
       01  WS-TEMP-NUM         PIC 9(6)   VALUE 0.
       01  WS-TEMP-STR         PIC X(20)  VALUE SPACES.
       01  WS-DISP-DAY         PIC 99.

       LINKAGE SECTION.
       01  LS-DATE-IN          PIC X(10).
       01  LS-DATE-OUT         PIC X(10).
       01  LS-RC               PIC S9(4).

       PROCEDURE DIVISION USING LS-DATE-IN LS-DATE-OUT LS-RC.

       MAIN-PARA.
           PERFORM INIT-MONTH-DAYS.
           PERFORM INIT-CALENDAR.
           PERFORM CALENDAR-MAIN-LOOP.
           MOVE WS-RESULT-DATE TO LS-DATE-OUT.
           STOP RUN.

      *================================================================*
      * 각 월 말일 초기화
      *================================================================*
       INIT-MONTH-DAYS.
           MOVE 31 TO WS-MD(1).
           MOVE 28 TO WS-MD(2).
           MOVE 31 TO WS-MD(3).
           MOVE 30 TO WS-MD(4).
           MOVE 31 TO WS-MD(5).
           MOVE 30 TO WS-MD(6).
           MOVE 31 TO WS-MD(7).
           MOVE 31 TO WS-MD(8).
           MOVE 30 TO WS-MD(9).
           MOVE 31 TO WS-MD(10).
           MOVE 30 TO WS-MD(11).
           MOVE 31 TO WS-MD(12).

      *================================================================*
      * 달력 초기화 (원본: dDATE, nROW, nCOL 설정)
      *================================================================*
       INIT-CALENDAR.
      *    초기 날짜 설정
           IF LS-DATE-IN = SPACES
               MOVE FUNCTION CURRENT-DATE(1:10) TO LS-DATE-IN
           END-IF.

           MOVE LS-DATE-IN(1:4) TO WS-CD-YEAR.
           MOVE LS-DATE-IN(6:2) TO WS-CD-MONTH.
           MOVE LS-DATE-IN(9:2) TO WS-CD-DAY.

           PERFORM CALC-CALENDAR-INFO.

      *================================================================*
      * 현재 월의 달력 정보 계산
      *  - 1일의 요일 (nFDAY에 해당)
      *  - 말일
      *================================================================*
       CALC-CALENDAR-INFO.
      *    윤년 체크
           MOVE 0 TO WS-CI-LEAP.
           DIVIDE WS-CD-YEAR BY 4
               GIVING WS-TEMP-NUM REMAINDER WS-IDX.
           IF WS-IDX = 0
               DIVIDE WS-CD-YEAR BY 100
                   GIVING WS-TEMP-NUM REMAINDER WS-IDX
               IF WS-IDX NOT = 0
                   MOVE 1 TO WS-CI-LEAP
               ELSE
                   DIVIDE WS-CD-YEAR BY 400
                       GIVING WS-TEMP-NUM REMAINDER WS-IDX
                   IF WS-IDX = 0
                       MOVE 1 TO WS-CI-LEAP
                   END-IF
               END-IF
           END-IF.

      *    말일 결정
           MOVE WS-MD(WS-CD-MONTH) TO WS-CI-LAST-DAY.
           IF WS-CD-MONTH = 2 AND WS-CI-LEAP = 1
               MOVE 29 TO WS-CI-LAST-DAY
           END-IF.

      *    1일의 요일 계산 (Tomohiko Sakamoto 알고리즘 간소화)
      *    기준: 1일로 이동 후 요일 계산
           MOVE WS-CD-YEAR TO WS-CW-Y.
           MOVE WS-CD-MONTH TO WS-CW-M.
           MOVE 1 TO WS-CW-D.
           PERFORM CALC-DOW.
           MOVE WS-CW-DOW TO WS-CI-FIRST-DOW.

      *    달력 셀 채움
           PERFORM FILL-CALENDAR-CELLS.

      *    커서 위치 설정 (현재 날짜 위치)
           PERFORM SET-CURSOR-TO-DATE.

      *================================================================*
      * 요일 계산 (Zeller 공식 기반)
      *  입력: WS-CW-Y, WS-CW-M, WS-CW-D
      *  출력: WS-CW-DOW (1=일, 2=월, ..., 7=토)
      *================================================================*
       CALC-DOW.
           MOVE WS-CW-Y TO WS-CW-TEMP.
           MOVE WS-CW-M TO WS-IDX.

           IF WS-IDX <= 2
               SUBTRACT 1 FROM WS-CW-TEMP
               ADD 12 TO WS-IDX
           END-IF.

      *    Zeller: h = (q + floor(13(m+1)/5) + K + floor(K/4)
      *               + floor(J/4) - 2J) mod 7
      *    여기서 K=year%100, J=year/100
           COMPUTE WS-CW-DOW =
               (WS-CW-D
               + (13 * (WS-IDX + 1) / 5)
               + FUNCTION MOD(WS-CW-TEMP, 100)
               + FUNCTION MOD(WS-CW-TEMP, 100) / 4
               + (WS-CW-TEMP / 100) / 4
               - 2 * (WS-CW-TEMP / 100)) .
           COMPUTE WS-CW-DOW =
               FUNCTION MOD(WS-CW-DOW + 6, 7) + 1.
      *    결과: 1=일, 2=월, 3=화, 4=수, 5=목, 6=금, 7=토

      *================================================================*
      * 달력 셀 배열 채우기 (원본: FOR nDAY = 1 TO nLAST 루프)
      *================================================================*
       FILL-CALENDAR-CELLS.
      *    전체 초기화
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 6
               PERFORM VARYING WS-IDX2 FROM 1 BY 1
                   UNTIL WS-IDX2 > 7
                   MOVE 0 TO WS-CAL-DAY(WS-IDX, WS-IDX2)
               END-PERFORM
           END-PERFORM.

           MOVE 1 TO WS-IDX.          *> 주 인덱스
           MOVE WS-CI-FIRST-DOW TO WS-IDX2.  *> 요일 인덱스

           PERFORM VARYING WS-TEMP-NUM FROM 1 BY 1
               UNTIL WS-TEMP-NUM > WS-CI-LAST-DAY
               MOVE WS-TEMP-NUM TO WS-CAL-DAY(WS-IDX, WS-IDX2)
               ADD 1 TO WS-IDX2
               IF WS-IDX2 > 7
                   MOVE 1 TO WS-IDX2
                   ADD 1 TO WS-IDX
               END-IF
           END-PERFORM.

      *================================================================*
      * 현재 날짜 위치를 커서로 설정
      *================================================================*
       SET-CURSOR-TO-DATE.
           MOVE 1 TO WS-CURSOR-WEEK.
           COMPUTE WS-CURSOR-DOW = WS-CI-FIRST-DOW.

           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX >= WS-CD-DAY
               ADD 1 TO WS-CURSOR-DOW
               IF WS-CURSOR-DOW > 7
                   MOVE 1 TO WS-CURSOR-DOW
                   ADD 1 TO WS-CURSOR-WEEK
               END-IF
           END-PERFORM.

      *================================================================*
      * 달력 메인 루프
      *================================================================*
       CALENDAR-MAIN-LOOP.
           MOVE 0 TO WS-EXIT-LOOP.
           PERFORM UNTIL WS-EXIT-LOOP = 1
               PERFORM DISPLAY-CALENDAR
               PERFORM GET-KEY-AND-PROCESS
           END-PERFORM.

      *================================================================*
      * 달력 화면 표시 (원본: DispCalendar())
      *================================================================*
       DISPLAY-CALENDAR.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────┐".
           DISPLAY "  │  " WS-CD-YEAR "년 "
                   WS-CD-MONTH "월             │".
           DISPLAY "  ├──────────────────────┤".
           DISPLAY "  │ 일 월 화 수 목 금 토   │".
           DISPLAY "  ├──────────────────────┤".

      *    6주 표시
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 6

               DISPLAY "  │" WITH NO ADVANCING
               PERFORM VARYING WS-IDX2 FROM 1 BY 1
                   UNTIL WS-IDX2 > 7
                   IF WS-CAL-DAY(WS-IDX, WS-IDX2) = 0
                       DISPLAY "   " WITH NO ADVANCING
                   ELSE
                       MOVE WS-CAL-DAY(WS-IDX, WS-IDX2)
                            TO WS-DISP-DAY
      *                현재 선택 날짜 강조
                       IF WS-IDX = WS-CURSOR-WEEK
                          AND WS-IDX2 = WS-CURSOR-DOW
                           DISPLAY "[" WS-DISP-DAY "]"
                               WITH NO ADVANCING
                       ELSE
                           DISPLAY " " WS-DISP-DAY WITH NO ADVANCING
                       END-IF
                   END-IF
               END-PERFORM
               DISPLAY " │"
           END-PERFORM.
           DISPLAY "  └──────────────────────┘".
           DISPLAY "  ← → ↑ ↓: 날짜이동  PgUp/PgDn: 월이동".
           DISPLAY "  Home/End: 연이동   Enter: 선택  ESC: 취소".

      *================================================================*
      * 키 입력 처리 (원본: DO WHILE 루프의 DO CASE)
      *================================================================*
       GET-KEY-AND-PROCESS.
           DISPLAY "  키 입력: " WITH NO ADVANCING.
           ACCEPT WS-KEY-INPUT.

           EVALUATE WS-KEY-INPUT
      *        Enter = 날짜 선택 (원본: K_ENTER → EXIT)
               WHEN "ENTER" OR " " OR ""
                   PERFORM SELECT-DATE
                   MOVE 1 TO LS-RC
                   MOVE 1 TO WS-EXIT-LOOP

      *        ESC = 취소 (원본: K_ESC → dDATE = CTOD(SPACE(8)))
               WHEN "ESC" OR "Q" OR "q"
                   MOVE SPACES TO WS-RESULT-DATE
                   MOVE 0 TO LS-RC
                   MOVE 1 TO WS-EXIT-LOOP

      *        오른쪽 화살표 = 하루 뒤 (원본: dDATE++)
               WHEN "R" OR "r" OR "RIGHT" OR "6"
                   PERFORM MOVE-DATE-NEXT-DAY

      *        왼쪽 화살표 = 하루 앞 (원본: dDATE--)
               WHEN "L" OR "l" OR "LEFT" OR "4"
                   PERFORM MOVE-DATE-PREV-DAY

      *        위쪽 화살표 = 7일 앞 (원본: dDATE -= 7)
               WHEN "U" OR "u" OR "UP" OR "8"
                   PERFORM MOVE-DATE-PREV-WEEK

      *        아래쪽 화살표 = 7일 뒤 (원본: dDATE += 7)
               WHEN "D" OR "d" OR "DOWN" OR "2"
                   PERFORM MOVE-DATE-NEXT-WEEK

      *        PgUp = 이전 월 (원본: Cal_Month(-1))
               WHEN "PU" OR "PGUP" OR "-"
                   PERFORM MOVE-MONTH-PREV

      *        PgDn = 다음 월 (원본: Cal_Month(1))
               WHEN "PD" OR "PGDN" OR "+"
                   PERFORM MOVE-MONTH-NEXT

      *        Home = 이전 연 (원본: Cal_Year(-1))
               WHEN "HOME" OR "H" OR "["
                   PERFORM MOVE-YEAR-PREV

      *        End = 다음 연 (원본: Cal_Year(1))
               WHEN "END" OR "E" OR "]"
                   PERFORM MOVE-YEAR-NEXT

      *        숫자 직접 입력 (일 지정)
               WHEN OTHER
                   IF FUNCTION NUMVAL(WS-KEY-INPUT) > 0
                       MOVE FUNCTION NUMVAL(WS-KEY-INPUT)
                            TO WS-TEMP-NUM
                       IF WS-TEMP-NUM <= WS-CI-LAST-DAY
                           MOVE WS-TEMP-NUM TO WS-CD-DAY
                           PERFORM RECALC-CURSOR
                       END-IF
                   END-IF
           END-EVALUATE.

      *================================================================*
      * 날짜 선택 → 결과 조립
      *================================================================*
       SELECT-DATE.
           IF WS-CAL-DAY(WS-CURSOR-WEEK, WS-CURSOR-DOW) > 0
               MOVE WS-CAL-DAY(WS-CURSOR-WEEK, WS-CURSOR-DOW)
                    TO WS-CD-DAY
           END-IF.

           STRING WS-CD-YEAR "-"
                  WS-CD-MONTH "-"
                  WS-CD-DAY
                  DELIMITED SIZE INTO WS-RESULT-DATE.

      *================================================================*
      * 하루 앞으로 (원본: dDATE++)
      *================================================================*
       MOVE-DATE-NEXT-DAY.
           ADD 1 TO WS-CD-DAY.
           IF WS-CD-DAY > WS-CI-LAST-DAY
               MOVE 1 TO WS-CD-DAY
               PERFORM MOVE-MONTH-NEXT
           ELSE
               PERFORM RECALC-CURSOR
           END-IF.

      *================================================================*
      * 하루 전으로 (원본: dDATE--)
      *================================================================*
       MOVE-DATE-PREV-DAY.
           SUBTRACT 1 FROM WS-CD-DAY.
           IF WS-CD-DAY < 1
               PERFORM MOVE-MONTH-PREV
               MOVE WS-CI-LAST-DAY TO WS-CD-DAY
               PERFORM RECALC-CURSOR
           ELSE
               PERFORM RECALC-CURSOR
           END-IF.

      *================================================================*
      * 한 주 앞으로 (원본: dDATE += 7)
      *================================================================*
       MOVE-DATE-NEXT-WEEK.
           ADD 7 TO WS-CD-DAY.
           PERFORM UNTIL WS-CD-DAY <= WS-CI-LAST-DAY
               SUBTRACT WS-CI-LAST-DAY FROM WS-CD-DAY
               PERFORM MOVE-MONTH-NEXT-KEEP-DAY
           END-PERFORM.
           PERFORM RECALC-CURSOR.

      *================================================================*
      * 한 주 전으로 (원본: dDATE -= 7)
      *================================================================*
       MOVE-DATE-PREV-WEEK.
           SUBTRACT 7 FROM WS-CD-DAY.
           PERFORM UNTIL WS-CD-DAY >= 1
               PERFORM MOVE-MONTH-PREV-KEEP-DAY
               ADD WS-CI-LAST-DAY TO WS-CD-DAY
           END-PERFORM.
           PERFORM RECALC-CURSOR.

      *================================================================*
      * 이전 월로 이동 (원본: Cal_Month(-1))
      *================================================================*
       MOVE-MONTH-PREV.
           SUBTRACT 1 FROM WS-CD-MONTH.
           IF WS-CD-MONTH < 1
               MOVE 12 TO WS-CD-MONTH
               SUBTRACT 1 FROM WS-CD-YEAR
           END-IF.
           PERFORM CALC-CALENDAR-INFO.
           IF WS-CD-DAY > WS-CI-LAST-DAY
               MOVE WS-CI-LAST-DAY TO WS-CD-DAY
           END-IF.
           PERFORM RECALC-CURSOR.

      *================================================================*
      * 다음 월로 이동 (원본: Cal_Month(1))
      *================================================================*
       MOVE-MONTH-NEXT.
           ADD 1 TO WS-CD-MONTH.
           IF WS-CD-MONTH > 12
               MOVE 1 TO WS-CD-MONTH
               ADD 1 TO WS-CD-YEAR
           END-IF.
           PERFORM CALC-CALENDAR-INFO.
           IF WS-CD-DAY > WS-CI-LAST-DAY
               MOVE WS-CI-LAST-DAY TO WS-CD-DAY
           END-IF.
           PERFORM RECALC-CURSOR.

       MOVE-MONTH-NEXT-KEEP-DAY.
           ADD 1 TO WS-CD-MONTH.
           IF WS-CD-MONTH > 12
               MOVE 1 TO WS-CD-MONTH
               ADD 1 TO WS-CD-YEAR
           END-IF.
           PERFORM CALC-CALENDAR-INFO.

       MOVE-MONTH-PREV-KEEP-DAY.
           SUBTRACT 1 FROM WS-CD-MONTH.
           IF WS-CD-MONTH < 1
               MOVE 12 TO WS-CD-MONTH
               SUBTRACT 1 FROM WS-CD-YEAR
           END-IF.
           PERFORM CALC-CALENDAR-INFO.

      *================================================================*
      * 이전 연도 (원본: Cal_Year(-1))
      *  윤년 2월 29일 처리 포함
      *================================================================*
       MOVE-YEAR-PREV.
      *    2월 29일이면 28일로 조정 후 -1년
           IF WS-CD-MONTH = 2 AND WS-CD-DAY = 29
               MOVE 28 TO WS-CD-DAY
           END-IF.
           SUBTRACT 1 FROM WS-CD-YEAR.
           PERFORM CALC-CALENDAR-INFO.
           IF WS-CD-DAY > WS-CI-LAST-DAY
               MOVE WS-CI-LAST-DAY TO WS-CD-DAY
           END-IF.
           PERFORM RECALC-CURSOR.

      *================================================================*
      * 다음 연도 (원본: Cal_Year(1))
      *================================================================*
       MOVE-YEAR-NEXT.
           IF WS-CD-MONTH = 2 AND WS-CD-DAY = 29
               MOVE 28 TO WS-CD-DAY
           END-IF.
           ADD 1 TO WS-CD-YEAR.
           PERFORM CALC-CALENDAR-INFO.
           IF WS-CD-DAY > WS-CI-LAST-DAY
               MOVE WS-CI-LAST-DAY TO WS-CD-DAY
           END-IF.
           PERFORM RECALC-CURSOR.

      *================================================================*
      * 현재 날짜에 맞게 커서 위치 재계산 (원본: Cal_Locate())
      *================================================================*
       RECALC-CURSOR.
           MOVE WS-CI-FIRST-DOW TO WS-CURSOR-DOW.
           MOVE 1               TO WS-CURSOR-WEEK.

           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX >= WS-CD-DAY
               ADD 1 TO WS-CURSOR-DOW
               IF WS-CURSOR-DOW > 7
                   MOVE 1 TO WS-CURSOR-DOW
                   ADD 1 TO WS-CURSOR-WEEK
               END-IF
           END-PERFORM.
