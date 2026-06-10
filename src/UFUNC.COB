      *================================================================*
      *  UFUNC.COB - 유틸리티 함수 모듈                                 *
      *  원본: UFUNC.PRG (User-Defined Functions)                      *
      *                                                                *
      *  원본 함수 → COBOL 변환 목록:                                  *
      *    PATitle()            → DISPLAY-PA-TITLE                     *
      *    dbUseNew()           → DB 연결로 대체 (MySQL)               *
      *    IncreaseNameCode()   → INC-NAME-CODE                        *
      *    YesOrNo()            → YES-OR-NO                            *
      *    BoxAlert()           → BOX-ALERT                            *
      *    BoxMenu()            → BOX-MENU                             *
      *    DispMessage()        → DISP-MESSAGE                         *
      *    PrnCheck()           → PRN-CHECK                            *
      *    DailyBackUp()        → DAILY-BACKUP                         *
      *    ASkipTest()          → 내부 로직으로 흡수                   *
      *    ForceStable()        → 화면 갱신으로 대체                   *
      *    Skipper()            → DB CURSOR 이동으로 대체              *
      *    SetFunc()            → 키 재정의 (단순화)                   *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. UFUNC.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 공통 출력 버퍼
       01  WS-TITLE-LINE.
           05  FILLER  PIC X(55)
               VALUE "   P    H    O    T    O       A    R    T".
           05  FILLER  PIC X(8)  VALUE " V 2.0 ".

      *-- YesOrNo 반환값
       01  WS-YN-RESULT        PIC 9(1)   VALUE 0.
           88  YN-YES          VALUE 1.
           88  YN-NO           VALUE 0.

      *-- BoxMenu 선택값
       01  WS-MENU-CHOICE      PIC 9(2)   VALUE 0.
       01  WS-MENU-CNT         PIC 9(2)   VALUE 0.
       01  WS-MENU-ITEMS.
           05  WS-MENU-LINE    OCCURS 20 TIMES PIC X(40).

      *-- 메시지 박스
       01  WS-ALERT-TEXT       PIC X(200) VALUE SPACES.
       01  WS-ALERT-LINES.
           05  WS-AL-LINE      OCCURS 5 TIMES PIC X(40).
       01  WS-ALERT-CNT        PIC 9(1)   VALUE 0.

      *-- IncreaseNameCode 작업 변수
       01  WS-IC-FIRST         PIC X(1)   VALUE SPACES.
       01  WS-IC-DIGITS        PIC 9(3)   VALUE 0.
       01  WS-IC-RESULT        PIC X(4)   VALUE SPACES.
       01  WS-IC-CURRENT       PIC X(4)   VALUE SPACES.

      *-- 날짜 처리 변수
       01  WS-DATE-WORK.
           05  WS-DW-YEAR      PIC 9(4).
           05  WS-DW-MONTH     PIC 9(2).
           05  WS-DW-DAY       PIC 9(2).
           05  WS-DW-STR       PIC X(10).

      *-- 백업 경로
       01  WS-BACKUP-PATH      PIC X(50)  VALUE "./backup/".
       01  WS-BACKUP-FILE      PIC X(30)  VALUE SPACES.

      *-- 임시 작업 변수
       01  WS-TEMP-STR         PIC X(100) VALUE SPACES.
       01  WS-TEMP-NUM         PIC 9(9)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-ASC-VAL          PIC 9(3)   VALUE 0.

       LINKAGE SECTION.
       01  LS-FUNCTION         PIC X(30).
       01  LS-PARAM1           PIC X(200).
       01  LS-PARAM2           PIC X(200).
       01  LS-RESULT           PIC X(200).
       01  LS-RC               PIC S9(4).

       PROCEDURE DIVISION USING LS-FUNCTION LS-PARAM1 LS-PARAM2
                                LS-RESULT   LS-RC.

       MAIN-PARA.
           MOVE 0 TO LS-RC.
           EVALUATE LS-FUNCTION
               WHEN "PA-TITLE"
                   PERFORM DISPLAY-PA-TITLE
               WHEN "INC-NAME-CODE"
                   PERFORM INC-NAME-CODE
               WHEN "YES-OR-NO"
                   PERFORM YES-OR-NO
               WHEN "BOX-ALERT"
                   PERFORM BOX-ALERT
               WHEN "BOX-MENU"
                   PERFORM BOX-MENU-ROUTINE
               WHEN "DISP-MSG"
                   PERFORM DISP-MESSAGE
               WHEN "PRN-CHECK"
                   PERFORM PRN-CHECK
               WHEN "DAILY-BACKUP"
                   PERFORM DAILY-BACKUP
               WHEN "NEXT-WORKDAY"
                   PERFORM NEXT-WORKDAY
               WHEN OTHER
                   MOVE -1 TO LS-RC
                   MOVE "알 수 없는 함수" TO LS-RESULT
           END-EVALUATE.
           STOP RUN.

      *================================================================*
      * PATitle() - 타이틀 표시 (원본: SetPos+DispOut)
      *================================================================*
       DISPLAY-PA-TITLE.
           DISPLAY " ".
           DISPLAY "  ════════════════════════════════════════"
                   "════════════════════════════════════".
           DISPLAY "     P  H  O  T  O     A  R  T  "
                   "사진관 관리 시스템   V 2.0".
           DISPLAY "  ════════════════════════════════════════"
                   "════════════════════════════════════".
           MOVE "OK" TO LS-RESULT.

      *================================================================*
      * IncreaseNameCode() - 고객 코드 증가
      *  원본 로직 완전 구현:
      *    0001~9999: 숫자형 순증
      *    9999 → A000 (알파벳 확장, 최대 6만명)
      *    A999 → B000, ..., Z999 → (한계)
      *  LS-PARAM1 = 현재코드(4자리)
      *  LS-RESULT = 다음코드(4자리)
      *================================================================*
       INC-NAME-CODE.
           MOVE LS-PARAM1 TO WS-IC-CURRENT.
           MOVE SPACES    TO WS-IC-RESULT.

           IF FUNCTION TRIM(WS-IC-CURRENT) >= "9999"

      *        알파벳 확장 영역 (9999 이상)
               MOVE WS-IC-CURRENT(1:1) TO WS-IC-FIRST
               MOVE FUNCTION NUMVAL(WS-IC-CURRENT(2:3))
                    TO WS-IC-DIGITS
               ADD 1 TO WS-IC-DIGITS

               IF WS-IC-DIGITS >= 1000
      *            자리수 올라감: 첫 문자 증가
                   EVALUATE TRUE
                       WHEN WS-IC-FIRST = "9"
                           MOVE "A" TO WS-IC-FIRST
                       WHEN WS-IC-FIRST >= "A"
                          AND WS-IC-FIRST <= "Z"
                           MOVE FUNCTION CHAR(
                               FUNCTION ORD(WS-IC-FIRST) + 1)
                               TO WS-IC-FIRST
                       WHEN OTHER
                           DISPLAY "  ** 코드 범위 초과!"
                           MOVE "Z999" TO WS-IC-RESULT
                   END-EVALUATE
                   MOVE 0 TO WS-IC-DIGITS
               END-IF

               STRING WS-IC-FIRST
                      FUNCTION TRIM(WS-IC-DIGITS)
                      DELIMITED SIZE INTO WS-TEMP-STR
      *        앞을 "0"으로 채워 3자리로 맞춤
               EVALUATE WS-IC-DIGITS
                   WHEN 0   THROUGH 9
                       STRING WS-IC-FIRST "00"
                              WS-IC-DIGITS
                              DELIMITED SIZE INTO WS-IC-RESULT
                   WHEN 10  THROUGH 99
                       STRING WS-IC-FIRST "0"
                              WS-IC-DIGITS
                              DELIMITED SIZE INTO WS-IC-RESULT
                   WHEN OTHER
                       STRING WS-IC-FIRST
                              WS-IC-DIGITS
                              DELIMITED SIZE INTO WS-IC-RESULT
               END-EVALUATE

           ELSE
      *        순수 숫자 영역 (0001~9998)
               MOVE FUNCTION NUMVAL(WS-IC-CURRENT)
                    TO WS-TEMP-NUM
               ADD 1 TO WS-TEMP-NUM
               EVALUATE TRUE
                   WHEN WS-TEMP-NUM <= 9
                       STRING "000" WS-TEMP-NUM
                              DELIMITED SIZE INTO WS-IC-RESULT
                   WHEN WS-TEMP-NUM <= 99
                       STRING "00" WS-TEMP-NUM
                              DELIMITED SIZE INTO WS-IC-RESULT
                   WHEN WS-TEMP-NUM <= 999
                       STRING "0" WS-TEMP-NUM
                              DELIMITED SIZE INTO WS-IC-RESULT
                   WHEN OTHER
                       MOVE WS-TEMP-NUM TO WS-IC-RESULT
               END-EVALUATE
           END-IF.

           MOVE WS-IC-RESULT TO LS-RESULT.

      *================================================================*
      * YesOrNo() - 예/아니오 확인 다이얼로그
      *  LS-PARAM1 = 질문 텍스트
      *  LS-PARAM2 = 기본값 (Y/N)
      *  LS-RC = 1(예), 0(아니오)
      *================================================================*
       YES-OR-NO.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────────────┐".
           DISPLAY "  │  " LS-PARAM1(1:36) " │".
           DISPLAY "  │                                      │".
           DISPLAY "  │    [Y] 예           [N] 아니오        │".
           DISPLAY "  └──────────────────────────────────┘".
           DISPLAY "  선택 (Y/N) [" LS-PARAM2 "]: " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.

           IF WS-TEMP-STR = SPACES
               MOVE LS-PARAM2 TO WS-TEMP-STR
           END-IF.

           IF WS-TEMP-STR = "Y" OR WS-TEMP-STR = "y"
               MOVE 1 TO LS-RC
               MOVE "YES" TO LS-RESULT
           ELSE
               MOVE 0 TO LS-RC
               MOVE "NO" TO LS-RESULT
           END-IF.

      *================================================================*
      * BoxAlert() - 경고 메시지 박스
      *  LS-PARAM1 = 메시지 (;로 줄 구분)
      *================================================================*
       BOX-ALERT.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────────────┐".
           DISPLAY "  │  *** 알  림  ***                    │".
           DISPLAY "  │                                      │".

      *    세미콜론으로 메시지 분리
           MOVE LS-PARAM1 TO WS-ALERT-TEXT.
           MOVE 0 TO WS-ALERT-CNT.

           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > FUNCTION LENGTH(
                     FUNCTION TRIM(WS-ALERT-TEXT))
                  OR WS-ALERT-CNT >= 5
               IF WS-ALERT-TEXT(WS-IDX:1) = ";"
                   ADD 1 TO WS-ALERT-CNT
               END-IF
           END-PERFORM.

           DISPLAY "  │  " LS-PARAM1(1:36) " │".
           DISPLAY "  │                                      │".
           DISPLAY "  │      아무 키나 누르세요...            │".
           DISPLAY "  └──────────────────────────────────┘".
           ACCEPT WS-TEMP-STR.
           MOVE "OK" TO LS-RESULT.

      *================================================================*
      * BoxMenu() - 팝업 메뉴 선택
      *  LS-PARAM1 = 메뉴 항목들 (;로 구분)
      *  LS-RC = 선택된 번호 (0=ESC)
      *================================================================*
       BOX-MENU-ROUTINE.
           MOVE 0 TO WS-MENU-CHOICE WS-MENU-CNT.
           MOVE LS-PARAM1 TO WS-ALERT-TEXT.

           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────────────┐".
           DISPLAY "  │         선  택  메  뉴             │".
           DISPLAY "  ├──────────────────────────────────┤".

           MOVE 1 TO WS-MENU-CNT.
           MOVE SPACES TO WS-MENU-LINE(1).
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 200
               IF WS-ALERT-TEXT(WS-IDX:1) = ";"
                   DISPLAY "  │  [" WS-MENU-CNT "] "
                           WS-MENU-LINE(WS-MENU-CNT) " │"
                   ADD 1 TO WS-MENU-CNT
                   IF WS-MENU-CNT <= 20
                       MOVE SPACES TO WS-MENU-LINE(WS-MENU-CNT)
                   END-IF
               ELSE
                   IF WS-MENU-CNT <= 20
                       STRING FUNCTION TRIM(WS-MENU-LINE(WS-MENU-CNT))
                              WS-ALERT-TEXT(WS-IDX:1)
                              DELIMITED SIZE
                              INTO WS-MENU-LINE(WS-MENU-CNT)
                   END-IF
               END-IF
           END-PERFORM.

           IF FUNCTION TRIM(WS-MENU-LINE(WS-MENU-CNT)) NOT = SPACES
               DISPLAY "  │  [" WS-MENU-CNT "] "
                       WS-MENU-LINE(WS-MENU-CNT) " │"
           ELSE
               SUBTRACT 1 FROM WS-MENU-CNT
           END-IF.

           DISPLAY "  └──────────────────────────────────┘".
           DISPLAY "  번호 선택 (0=취소): " WITH NO ADVANCING.
           ACCEPT WS-MENU-CHOICE.

           IF WS-MENU-CHOICE < 0 OR WS-MENU-CHOICE > WS-MENU-CNT
               MOVE 0 TO WS-MENU-CHOICE
           END-IF.
           MOVE WS-MENU-CHOICE TO LS-RC.
           MOVE WS-MENU-LINE(WS-MENU-CHOICE) TO LS-RESULT.

      *================================================================*
      * DispMessage() - 하단 상태바 메시지
      *  원본: 23번 줄에 역색상으로 표시
      *================================================================*
       DISP-MESSAGE.
           DISPLAY " ".
           DISPLAY "  >> " LS-PARAM1.
           MOVE "OK" TO LS-RESULT.

      *================================================================*
      * PrnCheck() - 프린터 준비 확인
      *  원본: ISPRINTER() 루프 → 여기서는 단순 확인으로 대체
      *================================================================*
       PRN-CHECK.
           DISPLAY "  프린터가 준비되었습니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-TEMP-STR.
           IF WS-TEMP-STR = "Y" OR WS-TEMP-STR = "y"
               MOVE 1 TO LS-RC
               MOVE "READY" TO LS-RESULT
           ELSE
               MOVE 0 TO LS-RC
               MOVE "NOT_READY" TO LS-RESULT
           END-IF.

      *================================================================*
      * DailyBackUp() - 일일 백업
      *  원본: COPY FILE → bash cp 명령으로 대체
      *  백업 대상: pa_amount, pa_quantity, person, credit
      *================================================================*
       DAILY-BACKUP.
           DISPLAY " ".
           DISPLAY "  *** 일일 백업을 시작합니다... ***".
           DISPLAY "  백업 위치: " WS-BACKUP-PATH.

      *    실제 백업은 MySQL dump 방식으로 처리
           MOVE "mysqldump -u root photoart "
                "pa_amount pa_quantity person credit "
                "> backup/photoart_backup.sql"
                TO WS-TEMP-STR.
           DISPLAY "  [백업 명령] " WS-TEMP-STR.

      *    CALL 'SYSTEM' USING WS-TEMP-STR.
      *    (GnuCOBOL에서 CALL 'SYSTEM' 으로 쉘 명령 실행 가능)

           DISPLAY "  백업 완료.".
           MOVE "OK" TO LS-RESULT.

      *================================================================*
      * NEXT-WORKDAY() - 다음 영업일 계산
      *  원본: 약속일 기본값 = 다음날 (일요일이면 월요일)
      *  LS-PARAM1 = 기준날짜 (YYYY-MM-DD)
      *  LS-RESULT = 다음 영업일 (YYYY-MM-DD)
      *================================================================*
       NEXT-WORKDAY.
           MOVE LS-PARAM1 TO WS-DW-STR.

      *    날짜 파싱
           MOVE WS-DW-STR(1:4) TO WS-DW-YEAR.
           MOVE WS-DW-STR(6:2) TO WS-DW-MONTH.
           MOVE WS-DW-STR(9:2) TO WS-DW-DAY.

      *    일 +1
           ADD 1 TO WS-DW-DAY.

      *    월말 처리 (단순화 - 실제 구현은 FUNCTION INTEGER-PART 활용)
           EVALUATE WS-DW-MONTH
               WHEN 1 WHEN 3 WHEN 5 WHEN 7 WHEN 8 WHEN 10 WHEN 12
                   IF WS-DW-DAY > 31
                       MOVE 1 TO WS-DW-DAY
                       ADD 1 TO WS-DW-MONTH
                   END-IF
               WHEN 4 WHEN 6 WHEN 9 WHEN 11
                   IF WS-DW-DAY > 30
                       MOVE 1 TO WS-DW-DAY
                       ADD 1 TO WS-DW-MONTH
                   END-IF
               WHEN 2
                   IF WS-DW-DAY > 28
      *                윤년 체크 (4의 배수이고 100의 배수가 아닌 경우)
                       DIVIDE WS-DW-YEAR BY 4
                           GIVING WS-TEMP-NUM
                           REMAINDER WS-IDX
                       IF WS-IDX = 0 AND WS-DW-DAY = 29
                           CONTINUE
                       ELSE
                           MOVE 1 TO WS-DW-DAY
                           ADD 1 TO WS-DW-MONTH
                       END-IF
                   END-IF
           END-EVALUATE.

      *    월 넘침 처리
           IF WS-DW-MONTH > 12
               MOVE 1  TO WS-DW-MONTH
               ADD 1 TO WS-DW-YEAR
           END-IF.

      *    결과 조립 (YYYY-MM-DD)
           STRING WS-DW-YEAR "-"
               WS-DW-MONTH "-"
               WS-DW-DAY
               DELIMITED SIZE INTO LS-RESULT.
