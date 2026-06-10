      *>================================================================*
      *>  PA.COB - 메인 루틴                                            *
      *>  원본: PA.PRG (Main Routine)                                   *
      *>  Photo Art 사진관 관리 시스템                                  *
      *>                                                                *
      *>  메뉴 구성:                                                    *
      *>    1. 기초코드관리  → CODEMAN.COB                             *
      *>    2. 고객관리      → CUST_IN.COB (접수), CUST_OUT.COB(출고) *
      *>    3. 현상소관리    → DPIN.COB, DPOUT.COB                     *
      *>    4. 정산          → PAYTODP.COB                             *
      *>    5. 종료                                                     *
      *>================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PA.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. LINUX.
       OBJECT-COMPUTER. LINUX.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

       DATA DIVISION.
       FILE SECTION.

       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *>-- 메뉴 선택
       01  WS-MAIN-CHOICE      PIC 9(1)   VALUE 0.
       01  WS-SUB-CHOICE       PIC 9(1)   VALUE 0.
       01  WS-CONTINUE         PIC 9(1)   VALUE 1.
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.

      *>-- DB 연결용 파라미터
       01  WS-DB-FUNC          PIC X(20)  VALUE SPACES.
       01  WS-DB-P1            PIC X(200) VALUE SPACES.
       01  WS-DB-P2            PIC X(200) VALUE SPACES.
       01  WS-DB-RES           PIC X(200) VALUE SPACES.
       01  WS-DB-RC            PIC S9(4)  VALUE 0.

      *>-- 화면 표시용
       01  WS-TITLE-LINE.
           05  FILLER          PIC X(40)
               VALUE " P    H    O    T    O       A    R   T".
           05  FILLER          PIC X(40)
               VALUE "                        V 2.0         ".

       01  WS-MENU-ITEMS.
           05  WS-MENU-1       PIC X(14) VALUE "1.기초코드관리".
           05  WS-MENU-2       PIC X(14) VALUE "2.고 객  관 리".
           05  WS-MENU-3       PIC X(14) VALUE "3.현 상 소관리".
           05  WS-MENU-4       PIC X(8)  VALUE "4.정  산".
           05  WS-MENU-5       PIC X(8)  VALUE "5.종    료".


       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM INIT-SYSTEM.
           PERFORM MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           PERFORM CLEANUP-SYSTEM.
           STOP RUN.

      *>================================================================*
      *> 시스템 초기화: DB 연결
      *>================================================================*
       INIT-SYSTEM.
           MOVE "DB-CONNECT" TO WS-DB-FUNC.
           CALL "DBUTIL" USING WS-DB-FUNC WS-DB-P1 WS-DB-P2
                               WS-DB-RES  WS-DB-RC.
           IF WS-DB-RC NOT = 0
               DISPLAY "데이터베이스 연결 실패: " WS-DB-RES
               STOP RUN
           END-IF.

           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY.
           PERFORM SHOW-MAIN-SCREEN.

      *>================================================================*
      *> 메인 루프
      *>================================================================*
       MAIN-LOOP.
           MOVE 0 TO WS-MAIN-CHOICE.
           PERFORM SHOW-MENU-SCREEN.
           

           EVALUATE WS-MAIN-CHOICE
             WHEN 1  PERFORM MENU-CODE-MGMT
             WHEN 2  PERFORM MENU-CUSTOMER-MGMT
             WHEN 3  PERFORM MENU-DP-MGMT
             WHEN 4  PERFORM MENU-SETTLEMENT
             WHEN 5  PERFORM CONFIRM-EXIT
             WHEN OTHER
               DISPLAY "  1에서 5 사이의 번호를 입력하세요."
               PERFORM WAIT-KEY
           END-EVALUATE.

      *>================================================================*
      *> 1. 기초 코드 관리 서브메뉴
      *>================================================================*
       MENU-CODE-MGMT.
           CALL "CODEMAN" USING WS-SUB-CHOICE.

      *>================================================================*
      *> 2. 고객 관리 서브메뉴
      *>================================================================*
       MENU-CUSTOMER-MGMT.
           DISPLAY " ".
           DISPLAY "  ┌─────────────────────┐".
           DISPLAY "  │  고 객 관 리         │".
           DISPLAY "  ├─────────────────────┤".
           DISPLAY "  │  1. 고 객 접 수      │".
           DISPLAY "  │  2. 고 객 출 고      │".
           DISPLAY "  │  3. 고 객 신 상      │".
           DISPLAY "  │  4. 접 수 조 회      │".
           DISPLAY "  │  5. 고객별 조회      │".
           DISPLAY "  │  6. 미 수 관 리      │".
           DISPLAY "  │  0. 돌  아  가  기   │".
           DISPLAY "  └─────────────────────┘".
           DISPLAY "  선택: " WITH NO ADVANCING.
           ACCEPT WS-SUB-CHOICE.

           EVALUATE WS-SUB-CHOICE
             WHEN 1  CALL "CUST-IN"
             WHEN 2  CALL "CUST-OUT"
             WHEN 3  CALL "PERSON"
             WHEN 4  CALL "V-CUSTIN"
             WHEN 5  CALL "V-C-IO"
             WHEN 6  CALL "V-PEND"
             WHEN 0  CONTINUE
             WHEN OTHER
               DISPLAY "올바른 번호를 입력하세요."
           END-EVALUATE.

      *>================================================================*
      *> 3. 현상소 관리 서브메뉴
      *>================================================================*
       MENU-DP-MGMT.
           DISPLAY " ".
           DISPLAY "  ┌─────────────────────┐".
           DISPLAY "  │  현 상 소 관 리      │".
           DISPLAY "  ├─────────────────────┤".
           DISPLAY "  │  1. 현상소 접 수     │".
           DISPLAY "  │  2. 현상소 출 고     │".
           DISPLAY "  │  3. 현상소 조 회     │".
           DISPLAY "  │  0. 돌  아  가  기   │".
           DISPLAY "  └─────────────────────┘".
           DISPLAY "  선택: " WITH NO ADVANCING.
           ACCEPT WS-SUB-CHOICE.

           EVALUATE WS-SUB-CHOICE
             WHEN 1  CALL "DPIN"
             WHEN 2  CALL "DPOUT"
             WHEN 3  CALL "V-DPIO"
             WHEN 0  CONTINUE
             WHEN OTHER
               DISPLAY "올바른 번호를 입력하세요."
           END-EVALUATE.

      *>================================================================*
      *> 4. 정산
      *>================================================================*
       MENU-SETTLEMENT.
           CALL "PAYTODP".

      *>================================================================*
      *> 5. 종료 확인
      *>================================================================*
       CONFIRM-EXIT.
           DISPLAY " ".
           DISPLAY "  정말 종료하시겠습니까? (Y/N): "
               WITH NO ADVANCING.
           ACCEPT WS-CONFIRM.
           IF WS-CONFIRM = "Y" OR WS-CONFIRM = "y"
               MOVE 1 TO WS-EXIT-FLAG
           END-IF.

      *>================================================================*
      *> 시스템 정리
      *>================================================================*
       CLEANUP-SYSTEM.
           MOVE "DB-DISCONNECT" TO WS-DB-FUNC.
           CALL "DBUTIL" USING WS-DB-FUNC WS-DB-P1 WS-DB-P2
                               WS-DB-RES  WS-DB-RC.
           DISPLAY "  PhotoArt 시스템을 종료합니다. 감사합니다.".

      *>================================================================*
      *> 키 입력 대기
      *>================================================================*
       WAIT-KEY.
           DISPLAY "  아무 키나 누르세요..." WITH NO ADVANCING.
           ACCEPT WS-INPUT-KEY.

      *>================================================================*
      *> 화면 표시 단락 (SCREEN SECTION 대체)
      *>================================================================*
       SHOW-MAIN-SCREEN.
           DISPLAY " ".
           DISPLAY "  ════════════════════════════════════════"
                   "════════════════════".
           DISPLAY "      P  H  O  T  O     A  R  T  "
                   "사진관 관리 시스템  V 2.0".
           DISPLAY "  ════════════════════════════════════════"
                   "════════════════════".

       SHOW-MENU-SCREEN.
           DISPLAY " ".
           DISPLAY "  ┌────────────────────────────────────┐".
           DISPLAY "  │   1. 기 초 코 드 관 리              │".
           DISPLAY "  │   2. 고 객   관 리  (접수/출고)     │".
           DISPLAY "  │   3. 현 상 소 관 리  (접수/출고)    │".
           DISPLAY "  │   4. 정     산  (현상소 대금)       │".
           DISPLAY "  │   5. 종     료                      │".
           DISPLAY "  └────────────────────────────────────┘".
           DISPLAY "  선택 (1-5): " WITH NO ADVANCING.
           ACCEPT WS-MAIN-CHOICE.
