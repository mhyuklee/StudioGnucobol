      *================================================================*
      *  PERSON.COB - 고객 신상 관리 모듈                              *
      *  원본: PERSON.PRG (PersonManager, NewOrModiPerson)             *
      *                                                                *
      *  기능:                                                          *
      *    - 고객 목록 조회 (코드순/이름순)                            *
      *    - 고객 신규 등록                                             *
      *    - 고객 정보 수정                                             *
      *    - 고객 삭제/복구                                             *
      *    - 이름/코드로 검색                                           *
      *    - 우편번호 자동 완성                                         *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PERSON.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 고객 목록 (최대 200명)
       01  WS-LIST-MAX         PIC 9(3)   VALUE 200.
       01  WS-LIST-CNT         PIC 9(3)   VALUE 0.
       01  WS-LIST-POS         PIC 9(3)   VALUE 1.
       01  WS-PERSON-LIST.
           05  WS-PL-ITEM      OCCURS 200 TIMES.
               10  WS-PL-CODE      PIC X(4).
               10  WS-PL-NAME      PIC X(20).
               10  WS-PL-PHONE     PIC X(12).
               10  WS-PL-JOB       PIC X(20).
               10  WS-PL-SEX       PIC 9(1).
               10  WS-PL-BDAY      PIC X(10).
               10  WS-PL-AMOUNT    PIC 9(12).
               10  WS-PL-DEBT      PIC 9(12).
               10  WS-PL-LAST-DEAL PIC X(10).

      *-- 조회 설정
       01  WS-ORDER-MODE       PIC 9(1)   VALUE 1. *> 1=코드순, 2=이름순
       01  WS-PAGE-SIZE        PIC 9(3)   VALUE 15.
       01  WS-PAGE-NO          PIC 9(4)   VALUE 1.
       01  WS-TOTAL-PAGES      PIC 9(4)   VALUE 1.

      *-- 작업 변수
       01  WS-FUNC-KEY         PIC 9(2)   VALUE 0.
       01  WS-CHOICE           PIC X(2)   VALUE SPACES.
       01  WS-SEARCH-NAME      PIC X(20)  VALUE SPACES.
       01  WS-SEARCH-CODE      PIC X(4)   VALUE SPACES.
       01  WS-FOUND            PIC 9(1)   VALUE 0.
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-APPEND-CODE      PIC X(4)   VALUE SPACES.
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-OFFSET           PIC 9(6)   VALUE 0.

      *-- 표시용 편집 변수
       01  WS-DISP-AMT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-DEBT        PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-PHONE       PIC X(15).
       01  WS-DISP-LINE        PIC X(78).

       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM INIT-MODULE.
           PERFORM PERSON-MAIN-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

      *================================================================*
      * 초기화
      *================================================================*
       INIT-MODULE.
           PERFORM LOAD-APPEND-CODE.
           PERFORM LOAD-PERSON-LIST.
           PERFORM DISPLAY-PERSON-SCREEN.

      *================================================================*
      * 마지막 고객 코드 조회 → 다음 등록 코드 준비
      *================================================================*
       LOAD-APPEND-CODE.
           MOVE "SELECT IFNULL(MAX(code),'0000') FROM person "
                "WHERE deleted=0"
                TO WS-SQL.
      *    DB 조회 후 결과로 WS-APPEND-CODE 설정
      *    실제 구현에서 INC-NAME-CODE 호출
           MOVE "0001" TO WS-APPEND-CODE.

      *================================================================*
      * 고객 목록 로딩
      *================================================================*
       LOAD-PERSON-LIST.
           COMPUTE WS-OFFSET = (WS-PAGE-NO - 1) * WS-PAGE-SIZE.

           EVALUATE WS-ORDER-MODE
             WHEN 1
               STRING "SELECT code,name,phone,job,sex,"
                      "birthday,t_amount,debt,last_deal "
                      "FROM person WHERE deleted=0 "
                      "ORDER BY code "
                      "LIMIT " WS-PAGE-SIZE
                      " OFFSET " WS-OFFSET
                      DELIMITED SIZE INTO WS-SQL
             WHEN 2
               STRING "SELECT code,name,phone,job,sex,"
                      "birthday,t_amount,debt,last_deal "
                      "FROM person WHERE deleted=0 "
                      "ORDER BY name "
                      "LIMIT " WS-PAGE-SIZE
                      " OFFSET " WS-OFFSET
                      DELIMITED SIZE INTO WS-SQL
           END-EVALUATE.

      *    실제 DB 조회 후 WS-PERSON-LIST 채움
           DISPLAY "  [고객목록 SQL] " WS-SQL(1:80).

      *================================================================*
      * 고객 관리 화면 표시
      *================================================================*
       DISPLAY-PERSON-SCREEN.
           DISPLAY " ".
           DISPLAY "================================================================".
           DISPLAY " [ 고 객 관 리 ]"
               "  F3:종료 F5:이름순/코드순 F7:찾기 F8:삭제 F9:복구 F10:등록".
           DISPLAY "================================================================".
           DISPLAY "코드  이  름                연 락 처         "
                   " 총거래액        미수금      최종거래".
           DISPLAY "----------------------------------------------------------------".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-AMOUNT TO WS-DISP-AMT
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-DEBT   TO WS-DISP-DEBT

      *        전화번호 포맷: XXXX)XXXX-XXXX
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-PHONE(1:4)
                    TO WS-DISP-PHONE(1:4).
               MOVE ")"  TO WS-DISP-PHONE(5:1).
               MOVE WS-PL-ITEM(WS-IDX).WS-PL-PHONE(5:8)
                    TO WS-DISP-PHONE(6:8).

               DISPLAY WS-PL-ITEM(WS-IDX).WS-PL-CODE " "
                       WS-PL-ITEM(WS-IDX).WS-PL-NAME " "
                       WS-DISP-PHONE " "
                       WS-DISP-AMT " "
                       WS-DISP-DEBT " "
                       WS-PL-ITEM(WS-IDX).WS-PL-LAST-DEAL
           END-PERFORM.

           DISPLAY "----------------------------------------------------------------".
           DISPLAY "페이지: " WS-PAGE-NO " / " WS-TOTAL-PAGES
                   "  PgUp/PgDn: 페이지 이동".

      *================================================================*
      * 고객 관리 메인 루프
      *================================================================*
       PERSON-MAIN-LOOP.
           DISPLAY " ".
           DISPLAY "기능키 입력 (F3:종료, F5:정렬, F7:검색, "
                   "F8:삭제, F9:복구, F10:등록): "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           EVALUATE WS-CHOICE
             WHEN "F3" OR "3" OR "Q" OR "q"
               MOVE 1 TO WS-EXIT-FLAG
             WHEN "F5" OR "5"
               PERFORM TOGGLE-ORDER-MODE
             WHEN "F7" OR "7"
               PERFORM SEARCH-PERSON
             WHEN "F8" OR "8"
               PERFORM DELETE-PERSON
             WHEN "F9" OR "9"
               PERFORM RECALL-PERSON
             WHEN "F10" OR "10" OR "N" OR "n"
               PERFORM NEW-PERSON
             WHEN "E" OR "e"
               PERFORM EDIT-PERSON
             WHEN "+" OR ">"
               PERFORM NEXT-PAGE
             WHEN "-" OR "<"
               PERFORM PREV-PAGE
             WHEN OTHER
               DISPLAY "  F3:종료, F5:정렬, F7:검색, F8:삭제, "
                       "F9:복구, F10:신규, E:수정"
           END-EVALUATE.

      *================================================================*
      * 정렬 순서 전환 (원본: F5키 토글)
      *================================================================*
       TOGGLE-ORDER-MODE.
           IF WS-ORDER-MODE = 1
               MOVE 2 TO WS-ORDER-MODE
               DISPLAY "  → 이름순으로 변경"
           ELSE
               MOVE 1 TO WS-ORDER-MODE
               DISPLAY "  → 코드순으로 변경"
           END-IF.
           PERFORM LOAD-PERSON-LIST.
           PERFORM DISPLAY-PERSON-SCREEN.

      *================================================================*
      * 고객 검색 (원본: FindPerson())
      *================================================================*
       SEARCH-PERSON.
           DISPLAY "  검색 방법: [1]이름  [2]코드: " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           EVALUATE WS-CHOICE
             WHEN "1"
               DISPLAY "  찾을 이름: " WITH NO ADVANCING.
               ACCEPT WS-SEARCH-NAME.
               STRING "SELECT code,name,phone,job,sex,"
                      "birthday,t_amount,debt,last_deal "
                      "FROM person WHERE deleted=0 "
                      "AND name LIKE '%" WS-SEARCH-NAME "%' "
                      "ORDER BY name LIMIT 20"
                      DELIMITED SIZE INTO WS-SQL
             WHEN "2"
               DISPLAY "  찾을 코드: " WITH NO ADVANCING.
               ACCEPT WS-SEARCH-CODE.
               STRING "SELECT code,name,phone,job,sex,"
                      "birthday,t_amount,debt,last_deal "
                      "FROM person WHERE deleted=0 "
                      "AND code='" WS-SEARCH-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
             WHEN OTHER
               CONTINUE
           END-EVALUATE.

           DISPLAY "  [검색SQL] " WS-SQL(1:80).

      *================================================================*
      * 고객 삭제 (논리 삭제)
      *================================================================*
       DELETE-PERSON.
           DISPLAY "  삭제할 고객 코드: " WITH NO ADVANCING.
           ACCEPT WS-SEARCH-CODE.

           IF WS-SEARCH-CODE = "0001"
               DISPLAY "  코드 0001은 삭제할 수 없습니다."
               EXIT PARAGRAPH
           END-IF.

           DISPLAY "  정말 삭제합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CONFIRM.
           IF WS-CONFIRM = "Y" OR WS-CONFIRM = "y"
               STRING "UPDATE person SET deleted=1 "
                      "WHERE code='" WS-SEARCH-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [삭제SQL] " WS-SQL
               PERFORM LOAD-PERSON-LIST
               PERFORM DISPLAY-PERSON-SCREEN
           END-IF.

      *================================================================*
      * 고객 복구
      *================================================================*
       RECALL-PERSON.
           DISPLAY "  복구할 고객 코드: " WITH NO ADVANCING.
           ACCEPT WS-SEARCH-CODE.
           STRING "UPDATE person SET deleted=0 "
                  "WHERE code='" WS-SEARCH-CODE "'"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [복구SQL] " WS-SQL.
           PERFORM LOAD-PERSON-LIST.
           PERFORM DISPLAY-PERSON-SCREEN.

      *================================================================*
      * 신규 고객 등록 (원본: NewOrModiPerson(""))
      *================================================================*
       NEW-PERSON.
           DISPLAY " ".
           DISPLAY "  === 신규 고객 등록 (코드: " WS-APPEND-CODE ") ===".
           PERFORM INPUT-PERSON-DATA.
           PERFORM SAVE-NEW-PERSON.
           PERFORM LOAD-PERSON-LIST.
           PERFORM DISPLAY-PERSON-SCREEN.

      *================================================================*
      * 기존 고객 수정
      *================================================================*
       EDIT-PERSON.
           DISPLAY "  수정할 고객 코드: " WITH NO ADVANCING.
           ACCEPT WS-SEARCH-CODE.
           PERFORM LOAD-ONE-PERSON.
           IF WS-FOUND = 1
               PERFORM INPUT-PERSON-DATA
               PERFORM SAVE-UPDATE-PERSON
               PERFORM LOAD-PERSON-LIST
               PERFORM DISPLAY-PERSON-SCREEN
           ELSE
               DISPLAY "  해당 고객을 찾을 수 없습니다."
           END-IF.

      *================================================================*
      * 고객 한 명 조회
      *================================================================*
       LOAD-ONE-PERSON.
           MOVE 0 TO WS-FOUND.
           STRING "SELECT code,name,phone,job,sex,birthday,"
                  "sun_moon,h_zip,h_address1,h_address2,h_tel,"
                  "w_zip,w_address1,w_address2,w_tel,memo "
                  "FROM person WHERE code='" WS-SEARCH-CODE
                  "' AND deleted=0"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [조회SQL] " WS-SQL(1:80).
      *    실제 DB 조회 후 WS-PERSON 채움

      *================================================================*
      * 고객 정보 입력 (원본: DispWindow + GetList 입력)
      *================================================================*
       INPUT-PERSON-DATA.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────────┐".
           DISPLAY "  │         고 객 신 상 입 력      │".
           DISPLAY "  └──────────────────────────────┘".
           DISPLAY "  성  명: " WITH NO ADVANCING.
           ACCEPT WS-PS-NAME.

           DISPLAY "  연락처(지역코드): " WITH NO ADVANCING.
           ACCEPT WS-PS-PHONE(1:4).
           DISPLAY "  연락처(번호)    : " WITH NO ADVANCING.
           ACCEPT WS-PS-PHONE(5:8).

           DISPLAY "  직  업: " WITH NO ADVANCING.
           ACCEPT WS-PS-JOB.

           DISPLAY "  성  별 (1=남/0=여): " WITH NO ADVANCING.
           ACCEPT WS-PS-SEX.

           DISPLAY "  생년월일(YYYY-MM-DD): " WITH NO ADVANCING.
           ACCEPT WS-PS-BIRTHDAY.

           DISPLAY "  자택 우편번호(XXX-XXX): " WITH NO ADVANCING.
           ACCEPT WS-PS-H-ZIP.

           DISPLAY "  자택 주소1: " WITH NO ADVANCING.
           ACCEPT WS-PS-H-ADDR1.

           DISPLAY "  자택 주소2: " WITH NO ADVANCING.
           ACCEPT WS-PS-H-ADDR2.

           DISPLAY "  자택 전화(지역코드): " WITH NO ADVANCING.
           ACCEPT WS-PS-H-TEL(1:4).
           DISPLAY "  자택 전화(번호): " WITH NO ADVANCING.
           ACCEPT WS-PS-H-TEL(5:8).

           DISPLAY "  직장 우편번호(XXX-XXX): " WITH NO ADVANCING.
           ACCEPT WS-PS-W-ZIP.

           DISPLAY "  직장 주소1: " WITH NO ADVANCING.
           ACCEPT WS-PS-W-ADDR1.

           DISPLAY "  직장 주소2: " WITH NO ADVANCING.
           ACCEPT WS-PS-W-ADDR2.

           DISPLAY "  직장 전화(지역코드): " WITH NO ADVANCING.
           ACCEPT WS-PS-W-TEL(1:4).
           DISPLAY "  직장 전화(번호): " WITH NO ADVANCING.
           ACCEPT WS-PS-W-TEL(5:8).

           DISPLAY "  메  모: " WITH NO ADVANCING.
           ACCEPT WS-PS-MEMO.

      *================================================================*
      * 신규 고객 저장
      *================================================================*
       SAVE-NEW-PERSON.
           MOVE WS-APPEND-CODE TO WS-PS-CODE.
           STRING
             "INSERT INTO person"
             "(code,name,phone,job,sex,birthday,sun_moon,"
             "h_zip,h_address1,h_address2,h_tel,"
             "w_zip,w_address1,w_address2,w_tel,memo)"
             " VALUES ('"
             WS-PS-CODE      "','"
             WS-PS-NAME      "','"
             WS-PS-PHONE     "','"
             WS-PS-JOB       "','"
             WS-PS-SEX       "','"
             WS-PS-BIRTHDAY  "','1','"
             WS-PS-H-ZIP     "','"
             WS-PS-H-ADDR1   "','"
             WS-PS-H-ADDR2   "','"
             WS-PS-H-TEL     "','"
             WS-PS-W-ZIP     "','"
             WS-PS-W-ADDR1   "','"
             WS-PS-W-ADDR2   "','"
             WS-PS-W-TEL     "','"
             WS-PS-MEMO      "')"
             DELIMITED SIZE INTO WS-SQL.

           DISPLAY "  [신규저장SQL] " WS-SQL(1:100).
      *    다음 코드 준비
           PERFORM ADVANCE-APPEND-CODE.

      *================================================================*
      * 고객 정보 수정 저장
      *================================================================*
       SAVE-UPDATE-PERSON.
           STRING
             "UPDATE person SET"
             " name='" WS-PS-NAME "',phone='" WS-PS-PHONE
             "',job='" WS-PS-JOB "',sex=" WS-PS-SEX
             ",birthday='" WS-PS-BIRTHDAY
             "',h_zip='" WS-PS-H-ZIP
             "',h_address1='" WS-PS-H-ADDR1
             "',h_address2='" WS-PS-H-ADDR2
             "',h_tel='" WS-PS-H-TEL
             "',w_zip='" WS-PS-W-ZIP
             "',w_address1='" WS-PS-W-ADDR1
             "',w_address2='" WS-PS-W-ADDR2
             "',w_tel='" WS-PS-W-TEL
             "',memo='" WS-PS-MEMO
             "' WHERE code='" WS-PS-CODE "'"
             DELIMITED SIZE INTO WS-SQL.

           DISPLAY "  [수정저장SQL] " WS-SQL(1:100).

      *================================================================*
      * 등록 코드 증가 (원본: IncreaseNameCode)
      *================================================================*
       ADVANCE-APPEND-CODE.
           MOVE "INC-NAME-CODE" TO WS-DB-FUNC.
           MOVE WS-APPEND-CODE  TO WS-DB-P1.
           CALL "DBUTIL" USING WS-DB-FUNC WS-DB-P1 WS-DB-P2
                               WS-DB-RES  WS-DB-RC.
           MOVE WS-DB-RES TO WS-APPEND-CODE.

      *================================================================*
      * 페이지 이동
      *================================================================*
       NEXT-PAGE.
           IF WS-PAGE-NO < WS-TOTAL-PAGES
               ADD 1 TO WS-PAGE-NO
               PERFORM LOAD-PERSON-LIST
               PERFORM DISPLAY-PERSON-SCREEN
           ELSE
               DISPLAY "  마지막 페이지입니다."
           END-IF.

       PREV-PAGE.
           IF WS-PAGE-NO > 1
               SUBTRACT 1 FROM WS-PAGE-NO
               PERFORM LOAD-PERSON-LIST
               PERFORM DISPLAY-PERSON-SCREEN
           ELSE
               DISPLAY "  첫 번째 페이지입니다."
           END-IF.

      *-- DB 유틸 호출을 위한 변수 (COPY에서 상속)
       01  WS-DB-FUNC          PIC X(20)  VALUE SPACES.
       01  WS-DB-P1            PIC X(200) VALUE SPACES.
       01  WS-DB-P2            PIC X(200) VALUE SPACES.
       01  WS-DB-RES           PIC X(200) VALUE SPACES.
       01  WS-DB-RC            PIC S9(4)  VALUE 0.
