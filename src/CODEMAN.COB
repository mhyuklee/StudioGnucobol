      *================================================================*
      *  CODEMAN.COB - 코드 등록/관리 모듈                             *
      *  원본: CODEMAN.PRG (Regi_Code, WorkCode, SizeCode, etc.)       *
      *                                                                *
      *  기능:                                                          *
      *    1. 작업 코드 관리   (order_code 테이블)                     *
      *    2. 규격 코드 관리   (size_code 테이블)                      *
      *    3. 코드별 단가 관리 (price_code 테이블)                     *
      *    4. 현상소 코드 관리 (dp_shop 테이블)                        *
      *    5. 현금출납 코드    (cash_code 테이블)                      *
      *    6. 우편번호 관리    (zip_code 테이블)                       *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CODEMAN.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 메뉴 선택
       01  WS-CHOICE           PIC 9(1)   VALUE 0.
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-FOUND            PIC 9(1)   VALUE 0.

      *-- 코드 편집 버퍼
       01  WS-EDIT-CODE        PIC X(7)   VALUE SPACES.
       01  WS-EDIT-DESC        PIC X(40)  VALUE SPACES.
       01  WS-EDIT-NUM         PIC 9(12)  VALUE 0.
       01  WS-EDIT-CONFIRM     PIC X(1)   VALUE SPACES.
       01  WS-EDIT-ACTION      PIC X(2)   VALUE SPACES.

      *-- 목록 표시용
       01  WS-LIST-CNT         PIC 9(4)   VALUE 0.
       01  WS-LIST-MAX         PIC 9(4)   VALUE 50.
       01  WS-CODE-LIST.
           05  WS-CL-ITEM      OCCURS 50 TIMES.
               10  WS-CL-CODE  PIC X(7).
               10  WS-CL-DESC  PIC X(40).
               10  WS-CL-NUM1  PIC 9(12).
               10  WS-CL-NUM2  PIC 9(12).
               10  WS-CL-NUM3  PIC 9(12).
               10  WS-CL-NUM4  PIC 9(12).

      *-- 현재 서브메뉴 ID
       01  WS-SUB-ID           PIC 9(1)   VALUE 0.

       LINKAGE SECTION.
       01  LS-FUNC-REQ         PIC 9(1).  *> 직접 기능 번호 (0=메뉴)

       PROCEDURE DIVISION USING LS-FUNC-REQ.

       MAIN-PARA.
           PERFORM DISPLAY-MAIN-MENU.
           PERFORM CODE-MENU-LOOP UNTIL WS-EXIT-FLAG = 1.
           STOP RUN.

      *================================================================*
      * 메인 메뉴 표시
      *================================================================*
       DISPLAY-MAIN-MENU.
           DISPLAY " ".
           DISPLAY "  ┌──────────────────────────┐".
           DISPLAY "  │   코 드 등 록 / 조 회     │".
           DISPLAY "  ├──────────────────────────┤".
           DISPLAY "  │  1. 작 업   코 드          │".
           DISPLAY "  │  2. 규 격   코 드          │".
           DISPLAY "  │  3. 코드별  단 가          │".
           DISPLAY "  │  4. 현 상 소 코 드         │".
           DISPLAY "  │  5. 현금출납 코 드         │".
           DISPLAY "  │  6. 우 편 번 호            │".
           DISPLAY "  │  0. 그 만 하 기            │".
           DISPLAY "  └──────────────────────────┘".

      *================================================================*
      * 코드 관리 메인 루프
      *================================================================*
       CODE-MENU-LOOP.
           IF LS-FUNC-REQ > 0
               MOVE LS-FUNC-REQ TO WS-CHOICE
           ELSE
               DISPLAY "  선택 (0-6): " WITH NO ADVANCING.
               ACCEPT WS-CHOICE
           END-IF.

           EVALUATE WS-CHOICE
             WHEN 1  PERFORM MANAGE-WORK-CODE
             WHEN 2  PERFORM MANAGE-SIZE-CODE
             WHEN 3  PERFORM MANAGE-PRICE-CODE
             WHEN 4  PERFORM MANAGE-DP-CODE
             WHEN 5  PERFORM MANAGE-CASH-CODE
             WHEN 6  PERFORM MANAGE-ZIP-CODE
             WHEN 0  MOVE 1 TO WS-EXIT-FLAG
             WHEN OTHER
               DISPLAY "  0에서 6 사이의 번호를 입력하세요."
           END-EVALUATE.

           IF LS-FUNC-REQ > 0
               MOVE 1 TO WS-EXIT-FLAG
           END-IF.

      *================================================================*
      * 1. 작업 코드 관리 (원본: WorkCode())
      *    테이블: order_code (code CHAR(3), descript VARCHAR(16))
      *================================================================*
       MANAGE-WORK-CODE.
           MOVE 1 TO WS-SUB-ID.
           DISPLAY " ".
           DISPLAY "  === 작 업 코 드 관 리 ===".
           DISPLAY "  (예: 1=촬영, 2=현상, 3=인화, 4=듀프, 5=필름판매)".
           MOVE "SELECT code, descript FROM order_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM LOAD-CODE-LIST.
           PERFORM DISPLAY-CODE-LIST-2COL.
           PERFORM CODE-EDIT-LOOP.

      *================================================================*
      * 2. 규격 코드 관리 (원본: SizeCode())
      *    테이블: size_code (code CHAR(2), size_name VARCHAR(8))
      *================================================================*
       MANAGE-SIZE-CODE.
           MOVE 2 TO WS-SUB-ID.
           DISPLAY " ".
           DISPLAY "  === 규 격 코 드 관 리 ===".
           DISPLAY "  (01-50=인화, 51-70=듀프, 71-90=촬영/현상)".
           MOVE "SELECT code, size_name FROM size_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM LOAD-CODE-LIST.
           PERFORM DISPLAY-CODE-LIST-2COL.
           PERFORM CODE-EDIT-LOOP.

      *================================================================*
      * 3. 코드별 단가 관리 (원본: PricePerCode())
      *    테이블: price_code (code CHAR(5), cprice1~4 등)
      *================================================================*
       MANAGE-PRICE-CODE.
           MOVE 3 TO WS-SUB-ID.
           DISPLAY " ".
           DISPLAY "  === 코 드 별 단 가 관 리 ===".
           DISPLAY "  (코드 = 작업코드3자리 + 규격코드2자리)".
           MOVE "SELECT p.code, "
                "CONCAT(IFNULL(o.descript,'???'),' ',IFNULL(s.size_name,'???')) AS desc,"
                "p.cprice1,p.cprice2,p.cprice3,p.cprice4 "
                "FROM price_code p "
                "LEFT JOIN order_code o ON o.code=SUBSTR(p.code,1,3) "
                "LEFT JOIN size_code s ON s.code=SUBSTR(p.code,4,2) "
                "WHERE p.deleted=0 ORDER BY p.code"
                TO WS-SQL.
           PERFORM LOAD-CODE-LIST-PRICE.
           PERFORM DISPLAY-PRICE-LIST.
           PERFORM PRICE-EDIT-LOOP.

      *================================================================*
      * 4. 현상소 코드 관리 (원본: DPCode())
      *    테이블: dp_shop (code CHAR(2), name VARCHAR(20))
      *================================================================*
       MANAGE-DP-CODE.
           MOVE 4 TO WS-SUB-ID.
           DISPLAY " ".
           DISPLAY "  === 현 상 소 코 드 관 리 ===".
           MOVE "SELECT code, name FROM dp_shop "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM LOAD-CODE-LIST.
           PERFORM DISPLAY-CODE-LIST-2COL.
           PERFORM CODE-EDIT-LOOP.

      *================================================================*
      * 5. 현금출납 코드 관리 (원본: CashIOCode())
      *    테이블: cash_code (code CHAR(2), descript VARCHAR(20))
      *    01-50: 수입, 51-99: 지출
      *================================================================*
       MANAGE-CASH-CODE.
           MOVE 5 TO WS-SUB-ID.
           DISPLAY " ".
           DISPLAY "  === 현 금 출 납 코 드 관 리 ===".
           DISPLAY "  (01-50=수입코드, 51-99=지출코드)".
           MOVE "SELECT code, descript FROM cash_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM LOAD-CODE-LIST.
           PERFORM DISPLAY-CODE-LIST-2COL.
           PERFORM CODE-EDIT-LOOP.

      *================================================================*
      * 6. 우편번호 관리 (원본: ZipCode())
      *    테이블: zip_code (zipcode CHAR(7), address VARCHAR(40))
      *================================================================*
       MANAGE-ZIP-CODE.
           MOVE 6 TO WS-SUB-ID.
           DISPLAY " ".
           DISPLAY "  === 우 편 번 호 관 리 ===".
           DISPLAY "  검색어 입력 (우편번호 또는 주소 일부): "
                   WITH NO ADVANCING.
           ACCEPT WS-EDIT-DESC.

           STRING "SELECT zipcode, address FROM zip_code "
                  "WHERE zipcode LIKE '%" WS-EDIT-DESC
                  "%' OR address LIKE '%" WS-EDIT-DESC
                  "%' ORDER BY zipcode LIMIT 30"
                  DELIMITED SIZE INTO WS-SQL.
           PERFORM LOAD-CODE-LIST.
           PERFORM DISPLAY-ZIP-LIST.
           PERFORM CODE-EDIT-LOOP.

      *================================================================*
      * 코드 목록 로딩 (2컬럼 조회)
      *================================================================*
       LOAD-CODE-LIST.
           MOVE 0 TO WS-LIST-CNT.
           DISPLAY "  [SQL] " WS-SQL(1:80).
      *    실제 DB 조회 후 WS-CODE-LIST 채움

      *================================================================*
      * 가격 목록 로딩
      *================================================================*
       LOAD-CODE-LIST-PRICE.
           MOVE 0 TO WS-LIST-CNT.
           DISPLAY "  [SQL] " WS-SQL(1:80).
      *    실제 DB 조회 후 WS-CODE-LIST 채움 (num1~4 포함)

      *================================================================*
      * 2컬럼 목록 표시 (코드 + 설명)
      *================================================================*
       DISPLAY-CODE-LIST-2COL.
           DISPLAY "  코  드  │  설         명".
           DISPLAY "  ────────┼────────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               DISPLAY "  " WS-CL-ITEM(WS-IDX).WS-CL-CODE
                       "       │  " WS-CL-ITEM(WS-IDX).WS-CL-DESC
           END-PERFORM.
           DISPLAY "  ────────┴────────────────────────────────".

      *================================================================*
      * 단가 목록 표시
      *================================================================*
       DISPLAY-PRICE-LIST.
           DISPLAY "  코드     설  명                   단가1"
                   "       단가2       단가3       단가4".
           DISPLAY "  ─────────────────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               DISPLAY "  " WS-CL-ITEM(WS-IDX).WS-CL-CODE " "
                       WS-CL-ITEM(WS-IDX).WS-CL-DESC(1:20) " "
                       WS-CL-ITEM(WS-IDX).WS-CL-NUM1 " "
                       WS-CL-ITEM(WS-IDX).WS-CL-NUM2 " "
                       WS-CL-ITEM(WS-IDX).WS-CL-NUM3 " "
                       WS-CL-ITEM(WS-IDX).WS-CL-NUM4
           END-PERFORM.

      *================================================================*
      * 우편번호 목록 표시
      *================================================================*
       DISPLAY-ZIP-LIST.
           DISPLAY "  우편번호 │  주          소".
           DISPLAY "  ─────────┼─────────────────────────────────".
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-LIST-CNT
               DISPLAY "  " WS-CL-ITEM(WS-IDX).WS-CL-CODE
                       "  │  " WS-CL-ITEM(WS-IDX).WS-CL-DESC
           END-PERFORM.

      *================================================================*
      * 코드 편집 루프 (추가/수정/삭제)
      *================================================================*
       CODE-EDIT-LOOP.
           DISPLAY " ".
           DISPLAY "  작업 선택: [A]추가  [D]삭제  [U]수정  [Q]나가기".
           DISPLAY "  선택: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-ACTION.

           EVALUATE WS-EDIT-ACTION
             WHEN "A" OR "a"
               PERFORM ADD-CODE-RECORD
             WHEN "D" OR "d"
               PERFORM DELETE-CODE-RECORD
             WHEN "U" OR "u"
               PERFORM UPDATE-CODE-RECORD
             WHEN "Q" OR "q"
               CONTINUE
             WHEN OTHER
               DISPLAY "  A:추가, D:삭제, U:수정, Q:나가기"
               PERFORM CODE-EDIT-LOOP
           END-EVALUATE.

      *================================================================*
      * 코드 추가 (원본: AppendData())
      *================================================================*
       ADD-CODE-RECORD.
           DISPLAY "  새 코드: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CODE.
           DISPLAY "  설  명: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-DESC.

           EVALUATE WS-SUB-ID
             WHEN 1
               STRING "INSERT INTO order_code(code,descript) VALUES('"
                      WS-EDIT-CODE "','" WS-EDIT-DESC "')"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 2
               STRING "INSERT INTO size_code(code,size_name) VALUES('"
                      WS-EDIT-CODE "','" WS-EDIT-DESC "')"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 4
               STRING "INSERT INTO dp_shop(code,name) VALUES('"
                      WS-EDIT-CODE "','" WS-EDIT-DESC "')"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 5
               STRING "INSERT INTO cash_code(code,descript) VALUES('"
                      WS-EDIT-CODE "','" WS-EDIT-DESC "')"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 6
               STRING "INSERT INTO zip_code(zipcode,address) VALUES('"
                      WS-EDIT-CODE "','" WS-EDIT-DESC "')"
                      DELIMITED SIZE INTO WS-SQL
           END-EVALUATE.

           DISPLAY "  [추가SQL] " WS-SQL(1:100).

      *================================================================*
      * 코드 삭제
      *================================================================*
       DELETE-CODE-RECORD.
           DISPLAY "  삭제할 코드: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CODE.
           DISPLAY "  정말 삭제합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CONFIRM.

           IF WS-EDIT-CONFIRM = "Y" OR WS-EDIT-CONFIRM = "y"
               EVALUATE WS-SUB-ID
                 WHEN 1
                   STRING "UPDATE order_code SET deleted=1 WHERE code='"
                          WS-EDIT-CODE "'"
                          DELIMITED SIZE INTO WS-SQL
                 WHEN 2
                   STRING "UPDATE size_code SET deleted=1 WHERE code='"
                          WS-EDIT-CODE "'"
                          DELIMITED SIZE INTO WS-SQL
                 WHEN 4
                   STRING "UPDATE dp_shop SET deleted=1 WHERE code='"
                          WS-EDIT-CODE "'"
                          DELIMITED SIZE INTO WS-SQL
                 WHEN 5
                   STRING "UPDATE cash_code SET deleted=1 WHERE code='"
                          WS-EDIT-CODE "'"
                          DELIMITED SIZE INTO WS-SQL
                 WHEN 6
                   STRING "DELETE FROM zip_code WHERE zipcode='"
                          WS-EDIT-CODE "'"
                          DELIMITED SIZE INTO WS-SQL
               END-EVALUATE
               DISPLAY "  [삭제SQL] " WS-SQL(1:100)
           END-IF.

      *================================================================*
      * 코드 수정
      *================================================================*
       UPDATE-CODE-RECORD.
           DISPLAY "  수정할 코드: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CODE.
           DISPLAY "  새 설 명: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-DESC.

           EVALUATE WS-SUB-ID
             WHEN 1
               STRING "UPDATE order_code SET descript='"
                      WS-EDIT-DESC "' WHERE code='" WS-EDIT-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 2
               STRING "UPDATE size_code SET size_name='"
                      WS-EDIT-DESC "' WHERE code='" WS-EDIT-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 4
               STRING "UPDATE dp_shop SET name='"
                      WS-EDIT-DESC "' WHERE code='" WS-EDIT-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 5
               STRING "UPDATE cash_code SET descript='"
                      WS-EDIT-DESC "' WHERE code='" WS-EDIT-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
             WHEN 6
               STRING "UPDATE zip_code SET address='"
                      WS-EDIT-DESC "' WHERE zipcode='" WS-EDIT-CODE "'"
                      DELIMITED SIZE INTO WS-SQL
           END-EVALUATE.
           DISPLAY "  [수정SQL] " WS-SQL(1:100).

      *================================================================*
      * 단가 코드 편집 루프
      *================================================================*
       PRICE-EDIT-LOOP.
           DISPLAY " ".
           DISPLAY "  작업: [A]추가  [D]삭제  [U]수정  [Q]나가기".
           DISPLAY "  선택: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-ACTION.

           EVALUATE WS-EDIT-ACTION
             WHEN "A" OR "a"
               PERFORM ADD-PRICE-RECORD
             WHEN "D" OR "d"
               PERFORM DELETE-PRICE-RECORD
             WHEN "U" OR "u"
               PERFORM UPDATE-PRICE-RECORD
             WHEN "Q" OR "q"
               CONTINUE
             WHEN OTHER
               PERFORM PRICE-EDIT-LOOP
           END-EVALUATE.

       ADD-PRICE-RECORD.
           DISPLAY "  코드(작업3+규격2=5자리): " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CODE.
           DISPLAY "  매출단가1: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM1.
           DISPLAY "  매출단가2: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM2.
           DISPLAY "  매출단가3: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM3.
           DISPLAY "  매출단가4: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM4.

           STRING "INSERT INTO price_code"
                  "(code,cprice1,cprice2,cprice3,cprice4) VALUES('"
                  WS-EDIT-CODE "','"
                  WS-CL-ITEM(1).WS-CL-NUM1 "','"
                  WS-CL-ITEM(1).WS-CL-NUM2 "','"
                  WS-CL-ITEM(1).WS-CL-NUM3 "','"
                  WS-CL-ITEM(1).WS-CL-NUM4 "')"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [단가추가SQL] " WS-SQL(1:100).

       DELETE-PRICE-RECORD.
           DISPLAY "  삭제할 코드: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CODE.
           STRING "UPDATE price_code SET deleted=1 WHERE code='"
                  WS-EDIT-CODE "'"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [단가삭제SQL] " WS-SQL.

       UPDATE-PRICE-RECORD.
           DISPLAY "  수정할 코드: " WITH NO ADVANCING.
           ACCEPT WS-EDIT-CODE.
           DISPLAY "  매출단가1: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM1.
           DISPLAY "  매출단가2: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM2.
           DISPLAY "  매출단가3: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM3.
           DISPLAY "  매출단가4: " WITH NO ADVANCING.
           ACCEPT WS-CL-ITEM(1).WS-CL-NUM4.

           STRING "UPDATE price_code SET "
                  "cprice1=" WS-CL-ITEM(1).WS-CL-NUM1
                  ",cprice2=" WS-CL-ITEM(1).WS-CL-NUM2
                  ",cprice3=" WS-CL-ITEM(1).WS-CL-NUM3
                  ",cprice4=" WS-CL-ITEM(1).WS-CL-NUM4
                  " WHERE code='" WS-EDIT-CODE "'"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [단가수정SQL] " WS-SQL(1:100).
