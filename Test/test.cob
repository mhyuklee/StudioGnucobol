       IDENTIFICATION DIVISION.
       PROGRAM-ID. MEMBER-MANAGER.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MEMBER-FILE ASSIGN TO "members.dat"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD MEMBER-FILE.
       01 MEMBER-RECORD.
           05 MEMBER-ID     PIC 9(5).
           05 MEMBER-NAME   PIC X(20).
           05 MEMBER-AGE    PIC 9(3).

       WORKING-STORAGE SECTION.
       01 WS-CHOICE        PIC 9 VALUE 0.
       01 WS-MORE          PIC X VALUE SPACE.
       01 WS-ID            PIC 9(5).
       01 WS-NAME          PIC X(20).
       01 WS-AGE           PIC 9(3).

       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM UNTIL WS-CHOICE = 9
               DISPLAY "============================="
               DISPLAY " 회원 관리 프로그램 (GnuCOBOL)"
               DISPLAY " 1. 회원 등록"
               DISPLAY " 2. 회원 조회"
               DISPLAY " 3. 회원 삭제"
               DISPLAY " 9. 종료"
               DISPLAY "============================="
               ACCEPT WS-CHOICE

               EVALUATE WS-CHOICE
                   WHEN 1
                       PERFORM ADD-MEMBER
                   WHEN 2
                       PERFORM LIST-MEMBERS
                   WHEN 3
                       PERFORM DELETE-MEMBER
                   WHEN 9
                       DISPLAY "프로그램을 종료합니다."
                   WHEN OTHER
                       DISPLAY "잘못된 선택입니다."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       ADD-MEMBER.
           DISPLAY "회원 ID 입력: " ACCEPT WS-ID
           DISPLAY "회원 이름 입력: " ACCEPT WS-NAME
           DISPLAY "회원 나이 입력: " ACCEPT WS-AGE

           MOVE WS-ID   TO MEMBER-ID
           MOVE WS-NAME TO MEMBER-NAME
           MOVE WS-AGE  TO MEMBER-AGE

           OPEN EXTEND MEMBER-FILE
           WRITE MEMBER-RECORD
           CLOSE MEMBER-FILE

           DISPLAY "회원 등록 완료!".

       LIST-MEMBERS.
           OPEN INPUT MEMBER-FILE
           PERFORM UNTIL EOF
               READ MEMBER-FILE
                   AT END MOVE "Y" TO EOF
                   NOT AT END
                       DISPLAY "ID: " MEMBER-ID
                       DISPLAY "이름: " MEMBER-NAME
                       DISPLAY "나이: " MEMBER-AGE
                       DISPLAY "---------------------"
               END-READ
           END-PERFORM
           CLOSE MEMBER-FILE.

       DELETE-MEMBER.
           DISPLAY "삭제할 회원 ID 입력: " ACCEPT WS-ID

           OPEN INPUT MEMBER-FILE
           OPEN OUTPUT TEMP-FILE ASSIGN TO "temp.dat"
           PERFORM UNTIL EOF
               READ MEMBER-FILE
                   AT END MOVE "Y" TO EOF
                   NOT AT END
                       IF MEMBER-ID NOT = WS-ID
                           WRITE MEMBER-RECORD
                       END-IF
               END-READ
           END-PERFORM
           CLOSE MEMBER-FILE
           CLOSE TEMP-FILE

           CALL "SYSTEM" USING "del members.dat"
           CALL "SYSTEM" USING "rename temp.dat members.dat"

           DISPLAY "회원 삭제 완료!".

======================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MEMBER-MANAGER-ODBC.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SQL-DB ASSIGN TO DATABASE.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-CHOICE        PIC 9 VALUE 0.
       01 WS-ID            PIC 9(5).
       01 WS-NAME          PIC X(20).
       01 WS-AGE           PIC 9(3).
       01 SQLCODE          PIC S9(9) COMP-5.
       01 SQLSTATE         PIC X(5).

       EXEC SQL INCLUDE SQLCA END-EXEC.

       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM UNTIL WS-CHOICE = 9
               DISPLAY "============================="
               DISPLAY " 회원 관리 프로그램 (ODBC)"
               DISPLAY " 1. 회원 등록"
               DISPLAY " 2. 회원 조회"
               DISPLAY " 3. 회원 삭제"
               DISPLAY " 9. 종료"
               DISPLAY "============================="
               ACCEPT WS-CHOICE

               EVALUATE WS-CHOICE
                   WHEN 1
                       PERFORM ADD-MEMBER
                   WHEN 2
                       PERFORM LIST-MEMBERS
                   WHEN 3
                       PERFORM DELETE-MEMBER
                   WHEN 9
                       DISPLAY "프로그램을 종료합니다."
                   WHEN OTHER
                       DISPLAY "잘못된 선택입니다."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       ADD-MEMBER.
           DISPLAY "회원 ID 입력: " ACCEPT WS-ID
           DISPLAY "회원 이름 입력: " ACCEPT WS-NAME
           DISPLAY "회원 나이 입력: " ACCEPT WS-AGE

           EXEC SQL
               INSERT INTO members (id, name, age)
               VALUES (:WS-ID, :WS-NAME, :WS-AGE)
           END-EXEC

           IF SQLCODE = 0
               DISPLAY "회원 등록 완료!"
           ELSE
               DISPLAY "회원 등록 실패, SQLCODE=" SQLCODE
           END-IF.

       LIST-MEMBERS.
           EXEC SQL DECLARE C1 CURSOR FOR
               SELECT id, name, age FROM members
           END-EXEC

           EXEC SQL OPEN C1 END-EXEC

           PERFORM UNTIL SQLCODE NOT = 0
               EXEC SQL FETCH C1 INTO :WS-ID, :WS-NAME, :WS-AGE END-EXEC
               IF SQLCODE = 0
                   DISPLAY "ID: " WS-ID
                   DISPLAY "이름: " WS-NAME
                   DISPLAY "나이: " WS-AGE
                   DISPLAY "---------------------"
               END-IF
           END-PERFORM

           EXEC SQL CLOSE C1 END-EXEC.

       DELETE-MEMBER.
           DISPLAY "삭제할 회원 ID 입력: " ACCEPT WS-ID

           EXEC SQL
               DELETE FROM members WHERE id = :WS-ID
           END-EXEC

           IF SQLCODE = 0
               DISPLAY "회원 삭제 완료!"
           ELSE
               DISPLAY "회원 삭제 실패, SQLCODE=" SQLCODE
           END-IF.

===================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MEMBER-GUI-ODBC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 hInstance       USAGE POINTER.
       01 hWnd            USAGE POINTER.
       01 msg             PIC 9(9) COMP-5.
       01 wParam          PIC 9(9) COMP-5.
       01 lParam          PIC 9(9) COMP-5.

       01 WS-ID           PIC 9(5).
       01 WS-NAME         PIC X(20).
       01 WS-AGE          PIC 9(3).

       EXEC SQL INCLUDE SQLCA END-EXEC.

       PROCEDURE DIVISION.
       MAIN-PARA.
           *> DB 연결
           EXEC SQL
               CONNECT TO 'COBOLDB' USER 'dbuser' USING 'dbpassword'
           END-EXEC

           *> 윈도우 및 컨트롤 생성 (입력창, 버튼, 리스트박스)
           PERFORM CREATE-MAIN-WINDOW

           *> 메시지 루프
           PERFORM UNTIL msg = 18
               CALL "GetMessageA" USING msg hWnd 0 0 RETURNING msg
               CALL "TranslateMessage" USING msg
               CALL "DispatchMessageA" USING msg
           END-PERFORM

           STOP RUN.

       CREATE-MAIN-WINDOW.
           *> 메인 윈도우
           CALL "CreateWindowExA" USING 0 "STATIC" "회원 관리 프로그램"
               0xCF0000 100 100 600 400 0 0 hInstance 0 RETURNING hWnd END-CALL

           *> 입력창
           CALL "CreateWindowExA" USING 0 "EDIT" "" 0x50010000 50 50 100 25 hWnd 101 hInstance 0 END-CALL
           CALL "CreateWindowExA" USING 0 "EDIT" "" 0x50010000 50 90 200 25 hWnd 102 hInstance 0 END-CALL
           CALL "CreateWindowExA" USING 0 "EDIT" "" 0x50010000 50 130 50 25 hWnd 103 hInstance 0 END-CALL

           *> 버튼
           CALL "CreateWindowExA" USING 0 "BUTTON" "등록" 0x50010000 300 50 80 30 hWnd 201 hInstance 0 END-CALL
           CALL "CreateWindowExA" USING 0 "BUTTON" "조회" 0x50010000 300 90 80 30 hWnd 202 hInstance 0 END-CALL
           CALL "CreateWindowExA" USING 0 "BUTTON" "삭제" 0x50010000 300 130 80 30 hWnd 203 hInstance 0 END-CALL

           *> 리스트박스
           CALL "CreateWindowExA" USING 0 "LISTBOX" "" 0x50010000 50 200 400 150 hWnd 301 hInstance 0 END-CALL.

       *> 버튼 이벤트 처리
       ADD-MEMBER.
           EXEC SQL
               INSERT INTO members (id, name, age)
               VALUES (:WS-ID, :WS-NAME, :WS-AGE)
           END-EXEC.

       LIST-MEMBERS.
           EXEC SQL DECLARE C1 CURSOR FOR
               SELECT id, name, age FROM members
           END-EXEC
           EXEC SQL OPEN C1 END-EXEC
           PERFORM UNTIL SQLCODE NOT = 0
               EXEC SQL FETCH C1 INTO :WS-ID, :WS-NAME, :WS-AGE END-EXEC
               IF SQLCODE = 0
                   CALL "SendMessageA" USING hWnd 301 0x180 WS-NAME
               END-IF
           END-PERFORM
           EXEC SQL CLOSE C1 END-EXEC.

       DELETE-MEMBER.
           EXEC SQL
               DELETE FROM members WHERE id = :WS-ID
           END-EXEC.

====================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ManagementSystem.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 choice        PIC 9.
       01 action        PIC 9.
       01 sqlcode       PIC S9(9) COMP-5.

       *> 회원관리 변수
       01 name          PIC X(30).
       01 email         PIC X(50).
       01 phone         PIC X(20).

       *> 상품관리 변수
       01 product-id    PIC 9(5).
       01 product-name  PIC X(30).
       01 category      PIC X(20).
       01 price         PIC 9(7)V99.
       01 stock         PIC 9(5).

       *> 매출관리 변수
       01 sale-id       PIC 9(5).
       01 qty           PIC 9(5).
       01 sale-date     PIC X(10).
       01 total         PIC 9(9)V99.

       *> 집계 변수
       01 sum-product-id PIC 9(5).
       01 sum-month      PIC X(7).
       01 sum-total      PIC 9(9)V99.

       *> 프린터 출력
       FILE-CONTROL.
           SELECT PRINT-FILE ASSIGN TO "PRN"
               ORGANIZATION LINE SEQUENTIAL.

       FILE SECTION.
       FD PRINT-FILE.
       01 PRINT-LINE PIC X(132).

       SCREEN SECTION.
       01 MAIN-MENU.
          05 BLANK SCREEN.
          05 LINE 2 COLUMN 10 VALUE "=== 관리 시스템 ===".
          05 LINE 4 COLUMN 10 VALUE "1. 회원관리".
          05 LINE 5 COLUMN 10 VALUE "2. 상품관리".
          05 LINE 6 COLUMN 10 VALUE "3. 매출관리".
          05 LINE 7 COLUMN 10 VALUE "4. 종료".
          05 LINE 9 COLUMN 10 VALUE "선택: ".
             10 choice PIC 9.

       01 MEMBER-SCREEN.
          05 BLANK SCREEN.
          05 LINE 2 COLUMN 10 VALUE "회원 등록".
          05 LINE 4 COLUMN 5 VALUE "이름: ".
             10 name PIC X(30).
          05 LINE 5 COLUMN 5 VALUE "이메일: ".
             10 email PIC X(50).
          05 LINE 6 COLUMN 5 VALUE "전화번호: ".
             10 phone PIC X(20).

       01 PRODUCT-SCREEN.
          05 BLANK SCREEN.
          05 LINE 2 COLUMN 10 VALUE "상품 관리".
          05 LINE 4 COLUMN 5 VALUE "상품ID: ".
             10 product-id PIC 9(5).
          05 LINE 5 COLUMN 5 VALUE "상품명: ".
             10 product-name PIC X(30).
          05 LINE 6 COLUMN 5 VALUE "카테고리: ".
             10 category PIC X(20).
          05 LINE 7 COLUMN 5 VALUE "단가: ".
             10 price PIC 9(7)V99.
          05 LINE 8 COLUMN 5 VALUE "재고: ".
             10 stock PIC 9(5).
          05 LINE 10 COLUMN 5 VALUE "1=등록 2=조회 3=수정 4=삭제".
             10 action PIC 9.

       01 SALES-SCREEN.
          05 BLANK SCREEN.
          05 LINE 2 COLUMN 10 VALUE "매출 관리".
          05 LINE 4 COLUMN 5 VALUE "매출ID: ".
             10 sale-id PIC 9(5).
          05 LINE 5 COLUMN 5 VALUE "상품ID: ".
             10 product-id PIC 9(5).
          05 LINE 6 COLUMN 5 VALUE "수량: ".
             10 qty PIC 9(5).
          05 LINE 7 COLUMN 5 VALUE "단가: ".
             10 price PIC 9(7)V99.
          05 LINE 9 COLUMN 5 VALUE "1=등록 2=조회 3=수정 4=삭제 5=전체목록 6=합계집계".
             10 action PIC 9.

       PROCEDURE DIVISION.
       MAIN-PROC.
           PERFORM UNTIL choice = 4
               DISPLAY MAIN-MENU
               ACCEPT MAIN-MENU
               EVALUATE choice
                   WHEN 1 PERFORM MEMBER-MANAGEMENT
                   WHEN 2 PERFORM PRODUCT-MANAGEMENT
                   WHEN 3 PERFORM SALES-MANAGEMENT
                   WHEN 4 DISPLAY "프로그램 종료"
                   WHEN OTHER DISPLAY "잘못된 선택입니다."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       MEMBER-MANAGEMENT SECTION.
       MEMBER-MANAGEMENT.
           DISPLAY MEMBER-SCREEN
           ACCEPT MEMBER-SCREEN
           EXEC SQL
               INSERT INTO members (name, email, phone, join_date)
               VALUES (:name, :email, :phone, CURRENT_DATE)
           END-EXEC
           EXEC SQL COMMIT END-EXEC
           DISPLAY "회원 등록 완료!" AT LINE 8 COLUMN 5.

       PRODUCT-MANAGEMENT SECTION.
       PRODUCT-MANAGEMENT.
           DISPLAY PRODUCT-SCREEN
           ACCEPT PRODUCT-SCREEN
           EVALUATE action
               WHEN 1
                   EXEC SQL
                       INSERT INTO products (name, category, price, stock, reg_date)
                       VALUES (:product-name, :category, :price, :stock, CURRENT_DATE)
                   END-EXEC
                   DISPLAY "상품 등록 완료!" AT LINE 12 COLUMN 5
               WHEN 2
                   EXEC SQL
                       SELECT name, category, price, stock
                       INTO :product-name, :category, :price, :stock
                       FROM products WHERE product_id = :product-id
                   END-EXEC
                   DISPLAY "조회 결과:" AT LINE 13 COLUMN 5
                   DISPLAY "상품명: " product-name AT LINE 14 COLUMN 5
                   DISPLAY "카테고리: " category AT LINE 15 COLUMN 5
                   DISPLAY "단가: " price AT LINE 16 COLUMN 5
                   DISPLAY "재고: " stock AT LINE 17 COLUMN 5
               WHEN 3
                   EXEC SQL
                       UPDATE products
                       SET name = :product-name, category = :category,
                           price = :price, stock = :stock
                       WHERE product_id = :product-id
                   END-EXEC
                   DISPLAY "상품 수정 완료!" AT LINE 12 COLUMN 5
               WHEN 4
                   EXEC SQL
                       DELETE FROM products WHERE product_id = :product-id
                   END-EXEC
                   DISPLAY "상품 삭제 완료!" AT LINE 12 COLUMN 5
           END-EVALUATE
           EXEC SQL COMMIT END-EXEC.

       SALES-MANAGEMENT SECTION.
       SALES-MANAGEMENT.
           DISPLAY SALES-SCREEN
           ACCEPT SALES-SCREEN
           EVALUATE action
               WHEN 1
                   COMPUTE total = qty * price
                   EXEC SQL
                       INSERT INTO sales (product_id, quantity, price, sale_date)
                       VALUES (:product-id, :qty, :price, CURRENT_DATE)
                   END-EXEC
                   EXEC SQL COMMIT END-EXEC
                   DISPLAY "매출 등록 완료!" AT LINE 11 COLUMN 5
                   OPEN OUTPUT PRINT-FILE
                   WRITE PRINT-LINE FROM "******** 거래내역 영수증 ********"
                   WRITE PRINT-LINE FROM "상품ID: " & product-id
                   WRITE PRINT-LINE FROM "수량: " & qty
                   WRITE PRINT-LINE FROM "단가: " & price
                   WRITE PRINT-LINE FROM "합계: " & total
                   WRITE PRINT-LINE FROM "-------------------------------"
                   WRITE PRINT-LINE FROM "감사합니다!"
                   CLOSE PRINT-FILE
               WHEN 2
                   EXEC SQL
                       SELECT product_id, quantity, price, sale_date
                       INTO :product-id, :qty, :price, :sale-date
                       FROM sales WHERE sale_id = :sale-id
                   END-EXEC
                   DISPLAY "조회 결과:" AT LINE 12 COLUMN 5
                   DISPLAY "상품ID: " product-id AT LINE 13 COLUMN 5
                   DISPLAY "수량: " qty AT LINE 14 COLUMN 5
                   DISPLAY "단가: " price AT LINE 15 COLUMN 5
                   DISPLAY "날짜: " sale-date AT LINE 16 COLUMN 5
               WHEN 3
                   EXEC SQL
                       UPDATE sales
                       SET product_id = :product-id,
                           quantity = :qty,
                           price = :price
                       WHERE sale_id = :sale-id
                   END-EXEC
                   EXEC SQL COMMIT END-EXEC
                   DISPLAY "매출 수정 완료!" AT LINE 12 COLUMN 5
               WHEN 4
                   EXEC SQL
                       DELETE FROM sales WHERE sale_id = :sale-id
                   END-EXEC
                   EXEC SQL COMMIT END-EXEC
                   DISPLAY "매출 삭제 완료!" AT LINE 12 COLUMN 5
               WHEN 5
                   PERFORM SALES-LIST
               WHEN 6
                   PERFORM SALES-SUMMARY
           END-EVALUATE.

       SALES-LIST SECTION.
       SALES-LIST.

\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\
CREATE TABLE customer (
  id INT AUTO_INCREMENT PRIMARY KEY,
  name VARCHAR(100) NOT NULL,
  phone VARCHAR(30),
  email VARCHAR(100),
  address VARCHAR(200),
  join_date DATE DEFAULT CURRENT_DATE
);

CREATE TABLE inventory (
  id INT AUTO_INCREMENT PRIMARY KEY,
  product VARCHAR(100) NOT NULL,
  category VARCHAR(50),
  quantity INT DEFAULT 0,
  unit_price DECIMAL(10,2) DEFAULT 0.00
);

CREATE TABLE sales (
  id INT AUTO_INCREMENT PRIMARY KEY,
  customer_id INT,
  total DECIMAL(12,2),
  payment_method VARCHAR(20),
  status VARCHAR(20) DEFAULT '접수',
  created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
  FOREIGN KEY (customer_id) REFERENCES customer(id)
);

CREATE TABLE shipment (
  id INT AUTO_INCREMENT PRIMARY KEY,
  sales_id INT,
  product VARCHAR(100),
  qty INT,
  ship_date DATE,
  status VARCHAR(20) DEFAULT '미출',
  FOREIGN KEY (sales_id) REFERENCES sales(id)
);

CREATE TABLE receivable (
  id INT AUTO_INCREMENT PRIMARY KEY,
  customer_id INT,
  sales_id INT,
  amount DECIMAL(12,2),
  due_date DATE,
  status VARCHAR(20) DEFAULT '미수',
  created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
  FOREIGN KEY (customer_id) REFERENCES customer(id),
  FOREIGN KEY (sales_id) REFERENCES sales(id)
);

       *> mgmt_system.cob
       *> GnuCOBOL + Embedded SQL 예제
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MGMT-SYSTEM.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       FILE SECTION.
       FD  RECEIPT-FILE
           LABEL RECORDS ARE STANDARD
           VALUE OF FILE-ID IS "C:\temp\receipt.txt".
       01  RECEIPT-REC    PIC X(1024).

       WORKING-STORAGE SECTION.
       * DB 접속 정보 (DSN 사용 권장)
       01  DSN            PIC X(64) VALUE "MGMT_DB".  *> ODBC DSN 이름
       01  DBUSER         PIC X(32) VALUE "dbuser".
       01  DBPASS         PIC X(32) VALUE "dbpass".

       * 공통 변수
       01  MAIN-CHOICE    PIC 9.
       01  SUB-CHOICE     PIC 9.
       01  IDX            PIC 9.
       01  SQL-CMD        PIC X(512).
       01  SQL-ERR        PIC S9(9) COMP.
       01  MSG-TXT        PIC X(200).

       * 고객 관련
       01  CUST-ID        PIC 9(9).
       01  CUST-NAME      PIC X(100).
       01  CUST-PHONE     PIC X(30).
       01  CUST-EMAIL     PIC X(100).
       01  CUST-ADDR      PIC X(200).

       * 매출 관련
       01  SALE-ID        PIC 9(9).
       01  SALE-CUST-ID   PIC 9(9).
       01  SALE-TOTAL     PIC 9(9)V99.
       01  PAYMENT-METHOD PIC X(20).

       * 출고/재고 관련
       01  PROD-NAME      PIC X(100).
       01  QTY            PIC 9(6).

       * 미수금 관련
       01  RECV-ID        PIC 9(9).
       01  RECV-AMOUNT    PIC 9(9)V99.
       01  DUE-DATE       PIC X(10).

       * 영수증 출력
       01  RECEIPT-TXT    PIC X(1024).
       01  PS-CMD         PIC X(512).
       01  TMP-FILE-PATH  PIC X(128) VALUE "C:\temp\receipt.txt".

       * SQLCODE (Embedded SQL에서 사용)
       01  SQLCODE        PIC S9(9) COMP.

       * Cursor용 (간단 예시)
       EXEC SQL BEGIN DECLARE SECTION END-EXEC.
       01  CUR_ID         PIC 9(9).
       01  CUR_NAME       PIC X(100).
       01  CUR_PHONE      PIC X(30).
       01  CUR_TOTAL      PIC 9(9)V99.
       EXEC SQL END DECLARE SECTION END-EXEC.

       SCREEN SECTION.
       01  MAIN-SCREEN.
           05 LINE 1 COLUMN 10 VALUE "=========================".
           05 LINE 2 COLUMN 10 VALUE "   통합 고객/매출 관리 시스템".
           05 LINE 3 COLUMN 10 VALUE "=========================".
           05 LINE 5 COLUMN 10 VALUE "1 : 고객관리".
           05 LINE 6 COLUMN 10 VALUE "2 : 매출관리".
           05 LINE 7 COLUMN 10 VALUE "3 : 재고관리".
           05 LINE 8 COLUMN 10 VALUE "4 : 미수금 관리".
           05 LINE 9 COLUMN 10 VALUE "5 : 통계".
           05 LINE 10 COLUMN 10 VALUE "0 : 종료".
           05 LINE 12 COLUMN 10 VALUE "메뉴 번호를 입력하세요: ".

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM INIT-DB-CONNECTION
           PERFORM UNTIL MAIN-CHOICE = 0
              DISPLAY MAIN-SCREEN
              ACCEPT MAIN-CHOICE
              EVALUATE MAIN-CHOICE
                 WHEN 1 PERFORM CUSTOMER-MENU
                 WHEN 2 PERFORM SALES-MENU
                 WHEN 3 PERFORM INVENTORY-MENU
                 WHEN 4 PERFORM RECEIVABLE-MENU
                 WHEN 5 PERFORM STATISTICS-MENU
                 WHEN 0 DISPLAY "프로그램 종료 중..."
                 WHEN OTHER DISPLAY "잘못된 선택입니다."
              END-EVALUATE
           END-PERFORM
           PERFORM CLOSE-DB-CONNECTION
           STOP RUN.

       *---------------------------
       * DB 연결/종료
       *---------------------------
       INIT-DB-CONNECTION.
           DISPLAY "DB 연결 시도: DSN=" DSN
           EXEC SQL
              CONNECT TO :DSN USER :DBUSER USING :DBPASS
           END-EXEC
           IF SQLCODE = 0
              DISPLAY "DB 연결 성공."
           ELSE
              DISPLAY "DB 연결 실패. SQLCODE=" SQLCODE
              STOP RUN
           END-IF.

       CLOSE-DB-CONNECTION.
           EXEC SQL
              DISCONNECT
           END-EXEC
           DISPLAY "DB 연결 종료.".

       *---------------------------
       * 고객관리 메뉴
       *---------------------------
       CUSTOMER-MENU.
           MOVE 9 TO SUB-CHOICE
           PERFORM UNTIL SUB-CHOICE = 0
              DISPLAY ">>> 고객관리"
              DISPLAY "1 : 고객 등록"
              DISPLAY "2 : 고객 조회"
              DISPLAY "3 : 고객 수정"
              DISPLAY "4 : 고객 삭제"
              DISPLAY "0 : 메인 메뉴로"
              DISPLAY "선택: " WITH NO ADVANCING
              ACCEPT SUB-CHOICE
              EVALUATE SUB-CHOICE
                 WHEN 1 PERFORM ADD-CUSTOMER
                 WHEN 2 PERFORM SEARCH-CUSTOMER
                 WHEN 3 PERFORM UPDATE-CUSTOMER
                 WHEN 4 PERFORM DELETE-CUSTOMER
                 WHEN 0 CONTINUE
                 WHEN OTHER DISPLAY "잘못된 선택"
              END-EVALUATE
           END-PERFORM.

       ADD-CUSTOMER.
           DISPLAY "=== 고객 등록 ==="
           DISPLAY "이름: " WITH NO ADVANCING
           ACCEPT CUST-NAME
           DISPLAY "전화: " WITH NO ADVANCING
           ACCEPT CUST-PHONE
           DISPLAY "이메일: " WITH NO ADVANCING
           ACCEPT CUST-EMAIL
           DISPLAY "주소: " WITH NO ADVANCING
           ACCEPT CUST-ADDR

           STRING "INSERT INTO customer (name, phone, email, address) VALUES ('"
                  CUST-NAME "', '" CUST-PHONE "', '" CUST-EMAIL "', '" CUST-ADDR "')" 
                  INTO SQL-CMD
           EXEC SQL
              EXECUTE IMMEDIATE :SQL-CMD
           END-EXEC

           IF SQLCODE = 0
              DISPLAY "고객 등록 완료."
           ELSE
              DISPLAY "고객 등록 실패. SQLCODE=" SQLCODE
           END-IF.

       SEARCH-CUSTOMER.
           DISPLAY "=== 고객 조회 ==="
           DISPLAY "검색어(이름 일부): " WITH NO ADVANCING
           ACCEPT CUST-NAME
           STRING "SELECT id, name, phone FROM customer WHERE name LIKE '%" CUST-NAME "%'" INTO SQL-CMD
           EXEC SQL
              PREPARE S1 FROM :SQL-CMD
           END-EXEC
           EXEC SQL
              DECLARE C1 CURSOR FOR S1
           END-EXEC
           EXEC SQL OPEN C1 END-EXEC
           IF SQLCODE NOT = 0
              DISPLAY "조회 실패. SQLCODE=" SQLCODE
              EXEC SQL CLOSE C1 END-EXEC
              EXIT PARAGRAPH
           END-IF
           DISPLAY "ID | 이름 | 전화"
           PERFORM
              EXEC SQL
                 FETCH C1 INTO :CUR_ID, :CUR_NAME, :CUR_PHONE
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY CUR_ID " | " CUR_NAME " | " CUR_PHONE
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C1 END-EXEC.

       UPDATE-CUSTOMER.
           DISPLAY "=== 고객 수정 ==="
           DISPLAY "수정할 고객 ID: " WITH NO ADVANCING
           ACCEPT CUST-ID
           DISPLAY "새 전화: " WITH NO ADVANCING
           ACCEPT CUST-PHONE
           DISPLAY "새 주소: " WITH NO ADVANCING
           ACCEPT CUST-ADDR
           STRING "UPDATE customer SET phone='" CUST-PHONE "', address='" CUST-ADDR "' WHERE id=" CUST-ID INTO SQL-CMD
           EXEC SQL
              EXECUTE IMMEDIATE :SQL-CMD
           END-EXEC
           IF SQLCODE = 0
              DISPLAY "수정 완료."
           ELSE
              DISPLAY "수정 실패. SQLCODE=" SQLCODE
           END-IF.

       DELETE-CUSTOMER.
           DISPLAY "=== 고객 삭제 ==="
           DISPLAY "삭제할 고객 ID: " WITH NO ADVANCING
           ACCEPT CUST-ID
           STRING "DELETE FROM customer WHERE id=" CUST-ID INTO SQL-CMD
           EXEC SQL
              EXECUTE IMMEDIATE :SQL-CMD
           END-EXEC
           IF SQLCODE = 0
              DISPLAY "삭제 완료."
           ELSE
              DISPLAY "삭제 실패. SQLCODE=" SQLCODE
           END-IF.

       *---------------------------
       * 매출관리 메뉴 (접수 + 출고 + 미출 관리)
       *---------------------------
       SALES-MENU.
           MOVE 9 TO SUB-CHOICE
           PERFORM UNTIL SUB-CHOICE = 0
              DISPLAY ">>> 매출관리"
              DISPLAY "1 : 매출 접수 (영수증 출력)"
              DISPLAY "2 : 매출 조회"
              DISPLAY "3 : 매출 완료 처리"
              DISPLAY "4 : 출고(미출) 등록"
              DISPLAY "5 : 출고 조회"
              DISPLAY "0 : 메인 메뉴로"
              DISPLAY "선택: " WITH NO ADVANCING
              ACCEPT SUB-CHOICE
              EVALUATE SUB-CHOICE
                 WHEN 1 PERFORM REGISTER-SALE
                 WHEN 2 PERFORM SEARCH-SALES
                 WHEN 3 PERFORM COMPLETE-SALE
                 WHEN 4 PERFORM REGISTER-SHIPMENT
                 WHEN 5 PERFORM SEARCH-SHIPMENT
                 WHEN 0 CONTINUE
                 WHEN OTHER DISPLAY "잘못된 선택"
              END-EVALUATE
           END-PERFORM.

       REGISTER-SALE.
           DISPLAY "=== 매출 접수 ==="
           DISPLAY "고객ID: " WITH NO ADVANCING
           ACCEPT SALE-CUST-ID
           DISPLAY "총액(예: 12345.67): " WITH NO ADVANCING
           ACCEPT SALE-TOTAL
           DISPLAY "결제방법(현금/카드/외상): " WITH NO ADVANCING
           ACCEPT PAYMENT-METHOD

           EXEC SQL START TRANSACTION END-EXEC

           STRING "INSERT INTO sales (customer_id, total, payment_method, status) VALUES ("
                  SALE-CUST-ID ", " SALE-TOTAL ", '" PAYMENT-METHOD "', '접수')" INTO SQL-CMD
           EXEC SQL
              EXECUTE IMMEDIATE :SQL-CMD
           END-EXEC

           IF SQLCODE NOT = 0
              EXEC SQL ROLLBACK END-EXEC
              DISPLAY "매출 등록 실패. SQLCODE=" SQLCODE
              EXIT PARAGRAPH
           END-IF

           EXEC SQL
              SELECT LAST_INSERT_ID() INTO :SALE-ID
           END-EXEC

           IF SQLCODE NOT = 0
              EXEC SQL ROLLBACK END-EXEC
              DISPLAY "매출 ID 취득 실패. SQLCODE=" SQLCODE
              EXIT PARAGRAPH
           END-IF

           *> 영수증 텍스트 생성
           MOVE SPACES TO RECEIPT-TXT
           STRING "===== 영수증 =====" X'0D0A'
                  "영수증번호: " SALE-ID X'0D0A'
                  "고객ID: " SALE-CUST-ID X'0D0A'
                  "총액: " SALE-TOTAL X'0D0A'
                  "결제방법: " PAYMENT-METHOD X'0D0A'
                  "상태: 접수" X'0D0A'
                  "=================" X'0D0A'
                  INTO RECEIPT-TXT

           *> 영수증 파일로 저장
           OPEN OUTPUT RECEIPT-FILE
           MOVE RECEIPT-TXT TO RECEIPT-REC
           WRITE RECEIPT-REC
           CLOSE RECEIPT-FILE

           *> Windows PowerShell로 인쇄 (프린터 이름을 환경에 맞게 변경)
           STRING "powershell -Command \"Get-Content -Raw '" TMP-FILE-PATH "' | Out-Printer -Name 'EPSON_TM_T20'\"" 
                  INTO PS-CMD
           CALL "system" USING PS-CMD

           EXEC SQL COMMIT END-EXEC
           DISPLAY "매출 접수 완료. 매출ID=" SALE-ID " 영수증 출력 시도됨.".

       SEARCH-SALES.
           DISPLAY "=== 매출 조회 ==="
           DISPLAY "검색(고객ID 또는 상태): " WITH NO ADVANCING
           ACCEPT MSG-TXT
           STRING "SELECT id, customer_id, total, status, created_at FROM sales WHERE customer_id LIKE '%" MSG-TXT "%' OR status LIKE '%" MSG-TXT "%'" INTO SQL-CMD
           EXEC SQL PREPARE S2 FROM :SQL-CMD END-EXEC
           EXEC SQL DECLARE C2 CURSOR FOR S2 END-EXEC
           EXEC SQL OPEN C2 END-EXEC
           PERFORM
              EXEC SQL FETCH C2 INTO :CUR_ID, :CUR_ID, :CUR_TOTAL, :CUR_NAME, :CUR_NAME
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY "매출ID:" CUR_ID " 고객ID:" CUR_ID " 총액:" CUR_TOTAL " 상태:" CUR_NAME
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C2 END-EXEC.

       COMPLETE-SALE.
           DISPLAY "=== 매출 완료 처리 ==="
           DISPLAY "완료할 매출ID: " WITH NO ADVANCING
           ACCEPT SALE-ID
           *> 실제로는 출고 항목 리스트를 받아 재고 차감 처리 필요
           DISPLAY "출고할 상품명: " WITH NO ADVANCING
           ACCEPT PROD-NAME
           DISPLAY "수량: " WITH NO ADVANCING
           ACCEPT QTY

           EXEC SQL START TRANSACTION END-EXEC

           *> shipment 상태 추가/업데이트 (간단: 새 출고 레코드 추가)
           STRING "INSERT INTO shipment (sales_id, product, qty, ship_date, status) VALUES ("
                  SALE-ID ", '" PROD-NAME "', " QTY ", CURDATE(), '출고완료')" INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE NOT = 0
              EXEC SQL ROLLBACK END-EXEC
              DISPLAY "출고 등록 실패. SQLCODE=" SQLCODE
              EXIT PARAGRAPH
           END-IF

           *> 재고 차감
           STRING "UPDATE inventory SET quantity = quantity - " QTY " WHERE product = '" PROD-NAME "'" INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE NOT = 0
              EXEC SQL ROLLBACK END-EXEC
              DISPLAY "재고 차감 실패. SQLCODE=" SQLCODE
              EXIT PARAGRAPH
           END-IF

           *> sales 상태 변경
           STRING "UPDATE sales SET status='완료' WHERE id=" SALE-ID INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE NOT = 0
              EXEC SQL ROLLBACK END-EXEC
              DISPLAY "매출 상태 변경 실패. SQLCODE=" SQLCODE
              EXIT PARAGRAPH
           END-IF

           *> 결제방법이 외상인 경우 미수금 등록 (간단 예시)
           EXEC SQL
              SELECT payment_method, customer_id, total INTO :PAYMENT-METHOD, :SALE-CUST-ID, :SALE-TOTAL
              FROM sales WHERE id = :SALE-ID
           END-EXEC
           IF SQLCODE = 0
              IF PAYMENT-METHOD = "외상"
                 STRING "INSERT INTO receivable (customer_id, sales_id, amount, due_date, status) VALUES ("
                        SALE-CUST-ID ", " SALE-ID ", " SALE-TOTAL ", DATE_ADD(CURDATE(), INTERVAL 30 DAY), '미수')" INTO SQL-CMD
                 EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
                 IF SQLCODE NOT = 0
                    EXEC SQL ROLLBACK END-EXEC
                    DISPLAY "미수금 등록 실패. SQLCODE=" SQLCODE
                    EXIT PARAGRAPH
                 END-IF
              END-IF
           ELSE
              EXEC SQL ROLLBACK END-EXEC
              DISPLAY "매출 정보 조회 실패. SQLCODE=" SQLCODE
              EXIT PARAGRAPH
           END-IF

           EXEC SQL COMMIT END-EXEC
           DISPLAY "매출 완료 처리 완료.".

       REGISTER-SHIPMENT.
           DISPLAY "=== 출고(미출) 등록 ==="
           DISPLAY "매출ID: " WITH NO ADVANCING
           ACCEPT SALE-ID
           DISPLAY "상품명: " WITH NO ADVANCING
           ACCEPT PROD-NAME
           DISPLAY "수량: " WITH NO ADVANCING
           ACCEPT QTY
           STRING "INSERT INTO shipment (sales_id, product, qty, status) VALUES ("
                  SALE-ID ", '" PROD-NAME "', " QTY ", '미출')" INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE = 0
              DISPLAY "미출 등록 완료."
           ELSE
              DISPLAY "미출 등록 실패. SQLCODE=" SQLCODE
           END-IF.

       SEARCH-SHIPMENT.
           DISPLAY "=== 출고 조회 ==="
           DISPLAY "검색(매출ID 또는 상태): " WITH NO ADVANCING
           ACCEPT MSG-TXT
           STRING "SELECT id, sales_id, product, qty, status, ship_date FROM shipment WHERE sales_id LIKE '%" MSG-TXT "%' OR status LIKE '%" MSG-TXT "%'" INTO SQL-CMD
           EXEC SQL PREPARE S3 FROM :SQL-CMD END-EXEC
           EXEC SQL DECLARE C3 CURSOR FOR S3 END-EXEC
           EXEC SQL OPEN C3 END-EXEC
           PERFORM
              EXEC SQL FETCH C3 INTO :CUR_ID, :CUR_ID, :CUR_NAME, :CUR_TOTAL, :CUR_NAME, :CUR_NAME
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY "출고ID:" CUR_ID " 매출ID:" CUR_ID " 상품:" CUR_NAME " 수량:" CUR_TOTAL " 상태:" CUR_NAME
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C3 END-EXEC.

       *---------------------------
       * 재고관리 메뉴 (간단)
       *---------------------------
       INVENTORY-MENU.
           MOVE 9 TO SUB-CHOICE
           PERFORM UNTIL SUB-CHOICE = 0
              DISPLAY ">>> 재고관리"
              DISPLAY "1 : 재고 등록"
              DISPLAY "2 : 재고 조회"
              DISPLAY "3 : 재고 수정"
              DISPLAY "4 : 재고 삭제"
              DISPLAY "0 : 메인 메뉴로"
              DISPLAY "선택: " WITH NO ADVANCING
              ACCEPT SUB-CHOICE
              EVALUATE SUB-CHOICE
                 WHEN 1 PERFORM ADD-INVENTORY
                 WHEN 2 PERFORM SEARCH-INVENTORY
                 WHEN 3 PERFORM UPDATE-INVENTORY
                 WHEN 4 PERFORM DELETE-INVENTORY
                 WHEN 0 CONTINUE
                 WHEN OTHER DISPLAY "잘못된 선택"
              END-EVALUATE
           END-PERFORM.

       ADD-INVENTORY.
           DISPLAY "=== 재고 등록 ==="
           DISPLAY "상품명: " WITH NO ADVANCING
           ACCEPT PROD-NAME
           DISPLAY "카테고리: " WITH NO ADVANCING
           ACCEPT MSG-TXT
           DISPLAY "수량: " WITH NO ADVANCING
           ACCEPT QTY
           DISPLAY "단가: " WITH NO ADVANCING
           ACCEPT SALE-TOTAL
           STRING "INSERT INTO inventory (product, category, quantity, unit_price) VALUES ('" PROD-NAME "', '" MSG-TXT "', " QTY ", " SALE-TOTAL ")" INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE = 0
              DISPLAY "재고 등록 완료."
           ELSE
              DISPLAY "재고 등록 실패. SQLCODE=" SQLCODE
           END-IF.

       SEARCH-INVENTORY.
           DISPLAY "=== 재고 조회 ==="
           DISPLAY "검색(상품명): " WITH NO ADVANCING
           ACCEPT PROD-NAME
           STRING "SELECT id, product, quantity, unit_price FROM inventory WHERE product LIKE '%" PROD-NAME "%'" INTO SQL-CMD
           EXEC SQL PREPARE S4 FROM :SQL-CMD END-EXEC
           EXEC SQL DECLARE C4 CURSOR FOR S4 END-EXEC
           EXEC SQL OPEN C4 END-EXEC
           PERFORM
              EXEC SQL FETCH C4 INTO :CUR_ID, :CUR_NAME, :CUR_TOTAL, :CUR_TOTAL
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY "ID:" CUR_ID " 상품:" CUR_NAME " 수량:" CUR_TOTAL
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C4 END-EXEC.

       UPDATE-INVENTORY.
           DISPLAY "=== 재고 수정 ==="
           DISPLAY "수정할 재고 ID: " WITH NO ADVANCING
           ACCEPT CUR_ID
           DISPLAY "새 수량: " WITH NO ADVANCING
           ACCEPT QTY
           STRING "UPDATE inventory SET quantity=" QTY " WHERE id=" CUR_ID INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE = 0
              DISPLAY "수정 완료."
           ELSE
              DISPLAY "수정 실패. SQLCODE=" SQLCODE
           END-IF.

       DELETE-INVENTORY.
           DISPLAY "=== 재고 삭제 ==="
           DISPLAY "삭제할 재고 ID: " WITH NO ADVANCING
           ACCEPT CUR_ID
           STRING "DELETE FROM inventory WHERE id=" CUR_ID INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE = 0
              DISPLAY "삭제 완료."
           ELSE
              DISPLAY "삭제 실패. SQLCODE=" SQLCODE
           END-IF.

       *---------------------------
       * 미수금 관리
       *---------------------------
       RECEIVABLE-MENU.
           MOVE 9 TO SUB-CHOICE
           PERFORM UNTIL SUB-CHOICE = 0
              DISPLAY ">>> 미수금 관리"
              DISPLAY "1 : 미수금 조회"
              DISPLAY "2 : 미수금 회수 처리"
              DISPLAY "0 : 메인 메뉴로"
              DISPLAY "선택: " WITH NO ADVANCING
              ACCEPT SUB-CHOICE
              EVALUATE SUB-CHOICE
                 WHEN 1 PERFORM SEARCH-RECEIVABLE
                 WHEN 2 PERFORM COLLECT-RECEIVABLE
                 WHEN 0 CONTINUE
                 WHEN OTHER DISPLAY "잘못된 선택"
              END-EVALUATE
           END-PERFORM.

       SEARCH-RECEIVABLE.
           DISPLAY "=== 미수금 조회 ==="
           DISPLAY "검색(고객명 또는 상태): " WITH NO ADVANCING
           ACCEPT MSG-TXT
           STRING "SELECT r.id, c.name, r.amount, r.due_date, r.status FROM receivable r JOIN customer c ON r.customer_id=c.id WHERE c.name LIKE '%" MSG-TXT "%' OR r.status LIKE '%" MSG-TXT "%'" INTO SQL-CMD
           EXEC SQL PREPARE S5 FROM :SQL-CMD END-EXEC
           EXEC SQL DECLARE C5 CURSOR FOR S5 END-EXEC
           EXEC SQL OPEN C5 END-EXEC
           PERFORM
              EXEC SQL FETCH C5 INTO :CUR_ID, :CUR_NAME, :CUR_TOTAL, :CUR_NAME, :CUR_NAME
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY "미수ID:" CUR_ID " 고객:" CUR_NAME " 금액:" CUR_TOTAL " 기한:" CUR_NAME " 상태:" CUR_NAME
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C5 END-EXEC.

       COLLECT-RECEIVABLE.
           DISPLAY "=== 미수금 회수 처리 ==="
           DISPLAY "회수할 미수금 ID: " WITH NO ADVANCING
           ACCEPT RECV-ID
           STRING "UPDATE receivable SET status='회수완료' WHERE id=" RECV-ID INTO SQL-CMD
           EXEC SQL EXECUTE IMMEDIATE :SQL-CMD END-EXEC
           IF SQLCODE = 0
              DISPLAY "회수 처리 완료."
           ELSE
              DISPLAY "회수 처리 실패. SQLCODE=" SQLCODE
           END-IF.

       *---------------------------
       * 통계 메뉴 (간단)
       *---------------------------
       STATISTICS-MENU.
           DISPLAY ">>> 통계"
           DISPLAY "1 : 월별 매출 합계"
           DISPLAY "2 : 고객별 매출 합계"
           DISPLAY "0 : 메인 메뉴로"
           DISPLAY "선택: " WITH NO ADVANCING
           ACCEPT SUB-CHOICE
           EVALUATE SUB-CHOICE
              WHEN 1 PERFORM STAT-MONTHLY
              WHEN 2 PERFORM STAT-CUSTOMER
              WHEN 0 CONTINUE
              WHEN OTHER DISPLAY "잘못된 선택"
           END-EVALUATE.

       STAT-MONTHLY.
           DISPLAY "=== 월별 매출 합계 ==="
           STRING "SELECT DATE_FORMAT(created_at, '%Y-%m') AS ym, SUM(total) FROM sales GROUP BY ym ORDER BY ym DESC" INTO SQL-CMD
           EXEC SQL PREPARE S6 FROM :SQL-CMD END-EXEC
           EXEC SQL DECLARE C6 CURSOR FOR S6 END-EXEC
           EXEC SQL OPEN C6 END-EXEC
           PERFORM
              EXEC SQL FETCH C6 INTO :CUR_NAME, :CUR_TOTAL
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY CUR_NAME " : " CUR_TOTAL
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C6 END-EXEC.

       STAT-CUSTOMER.
           DISPLAY "=== 고객별 매출 합계 ==="
           STRING "SELECT c.name, SUM(s.total) FROM sales s JOIN customer c ON s.customer_id=c.id GROUP BY c.name ORDER BY SUM(s.total) DESC" INTO SQL-CMD
           EXEC SQL PREPARE S7 FROM :SQL-CMD END-EXEC
           EXEC SQL DECLARE C7 CURSOR FOR S7 END-EXEC
           EXEC SQL OPEN C7 END-EXEC
           PERFORM
              EXEC SQL FETCH C7 INTO :CUR_NAME, :CUR_TOTAL
              END-EXEC
              UNTIL SQLCODE NOT = 0
              IF SQLCODE = 0
                 DISPLAY CUR_NAME " : " CUR_TOTAL
              END-IF
           END-PERFORM
           EXEC SQL CLOSE C7 END-EXEC.

       END PROGRAM MGMT-SYSTEM.
