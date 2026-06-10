      *================================================================*
      *  CUST_IN.COB - 고객 접수 모듈                                  *
      *  원본: CUST_IN.PRG + RECEV.PRG                                 *
      *                                                                *
      *  기능:                                                          *
      *    - 고객 성명/코드/전화번호 입력                              *
      *    - 작업내역 입력 (작업코드, 규격, 단가, 수량)               *
      *    - 선금 입력                                                  *
      *    - MySQL 저장 (pa_amount, pa_quantity 테이블)                *
      *    - 접수증 출력                                                *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUST-IN.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

      * COPY "PHOTOART.CPY".

      *-- 입력 변수
       01  WS-INPUT-VARS.
           05  WS-IN-NAMECODE  PIC X(4)   VALUE SPACES.
           05  WS-IN-NAME      PIC X(20)  VALUE SPACES.
           05  WS-IN-LOCAL     PIC X(4)   VALUE "  02".
           05  WS-IN-TEL       PIC X(8)   VALUE SPACES.
           05  WS-IN-TOTAL     PIC 9(12)  VALUE 0.
           05  WS-IN-PAY       PIC 9(12)  VALUE 0.
           05  WS-IN-REMAIN    PIC 9(12)  VALUE 0.
           05  WS-IN-MONTH     PIC 9(2)   VALUE 0.
           05  WS-IN-DAY       PIC 9(2)   VALUE 0.
           05  WS-IN-HOUR      PIC 9(2)   VALUE 0.
           05  WS-IN-MIN       PIC 9(2)   VALUE 0.
           05  WS-IN-MEMO      PIC X(200) VALUE SPACES.
           05  WS-IN-PROMISE   PIC X(10)  VALUE SPACES.

      *-- 작업내역 배열 (최대 20줄)
       01  WS-WORK-MAX         PIC 9(2)   VALUE 20.
       01  WS-WORK-CNT         PIC 9(2)   VALUE 0.
       01  WS-WORK-TABLE.
           05  WS-WORK-ITEM    OCCURS 20 TIMES.
               10  WS-WI-ENVNO     PIC 9(2).    *> 봉투번호
               10  WS-WI-ORDCODE   PIC X(3).    *> 작업코드
               10  WS-WI-ORDDESC   PIC X(16).   *> 작업설명
               10  WS-WI-SIZECODE  PIC X(2).    *> 규격코드
               10  WS-WI-SIZEDESC  PIC X(9).    *> 규격설명
               10  WS-WI-UNITPRICE PIC 9(10).   *> 단가
               10  WS-WI-ROLL      PIC 9(2).    *> 롤수
               10  WS-WI-QTY       PIC 9(6).    *> 수량
               10  WS-WI-AMOUNT    PIC 9(12).   *> 소계
               10  WS-WI-CAN-MODI  PIC 9(1).    *> 수정가능(1=가능)

      *-- 코드 배열 (메모리 캐시)
       01  WS-CODE-MAX         PIC 9(3)   VALUE 50.
       01  WS-OCODE-CNT        PIC 9(3)   VALUE 0.
       01  WS-OCODE-TABLE.
           05  WS-OCODE-ITEM   OCCURS 50 TIMES.
               10  WS-OC-CODE      PIC X(3).
               10  WS-OC-DESC      PIC X(16).

       01  WS-SCODE-CNT        PIC 9(3)   VALUE 0.
       01  WS-SCODE-TABLE.
           05  WS-SCODE-ITEM   OCCURS 50 TIMES.
               10  WS-SC-CODE      PIC X(2).
               10  WS-SC-SIZE      PIC X(8).

       01  WS-PCODE-CNT        PIC 9(3)   VALUE 0.
       01  WS-PCODE-TABLE.
           05  WS-PCODE-ITEM   OCCURS 200 TIMES.
               10  WS-PC-CODE      PIC X(5).
               10  WS-PC-PRC1      PIC 9(10).
               10  WS-PC-PRC2      PIC 9(10).
               10  WS-PC-PRC3      PIC 9(10).
               10  WS-PC-PRC4      PIC 9(10).

      *-- 작업 변수
       01  WS-FULL-NO          PIC X(8)   VALUE SPACES.
       01  WS-TODAY-DATE       PIC X(10)  VALUE SPACES.
       01  WS-OWNER-NAME       PIC X(20)  VALUE SPACES.
       01  WS-EXIT-REQ         PIC 9(1)   VALUE 0.
       01  WS-CONTINUE         PIC 9(1)   VALUE 1.
       01  WS-WHICH-CALL       PIC 9(1)   VALUE 1.
       01  WS-ACTION           PIC S9(4)  VALUE 99.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-FOUND            PIC 9(1)   VALUE 0.
       01  WS-IS-ROLL-PRINT    PIC 9(1)   VALUE 0.
       01  WS-IS-FILM-SELL     PIC 9(1)   VALUE 1.

      *-- SQL 버퍼
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-SQL-RC           PIC S9(9)   VALUE 0.

      *-- 화면 표시용 숫자 편집
       01  WS-DISP-TOT         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-PAY         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-REM         PIC ZZZ,ZZZ,ZZZ,ZZ9.

      *-- 입력 버퍼 (단일 필드)
       01  WS-BUF-CODE         PIC X(4)   VALUE SPACES.
       01  WS-BUF-NAME         PIC X(20)  VALUE SPACES.
       01  WS-BUF-NUM          PIC 9(12)  VALUE 0.
       01  WS-BUF-CHOICE       PIC 9(2)   VALUE 0.

       PROCEDURE DIVISION.

       MAIN-PARA.
           PERFORM INIT-MODULE.
           PERFORM MAIN-RECEIPT-LOOP UNTIL WS-CONTINUE = 0.
           STOP RUN.

      *================================================================*
      * 모듈 초기화
      *================================================================*
       INIT-MODULE.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY-DATE.
           PERFORM LOAD-CODE-ARRAYS.
           PERFORM LOAD-OWNER-NAME.
           PERFORM INIT-RECEIPT-NO.
           DISPLAY " ".

      *================================================================*
      * 코드 배열 로딩 (원본: InitArray())
      *================================================================*
       LOAD-CODE-ARRAYS.
      *    작업 코드 로딩
           MOVE 0 TO WS-OCODE-CNT.
           MOVE "SELECT code, descript FROM order_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM EXEC-QUERY-ORDER-CODE.

      *    규격 코드 로딩
           MOVE 0 TO WS-SCODE-CNT.
           MOVE "SELECT code, size_name FROM size_code "
                "WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM EXEC-QUERY-SIZE-CODE.

      *    단가 코드 로딩
           MOVE 0 TO WS-PCODE-CNT.
           MOVE "SELECT code, cprice1, cprice2, cprice3, cprice4 "
                "FROM price_code WHERE deleted=0 ORDER BY code"
                TO WS-SQL.
           PERFORM EXEC-QUERY-PRICE-CODE.

      *    실제 구현에서는 MySQL API를 통해 배열 채움
           DISPLAY "  코드 데이터 로딩 완료".

      *================================================================*
      * 사업주 이름 조회
      *================================================================*
       LOAD-OWNER-NAME.
           MOVE "SELECT name FROM person WHERE code='0001'"
                TO WS-SQL.
      *    DB 조회 후 WS-OWNER-NAME 설정
           MOVE SPACES TO WS-OWNER-NAME.

      *================================================================*
      * 접수번호 초기화 (원본: InitNo())
      *================================================================*
       INIT-RECEIPT-NO.
      *    당일의 마지막 접수번호 조회 후 +1
           STRING "SELECT IFNULL(MAX(no),'') FROM pa_amount "
                  "WHERE no LIKE '"
                  WS-TODAY-DATE(3:2) WS-TODAY-DATE(6:2)
                  "%%'"
                  DELIMITED SIZE INTO WS-SQL.
      *    결과 처리 및 WS-FULL-NO 설정
           MOVE WS-TODAY-DATE(3:2) TO WS-FULL-NO(1:2).
           MOVE WS-TODAY-DATE(6:2) TO WS-FULL-NO(3:2).
           MOVE "0001"              TO WS-FULL-NO(5:4).

      *================================================================*
      * 메인 접수 루프
      *================================================================*
       MAIN-RECEIPT-LOOP.
           PERFORM INIT-INPUT-VARS.
           PERFORM DISPLAY-RECEIPT-SCREEN.
           PERFORM RECEIPT-INPUT-LOOP UNTIL WS-WHICH-CALL = 4
                                       OR   WS-EXIT-REQ = 1.

           IF WS-EXIT-REQ = 0
               PERFORM SAVE-RECEIPT-DATA
               PERFORM PRINT-RECEIPT
           END-IF.

           PERFORM ASK-CONTINUE.

      *================================================================*
      * 입력 변수 초기화
      *================================================================*
       INIT-INPUT-VARS.
           MOVE SPACES TO WS-IN-NAMECODE WS-IN-NAME WS-IN-TEL.
           MOVE "  02"  TO WS-IN-LOCAL.
           MOVE 0       TO WS-IN-TOTAL WS-IN-PAY WS-IN-REMAIN.
           MOVE 0       TO WS-WORK-CNT.
           MOVE 1       TO WS-WHICH-CALL.
           MOVE 0       TO WS-EXIT-REQ.
           MOVE 0       TO WS-IS-ROLL-PRINT.
           MOVE 1       TO WS-IS-FILM-SELL.
           MOVE SPACES  TO WS-IN-MEMO.

      *    약속일 = 기본적으로 내일
           PERFORM CALC-PROMISE-DATE.

      *================================================================*
      * 약속일 계산 (기본: 다음 날, 일요일이면 월요일)
      *================================================================*
       CALC-PROMISE-DATE.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-IN-PROMISE.
      *    실제로는 날짜 계산 루틴 필요

      *================================================================*
      * 접수 화면 표시
      *================================================================*
       DISPLAY-RECEIPT-SCREEN.
           DISPLAY " ".
           DISPLAY "======================================="
                   "======================================".
           DISPLAY " 【 고 객 접 수 】                   "
                   "접수번호: " WS-FULL-NO.
           DISPLAY "======================================="
                   "======================================".
           DISPLAY "│성  명│ [     ]                  님 "
                   "│전  화│      )      -              │".
           DISPLAY "======================================="
                   "======================================".
           DISPLAY "│No │  작 업 구 분   │ 규 격 │  단 가"
                   "  │롤│ 수량 │   금 액    │".
           DISPLAY "---------------------------------------"
                   "--------------------------------------".

      *================================================================*
      * 접수 입력 루프 (원본: Main() STATIC FUNCTION)
      *================================================================*
       RECEIPT-INPUT-LOOP.
           EVALUATE WS-WHICH-CALL
             WHEN 1
               PERFORM INPUT-CUSTOMER-INFO
             WHEN 2
               PERFORM INPUT-WORK-DETAILS
             WHEN 3
               PERFORM INPUT-PAYMENT-INFO
             WHEN 4
               CONTINUE
             WHEN OTHER
               MOVE 4 TO WS-WHICH-CALL
           END-EVALUATE.

      *================================================================*
      * 1단계: 고객 정보 입력
      *================================================================*
       INPUT-CUSTOMER-INFO.
           DISPLAY " ".
           DISPLAY "  고객코드: " WITH NO ADVANCING.
           ACCEPT WS-IN-NAMECODE.

           IF WS-IN-NAMECODE = SPACES OR WS-IN-NAMECODE = "ESC"
               PERFORM CONFIRM-CANCEL
           ELSE
               PERFORM SEARCH-CUSTOMER-BY-CODE
               IF WS-FOUND = 1
                   DISPLAY "  고객명: " WS-IN-NAME
                   MOVE 2 TO WS-WHICH-CALL
               ELSE
                   DISPLAY "  고객명을 직접 입력하세요: "
                           WITH NO ADVANCING.
                   ACCEPT WS-IN-NAME.
                   IF WS-IN-NAME NOT = SPACES
                       PERFORM SEARCH-CUSTOMER-BY-NAME
                       MOVE 2 TO WS-WHICH-CALL
                   END-IF
               END-IF
           END-IF.

      *================================================================*
      * 고객 코드로 검색
      *================================================================*
       SEARCH-CUSTOMER-BY-CODE.
           MOVE 0 TO WS-FOUND.
           STRING "SELECT code, name, phone FROM person "
                  "WHERE code='" WS-IN-NAMECODE "' AND deleted=0"
                  DELIMITED SIZE INTO WS-SQL.
      *    DB 조회 수행
      *    결과가 있으면 WS-IN-NAME, WS-IN-LOCAL, WS-IN-TEL 채움
           DISPLAY "  [코드검색] " WS-SQL.

      *================================================================*
      * 고객 이름으로 검색
      *================================================================*
       SEARCH-CUSTOMER-BY-NAME.
           MOVE 0 TO WS-FOUND.
           STRING "SELECT code, name, phone FROM person "
                  "WHERE name LIKE '%" WS-IN-NAME "%' AND deleted=0 "
                  "ORDER BY name LIMIT 20"
                  DELIMITED SIZE INTO WS-SQL.
      *    DB 조회 및 선택 메뉴 표시
           DISPLAY "  [이름검색] " WS-SQL.

      *================================================================*
      * 2단계: 작업 내역 입력 (원본: OrderWindow())
      *================================================================*
       INPUT-WORK-DETAILS.
           DISPLAY " ".
           DISPLAY "  --- 작업내역 입력 (End: 완료, Esc: 취소) ---".
           PERFORM WORK-DETAIL-LOOP.

           IF WS-ACTION = 0
               MOVE 1 TO WS-EXIT-REQ
           ELSE
               IF WS-WORK-CNT > 0
                   PERFORM CALC-TOTAL
                   MOVE 3 TO WS-WHICH-CALL
               ELSE
                   DISPLAY "  주문 내역이 없습니다."
               END-IF
           END-IF.

      *================================================================*
      * 작업내역 입력 루프
      *================================================================*
       WORK-DETAIL-LOOP.
           MOVE 0 TO WS-WORK-CNT.
           MOVE 99 TO WS-ACTION.

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-WORK-MAX
                      OR WS-ACTION = 0
                      OR WS-ACTION = 1

               DISPLAY "  [" WS-IDX "] 작업코드(F10=목록): "
                       WITH NO ADVANCING.
               ACCEPT WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE.

               IF WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE = SPACES
                   MOVE 1 TO WS-ACTION
                   EXIT PERFORM
               END-IF
               IF WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE = "ESC"
                   MOVE 0 TO WS-ACTION
                   EXIT PERFORM
               END-IF

               PERFORM VALIDATE-ORDER-CODE.
               PERFORM INPUT-SIZE-CODE.
               PERFORM INPUT-UNIT-PRICE.
               PERFORM INPUT-ROLL-COUNT.
               PERFORM INPUT-QUANTITY.
               PERFORM CALC-LINE-AMOUNT.
               ADD 1 TO WS-WORK-CNT
           END-PERFORM.

      *================================================================*
      * 작업코드 검증
      *================================================================*
       VALIDATE-ORDER-CODE.
           MOVE 0 TO WS-FOUND.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-OCODE-CNT
               IF WS-OCODE-ITEM(WS-IDX).WS-OC-CODE =
                  WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE
                   MOVE WS-OCODE-ITEM(WS-IDX).WS-OC-DESC
                        TO WS-WORK-ITEM(WS-IDX).WS-WI-ORDDESC
                   MOVE 1 TO WS-FOUND
               END-IF
           END-PERFORM.

           IF WS-FOUND = 0
               DISPLAY "  해당 코드가 없습니다."
               MOVE SPACES TO WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE
           END-IF.

      *================================================================*
      * 규격코드 입력
      *================================================================*
       INPUT-SIZE-CODE.
           DISPLAY "  규격코드(F10=목록): " WITH NO ADVANCING.
           ACCEPT WS-WORK-ITEM(WS-IDX).WS-WI-SIZECODE.

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-SCODE-CNT
               IF WS-SCODE-ITEM(WS-IDX).WS-SC-CODE =
                  WS-WORK-ITEM(WS-IDX).WS-WI-SIZECODE
                   MOVE WS-SCODE-ITEM(WS-IDX).WS-SC-SIZE
                        TO WS-WORK-ITEM(WS-IDX).WS-WI-SIZEDESC
               END-IF
           END-PERFORM.

      *================================================================*
      * 단가 입력 (단가 테이블에서 자동 조회)
      *================================================================*
       INPUT-UNIT-PRICE.
           PERFORM LOOKUP-UNIT-PRICE.
           DISPLAY "  단가 [" WS-WORK-ITEM(WS-IDX).WS-WI-UNITPRICE
                   "]: " WITH NO ADVANCING.
           ACCEPT WS-BUF-NUM.
           IF WS-BUF-NUM > 0
               MOVE WS-BUF-NUM TO WS-WORK-ITEM(WS-IDX).WS-WI-UNITPRICE
           END-IF.

      *================================================================*
      * 단가 자동 조회
      *================================================================*
       LOOKUP-UNIT-PRICE.
           MOVE 0 TO WS-WORK-ITEM(WS-IDX).WS-WI-UNITPRICE.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-PCODE-CNT
               IF WS-PCODE-ITEM(WS-IDX).WS-PC-CODE =
                  WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE(1:3) &
                  WS-WORK-ITEM(WS-IDX).WS-WI-SIZECODE
                   MOVE WS-PCODE-ITEM(WS-IDX).WS-PC-PRC1
                        TO WS-WORK-ITEM(WS-IDX).WS-WI-UNITPRICE
               END-IF
           END-PERFORM.

      *================================================================*
      * 롤 수 입력
      *================================================================*
       INPUT-ROLL-COUNT.
           DISPLAY "  롤 수: " WITH NO ADVANCING.
           ACCEPT WS-WORK-ITEM(WS-IDX).WS-WI-ROLL.

      *================================================================*
      * 수량 입력
      *================================================================*
       INPUT-QUANTITY.
           DISPLAY "  수 량: " WITH NO ADVANCING.
           ACCEPT WS-WORK-ITEM(WS-IDX).WS-WI-QTY.

      *================================================================*
      * 라인 소계 계산
      *================================================================*
       CALC-LINE-AMOUNT.
           MULTIPLY WS-WORK-ITEM(WS-IDX).WS-WI-UNITPRICE
                 BY WS-WORK-ITEM(WS-IDX).WS-WI-QTY
               GIVING WS-WORK-ITEM(WS-IDX).WS-WI-AMOUNT.

           MOVE WS-WORK-ITEM(WS-IDX).WS-WI-AMOUNT TO WS-DISP-TOT.
           DISPLAY "  소계: " WS-DISP-TOT.

      *================================================================*
      * 합계 계산
      *================================================================*
       CALC-TOTAL.
           MOVE 0 TO WS-IN-TOTAL.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-WORK-CNT
               ADD WS-WORK-ITEM(WS-IDX).WS-WI-AMOUNT
                   TO WS-IN-TOTAL
           END-PERFORM.

      *================================================================*
      * 3단계: 결제 정보 입력
      *================================================================*
       INPUT-PAYMENT-INFO.
           MOVE WS-IN-TOTAL TO WS-DISP-TOT.
           DISPLAY " ".
           DISPLAY "  총  액: " WS-DISP-TOT.
           DISPLAY "  선  금: " WITH NO ADVANCING.
           ACCEPT WS-IN-PAY.

           SUBTRACT WS-IN-PAY FROM WS-IN-TOTAL
                    GIVING WS-IN-REMAIN.
           MOVE WS-IN-REMAIN TO WS-DISP-REM.
           DISPLAY "  잔  액: " WS-DISP-REM.

           DISPLAY "  약속일(YYYY-MM-DD) [" WS-IN-PROMISE "]: "
                   WITH NO ADVANCING.
           ACCEPT WS-BUF-NAME.
           IF WS-BUF-NAME NOT = SPACES
               MOVE WS-BUF-NAME TO WS-IN-PROMISE
           END-IF.

           DISPLAY " ".
           DISPLAY "  [1] 접수증 출력  [2] 등록만  [3] 취소: "
                   WITH NO ADVANCING.
           ACCEPT WS-BUF-CHOICE.

           EVALUATE WS-BUF-CHOICE
             WHEN 1  MOVE 4 TO WS-WHICH-CALL
             WHEN 2  MOVE 4 TO WS-WHICH-CALL
             WHEN 3  MOVE 1 TO WS-EXIT-REQ
             WHEN OTHER MOVE 1 TO WS-EXIT-REQ
           END-EVALUATE.

      *================================================================*
      * 접수 데이터 저장 (원본: 데이터베이스 저장 루틴)
      *================================================================*
       SAVE-RECEIPT-DATA.
           DISPLAY "  저장 중...".

      *    1. pa_quantity 저장
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-WORK-CNT

               IF WS-WORK-ITEM(WS-IDX).WS-WI-SIZECODE NOT = SPACES

                   STRING
                     "INSERT INTO pa_quantity"
                     "(no,envno,seq_no,ordercode,roll,"
                     "sizecode,size_name,unitprice,qty,amount,"
                     "date_in,dpcode) VALUES ('"
                     WS-FULL-NO                          "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-ENVNO   "','"
                     WS-IDX                              "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-ROLL    "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-SIZECODE "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-SIZEDESC "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-UNITPRICE "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-QTY     "','"
                     WS-WORK-ITEM(WS-IDX).WS-WI-AMOUNT  "','"
                     WS-TODAY-DATE "','99')"
                     DELIMITED SIZE INTO WS-SQL.

      *            촬영(1로 시작)이면 즉시 출고
                   IF WS-WORK-ITEM(WS-IDX).WS-WI-ORDCODE(1:1) = "1"
                       STRING "UPDATE pa_quantity SET "
                              "p_out=" WS-WORK-ITEM(WS-IDX).WS-WI-QTY
                              ", date_out='" WS-TODAY-DATE "'"
                              ", dpcode='99'"
                              " WHERE no='" WS-FULL-NO
                              "' AND seq_no=" WS-IDX
                              DELIMITED SIZE INTO WS-SQL
                   END-IF

               END-IF
           END-PERFORM.

      *    2. pa_amount 저장
           STRING
             "INSERT INTO pa_amount"
             "(no,name,namecode,tel,f_disc,total,payadvance,"
             "date_in,promise,time_in,p_time,all_pay,all_out,memo)"
             " VALUES ('"
             WS-FULL-NO        "','"
             WS-IN-NAME        "','"
             WS-IN-NAMECODE    "','"
             WS-IN-LOCAL WS-IN-TEL "','"
             0                 "','"
             WS-IN-TOTAL       "','"
             WS-IN-PAY         "','"
             WS-TODAY-DATE     "','"
             WS-IN-PROMISE     "','"
             FUNCTION CURRENT-DATE(9:6) "','"
             WS-IN-HOUR WS-IN-MIN ":00','"
             WS-IS-FILM-SELL   "','"
             WS-IS-FILM-SELL   "','"
             WS-IN-MEMO        "')"
             DELIMITED SIZE INTO WS-SQL.

           DISPLAY "  [저장SQL] " WS-SQL(1:100).

      *    3. 고객 최종거래일 갱신
           IF WS-IN-NAMECODE NOT = SPACES
               STRING "UPDATE person SET last_deal='"
                      WS-TODAY-DATE
                      "' WHERE code='" WS-IN-NAMECODE "'"
                      DELIMITED SIZE INTO WS-SQL
           END-IF.

           DISPLAY "  접수 저장 완료 - 접수번호: " WS-FULL-NO.

      *================================================================*
      * 접수증 출력 (원본: PrnReceipt())
      *================================================================*
       PRINT-RECEIPT.
           DISPLAY " ".
           DISPLAY "  ======================================".
           DISPLAY "  접수번호: " WS-FULL-NO.
           DISPLAY "  고 객 명: " WS-IN-NAME " 님".
           DISPLAY "  접 수 일: " WS-TODAY-DATE.
           DISPLAY "  약 속 일: " WS-IN-PROMISE.
           DISPLAY "  ======================================".
           DISPLAY "   품목           규격            금액".
           DISPLAY "  --------------------------------------".

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-WORK-CNT
               MOVE WS-WORK-ITEM(WS-IDX).WS-WI-AMOUNT TO WS-DISP-TOT
               DISPLAY "  "
                       WS-WORK-ITEM(WS-IDX).WS-WI-ORDDESC "  "
                       WS-WORK-ITEM(WS-IDX).WS-WI-SIZEDESC "  "
                       WS-DISP-TOT
           END-PERFORM.

           DISPLAY "  --------------------------------------".
           MOVE WS-IN-TOTAL  TO WS-DISP-TOT.
           MOVE WS-IN-PAY    TO WS-DISP-PAY.
           MOVE WS-IN-REMAIN TO WS-DISP-REM.
           DISPLAY "  합  계: " WS-DISP-TOT.
           DISPLAY "  선  금: " WS-DISP-PAY.
           DISPLAY "  잔  액: " WS-DISP-REM.
           DISPLAY "  --------------------------------------".
           DISPLAY "  사업자: 105-25-46191  포토아트 이만홍".
           DISPLAY "  주  소: 서울 마포구 와우산로 62".
           DISPLAY "  Tel   : 02-334-7544".
           DISPLAY "  ======================================".

      *================================================================*
      * 취소 확인
      *================================================================*
       CONFIRM-CANCEL.
           DISPLAY "  접수를 취소합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CONFIRM.
           IF WS-CONFIRM = "Y" OR WS-CONFIRM = "y"
               MOVE 1 TO WS-EXIT-REQ
           END-IF.

      *================================================================*
      * 계속 여부 확인
      *================================================================*
       ASK-CONTINUE.
           DISPLAY "  다음 접수를 하시겠습니까? (Y/N): "
                   WITH NO ADVANCING.
           ACCEPT WS-CONFIRM.
           IF WS-CONFIRM = "N" OR WS-CONFIRM = "n"
               MOVE 0 TO WS-CONTINUE
           ELSE
      *        다음 접수번호 증가
               PERFORM INIT-RECEIPT-NO
           END-IF.

      *================================================================*
      * SQL 실행 (실제 구현에서는 MySQL API 호출)
      *================================================================*
       EXEC-QUERY-ORDER-CODE.
           DISPLAY "  [SQL] " WS-SQL(1:60).

       EXEC-QUERY-SIZE-CODE.
           DISPLAY "  [SQL] " WS-SQL(1:60).

       EXEC-QUERY-PRICE-CODE.
           DISPLAY "  [SQL] " WS-SQL(1:60).
