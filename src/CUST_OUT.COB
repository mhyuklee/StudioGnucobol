      *================================================================*
      *  CUST_OUT.COB - 고객 출고 모듈                                  *
      *  원본: CUST_OUT.PRG                                             *
      *                                                                *
      *  기능:                                                          *
      *    - 접수번호 또는 고객명으로 검색                              *
      *    - 출고 처리 (pa_quantity.p_out, date_out 갱신)              *
      *    - 미수금 정산 (선금/할인/서비스 처리)                        *
      *    - 완출 처리 (pa_amount.all_out = 1)                         *
      *    - credit 테이블 미수금 기록                                  *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUST-OUT.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- 검색 입력 변수
       01  WS-SEARCH-NO        PIC X(8)   VALUE SPACES.
       01  WS-SEARCH-NAME      PIC X(20)  VALUE SPACES.
       01  WS-SEARCH-NAMECODE  PIC X(4)   VALUE SPACES.

      *-- 현재 접수 정보
       01  WS-CUR-AMT.
           05  WS-CA-NO        PIC X(8).
           05  WS-CA-NAME      PIC X(20).
           05  WS-CA-NAMECODE  PIC X(4).
           05  WS-CA-TEL       PIC X(12).
           05  WS-CA-TOTAL     PIC 9(12).
           05  WS-CA-PAY       PIC 9(12).
           05  WS-CA-DISC      PIC 9(12).
           05  WS-CA-SERVICE   PIC 9(12).
           05  WS-CA-REMAIN    PIC 9(12).
           05  WS-CA-ALL-PAY   PIC 9(1).
           05  WS-CA-ALL-OUT   PIC 9(1).
           05  WS-CA-DATE-IN   PIC X(10).
           05  WS-CA-PROMISE   PIC X(10).

      *-- 작업내역 목록 (최대 20줄)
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
               10  WS-QL-P-OUT     PIC 9(6).
               10  WS-QL-AMOUNT    PIC 9(12).
               10  WS-QL-DATE-OUT  PIC X(10).

      *-- 현상소 코드 배열
       01  WS-DP-CNT           PIC 9(2)   VALUE 0.
       01  WS-DP-LIST.
           05  WS-DL-ITEM      OCCURS 20 TIMES.
               10  WS-DL-CODE  PIC X(2).
               10  WS-DL-NAME  PIC X(20).

      *-- 결제 입력
       01  WS-PAY-TODAY        PIC 9(12)  VALUE 0.
       01  WS-DISCOUNT         PIC 9(12)  VALUE 0.
       01  WS-SERVICE          PIC 9(12)  VALUE 0.
       01  WS-FINAL-REMAIN     PIC 9(12)  VALUE 0.
       01  WS-ALL-OUT          PIC 9(1)   VALUE 0.

      *-- 작업 변수
       01  WS-FOUND            PIC 9(1)   VALUE 0.
       01  WS-EXIT-FLAG        PIC 9(1)   VALUE 0.
       01  WS-CONTINUE         PIC 9(1)   VALUE 1.
       01  WS-IDX              PIC 9(4)   VALUE 0.
       01  WS-SQL              PIC X(1000) VALUE SPACES.
       01  WS-TODAY-DATE       PIC X(10)  VALUE SPACES.
       01  WS-CHOICE           PIC X(2)   VALUE SPACES.

      *-- 표시용 편집 변수
       01  WS-DISP-TOTAL       PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-PAY         PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-DISC        PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-REMAIN      PIC ZZZ,ZZZ,ZZZ,ZZ9.
       01  WS-DISP-AMOUNT      PIC ZZZ,ZZZ,ZZZ,ZZ9.

       PROCEDURE DIVISION.

       MAIN-PARA.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-TODAY-DATE.
           PERFORM LOAD-DP-LIST.
           PERFORM MAIN-LOOP UNTIL WS-CONTINUE = 0.
           STOP RUN.

      *================================================================*
      * 현상소 코드 로딩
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
           PERFORM DISPLAY-OUT-SCREEN.
           PERFORM SEARCH-RECEIPT.
           IF WS-FOUND = 1
               PERFORM DISPLAY-RECEIPT-DETAIL
               PERFORM PROCESS-OUTPUT
           END-IF.
           PERFORM ASK-CONTINUE.

      *================================================================*
      * 출고 화면 표시
      *================================================================*
       DISPLAY-OUT-SCREEN.
           DISPLAY " ".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY " 【 고 객 출 고 】".
           DISPLAY "==========================================="
                   "===================================".
           DISPLAY "  접수번호 (####-####) 또는 Enter=이름검색".

      *================================================================*
      * 접수 검색 (번호 or 이름)
      *================================================================*
       SEARCH-RECEIPT.
           MOVE 0 TO WS-FOUND.
           DISPLAY "  접수번호: " WITH NO ADVANCING.
           ACCEPT WS-SEARCH-NO.

           IF WS-SEARCH-NO = SPACES
               DISPLAY "  고객명: " WITH NO ADVANCING.
               ACCEPT WS-SEARCH-NAME.
               PERFORM SEARCH-BY-NAME
           ELSE
      *        하이픈 제거 정규화
               PERFORM NORMALIZE-RECEIPT-NO
               PERFORM SEARCH-BY-NO
           END-IF.

      *================================================================*
      * 접수번호 정규화 (####-#### → YYMM0001 형식)
      *================================================================*
       NORMALIZE-RECEIPT-NO.
      *    입력이 "1501-0001" 형식이면 "15010001"로 변환
           IF WS-SEARCH-NO(5:1) = "-"
               MOVE WS-SEARCH-NO(1:4) TO WS-SEARCH-NO(1:4)
               MOVE WS-SEARCH-NO(6:4) TO WS-SEARCH-NO(5:4)
           END-IF.

      *================================================================*
      * 접수번호로 검색
      *================================================================*
       SEARCH-BY-NO.
           STRING "SELECT a.no,a.name,a.namecode,a.tel,"
                  "a.total,a.payadvance,a.f_disc,"
                  "a.all_pay,a.all_out,a.date_in,a.promise "
                  "FROM pa_amount a "
                  "WHERE a.no='" WS-SEARCH-NO "' AND a.deleted=0"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [접수조회SQL] " WS-SQL(1:100).
      *    DB 조회 후 WS-CUR-AMT 채움
           MOVE WS-SEARCH-NO TO WS-CA-NO.
           MOVE 1 TO WS-FOUND.

      *================================================================*
      * 이름으로 검색 (목록 표시 후 선택)
      *================================================================*
       SEARCH-BY-NAME.
           STRING "SELECT a.no,a.name,a.namecode,a.total,"
                  "a.date_in,a.promise,a.all_out "
                  "FROM pa_amount a "
                  "WHERE a.name LIKE '%" WS-SEARCH-NAME
                  "%' AND a.deleted=0 AND a.all_out=0 "
                  "ORDER BY a.no DESC LIMIT 20"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [이름검색SQL] " WS-SQL(1:100).
      *    결과 목록 표시 후 선택

      *================================================================*
      * 접수 상세 내역 표시
      *================================================================*
       DISPLAY-RECEIPT-DETAIL.
           MOVE WS-CA-TOTAL   TO WS-DISP-TOTAL.
           MOVE WS-CA-PAY     TO WS-DISP-PAY.

           DISPLAY " ".
           DISPLAY "  접수번호: " WS-CA-NO
                   "  접수일: " WS-CA-DATE-IN
                   "  약속일: " WS-CA-PROMISE.
           DISPLAY "  고객명: " WS-CA-NAME
                   "  코드: " WS-CA-NAMECODE
                   "  전화: " WS-CA-TEL.
           DISPLAY "  총  액: " WS-DISP-TOTAL.
           DISPLAY "  선  금: " WS-DISP-PAY.
           DISPLAY " ".
           DISPLAY "  No │ 작업구분        │ 규격     │ 접수량 │ 출고량".
           DISPLAY "  ─────────────────────────────────────────────────".

           PERFORM LOAD-QTY-LIST.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT
               MOVE WS-QL-ITEM(WS-IDX).WS-QL-AMOUNT TO WS-DISP-AMOUNT
               DISPLAY "  " WS-QL-ITEM(WS-IDX).WS-QL-ENVNO
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-ORDDESC
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-SIZEDESC
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-QTY
                       " │ " WS-QL-ITEM(WS-IDX).WS-QL-P-OUT
                       " │ " WS-DISP-AMOUNT
           END-PERFORM.
           DISPLAY "  ─────────────────────────────────────────────────".

      *================================================================*
      * 작업내역 목록 로딩
      *================================================================*
       LOAD-QTY-LIST.
           MOVE 0 TO WS-QTY-CNT.
           STRING "SELECT q.id,q.envno,q.ordercode,"
                  "IFNULL(o.descript,'') as orddesc,"
                  "q.sizecode,"
                  "IFNULL(s.size_name,'') as sizedesc,"
                  "q.qty,q.p_out,q.amount,q.date_out "
                  "FROM pa_quantity q "
                  "LEFT JOIN order_code o ON o.code=q.ordercode "
                  "LEFT JOIN size_code s ON s.code=q.sizecode "
                  "WHERE q.no='" WS-CA-NO "' AND q.deleted=0 "
                  "ORDER BY q.seq_no"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [수량조회SQL] " WS-SQL(1:100).

      *================================================================*
      * 출고 처리
      *================================================================*
       PROCESS-OUTPUT.
           IF WS-CA-ALL-OUT = 1
               DISPLAY "  이미 완출 처리된 접수입니다."
               EXIT PARAGRAPH
           END-IF.

           DISPLAY " ".
           DISPLAY "  서  비  스: " WITH NO ADVANCING.
           ACCEPT WS-SERVICE.
           DISPLAY "  할  인  액: " WITH NO ADVANCING.
           ACCEPT WS-DISCOUNT.
           DISPLAY "  금일결제액: " WITH NO ADVANCING.
           ACCEPT WS-PAY-TODAY.

      *    잔액 재계산
           COMPUTE WS-FINAL-REMAIN =
               WS-CA-TOTAL - WS-CA-PAY - WS-SERVICE
               - WS-DISCOUNT - WS-PAY-TODAY.

           IF WS-FINAL-REMAIN < 0
               MOVE 0 TO WS-FINAL-REMAIN
           END-IF.

           MOVE WS-FINAL-REMAIN TO WS-DISP-REMAIN.
           DISPLAY "  최종잔액: " WS-DISP-REMAIN.

           DISPLAY "  완출처리? (Y=완출/N=부분출고): "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           IF WS-CHOICE = "Y" OR WS-CHOICE = "y"
               MOVE 1 TO WS-ALL-OUT
           ELSE
               MOVE 0 TO WS-ALL-OUT
           END-IF.

           PERFORM CONFIRM-AND-SAVE-OUTPUT.

      *================================================================*
      * 출고 확인 및 저장
      *================================================================*
       CONFIRM-AND-SAVE-OUTPUT.
           DISPLAY "  출고를 확정합니까? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-CHOICE.

           IF WS-CHOICE NOT = "Y" AND WS-CHOICE NOT = "y"
               DISPLAY "  출고를 취소합니다."
               EXIT PARAGRAPH
           END-IF.

      *    1. pa_quantity 출고량 갱신
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-QTY-CNT
      *        촬영(1xx)은 이미 접수시 처리되므로 건너뜀
               IF WS-QL-ITEM(WS-IDX).WS-QL-ORDCODE(1:1) NOT = "1"
                   STRING "UPDATE pa_quantity SET "
                          "p_out=qty, date_out='" WS-TODAY-DATE "' "
                          "WHERE id=" WS-QL-ITEM(WS-IDX).WS-QL-ID
                          DELIMITED SIZE INTO WS-SQL
                   DISPLAY "  [출고갱신SQL] " WS-SQL(1:80)
               END-IF
           END-PERFORM.

      *    2. pa_amount 잔금/완출 갱신
           STRING "UPDATE pa_amount SET "
                  "payadvance=payadvance+" WS-PAY-TODAY
                  ",f_disc=" WS-DISCOUNT
                  ",all_out=" WS-ALL-OUT
                  ",all_pay=" WS-ALL-OUT
                  " WHERE no='" WS-CA-NO "'"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [금액갱신SQL] " WS-SQL(1:100).

      *    3. 미수금 기록 (credit 테이블)
           IF WS-FINAL-REMAIN > 0
               STRING "INSERT INTO credit"
                      "(namecode,name,deal_date,amount,remain,memo)"
                      " VALUES('" WS-CA-NAMECODE "','"
                      WS-CA-NAME "','" WS-TODAY-DATE "','"
                      WS-PAY-TODAY "','" WS-FINAL-REMAIN "','"
                      WS-CA-NO "')"
                      DELIMITED SIZE INTO WS-SQL
               DISPLAY "  [미수SQL] " WS-SQL(1:100)
           END-IF.

      *    4. 고객 거래액 갱신
           STRING "UPDATE person SET "
                  "t_amount=t_amount+" WS-CA-TOTAL
                  ",debt=debt+" WS-FINAL-REMAIN
                  " WHERE code='" WS-CA-NAMECODE "'"
                  DELIMITED SIZE INTO WS-SQL.
           DISPLAY "  [고객갱신SQL] " WS-SQL(1:100).

           DISPLAY " ".
           DISPLAY "  출고 처리 완료!  접수번호: " WS-CA-NO.
           IF WS-ALL-OUT = 1
               DISPLAY "  ※ 완출 처리 되었습니다."
           END-IF.

      *================================================================*
      * 계속 여부 확인
      *================================================================*
       ASK-CONTINUE.
           DISPLAY "  다음 출고를 하시겠습니까? (Y/N): "
                   WITH NO ADVANCING.
           ACCEPT WS-CHOICE.
           IF WS-CHOICE = "N" OR WS-CHOICE = "n"
               MOVE 0 TO WS-CONTINUE
           END-IF.
