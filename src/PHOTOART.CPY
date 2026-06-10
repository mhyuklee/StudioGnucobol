      *================================================================*
      *  PHOTOART.CPY  - 공통 복사책 (Copybook)                       *
      *  GnuCOBOL + MySQL ESQL 공통 변수 및 구조 정의                 *
      *================================================================*

      *----------------------------------------------------------------
      * MySQL 연결 설정
      *----------------------------------------------------------------
       01  WS-DB-CONFIG.
           05  WS-DB-HOST      PIC X(50)  VALUE "localhost".
           05  WS-DB-USER      PIC X(30)  VALUE "root".
           05  WS-DB-PASS      PIC X(30)  VALUE "".
           05  WS-DB-NAME      PIC X(30)  VALUE "photoart".
           05  WS-DB-PORT      PIC 9(5)   VALUE 3306.

      *----------------------------------------------------------------
      * 공통 작업 변수
      *----------------------------------------------------------------
       01  WS-SQLCODE          PIC S9(9)  VALUE 0.
       01  WS-SQLSTATE         PIC X(5)   VALUE SPACES.
       01  WS-SQL-MSG          PIC X(200) VALUE SPACES.
       01  WS-AFFECTED-ROWS    PIC 9(9)   VALUE 0.
       01  WS-RC               PIC S9(4)  VALUE 0.

      *----------------------------------------------------------------
      * 고객 레코드 (PERSON 테이블)
      *----------------------------------------------------------------
       01  WS-PERSON.
           05  WS-PS-CODE      PIC X(4).
           05  WS-PS-NAME      PIC X(20).
           05  WS-PS-PHONE     PIC X(12).
           05  WS-PS-JOB       PIC X(20).
           05  WS-PS-SEX       PIC 9(1).
           05  WS-PS-BIRTHDAY  PIC X(10).
           05  WS-PS-SUN-MOON  PIC 9(1).
           05  WS-PS-H-ZIP     PIC X(6).
           05  WS-PS-H-ADDR1   PIC X(30).
           05  WS-PS-H-ADDR2   PIC X(40).
           05  WS-PS-H-TEL     PIC X(12).
           05  WS-PS-W-ZIP     PIC X(6).
           05  WS-PS-W-ADDR1   PIC X(30).
           05  WS-PS-W-ADDR2   PIC X(40).
           05  WS-PS-W-TEL     PIC X(12).
           05  WS-PS-T-AMOUNT  PIC 9(12).
           05  WS-PS-DEBT      PIC 9(12).
           05  WS-PS-LAST-DEAL PIC X(10).
           05  WS-PS-MEMO      PIC X(400).

      *----------------------------------------------------------------
      * 접수 금액 레코드 (PA_AMOUNT 테이블)
      *----------------------------------------------------------------
       01  WS-PA-AMOUNT.
           05  WS-PA-NO        PIC X(8).
           05  WS-PA-NAME      PIC X(20).
           05  WS-PA-NAMECODE  PIC X(4).
           05  WS-PA-TEL       PIC X(12).
           05  WS-PA-F-DISC    PIC 9(12).
           05  WS-PA-TOTAL     PIC 9(12).
           05  WS-PA-PAYADVANCE PIC 9(12).
           05  WS-PA-DATE-IN   PIC X(10).
           05  WS-PA-PROMISE   PIC X(10).
           05  WS-PA-TIME-IN   PIC X(8).
           05  WS-PA-P-TIME    PIC X(8).
           05  WS-PA-ALL-PAY   PIC 9(1).
           05  WS-PA-ALL-OUT   PIC 9(1).
           05  WS-PA-MEMO      PIC X(400).

      *----------------------------------------------------------------
      * 접수 수량 레코드 (PA_QUANTITY 테이블)
      *----------------------------------------------------------------
       01  WS-PA-QTY.
           05  WS-PQ-NO        PIC X(8).
           05  WS-PQ-ENVNO     PIC 9(4).
           05  WS-PQ-SEQ-NO    PIC 9(4).
           05  WS-PQ-ORDERCODE PIC X(3).
           05  WS-PQ-ROLL      PIC 9(4).
           05  WS-PQ-SIZECODE  PIC X(2).
           05  WS-PQ-SIZE-NAME PIC X(9).
           05  WS-PQ-UNITPRICE PIC 9(10).
           05  WS-PQ-QTY       PIC 9(6).
           05  WS-PQ-AMOUNT    PIC 9(12).
           05  WS-PQ-DATE-IN   PIC X(10).
           05  WS-PQ-P-OUT     PIC 9(6).
           05  WS-PQ-DATE-OUT  PIC X(10).
           05  WS-PQ-DPCODE    PIC X(2).

      *----------------------------------------------------------------
      * 작업 코드 (ORDER_CODE 테이블)
      *----------------------------------------------------------------
       01  WS-ORDER-CODE.
           05  WS-OC-CODE      PIC X(3).
           05  WS-OC-DESCRIPT  PIC X(16).

      *----------------------------------------------------------------
      * 규격 코드 (SIZE_CODE 테이블)
      *----------------------------------------------------------------
       01  WS-SIZE-CODE.
           05  WS-SC-CODE      PIC X(2).
           05  WS-SC-SIZE      PIC X(8).

      *----------------------------------------------------------------
      * 단가 코드 (PRICE_CODE 테이블)
      *----------------------------------------------------------------
       01  WS-PRICE-CODE.
           05  WS-PC-CODE      PIC X(5).
           05  WS-PC-DPPRICE1  PIC 9(10).
           05  WS-PC-CPRICE1   PIC 9(10).
           05  WS-PC-DPPRICE2  PIC 9(10).
           05  WS-PC-CPRICE2   PIC 9(10).
           05  WS-PC-DPPRICE3  PIC 9(10).
           05  WS-PC-CPRICE3   PIC 9(10).
           05  WS-PC-DPPRICE4  PIC 9(10).
           05  WS-PC-CPRICE4   PIC 9(10).

      *----------------------------------------------------------------
      * 현상소 코드 (DP_SHOP 테이블)
      *----------------------------------------------------------------
       01  WS-DP-SHOP.
           05  WS-DS-CODE      PIC X(2).
           05  WS-DS-NAME      PIC X(20).

      *----------------------------------------------------------------
      * 현상소 접수/출고 (DP_INOUT 테이블)
      *----------------------------------------------------------------
       01  WS-DP-INOUT.
           05  WS-DI-DP-CODE   PIC X(2).
           05  WS-DI-REC-NO    PIC X(8).
           05  WS-DI-TO-BE     PIC 9(4).
           05  WS-DI-DP-RECNO  PIC X(6).
           05  WS-DI-ORDERCODE PIC X(3).
           05  WS-DI-SIZECODE  PIC X(2).
           05  WS-DI-QTY       PIC 9(6).
           05  WS-DI-P-OUT     PIC 9(6).
           05  WS-DI-PREV-OUT  PIC 9(6).
           05  WS-DI-DATE-IN   PIC X(10).
           05  WS-DI-DATE-OUT  PIC X(10).

      *----------------------------------------------------------------
      * 미수금 레코드 (CREDIT 테이블)
      *----------------------------------------------------------------
       01  WS-CREDIT.
           05  WS-CR-NAMECODE  PIC X(4).
           05  WS-CR-NAME      PIC X(20).
           05  WS-CR-DEAL-DATE PIC X(10).
           05  WS-CR-AMOUNT    PIC S9(12).
           05  WS-CR-REMAIN    PIC S9(12).
           05  WS-CR-MEMO      PIC X(40).

      *----------------------------------------------------------------
      * 화면 표시용 공통 변수
      *----------------------------------------------------------------
       01  WS-SCREEN-VARS.
           05  WS-TODAY        PIC X(10).
           05  WS-CURRENT-TIME PIC X(8).
           05  WS-RECEIPT-NO   PIC X(8).
           05  WS-MSG          PIC X(78).
           05  WS-CONFIRM      PIC X(1).
           05  WS-INPUT-KEY    PIC X(1).

      *----------------------------------------------------------------
      * 화면 입출력 버퍼
      *----------------------------------------------------------------
       01  WS-DISPLAY-VARS.
           05  WS-DISP-AMOUNT  PIC ZZZ,ZZZ,ZZZ,ZZ9.
           05  WS-DISP-DATE    PIC X(10).
           05  WS-DISP-CODE    PIC X(8).
           05  WS-DISP-NAME    PIC X(20).

      *----------------------------------------------------------------
      * 접수번호 생성용
      *----------------------------------------------------------------
       01  WS-RECNO-WORK.
           05  WS-RN-YYMM      PIC X(4).
           05  WS-RN-SEQ       PIC 9(4).
           05  WS-RN-SEQ-STR   PIC X(4).

      *----------------------------------------------------------------
      * 고객 코드 증가용
      *----------------------------------------------------------------
       01  WS-CODE-WORK.
           05  WS-CW-FIRST     PIC X(1).
           05  WS-CW-DIGITS    PIC 9(3).
           05  WS-CW-RESULT    PIC X(4).
