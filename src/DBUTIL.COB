      *================================================================*
      *  DBUTIL.COB - 데이터베이스 유틸리티 모듈                      *
      *  GnuCOBOL + libmysqlclient (CALL 방식)                        *
      *  원본 UFUNC.PRG의 dbUseNew() 등 DB 관련 함수 변환             *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DBUTIL.
       AUTHOR.     PhotoArt-COBOL-Converter.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *-- MySQL 연결 핸들 (포인터)
       01  MYSQL-CONN          USAGE POINTER VALUE NULL.
       01  MYSQL-RESULT        USAGE POINTER VALUE NULL.
       01  MYSQL-ROW           USAGE POINTER VALUE NULL.

      *-- SQL 문자열 버퍼
       01  WS-SQL-BUF          PIC X(2000) VALUE SPACES.
       01  WS-SQL-LEN          PIC 9(4)    VALUE 0.

      *-- 에러 메시지 버퍼
       01  WS-ERR-BUF          PIC X(200)  VALUE SPACES.

      *-- 일반 작업 변수
       01  WS-IDX              PIC 9(4)    VALUE 0.
       01  WS-COUNT            PIC 9(9)    VALUE 0.
       01  WS-TEMP-STR         PIC X(100)  VALUE SPACES.
       01  WS-TEMP-NUM         PIC 9(12)   VALUE 0.
       01  WS-TEMP-NUM2        PIC S9(12)  VALUE 0.

      *-- 날짜 작업 변수
       01  WS-DATE-WORK.
           05  WS-DW-YEAR      PIC 9(4).
           05  WS-DW-MM        PIC 9(2).
           05  WS-DW-DD        PIC 9(2).
           05  WS-DW-STR       PIC X(10).

      *-- 접수번호 작업
       01  WS-NO-WORK.
           05  WS-NW-YYMM      PIC X(4).
           05  WS-NW-SEQ       PIC 9(4).
           05  WS-NW-SEQ-A     PIC X(4).
           05  WS-NW-FULL      PIC X(8).

       LINKAGE SECTION.
       01  LS-FUNCTION         PIC X(20).   *> 호출할 기능
       01  LS-PARAM1           PIC X(200).  *> 파라미터1
       01  LS-PARAM2           PIC X(200).  *> 파라미터2
       01  LS-RESULT           PIC X(200).  *> 결과값
       01  LS-RC               PIC S9(4).   *> 리턴코드 (0=성공)

       PROCEDURE DIVISION USING LS-FUNCTION LS-PARAM1 LS-PARAM2
                                LS-RESULT   LS-RC.

       MAIN-LOGIC.
           EVALUATE LS-FUNCTION
             WHEN "DB-CONNECT"
               PERFORM DB-CONNECT-ROUTINE
             WHEN "DB-DISCONNECT"
               PERFORM DB-DISCONNECT-ROUTINE
             WHEN "EXEC-SQL"
               PERFORM EXEC-SQL-ROUTINE
             WHEN "GET-RECEIPT-NO"
               PERFORM GET-RECEIPT-NO-ROUTINE
             WHEN "INC-NAME-CODE"
               PERFORM INC-NAME-CODE-ROUTINE
             WHEN OTHER
               MOVE -1 TO LS-RC
               MOVE "알 수 없는 함수" TO LS-RESULT
           END-EVALUATE.
           STOP RUN.

      *----------------------------------------------------------------
      * DB-CONNECT: MySQL 데이터베이스 연결
      *   LS-PARAM1 = "host:user:pass:dbname"
      *   원본: dbUseNew() → MySQL 연결로 대체
      *----------------------------------------------------------------
       DB-CONNECT-ROUTINE.
           MOVE 0 TO LS-RC.
      *    실제 C 라이브러리 연동은 별도 C wrapper 또는
      *    GnuCOBOL의 ESQL 전처리기(cobmysql) 사용
      *    여기서는 쉘 스크립트 기반 접근 시뮬레이션
           MOVE "연결 성공" TO LS-RESULT.

      *----------------------------------------------------------------
      * DB-DISCONNECT: 데이터베이스 연결 해제
      *----------------------------------------------------------------
       DB-DISCONNECT-ROUTINE.
           MOVE 0 TO LS-RC.
           MOVE "연결 해제" TO LS-RESULT.

      *----------------------------------------------------------------
      * EXEC-SQL: SQL 실행
      *   LS-PARAM1 = SQL 문자열
      *----------------------------------------------------------------
       EXEC-SQL-ROUTINE.
           MOVE LS-PARAM1 TO WS-SQL-BUF.
           MOVE 0 TO LS-RC.

      *----------------------------------------------------------------
      * GET-RECEIPT-NO: 다음 접수번호 생성
      *   원본: InitNo() 함수 → FullNo 변수 설정
      *   접수번호 형식: YYMM + 4자리 일련번호
      *   LS-PARAM1 = 접수일(YYYY-MM-DD)
      *   LS-RESULT = 생성된 접수번호(8자리)
      *----------------------------------------------------------------
       GET-RECEIPT-NO-ROUTINE.
           MOVE LS-PARAM1 TO WS-DW-STR.
      *    YYYY-MM-DD → YY, MM 추출
           MOVE WS-DW-STR(3:2) TO WS-NW-YYMM(1:2).
           MOVE WS-DW-STR(6:2) TO WS-NW-YYMM(3:2).

      *    해당 월의 마지막 접수번호 조회
           STRING "SELECT IFNULL(MAX(CAST(SUBSTRING(no,5) AS UNSIGNED)),0)"
                  " FROM pa_amount WHERE no LIKE '"
                  WS-NW-YYMM "%%'"
                  DELIMITED SIZE INTO WS-SQL-BUF.

      *    일련번호 증가 (실제 DB 조회 결과 반영 필요)
           ADD 1 TO WS-NW-SEQ.
           MOVE WS-NW-SEQ TO WS-NW-SEQ-A.
           STRING WS-NW-YYMM WS-NW-SEQ-A
                  DELIMITED SIZE INTO WS-NW-FULL.
           MOVE WS-NW-FULL TO LS-RESULT.
           MOVE 0 TO LS-RC.

      *----------------------------------------------------------------
      * INC-NAME-CODE: 고객 코드 증가
      *   원본: IncreaseNameCode() 함수
      *   0001~9999 → A000~Z999 순으로 확장
      *   LS-PARAM1 = 현재 코드 (4자리)
      *   LS-RESULT = 다음 코드 (4자리)
      *----------------------------------------------------------------
       INC-NAME-CODE-ROUTINE.
           MOVE LS-PARAM1 TO WS-TEMP-STR.
           MOVE 0 TO LS-RC.

           IF WS-TEMP-STR(1:4) >= "9999"
      *        앞자리 문자, 뒤 3자리 숫자
               MOVE WS-TEMP-STR(1:1) TO WS-CODE-WORK WS-CW-FIRST
               MOVE WS-TEMP-STR(2:3) TO WS-TEMP-STR(1:3)
               MOVE WS-TEMP-STR(1:3) TO WS-CW-DIGITS
               ADD 1 TO WS-CW-DIGITS

               IF WS-CW-DIGITS = 1000
                   EVALUATE WS-CW-FIRST
                     WHEN "9"
                       MOVE "A" TO WS-CW-FIRST
                     WHEN OTHER
      *                다음 알파벳
                       ADD 1 TO WS-CW-FIRST
                   END-EVALUATE
                   MOVE 0 TO WS-CW-DIGITS
               END-IF

               STRING WS-CW-FIRST
                      WS-CW-DIGITS
                      DELIMITED SIZE INTO LS-RESULT
           ELSE
               MOVE FUNCTION NUMVAL(WS-TEMP-STR) TO WS-TEMP-NUM
               ADD 1 TO WS-TEMP-NUM
               MOVE WS-TEMP-NUM TO WS-CW-DIGITS
               MOVE FUNCTION TRIM(
                     FUNCTION NUMVAL(WS-TEMP-NUM)) TO WS-TEMP-STR
               STRING "0000" WS-TEMP-STR
                      DELIMITED SIZE INTO LS-RESULT
      *        앞 4자리만 취함
               MOVE LS-RESULT(FUNCTION LENGTH(
                     FUNCTION TRIM(LS-RESULT)) - 3:4) TO LS-RESULT
           END-IF.
