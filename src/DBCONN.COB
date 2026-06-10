      *>================================================================*
      *>  DBCONN.COB - MySQL 실제 연동 공통 모듈                         *
      *>  GnuCOBOL → mysql_wrapper.c (C 함수) CALL 방식                *
      *>                                                                *
      *>  제공 서비스:                                                   *
      *>    DB-OPEN       : 연결 (환경변수 또는 하드코딩 설정)           *
      *>    DB-CLOSE      : 연결 해제                                    *
      *>    DB-EXEC       : INSERT/UPDATE/DELETE 실행                    *
      *>    DB-SELECT-ONE : SELECT 단일 행 → 탭 구분 문자열 반환        *
      *>    DB-COUNT      : SELECT COUNT(*) 반환                        *
      *>    DB-BEGIN      : 트랜잭션 시작                                *
      *>    DB-COMMIT     : 커밋                                         *
      *>    DB-ROLLBACK   : 롤백                                         *
      *>    DB-ESCAPE     : SQL 이스케이프                               *
      *>    SPLIT-RESULT  : 탭 구분 결과 → 개별 필드 분리               *
      *>================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DBCONN.
       AUTHOR.     PhotoArt-COBOL.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "PHOTOART.CPY".

      *>-- DB 설정값 (환경변수에서 읽거나 기본값 사용)
       01  WS-CONN-CONFIG.
           05  WS-CC-HOST      PIC X(50) VALUE "localhost".
           05  WS-CC-USER      PIC X(30) VALUE "root".
           05  WS-CC-PASS      PIC X(30) VALUE SPACES.
           05  WS-CC-NAME      PIC X(30) VALUE "photoart".

      *>-- SQL 실행 버퍼
       01  WS-SQL-BUF          PIC X(4000) VALUE SPACES.
       01  WS-SQL-LEN          PIC 9(4)    VALUE 0.

      *>-- 결과 버퍼 (탭 구분 단일 행)
       01  WS-RES-BUF          PIC X(4000) VALUE SPACES.
       01  WS-RES-LEN          PIC 9(4)    VALUE 4000.

      *>-- 필드 분리 결과 (최대 30 컬럼)
       01  WS-FIELD-CNT        PIC 9(2)    VALUE 0.
       01  WS-FIELD-TABLE.
           05  WS-FIELD-ITEM   OCCURS 30 TIMES.
               10  WS-FI-VAL   PIC X(200).
               10  WS-FI-LEN   PIC 9(3).

      *>-- 공통 반환값
       01  WS-DB-FOUND         PIC 9(1)    VALUE 0.
       01  WS-DB-RC-INT        PIC S9(9)   VALUE 0.
       01  WS-DB-ROWS          PIC S9(9)   VALUE 0.
       01  WS-DB-LAST-ID       PIC S9(18)  VALUE 0.

      *>-- 임시 작업
       01  WS-IDX              PIC 9(4)    VALUE 0.
       01  WS-IDX2             PIC 9(4)    VALUE 0.
       01  WS-TEMP-STR         PIC X(200)  VALUE SPACES.
       01  WS-SPLIT-POS        PIC 9(4)    VALUE 0.
       01  WS-SPLIT-START      PIC 9(4)    VALUE 1.
       01  WS-ENV-VAL          PIC X(100)  VALUE SPACES.

      *>-- 연결 상태
       01  WS-IS-CONNECTED     PIC 9(1)    VALUE 0.

       LINKAGE SECTION.
       01  LS-FUNCTION         PIC X(20).
       01  LS-SQL              PIC X(4000).
       01  LS-RESULT           PIC X(4000).
       01  LS-RC               PIC S9(9).
       01  LS-EXTRA            PIC S9(9).

       PROCEDURE DIVISION USING LS-FUNCTION LS-SQL LS-RESULT
                                LS-RC       LS-EXTRA.

       MAIN-PARA.
           MOVE 0 TO LS-RC.
           EVALUATE LS-FUNCTION
               WHEN "DB-OPEN"
                   PERFORM DB-OPEN-ROUTINE
               WHEN "DB-CLOSE"
                   PERFORM DB-CLOSE-ROUTINE
               WHEN "DB-EXEC"
                   PERFORM DB-EXEC-ROUTINE
               WHEN "DB-SELECT-ONE"
                   PERFORM DB-SELECT-ONE-ROUTINE
               WHEN "DB-COUNT"
                   PERFORM DB-COUNT-ROUTINE
               WHEN "DB-BEGIN"
                   CALL "db_begin_transaction_" USING WS-DB-RC-INT
                   MOVE WS-DB-RC-INT TO LS-RC
               WHEN "DB-COMMIT"
                   CALL "db_commit_" USING WS-DB-RC-INT
                   MOVE WS-DB-RC-INT TO LS-RC
               WHEN "DB-ROLLBACK"
                   CALL "db_rollback_" USING WS-DB-RC-INT
                   MOVE WS-DB-RC-INT TO LS-RC
               WHEN "DB-ESCAPE"
                   PERFORM DB-ESCAPE-ROUTINE
               WHEN "SPLIT-RESULT"
                   PERFORM SPLIT-RESULT-ROUTINE
               WHEN "DB-LAST-ID"
                   CALL "db_get_last_id_"
                        USING WS-DB-LAST-ID WS-DB-RC-INT
                   MOVE WS-DB-LAST-ID TO LS-EXTRA
                   MOVE WS-DB-RC-INT  TO LS-RC
               WHEN OTHER
                   MOVE -99 TO LS-RC
                   MOVE "UNKNOWN FUNCTION" TO LS-RESULT
           END-EVALUATE.
           STOP RUN.

      *>================================================================*
      *> DB-OPEN: MySQL 연결
      *>  환경변수 PHOTOART_DB_HOST/USER/PASS/NAME 우선 사용
      *>================================================================*
       DB-OPEN-ROUTINE.
           MOVE 0 TO WS-IS-CONNECTED.

      *>    환경변수에서 설정 읽기 (GnuCOBOL ACCEPT FROM ENVIRONMENT)
           ACCEPT WS-ENV-VAL FROM ENVIRONMENT "PHOTOART_DB_HOST"
           IF WS-ENV-VAL NOT = SPACES
               MOVE WS-ENV-VAL TO WS-CC-HOST
           END-IF.
           ACCEPT WS-ENV-VAL FROM ENVIRONMENT "PHOTOART_DB_USER"
           IF WS-ENV-VAL NOT = SPACES
               MOVE WS-ENV-VAL TO WS-CC-USER
           END-IF.
           ACCEPT WS-ENV-VAL FROM ENVIRONMENT "PHOTOART_DB_PASS"
           IF WS-ENV-VAL NOT = SPACES
               MOVE WS-ENV-VAL TO WS-CC-PASS
           END-IF.
           ACCEPT WS-ENV-VAL FROM ENVIRONMENT "PHOTOART_DB_NAME"
           IF WS-ENV-VAL NOT = SPACES
               MOVE WS-ENV-VAL TO WS-CC-NAME
           END-IF.

      *>    C 래퍼 함수 호출
           CALL "db_connect_" USING
               BY REFERENCE WS-CC-HOST
               BY REFERENCE WS-CC-USER
               BY REFERENCE WS-CC-PASS
               BY REFERENCE WS-CC-NAME
               BY REFERENCE WS-DB-RC-INT
               BY VALUE     50
               BY VALUE     30
               BY VALUE     30
               BY VALUE     30.

           MOVE WS-DB-RC-INT TO LS-RC.
           IF WS-DB-RC-INT = 0
               MOVE 1 TO WS-IS-CONNECTED
               STRING "연결성공: " WS-CC-USER "@"
                      WS-CC-HOST "/" WS-CC-NAME
                      DELIMITED SIZE INTO LS-RESULT
           ELSE
               MOVE 0 TO WS-IS-CONNECTED
               MOVE "DB 연결 실패" TO LS-RESULT
           END-IF.

      *>================================================================*
      *> DB-CLOSE: 연결 해제
      *>================================================================*
       DB-CLOSE-ROUTINE.
           CALL "db_disconnect_" USING WS-DB-RC-INT.
           MOVE 0 TO WS-IS-CONNECTED.
           MOVE WS-DB-RC-INT TO LS-RC.
           MOVE "연결해제" TO LS-RESULT.

      *>================================================================*
      *> DB-EXEC: INSERT/UPDATE/DELETE 실행
      *>  LS-SQL   = SQL 문자열
      *>  LS-RC    = 0:성공, -1:실패
      *>  LS-EXTRA = 영향받은 행 수
      *>================================================================*
       DB-EXEC-ROUTINE.
           MOVE LS-SQL TO WS-SQL-BUF.
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-SQL-BUF))
                TO WS-SQL-LEN.

           CALL "db_exec_sql_" USING
               BY REFERENCE WS-SQL-BUF
               BY REFERENCE WS-SQL-LEN
               BY REFERENCE WS-DB-RC-INT
               BY REFERENCE WS-DB-ROWS.

           MOVE WS-DB-RC-INT TO LS-RC.
           MOVE WS-DB-ROWS   TO LS-EXTRA.

           IF WS-DB-RC-INT NOT = 0
               MOVE "SQL 실행 실패" TO LS-RESULT
           ELSE
               MOVE "OK" TO LS-RESULT
           END-IF.

      *>================================================================*
      *> DB-SELECT-ONE: SELECT 단일 행 조회
      *>  LS-SQL    = SELECT SQL
      *>  LS-RESULT = 탭 구분 결과 문자열
      *>  LS-EXTRA  = 1:행있음, 0:없음
      *>================================================================*
       DB-SELECT-ONE-ROUTINE.
           MOVE LS-SQL TO WS-SQL-BUF.
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-SQL-BUF))
                TO WS-SQL-LEN.
           MOVE SPACES TO WS-RES-BUF.
           MOVE 4000   TO WS-RES-LEN.

           CALL "db_query_single_" USING
               BY REFERENCE WS-SQL-BUF
               BY REFERENCE WS-SQL-LEN
               BY REFERENCE WS-RES-BUF
               BY REFERENCE WS-RES-LEN
               BY REFERENCE WS-DB-FOUND
               BY REFERENCE WS-DB-RC-INT.

           MOVE WS-DB-RC-INT  TO LS-RC.
           MOVE WS-DB-FOUND   TO LS-EXTRA.
           MOVE WS-RES-BUF    TO LS-RESULT.

      *>================================================================*
      *> DB-COUNT: COUNT 쿼리 실행
      *>  LS-EXTRA = 카운트 값
      *>================================================================*
       DB-COUNT-ROUTINE.
           MOVE LS-SQL TO WS-SQL-BUF.
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-SQL-BUF))
                TO WS-SQL-LEN.

           CALL "db_query_count_" USING
               BY REFERENCE WS-SQL-BUF
               BY REFERENCE WS-SQL-LEN
               BY REFERENCE WS-DB-ROWS
               BY REFERENCE WS-DB-RC-INT.

           MOVE WS-DB-RC-INT TO LS-RC.
           MOVE WS-DB-ROWS   TO LS-EXTRA.

      *>================================================================*
      *> DB-ESCAPE: 문자열 SQL 이스케이프
      *>  LS-SQL    = 원본 문자열
      *>  LS-RESULT = 이스케이프된 문자열
      *>================================================================*
       DB-ESCAPE-ROUTINE.
           MOVE LS-SQL TO WS-SQL-BUF.
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-SQL-BUF))
                TO WS-SQL-LEN.
           MOVE SPACES TO WS-RES-BUF.
           MOVE 4000   TO WS-RES-LEN.

           CALL "db_escape_string_" USING
               BY REFERENCE WS-SQL-BUF
               BY REFERENCE WS-SQL-LEN
               BY REFERENCE WS-RES-BUF
               BY REFERENCE WS-RES-LEN
               BY REFERENCE WS-DB-RC-INT.

           MOVE WS-DB-RC-INT TO LS-RC.
           MOVE WS-RES-BUF   TO LS-RESULT.

      *>================================================================*
      *> SPLIT-RESULT: 탭 구분 결과 문자열 → 개별 필드 분리
      *>  LS-SQL    = 탭 구분 문자열 (DB-SELECT-ONE 결과)
      *>  LS-EXTRA  = 분리된 필드 수
      *>
      *>  사용 후 WS-FIELD-TABLE 에서 WS-FI-VAL(n) 으로 접근
      *>================================================================*
       SPLIT-RESULT-ROUTINE.
           MOVE LS-SQL TO WS-RES-BUF.
           MOVE 0 TO WS-FIELD-CNT.
           MOVE 1 TO WS-SPLIT-START.

      *>    초기화
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 30
               MOVE SPACES TO WS-FI-VAL(WS-IDX)
               MOVE 0      TO WS-FI-LEN(WS-IDX)
           END-PERFORM.

      *>    탭(\t = X'09') 기준으로 분리
           MOVE 1 TO WS-FIELD-CNT.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 4000
                  OR WS-RES-BUF(WS-IDX:1) = SPACES

               IF WS-RES-BUF(WS-IDX:1) = X"09"
      *>            탭 발견: 현재 필드 종료
                   COMPUTE WS-IDX2 = WS-IDX - WS-SPLIT-START
                   IF WS-IDX2 > 0 AND WS-IDX2 <= 200
                       MOVE WS-RES-BUF(WS-SPLIT-START:WS-IDX2)
                            TO WS-FI-VAL(WS-FIELD-CNT)
                       MOVE WS-IDX2
                            TO WS-FI-LEN(WS-FIELD-CNT)
                   END-IF
                   ADD 1 TO WS-FIELD-CNT
                   COMPUTE WS-SPLIT-START = WS-IDX + 1
                   IF WS-FIELD-CNT > 30
                       EXIT PERFORM
                   END-IF
               END-IF
           END-PERFORM.

      *>    마지막 필드 처리
           COMPUTE WS-IDX2 = WS-IDX - WS-SPLIT-START.
           IF WS-IDX2 > 0 AND WS-IDX2 <= 200
               MOVE WS-RES-BUF(WS-SPLIT-START:WS-IDX2)
                    TO WS-FI-VAL(WS-FIELD-CNT)
               MOVE WS-IDX2 TO WS-FI-LEN(WS-FIELD-CNT)
           ELSE
               IF WS-FIELD-CNT > 1
                   SUBTRACT 1 FROM WS-FIELD-CNT
               END-IF
           END-IF.

           MOVE WS-FIELD-CNT TO LS-EXTRA.
           MOVE 0            TO LS-RC.
