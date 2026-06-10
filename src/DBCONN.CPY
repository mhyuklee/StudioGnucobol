      *>================================================================*
      *>  DBCONN.CPY - DBCONN 모듈 호출을 위한 공통 복사책              *
      *>  각 모듈에서 COPY "DBCONN.CPY" 하여 사용                       *
      *>================================================================*

      *>-- DBCONN 호출용 연결 변수
       01  DB-FUNC             PIC X(20)   VALUE SPACES.
       01  DB-SQL              PIC X(4000) VALUE SPACES.
       01  DB-RESULT           PIC X(4000) VALUE SPACES.
       01  DB-RC               PIC S9(9)   VALUE 0.
       01  DB-EXTRA            PIC S9(9)   VALUE 0.

      *>-- 필드 분리 결과 테이블 (SPLIT-RESULT 후 사용)
       01  DB-FIELDS.
           05  DB-FIELD        OCCURS 30 TIMES PIC X(200).

      *>================================================================*
      *>  매크로성 PERFORM 이름 (각 모듈에서 재정의 가능)
      *>================================================================*

      *>-- DB-EXEC-SQL: INSERT/UPDATE/DELETE
      *>   호출 전: DB-SQL에 SQL 설정
      *>   호출 후: DB-RC 확인 (0=성공)
      *>----------------------------------------------------------------
      *>  PERFORM DB-EXEC-SQL
      *>
       DB-EXEC-SQL.
           MOVE "DB-EXEC" TO DB-FUNC.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.
           IF DB-RC NOT = 0
               DISPLAY "  [DB오류] " DB-RESULT(1:60)
           END-IF.

      *>-- DB-SELECT-1ROW: 단일 행 SELECT
      *>   호출 전: DB-SQL에 SELECT SQL 설정
      *>   호출 후: DB-EXTRA=1이면 DB-RESULT에 탭 구분 결과
      *>            이후 PERFORM DB-SPLIT 으로 필드 분리
      *>----------------------------------------------------------------
       DB-SELECT-1ROW.
           MOVE "DB-SELECT-ONE" TO DB-FUNC.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.

      *>-- DB-SPLIT: 탭 구분 결과를 DB-FIELD(n)으로 분리
      *>----------------------------------------------------------------
       DB-SPLIT.
           MOVE "SPLIT-RESULT" TO DB-FUNC.
           MOVE DB-RESULT TO DB-SQL.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.
      *>    분리 후 WS-FIELD-TABLE을 DB-FIELDS에 복사하는 로직은
      *>    각 모듈에서 직접 WS-FI-VAL(n) 참조

      *>-- DB-COUNT-SQL: COUNT 조회
      *>   호출 후: DB-EXTRA = 카운트 값
      *>----------------------------------------------------------------
       DB-COUNT-SQL.
           MOVE "DB-COUNT" TO DB-FUNC.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.

      *>-- DB-BEGIN-TX: 트랜잭션 시작
      *>----------------------------------------------------------------
       DB-BEGIN-TX.
           MOVE "DB-BEGIN" TO DB-FUNC.
           MOVE SPACES TO DB-SQL.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.

      *>-- DB-COMMIT-TX: 커밋
      *>----------------------------------------------------------------
       DB-COMMIT-TX.
           MOVE "DB-COMMIT" TO DB-FUNC.
           MOVE SPACES TO DB-SQL.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.

      *>-- DB-ROLLBACK-TX: 롤백
      *>----------------------------------------------------------------
       DB-ROLLBACK-TX.
           MOVE "DB-ROLLBACK" TO DB-FUNC.
           MOVE SPACES TO DB-SQL.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.

      *>-- DB-ESCAPE-STR: SQL 이스케이프
      *>   호출 전: DB-SQL에 원본 문자열
      *>   호출 후: DB-RESULT에 이스케이프된 문자열
      *>----------------------------------------------------------------
       DB-ESCAPE-STR.
           MOVE "DB-ESCAPE" TO DB-FUNC.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.

      *>-- DB-LAST-INSERT-ID: 마지막 AUTO_INCREMENT ID 조회
      *>   호출 후: DB-EXTRA에 ID 값
      *>----------------------------------------------------------------
       DB-LAST-INSERT-ID.
           MOVE "DB-LAST-ID" TO DB-FUNC.
           MOVE SPACES TO DB-SQL.
           CALL "DBCONN" USING DB-FUNC DB-SQL DB-RESULT
                               DB-RC   DB-EXTRA.
