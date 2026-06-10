/*==============================================================
 *  mysql_wrapper.c
 *  GnuCOBOL ↔ MySQL 인터페이스 C 래퍼
 *
 *  GnuCOBOL에서 CALL "mysql_exec_sql" 등으로 호출
 *  컴파일: gcc -shared -fPIC -o libphotoart_db.so mysql_wrapper.c \
 *          $(mysql_config --cflags --libs)
 *==============================================================*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <mysql/mysql.h>

/* GnuCOBOL 문자열 구조체 */
typedef struct {
    int    size;
    char  *data;
} cob_field_str;

static MYSQL *g_conn = NULL;

/*--------------------------------------------------------------
 * db_connect : MySQL 연결
 *   host, user, pass, dbname (각 50/30/30/30바이트 COBOL 문자열)
 *   rc_out : 0=성공, -1=실패
 *--------------------------------------------------------------*/
void db_connect_(char *host, char *user, char *pass,
                 char *dbname, int *rc_out,
                 int h_len, int u_len, int p_len, int d_len)
{
    char c_host[64]  = {0};
    char c_user[32]  = {0};
    char c_pass[32]  = {0};
    char c_db[32]    = {0};

    /* COBOL 고정 길이 문자열 → C 문자열 변환 (우측 공백 제거) */
    int i;
    for (i = h_len - 1; i >= 0 && host[i] == ' '; i--);
    strncpy(c_host, host, i + 1);

    for (i = u_len - 1; i >= 0 && user[i] == ' '; i--);
    strncpy(c_user, user, i + 1);

    for (i = p_len - 1; i >= 0 && pass[i] == ' '; i--);
    strncpy(c_pass, pass, i + 1);

    for (i = d_len - 1; i >= 0 && dbname[i] == ' '; i--);
    strncpy(c_db, dbname, i + 1);

    if (g_conn) {
        mysql_close(g_conn);
        g_conn = NULL;
    }

    g_conn = mysql_init(NULL);
    if (!g_conn) {
        fprintf(stderr, "[DB] mysql_init 실패\n");
        *rc_out = -1;
        return;
    }

    /* UTF-8 한국어 처리 */
    mysql_options(g_conn, MYSQL_SET_CHARSET_NAME, "utf8mb4");

    if (!mysql_real_connect(g_conn, c_host, c_user, c_pass,
                            c_db, 3306, NULL, 0)) {
        fprintf(stderr, "[DB] 연결 실패: %s\n", mysql_error(g_conn));
        mysql_close(g_conn);
        g_conn = NULL;
        *rc_out = -1;
        return;
    }

    printf("[DB] MySQL 연결 성공: %s@%s/%s\n", c_user, c_host, c_db);
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_disconnect : MySQL 연결 해제
 *--------------------------------------------------------------*/
void db_disconnect_(int *rc_out)
{
    if (g_conn) {
        mysql_close(g_conn);
        g_conn = NULL;
    }
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_exec_sql : SELECT 이외 SQL 실행 (INSERT/UPDATE/DELETE)
 *   sql_in   : SQL 문자열 (COBOL PIC X(2000))
 *   sql_len  : SQL 길이
 *   rc_out   : 0=성공, -1=실패
 *   rows_out : 영향받은 행 수
 *--------------------------------------------------------------*/
void db_exec_sql_(char *sql_in, int *sql_len,
                  int *rc_out, int *rows_out)
{
    char sql[4096] = {0};
    int  i;

    if (!g_conn) {
        fprintf(stderr, "[DB] 연결되지 않음\n");
        *rc_out = -1;
        return;
    }

    /* 우측 공백 제거 */
    for (i = *sql_len - 1; i >= 0 && sql_in[i] == ' '; i--);
    strncpy(sql, sql_in, i + 1);

    if (mysql_query(g_conn, sql)) {
        fprintf(stderr, "[DB] SQL 실패: %s\n[SQL] %s\n",
                mysql_error(g_conn), sql);
        *rc_out = -1;
        *rows_out = 0;
        return;
    }

    *rows_out = (int)mysql_affected_rows(g_conn);
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_query_single : SELECT 결과 단일 행 반환
 *   sql_in      : SQL 문자열
 *   result_out  : 결과 문자열 (탭 구분, PIC X(2000))
 *   found_out   : 0=없음, 1=있음
 *--------------------------------------------------------------*/
void db_query_single_(char *sql_in, int *sql_len,
                      char *result_out, int *res_len,
                      int *found_out, int *rc_out)
{
    MYSQL_RES *res;
    MYSQL_ROW  row;
    MYSQL_FIELD *fields;
    char sql[4096] = {0};
    int  i, num_fields, total_len = 0;

    if (!g_conn) { *rc_out = -1; *found_out = 0; return; }

    for (i = *sql_len - 1; i >= 0 && sql_in[i] == ' '; i--);
    strncpy(sql, sql_in, i + 1);

    if (mysql_query(g_conn, sql)) {
        fprintf(stderr, "[DB] 쿼리 실패: %s\n", mysql_error(g_conn));
        *rc_out = -1; *found_out = 0;
        return;
    }

    res = mysql_store_result(g_conn);
    if (!res) { *rc_out = -1; *found_out = 0; return; }

    num_fields = mysql_num_fields(res);

    /* 결과 버퍼 초기화 (공백 채움) */
    memset(result_out, ' ', *res_len);

    row = mysql_fetch_row(res);
    if (!row) {
        *found_out = 0;
        mysql_free_result(res);
        *rc_out = 0;
        return;
    }

    /* 컬럼값을 탭(\t)으로 구분하여 result_out에 채움 */
    total_len = 0;
    for (i = 0; i < num_fields && total_len < *res_len - 1; i++) {
        if (i > 0 && total_len < *res_len - 1) {
            result_out[total_len++] = '\t';
        }
        if (row[i]) {
            int flen = strlen(row[i]);
            if (total_len + flen > *res_len - 1)
                flen = *res_len - 1 - total_len;
            memcpy(result_out + total_len, row[i], flen);
            total_len += flen;
        }
    }

    *found_out = 1;
    mysql_free_result(res);
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_query_count : SELECT COUNT(*) 결과 반환
 *--------------------------------------------------------------*/
void db_query_count_(char *sql_in, int *sql_len,
                     int *count_out, int *rc_out)
{
    MYSQL_RES *res;
    MYSQL_ROW  row;
    char sql[4096] = {0};
    int  i;

    if (!g_conn) { *rc_out = -1; *count_out = 0; return; }

    for (i = *sql_len - 1; i >= 0 && sql_in[i] == ' '; i--);
    strncpy(sql, sql_in, i + 1);

    if (mysql_query(g_conn, sql)) {
        *rc_out = -1; *count_out = 0; return;
    }

    res = mysql_store_result(g_conn);
    if (!res) { *rc_out = -1; *count_out = 0; return; }

    row = mysql_fetch_row(res);
    *count_out = row && row[0] ? atoi(row[0]) : 0;
    mysql_free_result(res);
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_get_last_insert_id : 마지막 AUTO_INCREMENT ID 반환
 *--------------------------------------------------------------*/
void db_get_last_id_(long long *id_out, int *rc_out)
{
    if (!g_conn) { *rc_out = -1; *id_out = 0; return; }
    *id_out = (long long)mysql_insert_id(g_conn);
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_escape_string : SQL Injection 방지용 문자열 이스케이프
 *--------------------------------------------------------------*/
void db_escape_string_(char *in_str, int *in_len,
                       char *out_str, int *out_len,
                       int *rc_out)
{
    char tmp[4096] = {0};
    int  i;

    if (!g_conn) { *rc_out = -1; return; }

    for (i = *in_len - 1; i >= 0 && in_str[i] == ' '; i--);
    strncpy(tmp, in_str, i + 1);

    char escaped[8192] = {0};
    mysql_real_escape_string(g_conn, escaped, tmp, strlen(tmp));

    memset(out_str, ' ', *out_len);
    int elen = strlen(escaped);
    if (elen > *out_len) elen = *out_len;
    memcpy(out_str, escaped, elen);
    *rc_out = 0;
}

/*--------------------------------------------------------------
 * db_begin_transaction / commit / rollback
 *--------------------------------------------------------------*/
void db_begin_transaction_(int *rc_out) {
    if (!g_conn) { *rc_out = -1; return; }
    *rc_out = mysql_query(g_conn, "START TRANSACTION") ? -1 : 0;
}

void db_commit_(int *rc_out) {
    if (!g_conn) { *rc_out = -1; return; }
    *rc_out = mysql_query(g_conn, "COMMIT") ? -1 : 0;
}

void db_rollback_(int *rc_out) {
    if (!g_conn) { *rc_out = -1; return; }
    *rc_out = mysql_query(g_conn, "ROLLBACK") ? -1 : 0;
}
