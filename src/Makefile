#==============================================================
#  Makefile - PhotoArt GnuCOBOL + MySQL 빌드 시스템
#
#  사용법:
#    make all        - 전체 빌드
#    make db-setup   - MySQL 스키마 생성
#    make clean      - 중간 파일 삭제
#    make install    - 실행 파일 설치
#    make run        - 시스템 실행
#
#  의존성:
#    sudo apt install gnucobol libmysqlclient-dev
#==============================================================

#--------------------------------------------------------------
# 컴파일러 및 옵션
#--------------------------------------------------------------
CC       = gcc
COBC     = cobc
CFLAGS   = -Wall -fPIC $(shell mysql_config --cflags)
LDFLAGS  = $(shell mysql_config --libs) -lcob
COBFLAGS = -x -free -Wall
COBLIB   = -dynamic

#--------------------------------------------------------------
# 경로 설정
#--------------------------------------------------------------
SRCDIR   = src
INCDIR   = include
SQLDIR   = sql
OUTDIR   = bin
OBJDIR   = obj

#--------------------------------------------------------------
# MySQL 접속 설정 (환경변수 또는 여기 직접 입력)
#--------------------------------------------------------------
DB_HOST  ?= localhost
DB_USER  ?= root
DB_PASS  ?=
DB_NAME  ?= photoart

#--------------------------------------------------------------
# 소스 파일 목록
#--------------------------------------------------------------
C_SRCS   = $(SRCDIR)/mysql_wrapper.c

COB_MODS = \
    $(SRCDIR)/DBUTIL.COB   \
    $(SRCDIR)/UFUNC.COB    \
    $(SRCDIR)/CALENDAR.COB \
    $(SRCDIR)/RECEV.COB    \
    $(SRCDIR)/CODEMAN.COB  \
    $(SRCDIR)/PERSON.COB   \
    $(SRCDIR)/CUST_IN.COB  \
    $(SRCDIR)/CUST_OUT.COB \
    $(SRCDIR)/DPIN.COB     \
    $(SRCDIR)/DPOUT.COB    \
    $(SRCDIR)/PAYTODP.COB  \
    $(SRCDIR)/V_CUSTIN.COB \
    $(SRCDIR)/V_INQUIRIES.COB \
    $(SRCDIR)/F_MODI.COB

COB_MAIN = $(SRCDIR)/PA.COB

#--------------------------------------------------------------
# 오브젝트 파일
#--------------------------------------------------------------
C_OBJS   = $(OBJDIR)/mysql_wrapper.o
COB_OBJS = $(patsubst $(SRCDIR)/%.COB, $(OBJDIR)/%.o, $(COB_MODS))

#--------------------------------------------------------------
# 기본 타겟
#--------------------------------------------------------------
.PHONY: all clean install run db-setup db-check help

all: dirs $(OUTDIR)/photoart
	@echo ""
	@echo "  ========================================="
	@echo "  PhotoArt 빌드 완료: $(OUTDIR)/photoart"
	@echo "  ========================================="

#--------------------------------------------------------------
# 디렉토리 생성
#--------------------------------------------------------------
dirs:
	@mkdir -p $(OUTDIR) $(OBJDIR) backup

#--------------------------------------------------------------
# C 래퍼 컴파일
#--------------------------------------------------------------
$(OBJDIR)/mysql_wrapper.o: $(SRCDIR)/mysql_wrapper.c
	@echo "  [CC] $<"
	$(CC) $(CFLAGS) -c $< -o $@

#--------------------------------------------------------------
# GnuCOBOL 모듈 컴파일 (공유 오브젝트)
#--------------------------------------------------------------
$(OBJDIR)/%.o: $(SRCDIR)/%.COB
	@echo "  [COBC] $<"
	$(COBC) -m -free \
	        -I $(INCDIR) \
	        -o $@ $<

#--------------------------------------------------------------
# 최종 실행 파일 링크
#--------------------------------------------------------------
$(OUTDIR)/photoart: $(C_OBJS) $(COB_OBJS) $(COB_MAIN)
	@echo "  [LINK] photoart"
	$(COBC) $(COBFLAGS) \
	        -I $(INCDIR) \
	        $(COB_MAIN) \
	        $(COB_OBJS) \
	        $(C_OBJS) \
	        $(LDFLAGS) \
	        -o $@
	@echo "  [DONE] $(OUTDIR)/photoart"

#--------------------------------------------------------------
# MySQL 스키마 설정
#--------------------------------------------------------------
db-setup:
	@echo "  MySQL 스키마 생성 중..."
	mysql -h $(DB_HOST) -u $(DB_USER) \
	      $(if $(DB_PASS),-p$(DB_PASS)) \
	      < $(SQLDIR)/schema.sql
	@echo "  스키마 생성 완료."

db-check:
	@echo "  DB 연결 테스트..."
	mysql -h $(DB_HOST) -u $(DB_USER) \
	      $(if $(DB_PASS),-p$(DB_PASS)) \
	      -e "USE $(DB_NAME); SHOW TABLES;" 2>&1

#--------------------------------------------------------------
# 실행
#--------------------------------------------------------------
run: all
	@echo "  PhotoArt 시작..."
	@export PHOTOART_DB_HOST=$(DB_HOST) && \
	 export PHOTOART_DB_USER=$(DB_USER) && \
	 export PHOTOART_DB_PASS=$(DB_PASS) && \
	 export PHOTOART_DB_NAME=$(DB_NAME) && \
	 $(OUTDIR)/photoart

#--------------------------------------------------------------
# 정리
#--------------------------------------------------------------
clean:
	rm -f $(OBJDIR)/*.o
	rm -f $(OUTDIR)/photoart
	@echo "  정리 완료."

distclean: clean
	rm -rf $(OBJDIR) $(OUTDIR)

#--------------------------------------------------------------
# 설치 (선택)
#--------------------------------------------------------------
install: all
	install -m 755 $(OUTDIR)/photoart /usr/local/bin/photoart
	@echo "  설치 완료: /usr/local/bin/photoart"

#--------------------------------------------------------------
# 도움말
#--------------------------------------------------------------
help:
	@echo ""
	@echo "  PhotoArt GnuCOBOL + MySQL 빌드 시스템"
	@echo ""
	@echo "  타겟:"
	@echo "    all        전체 빌드"
	@echo "    db-setup   MySQL 스키마 생성 (최초 1회)"
	@echo "    db-check   DB 연결 테스트"
	@echo "    run        빌드 후 실행"
	@echo "    clean      중간 파일 삭제"
	@echo "    install    /usr/local/bin에 설치"
	@echo ""
	@echo "  환경변수:"
	@echo "    DB_HOST    MySQL 호스트 (기본: localhost)"
	@echo "    DB_USER    MySQL 사용자 (기본: root)"
	@echo "    DB_PASS    MySQL 비밀번호 (기본: 없음)"
	@echo "    DB_NAME    데이터베이스명 (기본: photoart)"
	@echo ""
	@echo "  예시:"
	@echo "    make db-setup DB_USER=photoart DB_PASS=1234"
	@echo "    make run DB_USER=photoart DB_PASS=1234"
