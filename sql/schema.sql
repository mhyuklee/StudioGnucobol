-- ============================================================
--  PhotoArt 사진관 관리 시스템 - MySQL 스키마
--  원본: Clipper/Xbase DBF 파일들을 MySQL로 변환
--  변환 대상 DBF:
--    PERSON   → person        (고객 정보)
--    PAAMT    → pa_amount     (접수 금액)
--    PAQTY    → pa_quantity   (접수 수량/작업내역)
--    ORDER    → order_code    (작업 코드)
--    PSIZE    → size_code     (규격 코드)
--    PRICE    → price_code    (단가 코드)
--    DPSHOP   → dp_shop       (현상소 코드)
--    DPINOUT  → dp_inout      (현상소 접수/출고)
--    CASHCODE → cash_code     (현금 입출 코드)
--    ZIPCODE  → zip_code      (우편번호)
--    CREDIT   → credit        (미수금)
-- ============================================================

CREATE DATABASE IF NOT EXISTS photoart
  CHARACTER SET utf8mb4
  COLLATE utf8mb4_unicode_ci;

USE photoart;

-- ------------------------------------------------------------
-- 1. 고객 정보 (원본: PERSON.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS person (
    code        CHAR(4)      NOT NULL,           -- 고객 코드 (0001~9999, A000~Z999)
    name        VARCHAR(20)  NOT NULL DEFAULT '', -- 고객 성명
    phone       VARCHAR(12)  NOT NULL DEFAULT '', -- 주 전화 (지역코드4 + 번호8)
    job         VARCHAR(20)  NOT NULL DEFAULT '', -- 직업
    sex         TINYINT(1)   NOT NULL DEFAULT 1,  -- 성별 (1=남, 0=여)
    birthday    DATE             NULL,            -- 생년월일
    sun_moon    TINYINT(1)   NOT NULL DEFAULT 1,  -- 양음력 (1=양, 0=음)
    h_zip       CHAR(6)      NOT NULL DEFAULT '', -- 자택 우편번호
    h_address1  VARCHAR(30)  NOT NULL DEFAULT '', -- 자택 주소1
    h_address2  VARCHAR(40)  NOT NULL DEFAULT '', -- 자택 주소2
    h_tel       VARCHAR(12)  NOT NULL DEFAULT '', -- 자택 전화
    w_zip       CHAR(6)      NOT NULL DEFAULT '', -- 직장 우편번호
    w_address1  VARCHAR(30)  NOT NULL DEFAULT '', -- 직장 주소1
    w_address2  VARCHAR(40)  NOT NULL DEFAULT '', -- 직장 주소2
    w_tel       VARCHAR(12)  NOT NULL DEFAULT '', -- 직장 전화
    t_amount    DECIMAL(12,0) NOT NULL DEFAULT 0, -- 총 거래액
    debt        DECIMAL(12,0) NOT NULL DEFAULT 0, -- 미수금
    last_deal   DATE             NULL,            -- 최종 거래일
    memo        TEXT             NULL,            -- 메모
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,  -- 논리삭제
    PRIMARY KEY (code),
    INDEX idx_name (name)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 2. 작업 코드 (원본: ORDER.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS order_code (
    code        CHAR(3)      NOT NULL,           -- 작업 코드 (예: 1, 2, 3...)
    descript    VARCHAR(16)  NOT NULL DEFAULT '', -- 작업 설명
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (code)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- 기본 작업 코드 데이터
INSERT IGNORE INTO order_code (code, descript) VALUES
('1  ', '촬영            '),
('2  ', '현상            '),
('3  ', '인화            '),
('4  ', '듀프            '),
('5  ', '필름판매        ');

-- ------------------------------------------------------------
-- 3. 규격 코드 (원본: PSIZE.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS size_code (
    code        CHAR(2)      NOT NULL,           -- 규격 코드
    size_name   VARCHAR(8)   NOT NULL DEFAULT '', -- 규격 설명
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (code)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 4. 단가 코드 (원본: PRICE.DBF)
-- 복합키: 작업코드(3) + 규격코드(2) = 5자리
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS price_code (
    code        CHAR(5)      NOT NULL,           -- 작업코드+규격코드
    dpprice1    DECIMAL(10,0) NOT NULL DEFAULT 0,
    cprice1     DECIMAL(10,0) NOT NULL DEFAULT 0,
    dpprice2    DECIMAL(10,0) NOT NULL DEFAULT 0,
    cprice2     DECIMAL(10,0) NOT NULL DEFAULT 0,
    dpprice3    DECIMAL(10,0) NOT NULL DEFAULT 0,
    cprice3     DECIMAL(10,0) NOT NULL DEFAULT 0,
    dpprice4    DECIMAL(10,0) NOT NULL DEFAULT 0,
    cprice4     DECIMAL(10,0) NOT NULL DEFAULT 0,
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (code)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 5. 현상소 코드 (원본: DPSHOP.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS dp_shop (
    code        CHAR(2)      NOT NULL,           -- 현상소 코드
    name        VARCHAR(20)  NOT NULL DEFAULT '', -- 현상소 명
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (code)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 6. 현금 입출 코드 (원본: CASHCODE.DBF)
--    01~50: 수입, 51~99: 지출
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS cash_code (
    code        CHAR(2)      NOT NULL,
    descript    VARCHAR(20)  NOT NULL DEFAULT '',
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (code)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 7. 우편번호 (원본: ZIPCODE.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS zip_code (
    zipcode     CHAR(7)      NOT NULL,           -- XXX-XXX 형식
    address     VARCHAR(40)  NOT NULL DEFAULT '',
    PRIMARY KEY (zipcode),
    INDEX idx_address (address(20))
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 8. 접수 금액 (원본: PAAMT.DBF)
--    접수번호 형식: YYMM + 4자리 일련번호 (예: 150100001)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS pa_amount (
    no          CHAR(8)      NOT NULL,           -- 접수번호 (YYMM0001)
    name        VARCHAR(20)  NOT NULL DEFAULT '', -- 고객 성명
    namecode    CHAR(4)      NOT NULL DEFAULT '', -- 고객 코드
    tel         VARCHAR(12)  NOT NULL DEFAULT '', -- 전화번호
    f_disc      DECIMAL(12,0) NOT NULL DEFAULT 0, -- 할인액
    total       DECIMAL(12,0) NOT NULL DEFAULT 0, -- 실제 합계
    payadvance  DECIMAL(12,0) NOT NULL DEFAULT 0, -- 선금
    date_in     DATE             NULL,            -- 접수일
    promise     DATE             NULL,            -- 약속일(찾아가는 날)
    time_in     CHAR(8)      NOT NULL DEFAULT '', -- 접수시간
    p_time      CHAR(8)      NOT NULL DEFAULT '', -- 예약시간 (HH:MM:SS)
    all_pay     TINYINT(1)   NOT NULL DEFAULT 0,  -- 완불여부
    all_out     TINYINT(1)   NOT NULL DEFAULT 0,  -- 완출여부
    memo        TEXT             NULL,            -- 메모
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (no),
    INDEX idx_date_in (date_in),
    INDEX idx_namecode (namecode),
    INDEX idx_name (name)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 9. 접수 수량/작업내역 (원본: PAQTY.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS pa_quantity (
    id          BIGINT       NOT NULL AUTO_INCREMENT,
    no          CHAR(8)      NOT NULL,           -- 접수번호 (pa_amount.no)
    envno       SMALLINT     NOT NULL DEFAULT 0, -- 봉투 번호
    seq_no      SMALLINT     NOT NULL DEFAULT 0, -- 작업 일련번호
    ordercode   CHAR(3)      NOT NULL DEFAULT '', -- 주문 코드
    roll        SMALLINT     NOT NULL DEFAULT 0, -- 롤 수
    sizecode    CHAR(2)      NOT NULL DEFAULT '', -- 규격 코드
    size_name   VARCHAR(9)   NOT NULL DEFAULT '', -- 예외 규격명
    unitprice   DECIMAL(10,0) NOT NULL DEFAULT 0, -- 단가
    qty         SMALLINT     NOT NULL DEFAULT 0, -- 수량
    amount      DECIMAL(12,0) NOT NULL DEFAULT 0, -- 소계
    date_in     DATE             NULL,            -- 접수일
    p_out       SMALLINT     NOT NULL DEFAULT 0, -- 출고량
    date_out    DATE             NULL,            -- 출고일
    dpcode      CHAR(2)      NOT NULL DEFAULT '', -- 현상소 코드
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (id),
    INDEX idx_no (no),
    INDEX idx_date_in (date_in),
    INDEX idx_dpcode (dpcode)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 10. 현상소 접수/출고 (원본: DPINOUT.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS dp_inout (
    id          BIGINT       NOT NULL AUTO_INCREMENT,
    dp_code     CHAR(2)      NOT NULL DEFAULT '', -- 현상소 코드
    rec_no      CHAR(8)      NOT NULL DEFAULT '', -- 고객 접수번호
    to_be       SMALLINT     NOT NULL DEFAULT 0, -- 봉투 번호
    dp_rec_no   CHAR(6)      NOT NULL DEFAULT '', -- 현상소 접수번호
    ordercode   CHAR(3)      NOT NULL DEFAULT '', -- 작업 코드
    sizecode    CHAR(2)      NOT NULL DEFAULT '', -- 규격 코드
    qty         SMALLINT     NOT NULL DEFAULT 0, -- 접수량
    p_out       SMALLINT     NOT NULL DEFAULT 0, -- 출고량
    prev_out    SMALLINT     NOT NULL DEFAULT 0, -- 기 출고량
    date_in     DATE             NULL,           -- 접수일
    date_out    DATE             NULL,           -- 출고일
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (id),
    INDEX idx_dp_code (dp_code),
    INDEX idx_date_in (date_in),
    INDEX idx_rec_no (rec_no)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 11. 미수금 (원본: CREDIT.DBF)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS credit (
    id          BIGINT       NOT NULL AUTO_INCREMENT,
    namecode    CHAR(4)      NOT NULL DEFAULT '', -- 고객 코드
    name        VARCHAR(20)  NOT NULL DEFAULT '', -- 고객명
    deal_date   DATE             NULL,            -- 거래일
    amount      DECIMAL(12,0) NOT NULL DEFAULT 0, -- 거래액 (양수=입금, 음수=미수발생)
    remain      DECIMAL(12,0) NOT NULL DEFAULT 0, -- 잔액
    memo        VARCHAR(40)  NOT NULL DEFAULT '', -- 메모
    deleted     TINYINT(1)   NOT NULL DEFAULT 0,
    PRIMARY KEY (id),
    UNIQUE INDEX idx_namecode_date (namecode, deal_date),
    INDEX idx_namecode (namecode),
    INDEX idx_deal_date (deal_date)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ------------------------------------------------------------
-- 12. 시스템 설정 (접수번호 관리 등)
-- ------------------------------------------------------------
CREATE TABLE IF NOT EXISTS sys_config (
    config_key  VARCHAR(30)  NOT NULL,
    config_val  VARCHAR(100) NOT NULL DEFAULT '',
    PRIMARY KEY (config_key)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

INSERT IGNORE INTO sys_config VALUES ('owner_code', '0001');
INSERT IGNORE INTO sys_config VALUES ('owner_name', '');
INSERT IGNORE INTO sys_config VALUES ('last_receipt_no', '');
