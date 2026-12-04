CREATE DATABASE IF NOT EXISTS bilbasen;
USE bilbasen;

-- Forhandlere ======================================================
CREATE TABLE IF NOT EXISTS forhandler (
  forhandler_id   VARCHAR(36) PRIMARY KEY,
  lokation        VARCHAR(100)
);

-- Biler ============================================================
-- Skrives kun første gang bilen ses. Rækkerne ændres ikke bagefter
CREATE TABLE IF NOT EXISTS bil (
  bil_id              VARCHAR(10) PRIMARY KEY,
  forhandler_id       VARCHAR(36),          -- må være NULL: ikke alle biler har et forhandlerlogo
  soegning            VARCHAR(50),          -- fx 'VW el' eller 'Fiat el'
  model               VARCHAR(100),
  registrerings_år    INT,
  kørte_km            INT,
  drivmiddel          VARCHAR(20),
  rækkevidde          INT,
  link                VARCHAR(255),
  FOREIGN KEY (forhandler_id) REFERENCES forhandler(forhandler_id)
);

-- Priser ===========================================================
-- Ny række når bilen er ny, prisen har ændret sig, bilen er solgt,
-- eller en solgt bil er kommet til salg igen. Gamle rækker ændres aldrig
CREATE TABLE IF NOT EXISTS pris (
  pris_id         INT AUTO_INCREMENT PRIMARY KEY,
  bil_id          VARCHAR(10) NOT NULL,
  pris            INT,
  sold            TINYINT(1) DEFAULT 0,     -- 1 = bilen var væk fra søgningen ved denne kørsel
  scrapedate      DATETIME,
  FOREIGN KEY (bil_id) REFERENCES bil(bil_id)
);
