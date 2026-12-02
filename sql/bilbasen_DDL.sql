CREATE DATABASE IF NOT EXISTS bilbasen;
USE bilbasen;

-- Forhandlere ======================================================
CREATE TABLE IF NOT EXISTS forhandler (
  forhandler_id   VARCHAR(36) PRIMARY KEY,
  lokation        VARCHAR(100)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;

-- Biler ============================================================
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
  sold                TINYINT(1) DEFAULT 0,
  sidst_set           DATETIME,             -- sidste kørsel, hvor bilen var på Bilbasen
  FOREIGN KEY (forhandler_id) REFERENCES forhandler(forhandler_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;

-- Priser ======================================================
-- Ny række kun når bilen er ny, eller prisen har ændret sig
CREATE TABLE IF NOT EXISTS pris (
  pris_id         INT AUTO_INCREMENT PRIMARY KEY,
  bil_id          VARCHAR(10) NOT NULL,
  pris            INT,
  scrapedate      DATETIME,
  FOREIGN KEY (bil_id) REFERENCES bil(bil_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;

