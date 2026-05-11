# ============================================================
# Shiny App - ระบบแนะนำรายวิชา GEN
# ใช้โมเดลจาก BigCode.R (gen, grade, score, expect models)
# ต้องรัน build_models.R ก่อน เพื่อสร้างไฟล์ .rds
# ============================================================

library(shiny)
library(randomForest)
library(ggplot2)
library(dplyr)
library(base64enc)

# -------- ฟังก์ชันโหลดรูปเป็น data URI (อ่านจาก www/ ใน runtime) --------
img_uri <- function(filename) {
  # ใช้ path ของ app.R เป็น reference แทน getwd()
  # ซึ่งอาจไม่ตรงกับที่ app.R อยู่เมื่อรันจาก RStudio หรือ Rscript
  app_dir <- tryCatch(
    dirname(rstudioapi::getSourceEditorContext()$path),  # RStudio
    error = function(e) {
      tryCatch(
        dirname(sys.frame(1)$ofile),                     # Rscript
        error = function(e2) getwd()                     # fallback
      )
    }
  )
  path <- file.path(app_dir, "www", filename)
  
  # ถ้าหา path จาก app.R ไม่ได้ ลอง getwd() เผื่อบางกรณี
  if (!file.exists(path)) {
    path <- file.path(getwd(), "www", filename)
  }
  
  if (!file.exists(path)) {
    warning(paste("Image not found:", path))
    return("")
  }
  ext  <- tolower(tools::file_ext(filename))
  mime <- switch(ext,
                 "jpg"  = "image/jpeg",
                 "jpeg" = "image/jpeg",
                 "png"  = "image/png",
                 "gif"  = "image/gif",
                 "image/jpeg"
  )
  paste0("data:", mime, ";base64,", base64enc::base64encode(path))
}

# -------- โหลดรูปภาพ About Us (preload ครั้งเดียวตอนเริ่มแอป) --------
ball_src     <- img_uri("ball.jpg")
girl_src     <- img_uri("girl.jpg")
advisor1_src <- img_uri("advisor1.jpg")
advisor2_src <- img_uri("advisor2.jpg")


# -------- ตรวจสอบและรีเซ็ตไฟล์ CSV ถ้า column ไม่ถูกต้อง --------
for (f in c("ratings_log.csv", "visits_log.csv")) {
  if (file.exists(f)) {
    tryCatch({
      df <- read.csv(f, stringsAsFactors = FALSE)
      if (f == "ratings_log.csv" &&
          !all(c("score", "comment", "timestamp") %in% names(df))) file.remove(f)
      if (f == "visits_log.csv" &&
          !all(c("date", "analyzed") %in% names(df)))              file.remove(f)
    }, error = function(e) file.remove(f))
  }
}

# -------- โหลดโมเดล gen (Classification) --------
rf223 <- readRDS("rf223.rds"); feat223 <- readRDS("feat223.rds")
rf321 <- readRDS("rf321.rds"); feat321 <- readRDS("feat321.rds")
rf341 <- readRDS("rf341.rds"); feat341 <- readRDS("feat341.rds")
rf411 <- readRDS("rf411.rds"); feat411 <- readRDS("feat411.rds")
rf412 <- readRDS("rf412.rds"); feat412 <- readRDS("feat412.rds")

# -------- โหลดโมเดล grade (Classification: A,B+ vs Other) --------
rf_grade223 <- readRDS("rf_grade223.rds"); feat_grade223 <- readRDS("feat_grade223.rds")
rf_grade321 <- readRDS("rf_grade321.rds"); feat_grade321 <- readRDS("feat_grade321.rds")
rf_grade341 <- readRDS("rf_grade341.rds"); feat_grade341 <- readRDS("feat_grade341.rds")
rf_grade411 <- readRDS("rf_grade411.rds"); feat_grade411 <- readRDS("feat_grade411.rds")
rf_grade412 <- readRDS("rf_grade412.rds"); feat_grade412 <- readRDS("feat_grade412.rds")

# -------- โหลดโมเดล score (Regression: คะแนนความถูกใจ 1-5) --------
rf_score223 <- readRDS("rf_score223.rds"); feat_score223 <- readRDS("feat_score223.rds")
rf_score321 <- readRDS("rf_score321.rds"); feat_score321 <- readRDS("feat_score321.rds")
rf_score341 <- readRDS("rf_score341.rds"); feat_score341 <- readRDS("feat_score341.rds")
rf_score411 <- readRDS("rf_score411.rds"); feat_score411 <- readRDS("feat_score411.rds")
rf_score412 <- readRDS("rf_score412.rds"); feat_score412 <- readRDS("feat_score412.rds")

# -------- โหลดโมเดล expect (Regression: คะแนนบรรลุความคาดหวัง 1-5) --------
rf_expect223 <- readRDS("rf_expect223.rds"); feat_expect223 <- readRDS("feat_expect223.rds")
rf_expect321 <- readRDS("rf_expect321.rds"); feat_expect321 <- readRDS("feat_expect321.rds")
rf_expect341 <- readRDS("rf_expect341.rds"); feat_expect341 <- readRDS("feat_expect341.rds")
rf_expect411 <- readRDS("rf_expect411.rds"); feat_expect411 <- readRDS("feat_expect411.rds")
rf_expect412 <- readRDS("rf_expect412.rds"); feat_expect412 <- readRDS("feat_expect412.rds")

# -------- ข้อมูลรายวิชา --------
course_info <- data.frame(
  code    = c("GEN223", "GEN321", "GEN341", "GEN411", "GEN412"),
  name_th = c(
    "การเตรียมพร้อมรับภัยพิบัติ",
    "ประวัติศาสตร์อารยธรรม",
    "ภูมิปัญญาท้องถิ่นไทย",
    "การพัฒนาบุคลิกภาพและการพูดในที่สาธารณะ",
    "ศาสตร์และศิลป์ในการดำเนินชีวิตและการทำงาน"
  ),
  name_en = c(
    "Disaster Preparedness",
    "The History of Civilization",
    "Thai Indigenous Knowledge",
    "Personality Development and Public Speaking",
    "Science and Art of Living and Working"
  ),
  mode = c("Blended", "Blended", "Blended", "Online / Blended", "Online"),
  desc = c(
    "การเรียนรู้เกี่ยวกับภัยพิบัติเป็นสหวิทยาการในการนำเอาความรู้ทางเทคนิคและความรู้ทางสังคมศาสตร์มาร่วมกันใช้ติดตามสถานการณ์ภัย ประเมินความเสี่ยง วางแผนรับมือและการลดผลกระทบ โดยมีกรอบการทำงาน 4Cs ได้แก่ การรับรู้ถึงภัย การสื่อสาร การประสานงาน และการควบคุมภัย",
    "ศึกษาต้นกำเนิดและพัฒนาการของมนุษย์ใน 5 ยุค ได้แก่ ยุคก่อนประวัติศาสตร์ ยุคโบราณ ยุคกลาง ยุคทันสมัย และยุคปัจจุบัน โดยเน้นเหตุการณ์สำคัญที่สะท้อนปรากฏการณ์ทางสังคม เศรษฐกิจ และการเมือง รวมถึงความสามารถในการสื่อสารผ่านงานศิลปะและวรรณกรรม",
    "ศึกษาความหมายและความสำคัญของภูมิปัญญาท้องถิ่นและภูมิปัญญาไทยในมิติต่างๆ ทั้งทางวิทยาศาสตร์ เทคโนโลยี สังคมศาสตร์ และมนุษยศาสตร์ เพื่อให้ตระหนักถึงคุณค่าของภูมิปัญญาไทย และสร้างทักษะในการแสวงหาความรู้ด้วยตนเองอย่างเป็นระบบ",
    "พัฒนาบุคลิกภาพและทักษะการพูดในที่สาธารณะ ครอบคลุมกิริยาท่าทาง การแต่งกาย มารยาททางสังคม จิตวิทยาในการสื่อสาร การใช้ภาษาพูดและภาษากาย การอธิบาย แสดงความคิดเห็น เจรจา โน้มน้าวผู้อื่น และการนำเสนองานด้วยเทคโนโลยี",
    "การใช้ศาสตร์และศิลป์ในการดำเนินชีวิตและการทำงาน ครอบคลุมบุคลิกภาพและการแสดงออกทางสังคม ความฉลาดทางอารมณ์ การคิดวิเคราะห์ การแก้ปัญหาอย่างสร้างสรรค์ คุณค่าชีวิต การพัฒนาตนเอง และศิลปะในการทำงานอย่างมีความสุข"
  ),
  stringsAsFactors = FALSE
)

# -------- ฟังก์ชันทำนาย (Classification: ส่งคืน % เลือก) --------
safe_predict_class <- function(rf_model, feats, user_df) {
  tryCatch({
    pred_df <- data.frame(matrix(0, nrow = 1, ncol = length(feats)))
    names(pred_df) <- feats
    for (col in feats) {
      if (col %in% names(user_df)) pred_df[[col]] <- as.numeric(user_df[[col]])
    }
    pred_df[] <- lapply(pred_df, as.numeric)
    prob <- predict(rf_model, newdata = pred_df, type = "prob")
    if ("เลือก" %in% colnames(prob)) round(prob[1, "เลือก"] * 100, 1)
    else round(prob[1, 2] * 100, 1)
  }, error = function(e) { warning(e$message); 0 })
}

# -------- ฟังก์ชันทำนาย (Classification: ส่งคืน % A,B+) --------
safe_predict_grade <- function(rf_model, feats, user_df) {
  if (inherits(rf_model, "constant_grade")) {
    return(rf_model$pct)
  }
  tryCatch({
    if (length(feats) == 0) return(NA)
    pred_df <- data.frame(matrix(0, nrow = 1, ncol = length(feats)))
    names(pred_df) <- feats
    for (col in feats) {
      if (col %in% names(user_df)) pred_df[[col]] <- as.numeric(user_df[[col]])
    }
    pred_df[] <- lapply(pred_df, as.numeric)
    prob <- predict(rf_model, newdata = pred_df, type = "prob")
    if ("A,B+" %in% colnames(prob)) round(prob[1, "A,B+"] * 100, 1)
    else round(prob[1, 1] * 100, 1)
  }, error = function(e) { warning(e$message); NA })
}

# -------- ฟังก์ชันทำนาย (Regression: ส่งคืนคะแนน 1-5) --------
safe_predict_reg <- function(rf_model, feats, user_df) {
  tryCatch({
    if (length(feats) == 0) return(NA)
    pred_df <- data.frame(matrix(0, nrow = 1, ncol = length(feats)))
    names(pred_df) <- feats
    for (col in feats) {
      if (col %in% names(user_df)) pred_df[[col]] <- as.numeric(user_df[[col]])
    }
    pred_df[] <- lapply(pred_df, as.numeric)
    val <- predict(rf_model, newdata = pred_df)
    round(min(5, max(1, as.numeric(val))), 2)
  }, error = function(e) { warning(e$message); NA })
}

# -------- ฟังก์ชันดาว HTML --------
stars_html <- function(score, max_score = 5) {
  s <- max(1, min(5, score))
  filled <- floor(s)
  half   <- ifelse((s - filled) >= 0.5, 1, 0)
  empty  <- 5 - filled - half
  paste0(strrep("\u2605", filled),
         strrep("\u00bd", half),
         strrep("\u2606", empty),
         sprintf(" %.2f / 5", s))
}

# -------- ฟังก์ชัน progress bar html --------
progress_bar <- function(pct, color = "#2b6cb0") {
  tags$div(
    style = "background:#e2e8f0; border-radius:20px; height:10px; overflow:hidden; margin-top:4px;",
    tags$div(style = sprintf(
      "width:%s%%; background:%s; height:100%%; border-radius:20px; transition:width 0.5s;",
      min(pct, 100), color
    ))
  )
}

# ============================================================
# UI
# ============================================================

ui <- fluidPage(
  
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Sarabun:wght@300;400;600;700;800&display=swap');

      * { font-family: 'Sarabun', sans-serif; box-sizing: border-box; }
      body { background-color: #f0f4f8; color: #2d3748; font-size: 16px; }

      /* ---- Navbar ---- */
      .navbar { background-color: #1a3a6b !important; border: none; box-shadow: 0 2px 8px rgba(0,0,0,0.15); }
      .navbar-brand, .navbar-nav > li > a { color: #ffffff !important; font-weight: 600; font-size: 1.5rem; }
      .navbar-nav > li > a:hover { color: #bee3f8 !important; }
      .navbar-nav > li.active > a,
      .navbar-nav > li.active > a:hover,
      .navbar-nav > li.active > a:focus {
        background-color: #2b6cb0 !important; color: #ffffff !important; font-weight: 700;
      }

      /* ---- Card ---- */
      .card {
        background: #ffffff; border-radius: 14px;
        padding: 26px; margin-bottom: 22px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.07);
      }

      /* ---- Section title ---- */
      .section-title {
        font-size: 1.15rem; font-weight: 700; color: #1a3a6b;
        margin-bottom: 18px; border-left: 5px solid #2b6cb0; padding-left: 12px;
      }

      /* ---- Input form ---- */
      .form-control { font-size: 1.8rem; }
      .control-label { font-weight: 600; font-size: 1.3rem; color: #4a5568; }

      /* ---- Button วิเคราะห์ ---- */
      .btn-analyze {
        background: linear-gradient(135deg, #2b6cb0, #1a3a6b);
        color: white; border: none; border-radius: 10px;
        padding: 14px 32px; font-size: 2rem; font-weight: 700;
        width: 100%; transition: all 0.2s; letter-spacing: 0.5px;
        box-shadow: 0 4px 14px rgba(43,108,176,0.35);
      }
      .btn-analyze:hover { background: linear-gradient(135deg, #2c5282, #1a3a6b); color: white; transform: translateY(-1px); }

      /* ---- Result Cards ---- */
      .result-section-header {
        background: linear-gradient(135deg, #1a3a6b, #2b6cb0);
        border-radius: 14px; padding: 24px 28px;
        margin-bottom: 20px; color: white;
      }
      .result-section-header h3 { margin: 0 0 6px 0; font-size: 2rem; font-weight: 800; }
      .result-section-header p  { margin: 0; opacity: 0.85; font-size: 2rem; }

      .result-card {
        background: #ffffff; border-radius: 16px; margin-bottom: 22px;
        box-shadow: 0 3px 14px rgba(0,0,0,0.09); border: 2px solid #e2e8f0;
        overflow: hidden; transition: transform 0.2s, box-shadow 0.2s;
      }
      .result-card:hover { transform: translateY(-3px); box-shadow: 0 8px 24px rgba(0,0,0,0.12); }
      .result-card.suitable     { border-color: #68d391; }
      .result-card.not-suitable { border-color: #fc8181; }

      .card-header-strip {
        padding: 14px 22px 12px 22px; display: flex; align-items: center; gap: 14px;
        border-bottom: 1px solid #f0f4f8;
      }
      .card-header-strip.suitable     { background: linear-gradient(90deg, #f0fff4, #ffffff); }
      .card-header-strip.not-suitable { background: linear-gradient(90deg, #fff5f5, #ffffff); }

      .rank-badge {
        width: 48px; height: 48px; border-radius: 50%;
        display: flex; align-items: center; justify-content: center;
        font-size: 1.5rem; font-weight: 800; flex-shrink: 0;
      }
      .rank-1     { background: #fefcbf; color: #b7791f; border: 2px solid #f6e05e; }
      .rank-2     { background: #e2e8f0; color: #4a5568; border: 2px solid #cbd5e0; }
      .rank-3     { background: #feebc8; color: #c05621; border: 2px solid #fbd38d; }
      .rank-other { background: #ebf8ff; color: #2b6cb0; border: 2px solid #90cdf4; }

      .course-code-tag {
        display: inline-block; background: #ebf8ff; color: #2b6cb0;
        border-radius: 6px; padding: 2px 10px; font-size: 1.5rem; font-weight: 700; margin-right: 8px;
      }
      .course-name-th { font-size: 1.5rem; font-weight: 700; color: #1a202c; line-height: 1.4; }
      .course-name-en { font-size: 1.5rem; color: #718096; font-style: italic; margin-top: 2px; }

      .suitable-pill {
        display: inline-flex; align-items: center; gap: 5px;
        border-radius: 50px; padding: 5px 16px; font-size: 1.5rem; font-weight: 700; white-space: nowrap;
      }
      .pill-yes { background: #c6f6d5; color: #276749; }
      .pill-no  { background: #fed7d7; color: #9b2c2c; }

      .card-body-content { padding: 18px 22px 20px 22px; }

      .desc-box {
        background: #f7fafc; border-left: 4px solid #90cdf4;
        border-radius: 8px; padding: 12px 16px;
        font-size: 1.7rem; color: #4a5568; line-height: 1.75; margin-bottom: 18px;
      }
      .mode-badge {
        display: inline-block; background: #e9d8fd; color: #553c9a;
        border-radius: 6px; padding: 3px 12px; font-size: 1rem; font-weight: 600; margin-bottom: 18px;
      }
      .stats-divider { border: none; border-top: 1px dashed #e2e8f0; margin: 14px 0; }

      .stat-row { display: flex; align-items: flex-start; gap: 10px; margin-bottom: 14px; }
      .stat-label { font-size: 1.5rem; font-weight: 700; color: #4a5568; min-width: 180px; flex-shrink: 0; padding-top: 2px; }
      .stat-value { flex: 1; font-size: 1.5rem; color: #2d3748; }

      .pct-number { font-size: 2rem; font-weight: 800; color: #2b6cb0; line-height: 1; }
      .grade-pct  { font-size: 1.5rem; font-weight: 700; }
      .grade-high { color: #276749; }
      .grade-low  { color: #9b2c2c; }
      .score-stars { color: #d69e2e; font-size: 1.5rem; font-weight: 600; }

      /* ---- Dashboard ---- */
      .metric-box { background: #ebf8ff; border-radius: 10px; padding: 16px; text-align: center; }
      .metric-value { font-size: 2rem; font-weight: 700; color: #2b6cb0; }
      .metric-label { font-size: 1.5rem; color: #4a5568; }

      /* ---- About Us ---- */
      .about-hero {
        background: linear-gradient(135deg, #1a3a6b 0%, #2b6cb0 60%, #3182ce 100%);
        border-radius: 16px; padding: 40px 36px; margin-bottom: 28px; color: white; text-align: center;
      }
      .about-hero h2 { font-size: 2rem; font-weight: 800; margin: 0 0 8px 0; }
      .about-hero p  { font-size: 2rem; opacity: 0.88; margin: 0; }

      .profile-card {
        background: #ffffff; border-radius: 18px; overflow: hidden;
        box-shadow: 0 4px 18px rgba(0,0,0,0.10); transition: transform 0.25s, box-shadow 0.25s;
        border: 1px solid #e2e8f0;
      }
      .profile-card:hover { transform: translateY(-5px); box-shadow: 0 12px 32px rgba(0,0,0,0.14); }

      /* ---- Profile Image: วงกลม ---- */
      .profile-img-wrap {
        width: 140px; height: 140px; border-radius: 50%;
        overflow: hidden; background: #edf2f7;
        margin: 28px auto 16px auto;
        border: 4px solid #e2e8f0;
        box-shadow: 0 4px 14px rgba(0,0,0,0.12);
        cursor: pointer;
        transition: border-color 0.2s, box-shadow 0.2s;
      }
      .profile-img-wrap:hover {
        border-color: #2b6cb0;
        box-shadow: 0 6px 20px rgba(43,108,176,0.25);
      }
      .profile-img-wrap img {
        width: 100%; height: 100%;
        object-fit: cover;
        object-position: center 15%;
        display: block;
        transition: transform 0.3s;
      }
      .profile-img-wrap:hover img { transform: scale(1.05); }

      /* ---- Profile card: จัดกึ่งกลาง ---- */
      .profile-body { padding: 0 22px 24px 22px; text-align: center; }
      .profile-email { justify-content: center; }

      /* ---- Lightbox ---- */
      #lightbox-overlay {
        display: none; position: fixed;
        top: 0; left: 0; width: 100%; height: 100%;
        background: rgba(0,0,0,0.82); z-index: 99999;
        align-items: center; justify-content: center;
        cursor: pointer;
      }
      #lightbox-overlay.active { display: flex; }
      #lightbox-overlay img {
        max-width: 88vw; max-height: 88vh;
        border-radius: 12px;
        box-shadow: 0 8px 40px rgba(0,0,0,0.5);
        object-fit: contain;
        cursor: default;
      }
      #lightbox-caption {
        position: absolute; bottom: 28px; left: 0; width: 100%;
        text-align: center; color: #fff; font-size: 1.5rem;
        font-weight: 600; opacity: 0.9;
      }
      #lightbox-close {
        position: absolute; top: 18px; right: 26px;
        font-size: 2rem; color: #fff; cursor: pointer;
        line-height: 1; opacity: 0.8;
      }
      #lightbox-close:hover { opacity: 1; }

      .profile-body { padding: 22px 22px 24px 22px; }
      .profile-name-th { font-size: 1.5rem; font-weight: 800; color: #1a202c; margin-bottom: 2px; }
      .profile-name-en { font-size: 1.5rem; font-weight: 600; color: #4a5568; margin-bottom: 14px; }
      .profile-divider { border: none; border-top: 1px solid #e2e8f0; margin: 14px 0; }
      .profile-email {
        display: flex; align-items: center; gap: 8px;
        font-size: 1rem; color: #2b6cb0; font-weight: 600; word-break: break-all;
      }
      .profile-email a { color: #2b6cb0; text-decoration: none; }
      .profile-email a:hover { text-decoration: underline; }

      .about-project-box {
        background: #f7fafc; border-radius: 14px; padding: 28px 30px;
        border-left: 6px solid #2b6cb0; margin-top: 28px;
      }
      .about-project-box h4 { font-size: 1.5rem; font-weight: 700; color: #1a3a6b; margin: 0 0 12px 0; }
      .about-project-box p  { font-size: 1.5rem; color: #4a5568; line-height: 1.8; margin: 0; }

      /* ---- Advisor Section ---- */
      .advisor-section-title {
        font-size: 1.5rem; font-weight: 800; color: #1a3a6b;
        margin: 32px 0 18px 0; padding-left: 14px;
        border-left: 5px solid #e9a84c;
        display: flex; align-items: center; gap: 8px;
      }
      .profile-card.advisor {
        border: 1px solid #fbd38d;
      }
      .profile-card.advisor .profile-img-wrap {
        background: #fffbeb;
      }
      .profile-role {
        font-size: 1.3rem; font-weight: 600; color: #b7791f;
        background: #fefcbf; border-radius: 6px;
        padding: 2px 10px; display: inline-block; margin-bottom: 10px;
      }

      /* ---- Modal ---- */
      .modal-content { border-radius: 16px; }
      .modal-header  { background: #2b6cb0; color: white; border-radius: 16px 16px 0 0; }
      .modal-title   { font-weight: 700; }
    "))
  ),
  
  # [BUG FIX 1] navbarPage ต้องอยู่ใน fluidPage เป็น argument เดียว
  # ปุ่มลอย + Modal + Script ต้องเป็น argument แยกของ fluidPage ไม่ใช่อยู่นอก
  navbarPage(
    title = "\U0001f393 ระบบแนะนำรายวิชา GEN",
    id    = "main_nav",
    
    # ============================================================
    # TAB 1: กรอกข้อมูล
    # ============================================================
    tabPanel("กรอกข้อมูล",
             br(),
             fluidRow(column(12,
                             div(class = "card",
                                 div(class = "section-title", "\U0001f4cb ข้อมูลส่วนตัว"),
                                 fluidRow(
                                   column(4, selectInput("gender", "เพศ",
                                                         choices = c("ชาย" = 1, "หญิง" = 2, "อื่นๆ" = 99))),
                                   column(4, selectInput("year", "ชั้นปี",
                                                         choices = c("ปี 1" = 1, "ปี 2" = 2, "ปี 3" = 3, "ปี 4" = 4))),
                                   column(4, selectInput("dept", "ภาควิชา",
                                                         choices = c("คณิตศาสตร์" = 1, "เคมี" = 2, "ฟิสิกส์" = 3, "จุลชีววิทยา" = 4)))
                                 ),
                                 fluidRow(
                                   column(4, selectInput("major", "สาขาวิชา",
                                                         choices = c("คณิตศาสตร์" = 1, "สถิติฯ" = 2, "วิทยาการคอมฯ" = 3,
                                                                     "เคมี" = 4, "ฟิสิกส์" = 5, "จุลชีววิทยา" = 6, "วิทยาศาสตร์อาหาร" = 7))),
                                   column(4, selectInput("mbti", "MBTI",
                                                         choices = c(
                                                           "INTJ-A"=1,"INTJ-T"=2,"INTP-A"=3,"INTP-T"=4,
                                                           "ENTJ-A"=5,"ENTJ-T"=6,"ENTP-A"=7,"ENTP-T"=8,
                                                           "INFJ-A"=9,"INFJ-T"=10,"INFP-A"=11,"INFP-T"=12,
                                                           "ENFJ-A"=13,"ENFJ-T"=14,"ENFP-A"=15,"ENFP-T"=16,
                                                           "ISTJ-A"=17,"ISTJ-T"=18,"ISFJ-A"=19,"ISFJ-T"=20,
                                                           "ESTJ-A"=21,"ESTJ-T"=22,"ESFJ-A"=23,"ESFJ-T"=24,
                                                           "ISTP-A"=25,"ISTP-T"=26,"ISFP-A"=27,"ISFP-T"=28,
                                                           "ESTP-A"=29,"ESTP-T"=30,"ESFP-A"=31,"ESFP-T"=32
                                                         ))),
                                   column(4, numericInput("gpax_current", "เกรดเฉลี่ยล่าสุด (GPAX)",
                                                          value = 3.00, min = 1.00, max = 4.00, step = 0.01))
                                 )
                             )
             )),
             
             fluidRow(column(12,
                             div(class = "card",
                                 div(class = "section-title", "\U0001f4ca เกรดเฉลี่ยจาก ม.6"),
                                 fluidRow(
                                   column(3, selectInput("gpax_m6", "เกรดเฉลี่ยรวม",
                                                         choices = c("1.00-1.50"=1,"1.51-2.00"=2,"2.01-2.50"=3,
                                                                     "2.51-3.00"=4,"3.01-3.50"=5,"3.51-4.00"=6))),
                                   column(3, selectInput("gpax_math", "เกรดคณิตศาสตร์",
                                                         choices = c("1.00-1.50"=1,"1.51-2.00"=2,"2.01-2.50"=3,
                                                                     "2.51-3.00"=4,"3.01-3.50"=5,"3.51-4.00"=6))),
                                   column(3, selectInput("gpax_sci", "เกรดวิทยาศาสตร์",
                                                         choices = c("1.00-1.50"=1,"1.51-2.00"=2,"2.01-2.50"=3,
                                                                     "2.51-3.00"=4,"3.01-3.50"=5,"3.51-4.00"=6))),
                                   column(3, selectInput("gpax_eng", "เกรดภาษาอังกฤษ",
                                                         choices = c("1.00-1.50"=1,"1.51-2.00"=2,"2.01-2.50"=3,
                                                                     "2.51-3.00"=4,"3.01-3.50"=5,"3.51-4.00"=6)))
                                 )
                             )
             )),
             
             fluidRow(column(12,
                             div(class = "card",
                                 div(class = "section-title", "\U0001f9e0 ลักษณะบุคลิกภาพ Holland Code"),
                                 p(style = "color:#718096; font-size:0.9rem;", "1 = น้อยที่สุด  \u2192  5 = มากที่สุด"),
                                 fluidRow(
                                   column(2, sliderInput("realistic",    "Realistic  สายลงมือทำ",    1, 5, 3, step = 1)),
                                   column(2, sliderInput("investigative","Investigative  สายนักคิด",1, 5, 3, step = 1)),
                                   column(2, sliderInput("conventional", "Conventional  สายเจ้าระเบียบ", 1, 5, 3, step = 1)),
                                   column(2, sliderInput("artistic",     "Artistic  สายศิลปะ",     1, 5, 3, step = 1)),
                                   column(2, sliderInput("enterprising", "Enterprising  สายนักโน้มน้าว", 1, 5, 3, step = 1)),
                                   column(2, sliderInput("social",       "Social  สายสังคม",       1, 5, 3, step = 1))
                                 )
                             )
             )),
             
             fluidRow(column(12,
                             div(class = "card",
                                 div(class = "section-title", "\U0001f4ad เหตุผลในการเลือกรายวิชา"),
                                 fluidRow(
                                   column(4,
                                          checkboxInput("reason_interest", "สนใจในเนื้อหาวิชา",  FALSE),
                                          checkboxInput("reason_friend",   "เพื่อนแนะนำ",         FALSE),
                                          checkboxInput("reason_reviews",  "อ่านรีวิวมาก่อน",     FALSE)
                                   ),
                                   column(4,
                                          checkboxInput("reason_teacher", "ชอบอาจารย์ผู้สอน",    FALSE),
                                          checkboxInput("reason_time",    "ตารางเรียนสะดวก",      FALSE)
                                   )
                                 )
                             )
             )),
             
             fluidRow(column(12,
                             div(class = "card",
                                 div(class = "section-title", "\U0001f3af ความคาดหวังจากรายวิชา"),
                                 fluidRow(
                                   column(3,
                                          checkboxInput("expect_grade",   "คาดว่าเกรดจะดีขึ้น",    FALSE),
                                          checkboxInput("expect_fun",     "คาดว่าจะสนุก",           FALSE)
                                   ),
                                   column(3,
                                          checkboxInput("expect_easy",    "คาดว่าเรียนง่าย",        FALSE),
                                          checkboxInput("expect_useful",  "คาดว่าเป็นประโยชน์",     FALSE)
                                   ),
                                   column(3,
                                          checkboxInput("expect_practice","คาดว่าได้ฝึกปฏิบัติ",   FALSE)
                                   )
                                 )
                             )
             )),
             
             fluidRow(column(4, offset = 4,
                             actionButton("analyze", "\U0001f50d วิเคราะห์ความเหมาะสม", class = "btn-analyze")
             )),
             br()
    ),
    
    # ============================================================
    # TAB 2: ผลการวิเคราะห์
    # ============================================================
    tabPanel("ผลการวิเคราะห์",
             br(),
             uiOutput("result_ui")
    ),
    
    # ============================================================
    # TAB 3: Dashboard
    # ============================================================
    tabPanel("Dashboard",
             br(),
             fluidRow(
               column(3, div(class = "card metric-box",
                             div(class = "metric-value", textOutput("total_visits",   inline = TRUE)),
                             div(class = "metric-label", "\U0001f465 ผู้เข้าใช้งานทั้งหมด")
               )),
               column(3, div(class = "card metric-box",
                             div(class = "metric-value", textOutput("total_analysis", inline = TRUE)),
                             div(class = "metric-label", "\U0001f50d ครั้งที่วิเคราะห์")
               )),
               column(3, div(class = "card metric-box",
                             div(class = "metric-value", textOutput("avg_app_rating", inline = TRUE)),
                             div(class = "metric-label", "\u2b50 คะแนน Web App เฉลี่ย")
               )),
               column(3, div(class = "card metric-box",
                             div(class = "metric-value", textOutput("total_ratings",  inline = TRUE)),
                             div(class = "metric-label", "\U0001f4ac จำนวนผู้ให้คะแนน")
               ))
             ),
             fluidRow(
               column(8, div(class = "card",
                             div(class = "section-title", "\U0001f4c5 จำนวนผู้เข้าใช้งานรายวัน"),
                             plotOutput("plot_daily_visits", height = "240px")
               )),
               column(4, div(class = "card",
                             div(class = "section-title", "\U0001f4ca การกระจายคะแนน Web App"),
                             uiOutput("rating_chart_or_msg")
               ))
             ),
             fluidRow(column(12, div(class = "card",
                                     div(class = "section-title", "\U0001f4ac ความคิดเห็นจากผู้ใช้งาน"),
                                     uiOutput("review_table_ui")
             )))
    ),
    
    # ============================================================
    # TAB 4: About Us
    # ============================================================
    tabPanel("About Us",
             br(),
             fluidRow(column(12,
                             div(class = "about-hero",
                                 tags$h2("\U0001f465 ผู้พัฒนาระบบ"),
                                 tags$p("ระบบแนะนำรายวิชา GEN \u2014 พัฒนาโดยนักศึกษาคณะวิทยาศาสตร์ มหาวิทยาลัยเทคโนโลยีพระจอมเกล้าธนบุรี")
                             )
             )),
             fluidRow(
               column(6,
                      div(class = "profile-card",
                          tags$div(class = "profile-img-wrap",
                                   onclick = "openLightbox(this.querySelector('img').src, '\u0e19\u0e32\u0e22\u0e13\u0e20\u0e31\u0e17\u0e23 \u0e40\u0e01\u0e35\u0e22\u0e23\u0e15\u0e34\u0e01\u0e2d\u0e1a\u0e25\u0e32\u0e20')",
                                   tags$img(src = ball_src, alt = "Napat Kiatkoblarb")
                          ),
                          div(class = "profile-body",
                              div(class = "profile-name-th", "นายณภัทร เกียรติกอบลาภ"),
                              div(class = "profile-name-en", "Napat Kiatkoblarb"),
                              tags$hr(class = "profile-divider"),
                              div(class = "profile-email",
                                  tags$span("\u2709"),
                                  tags$a(href = "mailto:napat4648@gmail.com", "napat4648@gmail.com")
                              )
                          )
                      )
               ),
               column(6,
                      div(class = "profile-card",
                          tags$div(class = "profile-img-wrap",
                                   onclick = "openLightbox(this.querySelector('img').src, '\u0e19\u0e32\u0e07\u0e2a\u0e32\u0e27\u0e1e\u0e34\u0e18\u0e38\u0e19\u0e34\u0e20\u0e32 \u0e01\u0e49\u0e2d\u0e19\u0e17\u0e2d\u0e07')",
                                   tags$img(src = girl_src, alt = "Pitunipa Konthong")
                          ),
                          div(class = "profile-body",
                              div(class = "profile-name-th", "นางสาวพิธุนิภา ก้อนทอง"),
                              div(class = "profile-name-en", "Pitunipa Konthong"),
                              tags$hr(class = "profile-divider"),
                              div(class = "profile-email",
                                  tags$span("\u2709"),
                                  tags$a(href = "mailto:pitunipa.kont@gmail.com", "pitunipa.kont@gmail.com")
                              )
                          )
                      )
               )
             ),
             # ---- Section อาจารย์ที่ปรึกษา ----
             tags$div(class = "advisor-section-title",
                      tags$span("🎓"), "อาจารย์ที่ปรึกษาโครงงานวิจัย"
             ),
             fluidRow(
               column(6,
                      div(class = "profile-card advisor",
                          tags$div(class = "profile-img-wrap",
                                   onclick = "openLightbox(this.querySelector('img').src, '\u0e14\u0e23.\u0e1e\u0e23\u0e17\u0e34\u0e1e\u0e22\u0e4c \u0e40\u0e14\u0e0a\u0e1e\u0e34\u0e0a\u0e31\u0e22')",
                                   tags$img(src = advisor1_src, alt = "Porntip Dechpichai")
                          ),
                          div(class = "profile-body",
                              div(class = "profile-role", "อาจารย์ที่ปรึกษา"),
                              div(class = "profile-name-th", "ดร.พรทิพย์ เดชพิชัย"),
                              div(class = "profile-name-en", "PORNTIP DECHPICHAI"),
                              tags$hr(class = "profile-divider"),
                              div(class = "profile-email",
                                  tags$span("✉"),
                                  tags$a(href = "mailto:porntip.dec@kmutt.ac.th", "porntip.dec@kmutt.ac.th")
                              )
                          )
                      )
               ),
               column(6,
                      div(class = "profile-card advisor",
                          tags$div(class = "profile-img-wrap",
                                   onclick = "openLightbox(this.querySelector('img').src, '\u0e1c\u0e28.\u0e14\u0e23.\u0e13\u0e23\u0e23\u0e10\u0e04\u0e38\u0e13 \u0e27\u0e34\u0e23\u0e38\u0e2c\u0e2b\u0e4c\u0e28\u0e23\u0e35')",
                                   tags$img(src = advisor2_src, alt = "Nathakhun Wiroonsri")
                          ),
                          div(class = "profile-body",
                              div(class = "profile-role", "อาจารย์ที่ปรึกษา"),
                              div(class = "profile-name-th", "รองศาสตราจารย์ ดร.ณรรฐคุณ วิรุฬห์ศรี"),
                              div(class = "profile-name-en", "NATHAKHUN WIROONSRI"),
                              tags$hr(class = "profile-divider"),
                              div(class = "profile-email",
                                  tags$span("✉"),
                                  tags$a(href = "mailto:nathakhun.wir@kmutt.ac.th", "nathakhun.wir@kmutt.ac.th")
                              )
                          )
                      )
               )
             ),
             
             div(class = "about-project-box",
                 tags$h4("\U0001f4cc เกี่ยวกับโปรเจกต์นี้"),
                 tags$p("ระบบนี้พัฒนาขึ้นเพื่อช่วยนักศึกษาในการตัดสินใจเลือกรายวิชา GEN โดยใช้แบบจำลอง Random Forest วิเคราะห์จากข้อมูลนักศึกษาในอดีต ครอบคลุมการทำนายความเหมาะสมของรายวิชา โอกาสได้รับเกรด A หรือ B+ คะแนนความถูกใจ และคะแนนบรรลุความคาดหวัง")
             ),
             br()
    )
    
  ), # ปิด navbarPage
  
  # [BUG FIX 2] ปุ่มลอย / Modal / Script เป็น argument ของ fluidPage (ไม่ใช่ navbarPage)
  # ---- ปุ่มลอยให้คะแนน ----
  tags$div(
    style = "position:fixed; bottom:28px; right:28px; z-index:9999;",
    actionButton("open_rating", "\u2b50 ให้คะแนน",
                 style = "background:#2b6cb0; color:white; border:none;
               border-radius:50px; padding:12px 22px;
               font-size:0.95rem; font-weight:600;
               box-shadow:0 4px 14px rgba(43,108,176,0.4);")
  ),
  
  # ---- Modal ให้คะแนน ----
  tags$div(id = "ratingModalWrap",
           tags$div(id = "ratingOverlay",
                    style = "display:none; position:fixed; top:0; left:0; width:100%; height:100%;
               background:rgba(0,0,0,0.45); z-index:10000;",
                    tags$div(
                      style = "background:white; border-radius:16px; padding:36px 32px;
                 width:420px; max-width:90%; margin:10% auto; text-align:center;
                 box-shadow:0 8px 32px rgba(0,0,0,0.18); position:relative;",
                      tags$span("\u00d7",
                                style = "position:absolute; top:14px; right:20px; font-size:1.5rem;
                   cursor:pointer; color:#718096; line-height:1;",
                                onclick = "closeRating()"),
                      tags$h3(style = "color:#2b6cb0; font-weight:700; margin-bottom:6px;",
                              "ให้คะแนนความพึงพอใจ"),
                      tags$p(style = "color:#718096; margin-bottom:20px; font-size:0.95rem;",
                             "ระบบแนะนำรายวิชา GEN มีประโยชน์กับคุณแค่ไหน?"),
                      tags$div(style = "font-size:3rem; margin-bottom:8px;",
                               lapply(1:5, function(i) {
                                 tags$span(id = paste0("star_", i),
                                           style = "cursor:pointer; color:#cbd5e0; transition:color 0.15s; margin:0 2px;",
                                           onclick = paste0("setRating(", i, ")"), "\u2605")
                               })
                      ),
                      uiOutput("rating_label"),
                      br(),
                      div(style = "text-align:left;",
                          tags$label(style = "color:#4a5568; font-weight:600; font-size:0.9rem;",
                                     "ความคิดเห็นเพิ่มเติม (ถ้ามี)"),
                          tags$textarea(id = "rating_comment",
                                        placeholder = "เช่น อยากให้เพิ่มเติมอะไร หรือติดปัญหาตรงไหนบ้าง...",
                                        style = "width:100%; border-radius:8px; padding:10px;
                     border:1px solid #e2e8f0; margin-top:6px;
                     font-family:Sarabun,sans-serif; font-size:0.9rem; resize:vertical;",
                                        rows = 3)
                      ),
                      br(),
                      actionButton("submit_rating", "\U0001f4e8 ส่งคะแนน",
                                   style = "background:#2b6cb0; color:white; border:none;
                   border-radius:8px; padding:10px 0; font-size:1rem;
                   font-weight:600; width:100%;"),
                      br(), br(),
                      uiOutput("rating_result")
                    )
           )
  ),
  
  # [BUG FIX 3] tags$script ต้องมี comma ต่อจาก Modal (เป็น argument ถัดไปของ fluidPage)
  tags$script(HTML("
    function setRating(val) {
      for (var i = 1; i <= 5; i++) {
        var s = document.getElementById('star_' + i);
        if (s) s.style.color = i <= val ? '#f6ad55' : '#cbd5e0';
      }
      Shiny.setInputValue('app_rating', val, {priority: 'event'});
    }
    function closeRating() {
      document.getElementById('ratingOverlay').style.display = 'none';
    }
    $(document).on('shiny:inputchanged', function(e) {
      if (e.name === 'open_rating') {
        document.getElementById('ratingOverlay').style.display = 'block';
      }
    });
    Shiny.addCustomMessageHandler('closeRatingModal', function(msg) {
      document.getElementById('ratingOverlay').style.display = 'none';
    });
  "))
  
  ,
  
  # ---- Lightbox ----
  tags$div(id = "lightbox-overlay",
           onclick = "closeLightbox(event)",
           tags$span(id = "lightbox-close", onclick = "closeLightbox(event)", "\u00d7"),
           tags$img(id = "lightbox-img", src = "", alt = ""),
           tags$div(id = "lightbox-caption", "")
  ),
  
  tags$script(HTML("
    function openLightbox(src, caption) {
      var el = document.getElementById('lightbox-overlay');
      document.getElementById('lightbox-img').src = src;
      document.getElementById('lightbox-caption').innerText = caption || '';
      el.classList.add('active');
      document.body.style.overflow = 'hidden';
    }
    function closeLightbox(e) {
      var img = document.getElementById('lightbox-img');
      if (e && e.target === img) return; // คลิกบนรูปไม่ปิด
      document.getElementById('lightbox-overlay').classList.remove('active');
      document.body.style.overflow = '';
    }
    document.addEventListener('keydown', function(e) {
      if (e.key === 'Escape') closeLightbox();
    });
  "))
  
) # ปิด fluidPage


# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  result_data <- reactiveVal(NULL)
  
  observeEvent(input$analyze, {
    req(input$gpax_current)
    
    user_df <- data.frame(
      gender          = as.numeric(input$gender),
      year            = as.numeric(input$year),
      dept            = as.numeric(input$dept),
      major           = as.numeric(input$major),
      mbti            = as.numeric(input$mbti),
      gpax_current    = as.numeric(input$gpax_current),
      gpax_m.6        = as.numeric(input$gpax_m6),
      gpax_math_m.6   = as.numeric(input$gpax_math),
      gpax_sci_m.6    = as.numeric(input$gpax_sci),
      gpax_eng_m.6    = as.numeric(input$gpax_eng),
      realistic       = as.numeric(input$realistic),
      investigative   = as.numeric(input$investigative),
      conventional    = as.numeric(input$conventional),
      artistic        = as.numeric(input$artistic),
      enterprising    = as.numeric(input$enterprising),
      social          = as.numeric(input$social),
      reason_interest = as.numeric(input$reason_interest),
      reason_friend   = as.numeric(input$reason_friend),
      reason_reviews  = as.numeric(input$reason_reviews),
      reason_teacher  = as.numeric(input$reason_teacher),
      reason_time     = as.numeric(input$reason_time),
      expect_grade    = as.numeric(input$expect_grade),
      expect_fun      = as.numeric(input$expect_fun),
      expect_easy     = as.numeric(input$expect_easy),
      expect_useful   = as.numeric(input$expect_useful),
      expect_practice = as.numeric(input$expect_practice),
      stringsAsFactors = FALSE
    )
    
    pct_suitable <- c(
      safe_predict_class(rf223, feat223, user_df),
      safe_predict_class(rf321, feat321, user_df),
      safe_predict_class(rf341, feat341, user_df),
      safe_predict_class(rf411, feat411, user_df),
      safe_predict_class(rf412, feat412, user_df)
    )
    
    pct_grade <- c(
      safe_predict_grade(rf_grade223, feat_grade223, user_df),
      safe_predict_grade(rf_grade321, feat_grade321, user_df),
      safe_predict_grade(rf_grade341, feat_grade341, user_df),
      safe_predict_grade(rf_grade411, feat_grade411, user_df),
      safe_predict_grade(rf_grade412, feat_grade412, user_df)
    )
    
    pred_score <- c(
      safe_predict_reg(rf_score223, feat_score223, user_df),
      safe_predict_reg(rf_score321, feat_score321, user_df),
      safe_predict_reg(rf_score341, feat_score341, user_df),
      safe_predict_reg(rf_score411, feat_score411, user_df),
      safe_predict_reg(rf_score412, feat_score412, user_df)
    )
    
    pred_expect <- c(
      safe_predict_reg(rf_expect223, feat_expect223, user_df),
      safe_predict_reg(rf_expect321, feat_expect321, user_df),
      safe_predict_reg(rf_expect341, feat_expect341, user_df),
      safe_predict_reg(rf_expect411, feat_expect411, user_df),
      safe_predict_reg(rf_expect412, feat_expect412, user_df)
    )
    
    result <- course_info
    result$pct_suitable <- pct_suitable
    result$pct_grade    <- pct_grade
    result$pred_score   <- pred_score
    result$pred_expect  <- pred_expect
    result <- result[order(-result$pct_suitable), ]
    result$rank <- 1:5
    
    cat("\n=== ผลการทำนาย ===\n")
    cat("pct_suitable:", pct_suitable, "\n")
    cat("pct_grade   :", pct_grade,    "\n")
    cat("pred_score  :", pred_score,   "\n")
    cat("pred_expect :", pred_expect,  "\n")
    
    result_data(result)
    updateNavbarPage(session, "main_nav", selected = "ผลการวิเคราะห์")
  })
  
  output$result_ui <- renderUI({
    df <- result_data()
    
    if (is.null(df)) {
      return(div(class = "card", style = "text-align:center; padding:80px;",
                 tags$span(style = "font-size:3rem;", "\U0001f50d"),
                 tags$h4(style = "color:#718096; margin-top:16px; font-size:1.2rem;",
                         "กรุณากรอกข้อมูลและกดปุ่ม 'วิเคราะห์ความเหมาะสม'"),
                 tags$p(style = "color:#a0aec0; font-size:1rem;",
                        "ระบบจะแสดงผลการแนะนำรายวิชา 5 อันดับที่เหมาะสมกับคุณที่นี่")
      ))
    }
    
    cards <- lapply(1:nrow(df), function(i) {
      row <- df[i, ]
      suitable <- !is.na(row$pct_suitable) && row$pct_suitable >= 50
      
      rank_class <- switch(as.character(row$rank),
                           "1" = "rank-1", "2" = "rank-2", "3" = "rank-3", "rank-other")
      
      grade_pct   <- if (!is.na(row$pct_grade)) row$pct_grade else 0
      grade_class <- if (grade_pct >= 50) "grade-high" else "grade-low"
      grade_icon  <- if (grade_pct >= 50) "\u2b06" else "\u2b07"
      
      s_score  <- if (!is.na(row$pred_score))  row$pred_score  else 0
      s_expect <- if (!is.na(row$pred_expect)) row$pred_expect else 0
      
      div(class = paste("result-card", if (suitable) "suitable" else "not-suitable"),
          
          div(class = paste("card-header-strip", if (suitable) "suitable" else "not-suitable"),
              div(class = paste("rank-badge", rank_class), paste0("#", row$rank)),
              div(style = "flex:1;",
                  div(
                    tags$span(class = "course-code-tag", row$code),
                    tags$span(class = paste("suitable-pill", if (suitable) "pill-yes" else "pill-no"),
                              if (suitable) "\u2705 แนะนำ" else "\u274c ไม่แนะนำ")
                  ),
                  tags$div(class = "course-name-th", style = "margin-top:6px;", row$name_th),
                  tags$div(class = "course-name-en", row$name_en)
              ),
              div(style = "text-align:right; min-width:110px;",
                  div(class = "pct-number",
                      paste0(if (!is.na(row$pct_suitable)) row$pct_suitable else 0, "%")),
                  div(style = "font-size:0.82rem; color:#718096;", "ความเหมาะสม")
              )
          ),
          
          div(class = "card-body-content",
              div(class = "desc-box", row$desc),
              tags$span(class = "mode-badge", paste0("\U0001f4d6 รูปแบบ: ", row$mode)),
              tags$hr(class = "stats-divider"),
              
              fluidRow(
                column(6,
                       div(class = "stat-row",
                           div(class = "stat-label", "\U0001f465 นักศึกษาลักษณะนี้เลือกวิชานี้"),
                           div(class = "stat-value",
                               div(style = "font-size:1.05rem; font-weight:700; color:#2b6cb0;",
                                   paste0(if (!is.na(row$pct_suitable)) row$pct_suitable else 0, "% เลือก")),
                               progress_bar(if (!is.na(row$pct_suitable)) row$pct_suitable else 0, "#2b6cb0")
                           )
                       ),
                       div(class = "stat-row",
                           div(class = "stat-label", "\U0001f3c6 โอกาสได้เกรด A หรือ B+"),
                           div(class = "stat-value",
                               div(class = paste("grade-pct", grade_class),
                                   paste0(grade_icon, " ", grade_pct, "%")),
                               progress_bar(grade_pct, if (grade_pct >= 50) "#38a169" else "#e53e3e"),
                               if (grade_pct == 100) {
                                 tags$div(
                                   style = "margin-top:5px; font-size:0.82rem; color:#276749;
                               background:#f0fff4; border-radius:6px; padding:3px 9px; display:inline-block;",
                                   "\U0001f4ca จากสถิติ: นักศึกษาทุกคนได้ A หรือ B+"
                                 )
                               } else if (grade_pct == 0) {
                                 tags$div(
                                   style = "margin-top:5px; font-size:0.82rem; color:#9b2c2c;
                               background:#fff5f5; border-radius:6px; padding:3px 9px; display:inline-block;",
                                   "\U0001f4ca จากสถิติ: ไม่มีนักศึกษาได้ A หรือ B+"
                                 )
                               }
                           )
                       )
                ),
                column(6,
                       div(class = "stat-row",
                           div(class = "stat-label", "\u2764\ufe0f คะแนนความถูกใจ"),
                           div(class = "stat-value",
                               div(class = "score-stars", stars_html(s_score)),
                               div(style = "font-size:0.88rem; color:#718096; margin-top:2px;",
                                   sprintf("%.2f / 5.00 คะแนน", s_score))
                           )
                       ),
                       div(class = "stat-row",
                           div(class = "stat-label", "\U0001f3af คะแนนบรรลุความคาดหวัง"),
                           div(class = "stat-value",
                               div(class = "score-stars", stars_html(s_expect)),
                               div(style = "font-size:0.88rem; color:#718096; margin-top:2px;",
                                   sprintf("%.2f / 5.00 คะแนน", s_expect))
                           )
                       )
                )
              )
          )
      )
    })
    
    tagList(
      div(class = "result-section-header",
          tags$h3("\U0001f3af ผลการวิเคราะห์ความเหมาะสมรายวิชา"),
          tags$p("จัดอันดับจากรายวิชาที่เหมาะสมที่สุด โดยใช้แบบจำลอง Random Forest วิเคราะห์จากข้อมูลนักศึกษาในอดีต")
      ),
      cards
    )
  })
  
  # ============================================================
  # ระบบ ratings & visits (CSV)
  # ============================================================
  RATINGS_FILE <- "ratings_log.csv"
  VISITS_FILE  <- "visits_log.csv"
  RATINGS_COLS <- c("score", "comment", "timestamp")
  VISITS_COLS  <- c("date", "analyzed")
  
  safe_rbind <- function(existing, new_row, cols) {
    for (col in cols) {
      if (!col %in% names(existing)) existing[[col]] <- NA
      if (!col %in% names(new_row))  new_row[[col]]  <- NA
    }
    rbind(existing[, cols, drop = FALSE], new_row[, cols, drop = FALSE])
  }
  
  read_ratings <- function() {
    if (file.exists(RATINGS_FILE)) {
      tryCatch({
        df <- read.csv(RATINGS_FILE, stringsAsFactors = FALSE)
        for (col in RATINGS_COLS) if (!col %in% names(df)) df[[col]] <- NA
        df[, RATINGS_COLS, drop = FALSE]
      }, error = function(e)
        data.frame(score = numeric(0), comment = character(0),
                   timestamp = character(0), stringsAsFactors = FALSE))
    } else {
      data.frame(score = numeric(0), comment = character(0),
                 timestamp = character(0), stringsAsFactors = FALSE)
    }
  }
  
  read_visits <- function() {
    if (file.exists(VISITS_FILE)) {
      tryCatch({
        df <- read.csv(VISITS_FILE, stringsAsFactors = FALSE)
        for (col in VISITS_COLS) if (!col %in% names(df)) df[[col]] <- NA
        df[, VISITS_COLS, drop = FALSE]
      }, error = function(e)
        data.frame(date = character(0), analyzed = integer(0), stringsAsFactors = FALSE))
    } else {
      data.frame(date = character(0), analyzed = integer(0), stringsAsFactors = FALSE)
    }
  }
  
  isolate({
    new_visit <- data.frame(
      date     = as.character(as.Date(Sys.time(), tz = "Asia/Bangkok")),
      analyzed = 0L, stringsAsFactors = FALSE)
    tryCatch(
      write.csv(safe_rbind(read_visits(), new_visit, VISITS_COLS), VISITS_FILE, row.names = FALSE),
      error = function(e) NULL)
  })
  
  ratings_data <- reactivePoll(5000, session,
                               checkFunc = function() if (file.exists(RATINGS_FILE)) file.info(RATINGS_FILE)$mtime else Sys.time(),
                               valueFunc  = read_ratings)
  
  visits_data <- reactivePoll(5000, session,
                              checkFunc = function() if (file.exists(VISITS_FILE)) file.info(VISITS_FILE)$mtime else Sys.time(),
                              valueFunc  = read_visits)
  
  observeEvent(result_data(), {
    req(result_data())
    tryCatch({
      visits <- read_visits()
      if (nrow(visits) > 0) {
        visits$analyzed[nrow(visits)] <- 1L
        write.csv(visits[, VISITS_COLS, drop = FALSE], VISITS_FILE, row.names = FALSE)
      }
    }, error = function(e) NULL)
  })
  
  output$total_visits   <- renderText({ nrow(visits_data()) })
  output$total_analysis <- renderText({ sum(visits_data()$analyzed, na.rm = TRUE) })
  
  output$avg_app_rating <- renderText({
    r <- ratings_data()
    if (nrow(r) == 0) return("-")
    paste0(round(mean(r$score, na.rm = TRUE), 1), " / 5")
  })
  
  output$total_ratings <- renderText({ paste0(nrow(ratings_data()), " รีวิว") })
  
  output$plot_daily_visits <- renderPlot({
    v <- visits_data()
    if (nrow(v) == 0) {
      return(ggplot() +
               annotate("text", x = 0.5, y = 0.5, label = "ยังไม่มีข้อมูล", color = "#a0aec0", size = 5) +
               theme_void())
    }
    v$date <- as.Date(v$date)
    df_count <- as.data.frame(table(v$date))
    names(df_count) <- c("date", "count")
    df_count$date <- as.Date(as.character(df_count$date))
    ggplot(df_count, aes(x = date, y = count)) +
      geom_col(fill = "#2b6cb0", width = 0.5) +
      geom_text(aes(label = count), vjust = -0.4, fontface = "bold", size = 4) +
      labs(x = NULL, y = "จำนวนครั้ง") +
      scale_x_date(date_labels = "%d %b") +
      theme_minimal(base_family = "sans") +
      theme(axis.text = element_text(size = 11), panel.grid.minor = element_blank())
  })
  
  output$rating_chart_or_msg <- renderUI({
    r <- ratings_data()
    if (nrow(r) == 0) {
      return(div(style = "text-align:center; padding:40px; color:#a0aec0;",
                 tags$p(style = "font-size:1rem;",
                        "\u2b50 ยังไม่มีคะแนน กดปุ่ม 'ให้คะแนน' มุมขวาล่างได้เลยครับ/ค่ะ")))
    }
    df_r <- data.frame(stars = factor(r$score, levels = 1:5))
    output$plot_app_rating <- renderPlot({
      ggplot(df_r, aes(x = stars, fill = stars)) +
        geom_bar(show.legend = FALSE, width = 0.6) +
        scale_fill_manual(values = c("#fed7d7","#feebc8","#fefcbf","#c6f6d5","#bee3f8")) +
        labs(x = "คะแนน (ดาว)", y = "จำนวนผู้ให้คะแนน") +
        theme_minimal(base_family = "sans") +
        theme(axis.text = element_text(size = 12))
    })
    plotOutput("plot_app_rating")
  })
  
  output$review_table_ui <- renderUI({
    r <- ratings_data()
    comments <- r[!is.na(r$comment) & trimws(r$comment) != "", ]
    if (nrow(comments) == 0) {
      return(div(style = "text-align:center; padding:30px; color:#a0aec0;",
                 tags$p(style = "font-size:1rem;", "\U0001f4ac ยังไม่มีความคิดเห็น")))
    }
    rows <- lapply(nrow(comments):1, function(i) {
      row <- comments[i, ]
      div(style = "border-bottom:1px solid #e2e8f0; padding:14px 0;",
          fluidRow(
            column(2,
                   tags$span(style = "color:#f6ad55; font-size:1.1rem;",
                             paste0(strrep("\u2605", row$score), strrep("\u2606", 5 - row$score))),
                   br(),
                   tags$small(style = "color:#a0aec0; font-size:0.8rem;",
                              tryCatch(format(as.POSIXct(row$timestamp), "%d %b %Y %H:%M"),
                                       error = function(e) row$timestamp))
            ),
            column(10,
                   tags$p(style = "margin:0; font-size:1rem; color:#2d3748; line-height:1.6;",
                          row$comment)
            )
          )
      )
    })
    div(rows)
  })
  
  # ---- ให้คะแนน ----
  rating_labels <- c("1"="\U0001f61e ไม่พอใจมาก","2"="\U0001f615 ไม่ค่อยพอใจ",
                     "3"="\U0001f610 พอใช้ได้","4"="\U0001f60a พอใจ","5"="\U0001f929 พอใจมากที่สุด")
  
  output$rating_label <- renderUI({
    req(input$app_rating)
    tags$p(style = "font-size:1rem; font-weight:600; color:#2b6cb0; margin:0;",
           rating_labels[as.character(input$app_rating)])
  })
  
  observeEvent(input$submit_rating, {
    req(input$app_rating)
    comment_val <- tryCatch(as.character(input$rating_comment), error = function(e) "")
    new_row <- data.frame(
      score     = as.numeric(input$app_rating),
      comment   = comment_val,
      timestamp = format(Sys.time(), tz = "Asia/Bangkok", usetz = FALSE),
      stringsAsFactors = FALSE
    )
    write.csv(safe_rbind(read_ratings(), new_row, RATINGS_COLS), RATINGS_FILE, row.names = FALSE)
    output$rating_result <- renderUI({
      div(style = "background:#c6f6d5; border-radius:10px; padding:14px;",
          tags$p(style = "color:#276749; font-weight:700; margin:0;",
                 paste0("\u2705 ขอบคุณสำหรับคะแนน ",
                        strrep("\u2605", input$app_rating),
                        " (", input$app_rating, "/5) ครับ/ค่ะ")))
    })
    session$sendCustomMessage("closeRatingModal", list())
  })
}

shinyApp(ui = ui, server = server)