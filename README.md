# HPLC
Read HPLC result
# Cài đặt các thư viện cần thiết
install.packages(c("pdftools", "tesseract", "stringr", "dplyr", "tibble"))
library(pdftools)
library(tesseract)
library(stringr)
library(dplyr)
library(tibble)

# Khởi tạo engine OCR (ngôn ngữ tiếng Anh, có thể đổi sang "vie" nếu cần tiếng Việt)
ocr_engine <- tesseract("eng")

# Hàm xử lý file PDF scan HPLC
read_hplc_scan_pdf <- function(pdf_path) {
  # Chuyển đổi từng trang PDF thành hình ảnh PNG
  images <- pdf_convert(pdf_path, format = "png", dpi = 300)
  
  # Nhận dạng chữ từ từng hình ảnh
  ocr_text <- sapply(images, function(img) {
    ocr(img, engine = ocr_engine)
  })
  
  # Ghép toàn bộ văn bản lại
  full_text <- paste(ocr_text, collapse = "\n")
  
  # Kiểm tra văn bản OCR (tùy chọn)
  cat("Văn bản nhận dạng OCR:\n", full_text, "\n\n")
  
  # Trích xuất các dòng chứa thông tin peak
  peak_lines <- str_extract_all(full_text, "Peak\\s*\\d+.*?(?=Peak\\s*\\d+|$)")[[1]]
  
  # Tạo bảng kết quả
  results <- tibble(
    Peak = integer(),
    RT = numeric(),
    Area = numeric(),
    Height = numeric(),
    Compound = character()
  )
  
  # Phân tích từng dòng peak
  for (line in peak_lines) {
    peak_num <- as.integer(str_extract(line, "Peak\\s*(\\d+)"))
    rt <- as.numeric(str_extract(line, "RT[:=]\\s*([0-9\\.]+)"))
    area <- as.numeric(str_extract(line, "Area[:=]\\s*([0-9]+)"))
    height <- as.numeric(str_extract(line, "Height[:=]\\s*([0-9]+)"))
    compound <- str_extract(line, "Compound[:=]\\s*([A-Za-z0-9\\s\\-]+)")
    compound <- str_replace(compound, "Compound[:=]\\s*", "")
    
    results <- add_row(results, Peak = peak_num, RT = rt, Area = area, Height = height, Compound = compound)
  }
  
  return(results)
}

# 🔗 Đường dẫn đến file PDF scan HPLC
pdf_file <- "C:/Users/yeuqu/OneDrive/Máy tính/hplc.pdf"

# 📊 Thực hiện phân tích
ketqua <- read_hplc_scan_pdf(pdf_file)

# 🖨️ Hiển thị kết quả
print(ketqua)
