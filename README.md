## SARIMA Forecasting — U.S. Natural Gas Consumption

### English

#### Project overview
This project analyzes monthly U.S. natural gas consumption and uses a seasonal time-series model to forecast future consumption.

#### My contribution
I was responsible for **Practical Exercise 3**, including time-series exploration, data transformation, SARIMA model selection, residual diagnostics, and forecasting with 95% confidence intervals.

#### Data and methodology
- Dataset: U.S. natural gas consumption
- Source: U.S. Energy Information Administration (EIA)
- Frequency: Monthly
- Period: January 2019 – August 2025
- Unit: Billion cubic feet (Bcf)
- Applied a logarithmic transformation and regular and seasonal differencing to address trend and seasonality.
- Compared candidate SARIMA models using AIC, AICc, and BIC.
- Examined residual plots, ACF/PACF, and Ljung–Box test results.
- Produced a 12-month-ahead forecast with 95% confidence intervals.

#### Selected model
The selected model was **SARIMA(0, 1, 1)(0, 1, 1)[12]**, based on the information criteria comparison.

---

## Dự báo SARIMA — Tiêu thụ khí tự nhiên tại Hoa Kỳ

### Tiếng Việt

#### Tổng quan
Bài thực hành phân tích chuỗi thời gian sản lượng tiêu thụ khí tự nhiên hằng tháng tại Hoa Kỳ và sử dụng mô hình chuỗi thời gian có yếu tố mùa vụ để dự báo.

#### Phần tôi phụ trách
Tôi phụ trách **Bài thực hành 3**, gồm khám phá chuỗi thời gian, biến đổi dữ liệu, lựa chọn mô hình SARIMA, chẩn đoán phần dư và dự báo kèm khoảng tin cậy 95%.

#### Dữ liệu và phương pháp
- Bộ dữ liệu: Sản lượng tiêu thụ khí tự nhiên tại Hoa Kỳ
- Nguồn: Cơ quan Thông tin Năng lượng Hoa Kỳ (EIA)
- Tần suất: Hằng tháng
- Giai đoạn: Tháng 01/2019 – tháng 08/2025
- Đơn vị: Tỷ feet khối (Bcf)
- Áp dụng biến đổi logarit, sai phân thường và sai phân mùa vụ để xử lý xu hướng và tính mùa vụ.
- So sánh các mô hình SARIMA ứng viên bằng AIC, AICc và BIC.
- Chẩn đoán phần dư qua đồ thị phần dư, ACF/PACF và kiểm định Ljung–Box.
- Dự báo 12 tháng tiếp theo kèm khoảng tin cậy 95%.

#### Mô hình được lựa chọn
Mô hình được chọn là **SARIMA(0, 1, 1)(0, 1, 1)[12]**, dựa trên kết quả so sánh các tiêu chuẩn thông tin.
