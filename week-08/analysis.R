#タスク2
library(RMeCab)
s <- "ご飯を食べた"

result1 <- RMeCabC(s)
result1

result2 <- RMeCabC(s, 1)
result2

#タスク2-2
result3 <- RMeCabText("kisoenshuS.txt")
class(result3)
View(result3)

#タスク2-3
result4 <- RMeCabFreq("kisoenshuS.txt")
class(result4)
View(result4)

#タスク3
#  (1) 外部パッケージのインストール
# install.packages(c("wordcloud"), dependencies=TRUE)
library("wordcloud")
par(family= "HiraKakuProN-W3") # 日本語フォント

# (2) 頻度表の結果からワードクラウドを作成
wordcloud(words = result4$Term, freq = result4$Freq)
title(main = "NE23-1144A")

# (３) min.freq引数を変えてみる
min_freq <- 1
wordcloud(words = result4$Term, freq = result4$Freq, min.freq = min_freq)
title(main = sprintf("NE23-1144A : min.freq=%s", min_freq))

#タスク4
# install.packages("rvest")
library(rvest)
kisoenshuS <- read_html("https://syllabus.acc.senshu-u.ac.jp/syllsenshu/slbssbdr.do?value(risyunen)=2024&value(semekikn)=1&value(kougicd)=32144&value(crclumcd)=606100")
xpath <- '/html/body/div/div[2]/table/tbody/tr/td[1]/div[2]/form/div[2]/table/tbody/tr[3]/td[3]'
element <- html_element(kisoenshuS, xpath = xpath)
result5 <- html_text(element)
print(result5)

#タスク4-4
new_xpath <- '/html/body/div/div[2]/table/tr/td[1]/div[2]/form/div[2]/table/tr[3]/td[3]'
element <- html_element(kisoenshuS, xpath = new_xpath)
result6 <- html_text(element)
print(result6)

#タスク4-5
new_xpath2 <- '/html/body/div/div[2]/table/tr/td[1]/div[2]/form/div[2]/table/tr[15]/td[3]'
element <- html_element(kisoenshuS, xpath = new_xpath2)
result6 <- html_text(element)
sprintf("tr=15 : %s",result6)

#タスク4-6
kisoenshuS <- read_html("https://syllabus.acc.senshu-u.ac.jp/syllsenshu/slbssbdr.do?value(risyunen)=2024&value(semekikn)=1&value(kougicd)=32194&value(crclumcd)=606100")
xpath <- '/html/body/div/div[2]/table/tr/td[1]/div[2]/form/div[2]/table/tr[3]/td[3]'
element <- html_element(kisoenshuS, xpath = xpath)
result7 <- html_text(element)
print(result7)

#タスク5-1
get_text_from_url_xpath <- function(url, xpath) {
  dom <- read_html(url) #
  element <- html_element(dom, xpath = xpath) #
  result <- html_text(element) #
  return(result)
}
# urlとして基礎演習Sのシラバス
url <- "https://syllabus.acc.senshu-u.ac.jp/syllsenshu/slbssbdr.do?value(risyunen)=2024&value(semekikn)=1&value(kougicd)=32144&value(crclumcd)="
# xpathとして、科目名の内容に相当するものを指定
xpath <- "/html/body/div/div[2]/table//tr/td[1]/div[2]/form/div[2]/table//tr[3]/td[3]"
# 関数に引数を与えて実行
result <- get_text_from_url_xpath(url, xpath)
# 科目名（基礎演習Ｓ）を取得できたか確認
result

# 5-2
# （2）kougicdとXPathを与えると、テキストが返ってくる関数を自作
get_text_from_kougicd_xpath <- function(kougicd, xpath) {
  url <- paste0("https://syllabus.acc.senshu-u.ac.jp/syllsenshu/slbssbdr.do?value(risyunen)=2024&value(semekikn)=1&value(kougicd)=", kougicd, "&value(crclumcd)=")
  result <- get_text_from_url_xpath(url, xpath)
  return (result)
}
# 基礎演習、応用演習のkougicdを使って関数を実行
# 科目名を取得できたか確認
for(id in c(32144, 32148, 32182, 32186, 32190, 32194, 32198, 32202)) {
  result <- get_text_from_kougicd_xpath(id, xpath)
  print (result)
  Sys.sleep(1) # 1秒間隔をあける
}

#タスク5-3
save_text_from_kougicd_xpath <- function(kougicd, xpath) {
  result <- get_text_from_kougicd_xpath(kougicd,xpath)#
    print(result) # for Debug
  file_name = paste0(kougicd, ".txt")
  f <- file(file_name, "w")
  writeLines(text = result, con = f)
  close(f)
}

for(id in c(32144, 32148, 32182, 32186, 32190, 32194, 32198, 32202)) {
  save_text_from_kougicd_xpath(id, xpath)
  Sys.sleep(1) # 1秒間隔をあける
}
