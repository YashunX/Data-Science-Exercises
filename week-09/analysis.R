#タスク1-2
#a
library(RMeCab)
#  (1) doDFでsylフォルダ内のファイルに対して、ターム・文書行列を作成
# 名詞・動詞・形容詞を対象に
result911 <- docDF("syl", type=1, pos=c("名詞", "動詞", "形容詞"))
View(result911)

# weight引数にtf*idfを指定
result912 <- docDF("syl", type=1, pos=c("名詞", "動詞", "形容詞"), minFreq=3, weight="tf*idf")
View(result912)

# weight引数にtf*idf*normを指定
result913 <- docDF("syl", type=1, pos=c("名詞", "動詞", "形容詞"), minFreq=3, weight="tf*idf*norm")
View(result913)

# 値の合計、二乗和を確認
colSums(result913[,4:5])
colSums(result913[,4:5]^2)

#タスク3
library(RMeCab)
# (1) NgramDF2関数の使用例
res <- NgramDF2("syl", type=1, N=2)
head(res, n=20)
#
res <- NgramDF2("syl", type=1, N=2, pos=c("名詞", "動詞"))
head(res, n=20)
#
res <- NgramDF2("syl", type=1, N=3, pos=c("名詞", "形容詞", "動詞"))
head(res, n=20)
#
res <- NgramDF2("syl", type=2, N=2)
head(res, n=20)
#
kamoku <- "kisoEnshuS"
fn <- paste0("syl", "/", kamoku, ".txt")
res <- NgramDF2(fn, type=0, N=2);
head(res, n=20)

#(2) collocate関数の使用例
lines <- readLines(fn)
lines
collocate(fn, node="は", span=1)
collocate(fn, node="は", span=2)
collocate(fn, node="は", span=3)
# collScores関数の使用例
res <- collocate(fn, node="は", span=2)
collScores(res, node="は", span=2)

#タスク3-add
kamoku <- "kisoEnshuS"
kamoku2 <- "kisoEnshuD"
fn2 <- paste0("syl", "/",kamoku2,".txt")

#基礎演習S
res1 <- collocate(fn, node="情報", span=4)
result3a <- collScores(res1, node="情報", span=4)
result3a

result3a$T_MI <- result3a$T * result3a$MI
result3a
head(arrange(result3a,desc(T_MI)),3)

#基礎演習D
res2 <- collocate(fn2, node="情報", span=4)
result3b <- collScores(res2, node="情報", span=4)
result3b

result3b$T_MI <- result3b$T * result3b$MI
result3b
head(arrange(result3b,desc(T_MI)),3)

#タスク4
# install.packages('igraph', dependencies = TRUE)
library(igraph)
pos = c("名詞", "動詞", "形容詞")
res <- NgramDF(fn, type=1, N=2, pos=pos) %>% subset(Freq>=2) #fnかfn2
graph <- graph_from_data_frame(res)

plot(graph, vertex.label=V(graph)$name, vertex.size=18,
     vertex.label.cex = 0.8, vertex.label.dist = 0,
     vertex.color = "SkyBlue", edge.arrow.size = 0.25,
     edge.width = 0.5, layout=layout.fruchterman.reingold,
     family = "HiraKakuProN-W3")

#タスク5-3
url <- "subject1.html"
dom <- read_html(url)  #(1)HTMLファイルを読み込む

# 科目名とシラバスURLのa要素を取得
xpath <- '//td[2]/a'
nodes <- html_elements(dom, xpath=xpath)
head (nodes, n=10) # 確認
# シラバスURL（href属性）
subj_urls <- html_attr(nodes, "href")

#タスク5-4
# kougicd（５桁の数字）
subj_cds <- sub(pattern = "^.*kougicd=(\\d{5})&.*", replacement = "\\1", subj_urls)
head(subj_cds, n=20) # 確認

#タスク5-5
xpath_teacher <- "//td[4]"
nodes_teacher <- html_elements(dom, xpath = xpath_teacher)
teacher_names <- html_text(nodes_teacher)

head(teacher_names, n=20) # 確認すると先頭に「担当教員」が入っている
teacher_names <- teacher_names[-1] # 先頭行を取り除く
head(teacher_names, n=20) # 確認

#タスク5-6
# ３つのベクトルをデータフレームにまとめる
subj_table <- data.frame(subj_cds, subj_names, subj_urls, teacher_names)
# データフレームの内容をcsvファイルとして保存
write.csv(subj_table, file="sub_table1.csv", row.names=F)
#---------------------------
#タスク5-7
url <- "subject2.html"
dom <- read_html(url)  #(1)HTMLファイルを読み込む

# 科目名とシラバスURLのa要素を取得
xpath <- '//td[2]/a'
nodes <- html_elements(dom, xpath=xpath)
head (nodes, n=10) # 確認
# シラバスURL（href属性）
subj_urls <- html_attr(nodes, "href")
head(subj_urls, n=10) #確認
# 科目名
subj_names <- html_text(nodes)
head(subj_names, n=20) # 確認
# kougicd（５桁の数字）
subj_cds <- sub(pattern = "^.*kougicd=(\\d{5})&.*", replacement = "\\1", subj_urls)
head(subj_cds, n=20) # 確認
# 同様にteacher_namesに担当者名入れる（コード省略）

xpath_teacher <- "//td[4]"
nodes_teacher <- html_elements(dom, xpath = xpath_teacher)
teacher_names <- html_text(nodes_teacher)

head(teacher_names, n=20) # 確認すると先頭に「担当教員」が入っている
teacher_names <- teacher_names[-1] # 先頭行を取り除く
head(teacher_names, n=20) # 確認

# ３つのベクトルをデータフレームにまとめる
subj_table2 <- data.frame(subj_cds, subj_names, subj_urls, teacher_names)
# データフレームの内容をcsvファイルとして保存
write.csv(subj_table2, file="sub_table2.csv", row.names=F)

#タスク5-8
# 2つのデータフレームを結合
subj_table3 <- rbind(subj_table, subj_table2)
# データフレームの内容をcsvファイルとして保存
write.csv(subj_table3, file="sub_table1&2.csv", row.names=F)
