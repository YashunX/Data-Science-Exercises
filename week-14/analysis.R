#1####
# データの読み込み
bike_df <- read.csv("day.csv")
bike_df
# データセットの大きさを確認
dim(bike_df)
# データセットの要約
summary(bike_df)
#Structure of dataset
str(bike_df)
# 変数名の変更
names(bike_df)<-c('rec_id','datetime','season','year','month','holiday','weekday','workingday','weather_condition','temp','atemp','humidity','windspeed','total_count')
#Read the data
head(bike_df,5)
#Typecasting the datetime and numerical attributes to category

bike_df$datetime<- as.Date(bike_df$datetime)
bike_df$year<-as.factor(bike_df$year)
bike_df$month<-as.factor(bike_df$month)
bike_df$season <- as.factor(bike_df$season)
bike_df$holiday<- as.factor(bike_df$holiday)
bike_df$weekday<- as.factor(bike_df$weekday)
bike_df$workingday<- as.factor(bike_df$workingday)
bike_df$weather_condition<- as.factor(bike_df$weather_condition)
#Missing values in dataset
missing_val<-data.frame(apply(bike_df,2,function(x){sum(is.na(x))}))
names(missing_val)[1]='missing_val'
missing_val

#2
#季節ごとのカウントの月次分布の縦棒プロット
ggplot(bike_df,aes(x=month,y=total_count,fill=season))+theme_bw()+geom_col()+
  labs(x='Month',y='Total_Count',title='Season wise monthly distribution of counts')
#カウントの平日ごとの月次分布の縦棒プロット
ggplot(bike_df,aes(x=month,y=total_count,fill=weekday))+theme_bw()+geom_col()+
  labs(x='Month',y='Total_Count',title='Weekday wise monthly distribution of counts')
#バイオリンのカウントの年次分布のプロット
ggplot(bike_df,aes(x=year,y=total_count,fill=year))+geom_violin()+theme_bw()+
  labs(x='Year',y='Total_Count',title='Yearly wise distribution of counts')
#休日ごとのカウント数の分布の縦棒プロット
ggplot(bike_df,aes(x=holiday,y=total_count,fill=season))+geom_col()+theme_bw()+
  labs(x='holiday',y='Total_Count',title='Holiday wise distribution of counts')
#稼働日ごとの件数分布の縦棒プロット
ggplot(bike_df,aes(x=workingday,y=total_count,fill=season))+geom_col()+theme_bw()+
  labs(x='workingday',y='Total_Count',title='Workingday wise distribution of counts')
#カウントのweather_condition分布の縦棒プロット
ggplot(bike_df,aes(x=weather_condition,y=total_count,fill=season))+geom_col()+theme_bw()+
  labs(x='Weather_condition',y='total_count',title='Weather_condition distribution of counts')
#total_count_outliers の箱ひげ図
par(mfrow=c(1, 1))#グラフ領域を1列1行に分割します
boxplot(bike_df$total_count,main='Total_count',sub=paste(boxplot.stats(bike_df$total_count)$out))
#外れ値の箱ひげ図
par(mfrow=c(2,2))
#温度外れ値の箱ひげ図
boxplot(bike_df$temp, main="Temp",sub=paste(boxplot.stats(bike_df$temp)$out))
#湿度の外れ値の箱ひげ図
boxplot(bike_df$humidity,main="Humidity",sub=paste(boxplot.stats(bike_df$humidity)$out))
#風速外れ値の箱ひげ図
boxplot(bike_df$windspeed,main="Windspeed",sub=paste(boxplot.stats(bike_df$windspeed)$out))
#DMwRライブラリをロードします
library(DMwR)
#風速と湿度の変数のサブセットを作成する
wind_hum<-subset(bike_df,select=c('windspeed','humidity'))
#Wind_hum の列名
cnames<-colnames(wind_hum)
for(i in cnames){
  val=wind_hum[,i][wind_hum[,i] %in% boxplot.stats(wind_hum[,i])$out] #外れ値
  wind_hum[,i][wind_hum[,i] %in% val]= NA  # 外れ値を NA に置き換えます
}
#平均補完法を使用した欠損値の補完
wind_hum$windspeed[is.na(wind_hum$windspeed)]<-mean(wind_hum$windspeed,na.rm=T)
wind_hum$humidity[is.na(wind_hum$humidity)]<-mean(wind_hum$humidity,na.rm=T)
#代入データを置き換えるために風速と湿度の変数を削除します
new_df<-subset(bike_df,select=-c(windspeed,humidity))
#new_df と Wind_hum データ フレームを組み合わせたもの
bike_df<-cbind(new_df,wind_hum)
head(bike_df,5)

#3
#クイントル-クイントル正規プロット
qqnorm(bike_df$total_count)
#クイントル-クイントルライン
qqline(bike_df$total_count)
#相関関係のコルグラムをロードします
#install.packages("corrgram")
library(corrgram)
#相関プロット
corrgram(bike_df[,10:14],order=F,upper.panel=panel.pie,text.panel=panel.txt,main='Correlation Plot')
#関数とベクトルの purrr ライブラリをロードします
library(purrr)
#単純なランダムなリサンプリングに基づいてデータセットを分割する
train_index<-sample(1:nrow(bike_df),0.7*nrow(bike_df))
train_data<-bike_df[train_index,]
test_data<-bike_df[-train_index,]
dim(train_data)
dim(test_data)

#トレーニングとテストのデータを読み取る
head(train_data,5)
head(test_data,5)
#Create a new subset for train attributes
train<-subset(train_data,select=c('season','year','month','holiday', 'weekday','workingday','weather_condition','temp','humidity','windspeed','total_count'))
#Create a new subset for test attributes
test<-subset(test_data,select=c('season','year','month','holiday','weekday','workingday','weather_condition','temp','humidity','windspeed','total_count'))
head(train,5)
head(test,5)
#create a new subset for train categorical attributes
train_cat_attributes<-subset(train,select=c('season','holiday','workingday','weather_condition','year'))
#create a new subset for test categorical attributes
test_cat_attributes<-subset(test,select=c('season','holiday','workingday','weather_condition','year'))
#create a new subset for train numerical attributes
train_num_attributes<-subset(train,select=c('weekday','month','temp','humidity','windspeed','total_count'))
#create a new subset for test numerical attributes
test_num_attributes<-subset(test,select=c('weekday','month','temp', 'humidity','windspeed','total_count'))
#load the caret library
library(caret)
#other variables along with target variable to get dummy variables
othervars<-c('month','weekday','temp','humidity','windspeed','total_count')
set.seed(2626)
#Categorical variables
vars<-setdiff(colnames(train),c(train$total_count,othervars))
#formula pass through encoder to get dummy variables
f <- paste('~', paste(vars, collapse = ' + '))
#encoder is encoded the categorical variables to numeric
encoder<-dummyVars(as.formula(f), train)
#Predicting the encode attributes
encode_attributes<-predict(encoder,train)
#Binding the train_num_attributes and encode_attributes
train_encoded_attributes<-cbind(train_num_attributes,encode_attributes)
head(train_encoded_attributes,5)

set.seed(5662)
#Categorical variables
vars<-setdiff(colnames(test),c(test$total_count,othervars))
#formula pass through encoder to get dummy variables
f<- paste('~',paste(vars,collapse='+'))
#Encoder is encoded the categorical variables to numeric
encoder<-dummyVars(as.formula(f),test)
#Predicting the encoder attributes
encode_attributes<-predict(encoder,test)
#Binding the test_num_attributes and encode_attributes
test_encoded_attributes<-cbind(test_num_attributes,encode_attributes)
head(test_encoded_attributes,5)

#Set seed to reproduce the results of random sampling
set.seed(672)
#training the lr_model
lr_model<-lm(train_encoded_attributes$total_count~.,train_encoded_attributes[,-c(6)])
#Summary of the model
summary(lr_model)

#Cross validation prediction
#To ignore warning messages
options(warn=-1)
#Set seed to reproduce results of random sampling
set.seed(623)
#Cross validation resampling method
train.control<-trainControl(method='CV',number=3)
#Cross validation prediction
CV_predict<-train(total_count~.,data=train_encoded_attributes,method='lm',trControl=train.control)
#Summary of cross validation prediction
summary(CV_predict)

#5####
library(tidymodels)
new_bike_df <- bike_df %>%
  select(season, year, month, holiday, weekday, workingday, weather_condition, temp, humidity, windspeed, total_count)

set.seed(1)
data_split <- initial_split(new_bike_df, prop = 0.7)
train_data <- training(data_split)
test_data <- testing(data_split)

#6
# レシピの作成
recipe <- recipe(total_count ~ season + holiday + workingday + weather_condition + year, data = new_bike_df) %>%
  step_dummy(all_nominal())

#7
# 線形回帰モデルの設定
linear_reg_model <- linear_reg() %>%
  set_engine("lm") %>%
  set_mode("regression")

# ワークフローの作成と訓練
workflow <- workflow() %>%
  add_model(linear_reg_model) %>%
  add_recipe(recipe) %>%
  fit(data = train_data)

# テストデータセットでの予測
predictions <- predict(workflow, new_data = test_data)

# 性能評価
results <- bind_cols(test_data, predictions) %>%
  metrics(truth = total_count, estimate = .pred)

#グラフ
library(ggplot2)

# 実際の値と予測値を組み合わせる
comparison_df <- bind_cols(test_data, predictions) %>%
  rename(predicted_count = .pred)

# 散布図の作成
ggplot(comparison_df, aes(x = total_count, y = predicted_count)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "blue", se = FALSE) +
  theme_minimal()
