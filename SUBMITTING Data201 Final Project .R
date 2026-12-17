#Base Inputs
#-------- 
# importing dataset
myData <- read.csv("Downloads/22ew-dxez_version_100.csv")
View(myData)

#Renaming every column
names(myData)<- c("Bond_Serie","Loan_Amount","Purchase_Date","Year","Loan_to_Value","Type_Loan","Advanced_Money","Terms",
                  "County","Zipcode","Family_Number","Property_Type","Housing_Type","Household_Size")


myData<-myData[,-1] #getting rid of Bond_Serie

#Changing Date --> maybe get rid of later on since there's the column "year"
myData$Purchase_Date<-as.Date(myData$Purchase_Date)
View(myData)
#------

#Visualizing types of Loan and creating new column for making Conventional=1 and Set=0
table(myData$Type_Loan)
myData$Conventional1_Set0<-ifelse(myData$Type_Loan=="Conventional",1,0)
table(myData$Conventional1_Set0)
myData<-myData[,-5] #Getting rid of the Type_Loan column

#Getting rid of word "Family" in the column and remaining with numbers only, AI used, and using table to check that the dat haven't been screwed
table(myData$Family_Number)
myData$Family_Number<-as.numeric(gsub(" .*", "", myData$Family_Number))
table(myData$Family_Number)

#Assigning a number to every type of property, AI used and checking with table function
table(myData$Property_Type)
myData$Property_Type<-as.numeric(factor(myData$Property_Type,
                                        levels=c("Detached","Condominium","Cooperative","Attached",
                                                 "PUD","Manufactured","Not Available")))
table(myData$Property_Type)
View(myData)


#Quick example for online class
#table(myData$Year)

#Creating dummy variables for Housing Type
table(myData$Housing_Type)
myData$Existing_House<-ifelse(myData$Housing_Type=="Existing",1,0)
myData$New_House<-ifelse(myData$Housing_Type=="New",1,0)
myData<-myData[,-11] #Getting rid of Housing_Type
View(myData)
`

#Average of Loan Amount and Loan to value
mean(myData$Loan_Amount)
mean(myData$Loan_to_Value)


#Creating table for number of variables and for averages of loan amount and year using a loop
result_table<-data.frame(Year=NA, Num_Loans=NA, Avg_Loan=NA, Avg_LTV=NA)
for (i in 1:13) {
  result_table[i,1]<-2003+i
  result_table[i,2]<-length(which(myData$Year==2003+i))
  result_table[i,3]<-mean(myData$Loan_Amount[which(myData$Year==2003+i)])
  result_table[i,4]<-mean(myData$Loan_to_Value[which(myData$Year==2003+i)])
}
result_table


#Linear model Example
#myLinearModel<-lm(Loan_Amount ~ Year + Loan_to_Value + Advanced_Money +
                     Conventional1_Set0 + Family_Number + Property_Type +
                     Household_Size +Existing_House + New_House + Terms, data = myData)
#summary(myLinearModel)


#Bringing in a spreadsheet with the counties on NYS
myCounty2 <- read.csv("Downloads/CountySpreadsheet.csv")
myCounty2<-myCounty2[,-1]
myCounty2<-myCounty2[,-2]
myCounty2<-myCounty2[,-3]
myCounty2<-myCounty2[,-3]
myCounty2<-myCounty2[,-5]
names(myCounty2)<-c("County","FIPS","Latitude","Longitude")
View(myCounty2)


# The five major cities.
myCities<-data.frame(City=c("NYC", "Buffalo", "Rochester", "Syracuse", "Albany"),
                     Latitude=c(40.7128, 42.8864, 43.1610, 43.0469, 42.6526),
                     Longitude=c(-74.0060, -78.8784, -77.6109, -76.1444, -73.7562))
View(myCities)
View(myCounty2)

#Loop, converting degrees to radians and calculating the distance on a globe using Haversine Formula
for (i in 1:5) {
  lat1 <- myCounty2$Latitude * pi / 180
  lon1 <- myCounty2$Longitude * pi / 180
  lat2 <- myCities$Latitude[i] * pi / 180
  lon2 <- myCities$Longitude[i] * pi / 180
  a <- sin((lat2 - lat1) / 2)^2 + cos(lat1) * cos(lat2) * sin((lon2 - lon1) / 2)^2
  myCounty2[, paste0("Dist_", myCities$City[i])] <- 3958.8 * 2 * asin(sqrt(a))
}

#creating the distances for every city
myDistances <- c("Dist_NYC", "Dist_Buffalo", "Dist_Rochester", "Dist_Syracuse", "Dist_Albany")
myCounty2$Dist_Nearest_City <- apply(myCounty2[, myDistances], 1, min)
View(myCounty2)

#merging the distance from the nearest city to the dataset
myData <- merge(myData, myCounty2[, c("FIPS", myDistances, "Dist_Nearest_City")],
                by.x = "Zipcode", by.y = "FIPS", all.x = TRUE)
View(myData)
myData$Dist_Nearest_City <- myCounty2$Dist_Nearest_City[match(myData$Zipcode, myCounty2$FIPS)]
View(myData)


#standard deviation and summary
sd(myData$Loan_Amount)
summary(myData$Loan_Amount)
sd(myData$Loan_to_Value)
summary(myData$Loan_to_Value)

#histogram, boxplot, scatterplot and correlation
hist(myData$Loan_Amount)
boxplot(myData$Loan_Amount ~ myData$Year)
plot(myData$Advanced_Money, myData$Loan_Amount)
cor(myData$Advanced_Money, myData$Loan_Amount, use = "complete.obs")


#######REGRESSION ANALYSIS, 1,2,3 all cited in the Word Document, comparing results and ending up picking LinearModel2
myLinearModel1<-lm(Loan_Amount ~ Year + Loan_to_Value + Advanced_Money +
                     Conventional1_Set0 + Family_Number + Property_Type +
                     Household_Size + Existing_House + New_House + Terms, data = myData)
summary(myLinearModel1)

myLinearModel2<-lm(Loan_Amount ~ Year + Loan_to_Value + Advanced_Money +
                     Conventional1_Set0 + Family_Number + factor(Property_Type) +
                     Household_Size + Existing_House + New_House + Terms + Dist_Nearest_City, data = myData)
summary(myLinearModel2)

myLinearModel3<-lm(Loan_Amount ~ Year + Advanced_Money + Loan_to_Value +
                    Conventional1_Set0 + Family_Number + factor(Property_Type) +
                    Household_Size + Dist_Nearest_City, data = myData)
summary(myLinearModel3)


#Verifying the correlations between my data
cor(myData[,c("Year", "Loan_to_Value", "Advanced_Money", "Conventional1_Set0",
              "Family_Number", "Property_Type", "Household_Size", "Dist_Nearest_City")])
library(car)
vif(myLinearModel)

######################################


#EXTRAA, differences between before and after 2008, real estate crisis

#######BEFORE AND AFTER 2008
#Before 2008
myData_before2008<-myData[myData$Year < 2008, ]
myLinearModel_bf<-lm(Loan_Amount ~ Year + Advanced_Money + Loan_to_Value +
                       Conventional1_Set0 + Family_Number + factor(Property_Type) +
                       Household_Size + Dist_Nearest_City, data = myData_before2008)
summary(myLinearModel_bf)
View(myData_before2008)

#2008 and after
myData_after2008<-myData[myData$Year >= 2008, ]
myLinearModel_af<-lm(Loan_Amount ~ Year + Advanced_Money + Loan_to_Value +
                       Conventional1_Set0 + Family_Number + factor(Property_Type) +
                       Household_Size + Dist_Nearest_City, data = myData_after2008)
summary(myLinearModel_af)
View(myData_after2008)
