########### Part 1 ################

# Setting up the dataframe
Dublin <- c(18.5,19.2,20.1,18.9,21.0,19.8,20.5,19.6,18.7,21.2,20.4,19.9)
Berlin <- c(17.9,18.8,19.5,20.0,18.6,19.2,20.1,18.9,19.8,20.5,21.1,19.7)


# Combine vectors into dataframe
Distribution_Data <- data.frame(
 Dublin,
 Berlin
)

View(Distribution_Data)

# check the summary for each column
summary(Distribution_Data)


library(ggplot2)
windows(20,10)

# arrange plots in 1 rows and 2 column
par(mfrow = c(1, 2))
boxplot(
  Distribution_Data$Dublin,
  main="Box plot for Dublin",
  ylab="Processed Orders"
)
boxplot(
  Distribution_Data$Berlin,
  main="Box plot for Berlin",
  ylab="Processed Orders"
)


########### Part 2 ################

# Load the dataset
University_Student_Dataset <- read.csv('University_Student_Dataset.csv')
View(University_Student_Dataset)

#check the structure of the dataset
str(University_Student_Dataset)


# Q1 

University_Student_Dataset$Admission_Date <- as.Date(
  University_Student_Dataset$Admission_Date,
  format = "%d-%m-%Y"
)
str(University_Student_Dataset)

# Q2 

# check the names of the columns
names(University_Student_Dataset)

library(data.table)

# set the new column names
setnames(University_Student_Dataset, old = c("Student_Name", "Admission_Date", "Programme_Level", "Attendance_Percentage", "Tuition_Fees", "Amount_Paid" ), 
         new = c("Full_Name", "Date_of_Enrollment", "Programme", "Attendance", "Total_Fees", "Fees_Paid"))


View(University_Student_Dataset)

# check updated names
names(University_Student_Dataset)


# Q3
##### remove columns

# remove emergency_contact
University_Student_Dataset <- subset(
  University_Student_Dataset,
  select = -Emergency_Contact
)

# remove hostel required
University_Student_Dataset <- subset(
  University_Student_Dataset,
  select = -Hostel_Required
)

# remove faculty assigned
University_Student_Dataset <- subset(
  University_Student_Dataset,
  select = -Faculty_Assigned
)

# remove blood_group
University_Student_Dataset <- subset(
  University_Student_Dataset,
  select = -Blood_Group
)

View(University_Student_Dataset)


# Q4
attach(University_Student_Dataset)
University_Student_Dataset$Academic_Status[
  Attendance < 60 & GPA < 2.0
] <- "At Risk"
View(University_Student_Dataset)
detach(University_Student_Dataset)


# Q5
attach(University_Student_Dataset)
University_Student_Dataset$Scholarship_Status[GPA > 3.7] <- "Merit Scholarship"
View(University_Student_Dataset)
detach(University_Student_Dataset)


# Q6

attach(University_Student_Dataset)
University_Student_Dataset$Balance_Fees <- Total_Fees - Fees_Paid
View(University_Student_Dataset)
detach(University_Student_Dataset)

# Q7

# find number of students with city_code3 and city_code5 enrolled in departments
attach(University_Student_Dataset)
City_Code3 <- subset(University_Student_Dataset, City_Code == 3)
City_Code5 <- subset(University_Student_Dataset, City_Code == 5)

City_Code3_Code5 <- rbind(
  City_Code3,
  City_Code5
)

# there are 39 students with city code 3 and 5
nrow(City_Code3_Code5)


detach(University_Student_Dataset)

# Q8

# total number of students enrolled in undergraduate program
attach(University_Student_Dataset)
Number_UG_Students <- subset(University_Student_Dataset, Programme == "Undergraduate")

# Number of undergraduate students are 80
nrow(Number_UG_Students)


Number_PG_Students <- subset(University_Student_Dataset, Programme == "Postgraduate")

# Number of post graduate students are 70
nrow(Number_PG_Students)



# Q9 

######### Bar Chart ########
windows(20,20)


Department_Count<-table(University_Student_Dataset$Department)

barplot(Department_Count,
        main = "Students Distribution by Department",
        xlab = "Department",
        ylab = "Number of Students",
        las = 3)

# Computer science has the highest number of students
Highest_Student_Department <- names(which.max(Department_Count))
Highest_Student_Department

# Business department has the lowest number of students
Lowest_Student_Department <- names(which.min(Department_Count))
Lowest_Student_Department


# Q10

# Add university admissions dataset
University_New_Admissions <- read.csv("University_New_Admissions.csv")
View(University_New_Admissions)

names(University_Student_Dataset)
names(University_New_Admissions)

#set new column names
setnames(University_New_Admissions, 
         old = c("Student_Name", "Admission_Date", "Programme_Level", "Attendance_Percentage", "Tuition_Fees", "Amount_Paid" ), 
         new = c("Full_Name", "Date_of_Enrollment", "Programme", "Attendance", "Total_Fees", "Fees_Paid"))
names(University_New_Admissions)

# remove blood group
University_New_Admissions <- subset(
  University_New_Admissions,
  select = -Blood_Group
)
names(University_New_Admissions)

# Add city code of 8 
University_New_Admissions$City_Code <- 8
View(University_New_Admissions)

# Add computer science as the department
University_New_Admissions$Department <- "Computer Science"
View(University_New_Admissions)

# check the structure
str(University_New_Admissions)

# change the structure of date of enrolment to date
University_New_Admissions$Date_of_Enrollment <- as.Date(
  University_New_Admissions$Date_of_Enrollment,
  format = "%d/%m/%Y"
)

# check the structure
str(University_New_Admissions)

attach(University_New_Admissions)
University_New_Admissions$Balance_Fees <- Total_Fees - Fees_Paid
View(University_New_Admissions)
detach(University_New_Admissions)


# Merge both datasets into one

Univeristy_Merged <- rbind(
  University_Student_Dataset,
  University_New_Admissions
)

View(Univeristy_Merged)

names(University_Student_Dataset)
names(University_New_Admissions)
