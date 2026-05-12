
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

######### Pie Chart ########
windows(20,20)

Department_Count<-table(University_Student_Dataset$Department)

# Percentage
Department_Percent <- prop.table(Department_Count) * 100

labels <- paste(
  names(Department_Count),
  round(Department_Percent, 1),
  "%"
)

pie(Department_Count,
    labels = labels,
    main = "Students Distribution by Department")