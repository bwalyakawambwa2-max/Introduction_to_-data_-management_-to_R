# Using R as a calculator, Zambart R training.
12 + 3
# Write names of all PHD students
Research_students <- c("Richard","Caren","Theresa","Ronald", "Emmanuel", "Chibwaya") 
Research_students
class(Research_students )
# Temperatures in Lusaka for the next week 
temperatures <- c(31, 30, 27, 29,32,32,31)
temperatures
class(temperatures)

#division
12/6

# multiplication 
123*234

#power 
12^3

#subtraction 
12-5

#square root
sqrt(144)

#exponet
exp(0.158)

#LOg
log(5)

# assign operators " <- ", = sign can also be used. 

#Characters are always put in quotation marks.e.g "Bwalya", Numeric are not put in quotation marks but are separated by a comma.
# TRUE, can also be written as T , sample as FALSE ,F.
# TO UNDO WE DO CONTROL Z 
# THE FUNCTION CALLED CLASS, this defines the kind of data you are dealing with.
# logical operators.
#Data cleaning resolves the combination of different data types.



#introduction to R objects 
#Vectors 
v <- c(10,5, 25,39,50,345, 67,1001, 45, 67)
# how to call the vectors.
v

#how to return the second element
v[2]


Research_students[6]

# length tells us how long the dataset is 
length(v)

# how to identify different values on different places.
v[3:9]
v[c(1,4,9)]

temperatures
temperatures[temperatures>23]
temperatures[-1]# - means do not give me position one for example. 
temperatures[-2:-6]



#Matrices 
#option: 1: combine vectors 
ID <- 1:9
Height <- c(165,160,162,184,189,175,172,179,152)

m1 <- cbind(ID,Height)
m1
class(m1)
help(matrix)

#option 2 ; Create directly
m2 <- matrix(
  c(1,165, 2,169, 3,162, 4,184, 5,189,6,175, 7,172, 8,179, 9,152),
  ncol = 2,
  byrow =TRUE
)
colnames(m2) <- c("ID", "Height")
m2


m3 <- matrix(
  c(1,165, 2,169, 3,162, 4,184, 5,189,6,175, 7,172, 8,179, 9,152),
  nrow = 9,
  byrow =TRUE
)
colnames(m3) <- c("ID", "Height")
m3

# matrix [Roman, catholic]
m2[1,] # for matrices 
m2[10] 
m2[,2]

#index the 6th row and 2nd column
m2[6,2]
m2[,"Height"]

m2[3:9,"Height"]

ww#data frame 



# Data_Frame
#
df <- data.frame( country = c("Zambia", "UK", "Brazil", "France", "Morocco", "Japan", "Mexico",
                              "Denmark","New Zealand", "Nigeria"),
                  Mean_temperature = c(32, 8.45, 24.95, 10.70, 17.10, 11.15, 21.00, 6.95, 19.53, 27.00)
)
#Indexing 
df
class(df)
str(df)
dim(df)
names(df)

df[1, ]
df [, 1]
df$country
df[1:3, "country"]
c("Country", "mean temperature ")

#lists 
#Definition: List contains objects of different types and different lengths
#$can call out name e.g $name 
#objects types S3 AND S4

# Conditions 
#look at variable 
df$Mean_temperature>30

#create a condidtion 
df$Mean_temperature>30
#extract values where the condidtion is TRUE 
df$Mean_temperature > 20
df$Mean_temperature[df$Mean_temperature > 20]
df[df$Mean_temperature > 20,]
dim(df$Mean_temperature)

df$Mean_temperature >20 c("country")
#AND: TEMPERATURE BETWEEN 10 AND 20 
df[df$Mean_temperature >=10 & df$Mean_temperature<=20,]

#OR:TEMPERATURE <10 OR >25
df[df$Mean_temperature < 10 |df$Mean_temperature > 25,]

#among or instead of %
df[df$country%in% c("uk", "Brazil", "Zambia"), ]

#Mean temperature among values >20
mean(df$Mean_temperature[df$Mean_temperature >20])

