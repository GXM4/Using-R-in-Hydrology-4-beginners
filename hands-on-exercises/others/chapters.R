# ------------Chapter 2---------------#
#--------------------------------------
Q <- 125.4        # suv sarfi, m³/s
n <- 5L           # integer: kuzatuvlar soni
class(Q)
class(n)

#--------------------------------------
toshqin <- Q > 100    # TRUE
class(toshqin)

#--------------------------------------
daryo <- "Chirchiq"
class(daryo)

#--------------------------------------
sarf <- c(85.2, 125.4, 210.7) # oylik suv sarfi, m³/s
sarf[2] 
mean(sarf)                    # o'rtacha qiymat

#--------------------------------------
m <- matrix(c(85.2, 125.4, 210.7, 90.1, 130.8, 198.5),
            nrow = 2, byrow = TRUE)
rownames(m) <- c("2019", "2020")
colnames(m) <- c("Mart", "Aprel", "May")
m["2020", "May"]

#--------------------------------------
df <- data.frame(
   daryo  = c("Chirchiq", "Ohangaron", "Zarafshon"),
   sarf   = c(125.4, 22.8, 160.0),
   glyatsial = c(TRUE, FALSE, TRUE)
 )
df$sarf               # bitta ustun
df[df$sarf > 100, ]   # suv sarfi 100 dan yuqori daryolar

#--------------------------------------
gidropost <- list(nomi = "Hojikent", balandlik = 880,
              sarf = c(85.2, 125.4, 210.7))
gidropost$nomi
gidropost$sarf[3]

#--------------------------------------
fasl <- factor(c("bahor", "yoz", "bahor", "kuz", "qish"),
                levels = c("qish", "bahor", "yoz", "kuz"))
levels(fasl)       # toifalar  
table(fasl)        # har bir toifadagi kuzatuvlar soni

#--------------------------------------
1/0                  
-1/0                 
0/0 
sqrt(-1)             # NaN (ogohlantirish bilan)
sarf <- c(85.2, NA, 210.7, 180.3)  # ikkinchi kun uchun o'lchov yo'q
is.na(sarf)
mean(sarf)
mean(sarf, na.rm = TRUE)
x <- NULL
length(x)         

#--------------------------------------
Q <- 125.4          # tavsiya etiladi
Q = 125.4           # ishlaydi, lekin tavsiya etilmaydi
mean(x = c(1, 2))   # "=" funksiya argumenti uchun

#--------------------------------------
F <- 2.5; v <- 1.2  # ko'ndalang kesim yuzasi (m²) va tezlik (m/s)
Q <- F * v          # 3 m³/s
Q
2^3                  
17 %% 5              
17 %/% 5  

#--------------------------------------
colors()                  # barcha rang nomlari ro'yxati
length(colors())          # rang nomlari soni: 657
colors()[1:10]            # dastlabki 10 ta rang nomi
"blue" %in% colors()      # "blue" rangi bormi? TRUE

#--------------------------------------
# oddiy grafikni chizish
file2<-read.csv("C:/User/Data/Pskom_2021.csv")  # bu yerda foydalanuvchi o'z komptyuteridagi fayl yo'lini ko'rsatishi zarur
x<-file2$Day 		    #kunlarni belgilash
y<-file2$mean_T 		#haroratni belgilash
plot(x,y, type='l',col="black", lwd=1.5, 
     main="Pskom meteostansiyasi havo harorati", ylab="Harorat t (°C)",xlab="Kun")[C5.1]
abline(h=0, col="blue", lwd=1.5) #noldan gorizontal chiziq o'tkazish
points(x, y,col="blue") #qiymatlarni doira ko'rinishida ifodalash[

#--------------------------------------
# pch belgilari ro'yxatini chizish
p <- 1:25
x <- (p - 1) %% 5 + 1
y <- 5 - (p - 1) %/% 5

plot(x, y, pch = p, cex = 2.5, bg = "lightblue",
     xlim = c(0.5, 5.5), ylim = c(0.5, 5.5),
     axes = FALSE, xlab = "", ylab = "",
     main = "pch belgilari (1-25)")
text(x, y - 0.35, labels = p)

#--------------------------------------
#--------------------------------------
#--------------------------------------
#--------------------------------------
#--------------------------------------

