## Case Study Lidl - Empfehlung Eigenschaften neue Süßigkeit
# ______________________________________________________________________________


# 1) Vorbereitung --------------------------------------------------------------

rm (list = ls()) 
cat ("\14")      
graphics.off()

packages <- c("tidyverse", "psych")
for (i in packages){
  if(!require(i, character.only = TRUE)) install.packages(i)
  library(i, character.only = TRUE) 
  print(paste("Is package", i, "loaded?", i %in% loadedNamespaces()))
}


# 2) Datensatz -----------------------------------------------------------------

df = read.csv("Data/candy-data.csv")

head(df)                              # Korekt eingelesen
dim(df)                               # 85 Süßigkeiten auf 13 Variablen
apply(df, 2, anyNA)                   # Keine fehlenden Werte in df
unique(df$competitorname) |> length() # Alle Süßigkeiten einzigartig
describe(df[2:13])                    # Werte erscheinen plausibel  
apply(df[2:10], 2, table)             # Werte der dichotomen Variablen plausibel 
str(df)                               # Variablentypen sind korrekt zugewiesen

# 3) 

cor(df[2:13]) |> round(2)

model <- lm(
  winpercent ~ chocolate + fruity + caramel +
    peanutyalmondy + nougat + crispedricewafer +
    hard + bar + pluribus + sugarpercent + pricepercent,
  data = df
)

summary(model)















