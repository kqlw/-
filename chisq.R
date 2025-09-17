library(dplyr)
library(tidyverse)

#Для датафрейма Heart_1 (убрать столбцы депрессия ST-сегмента, наклон ST-сегмента)
#Heart_1 <- Heart_1%>% select(-ST_Slope)
#Heart_1 <- Heart_1%>% select(-Oldpeak)

#Heart_1 <- Heart_1 %>% drop_na()

#Heart_1 %>% filter(ChestPainType == "TA" & Sex == 'F') %>% count()


conjugacy_table <- as.matrix( table(Heart_1$RestingECG, Heart_1$ExerciseAngina) )

result <- chisq.test(conjugacy_table)

# Извлекаем p-value
p_value <- result$p.value

print(p_value)
print(p_value < 0.05)



