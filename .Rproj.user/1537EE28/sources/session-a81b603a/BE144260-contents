library(dplyr)
library(car)


df_factor <- Heart_1 %>%
  mutate(
    Sex = factor(Sex),
    ChestPainType = factor(ChestPainType),
    RestingECG = factor(RestingECG),
    ExerciseAngina = factor(ExerciseAngina),
    HeartDisease = factor(HeartDisease)
)

factors <- c("Sex", "ChestPainType", "RestingECG", "ExerciseAngina", "HeartDisease")
metrics <- c("Age", "RestingBP", "Cholesterol", "MaxHR")

for(f in factors){
  for(m in metrics){
    formula <- as.formula(paste(m, "~", f))
    res <- aov(formula, data = df_factor)
    
    cat("\n---", m, "by", f, "---\n")
    
    anova_table <- summary(res)
    
    print(anova_table)
    p_value <- anova_table[[1]]$"Pr(>F)"[1]
    
    print(paste("p_value = ", p_value))
    print("====================================================================================")
    
    if(p_value < 0.05) 
    {
      print("Вывод: p_value < 0.05 => отвергаем нулевую гипотезу, различия есть")
      
      levene_result <- leveneTest(formula, data = df_factor)
      
      levene_p_value <- levene_result$`Pr(>F)`[1]
      
      print( paste("levene_p_value = ", levene_p_value ) )
      
      if (length( levels(df_factor[[f]])) > 2)
      {
        if(levene_p_value < 0.05)
          {
            print( paste("\n",  "Значение p-value теста Ливня", levene_p_value, "< 0.05 => отбрасываем нулевую гипотезу о равенстве дисперсий.") )
            
            gamesHowellTest <- PMCMRplus::gamesHowellTest(res)
            print(gamesHowellTest)
          
        }
        else
        {
          print( paste("\n",  "Значение p-value теста Ливня", levene_p_value, "> 0.05 => принимаем нулевую гипотезу о равенстве дисперсий.") )
          
          tukey_result <- TukeyHSD(res)
          print(tukey_result)
          
        }
      }
      else
      {
        if(levene_p_value < 0.05)
        {
          print( paste("p-value теста Ливня", levene_p_value, "< 0.05 => отбрасываем нулевую гипотезу о равенстве дисперсий.") )
          
          t_test <- t.test(formula, data = df_factor, var.equal = FALSE)
          print( t_test)
          
        }
        else
        {
          print( paste("p-value теста Ливня", levene_p_value, "> 0.05 => принимаем нулевую гипотезу о равенстве дисперсий.") )
          
          t_test <- t.test(formula, data = df_factor)
          print( t_test)
        }
        
      }
      
      
    }
    else 
    {
      print("Вывод: p_value >= 0.05 => принимаем нулевую гипотезу, различий нет")
    }
    
  }
}