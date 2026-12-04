# print subsetting 1

    Code
      print(gge[c(1:2, 4:6)], digits = 3)
    Output
      # Predicted values of mpg
      
      cyl: 4
      
      gear | Predicted |         95% CI
      ---------------------------------
         3 |    23.575 | 18.825, 28.325
         4 |    26.406 | 24.349, 28.463
      
      cyl: 6
      
      gear | Predicted |         95% CI
      ---------------------------------
         3 |    19.760 | 15.511, 24.009
         4 |    19.740 | 17.138, 22.342
      
      cyl: 8
      
      gear | Predicted |         95% CI
      ---------------------------------
         4 |    15.225 | 12.659, 17.791
      

---

    Code
      print(gge[c(1:2, 4:6)])
    Output
      # Predicted values of mpg
      
      : 1
      
      cyl | Predicted |       95% CI
      ------------------------------
        4 |     26.66 | 24.68, 28.65
        6 |     19.74 | 17.25, 22.23
      
    Message
      
      Not all rows are shown in the output. Use `print(..., n = Inf)` to show
        all rows.

