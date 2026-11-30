#Tính xác suất bẻ một que thành 3 đoạn tạo nên một bộ tam giác
PhepThu = function(){
  res = runif(2, 0, 1)
  if (res[1] > 0 & res[1] < res[2] & res[2] < 1)
      return (res)
  else 
      PhepThu()
}
A = function(){
  p = PhepThu()
  L1 = p[1]
  L2 = p[2] - p[1]
  L3 = 1 - p[2]
  return (L1 < L2 + L3 & L2 < L1 + L3 & L3 < L1 + L2)
}

n = 10000
BienCoA = replicate(n, A())
P_A = mean(BienCoA)
cat(P_A)






# Tính xác suất chọn một điểm trong hình tròn bán kính bằng 1 sao cho điểm đó nằm trong hình vuông nội tiếp

PhepThu = function(){
  res = runif(2, -1, 1)
  if (res[1]^2 + res[2]^2 <= 1)
    return (res)
  else 
    PhepThu()
}

B = function(){
  p = PhepThu()
  return (abs(p[1]) <= 1 /sqrt(2) & abs(p[2]) <= 1/sqrt(2))
}
n = 10000
BienCoB = replicate(n, B())
P_B = mean(BienCoB)
cat(P_B) 



#  Sinh ra 52 lá bài gồm 13 quân bài, mỗi quân bài có 3 chất cơ rô chuồng bích, rút ngẫu nhiên 5 lá từ bộ bài
#  hoàn lại, tính xác suất trong 5 lá có đúng 2 lá cùng số khác chất.

#Cách 1
PhepThu = function(){
  sample(x = 1:52, size = 5, replace = FALSE)
}
BienCo = function(){
  V = PhepThu()
  for (i in 1:5){
    V[i] = V[i] %/% 4 + (V[i] %% 4 != 0)
  }
  V = sort(V)
  for (i in 1:4){
    if (V[i] == V[i + 1])
      return (TRUE)
  }
  return (FALSE)
}

#Cách 2
BienCo = function() {
  V = sample(1:52, size = 5, FALSE)
  V = ceiling(V / 4) 
  return(anyDuplicated(V) > 0)
}

n = 10000
simp = replicate(n, BienCo())
cat(mean(simp))


#Bài 5: Chọn ngẫu nhiên 5 số từ tập hợp các số nguyên từ 1 đến 20, không hoàn lại. Tính XS có ít nhất 2 số liên tiếp

BienCo = function(){
  chooses = sample(x = 1:20, 5)
  chooses = sort(chooses)
  for (i in 1:4){
    if (chooses[i] + 1 == chooses[i + 1])
      return (TRUE)
  }
  return (FALSE)
}

n = 10000
cat(mean(replicate(n, BienCo())))




PhepThu = function(){
  S = sample(1:52, 5, FALSE);
  S = sort(S)
  for (i in 1:5){
    S[i] = S[i] %/% 4 + (S[i] %% 4 != 0)
  }
  return (S)
}
BienCo = function(){
  p = PhepThu()
  cnt = 0
  for (i in 1:4){
    cnt = cnt + (p[i] == p[i + 1])
  }
  return (cnt == 1)
}

n = 10000
P_A = mean(replicate(n, BienCo()))
cat(P_A)



PhepThu = function(){
  data = sample(1:20, 5, FALSE)
  return (sort(data))
}
BienCo = function(){
  data = PhepThu()
  for (i in 1:4){
    if (data[i] + 1 == data[i + 1])
      return (TRUE)
  }
  return (FALSE)
}

P_A = mean(replicate(1000, BienCo()))
cat(P_A)




BienCo = function(n, k){
  door = 1:n
  Car = sample(door, 1)
  choice = sample(door, 1)
  
  can_open = door[door != Car & door != choice]
  
  if (length(can_open) == 1)
    opened = can_open
  else 
    opened = sample(can_open, k, FALSE)
  
  switchs = door[door != choice & !(door %in% opened)]
  
  exchange = switchs[sample(length(switchs), 1)]
  
  return (c(choice == Car, exchange == Car))
}

simp = replicate(1000, BienCo(3, 1))

cat("Giu cua: ", mean(simp[1, ]), '\n')
cat("Doi cua: ", mean(simp[2, ]))









BienCo = function(n, k){
  doors = 1:n
  Car = sample(doors, 1)
  Choice = sample(doors, 1)
  
  can_open = doors[doors != Choice & doors != Car]
  if (length(can_open) == 1)
    opened = can_open
  else 
    opened = sample(can_open, k)
  
  can_switch = doors[doors != Choice & !(doors %in% opened)]
  
  exc = can_switch[sample(length(can_switch), 1)]
  
  return (c(Choice == Car, exc == Car))
}
n = 50
k = 20
simp = replicate(10000, BienCo(n, k))
cat("Xac suat neu giu cua:", mean(simp[1, ]), "Gia tri chinh xac:", 1/n, '\n')
cat("Xac suat neu doi cua:", mean(simp[2, ]), "Gia tri chinh xac:", (n-1)/ (n * (n - k - 1)))







