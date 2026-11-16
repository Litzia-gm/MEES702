#A leap year is when it is divisible by 4
#except for end-of-century years (divisible by 100)

is_leap_year = function(year) {
  if (!is.numeric(year)) {
    stop("Specify numeric year")
  }
  print("year is ")
  print(year)
  
  is_leap = (year %% 4 == 0) & ((year %% 100 != 0) | (year %% 400 ==0)) #!= means not equal
  
  return(is_leap)
}
