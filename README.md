# utility_R_functions

```
cb <- function(df, sep="\t", dec=".", max.size=(200*1000)){
    # Copy a data.frame to clipboard
    write.table(df, paste0("clipboard-", formatC(max.size, format="f", digits=0)), sep=sep, row.names=FALSE, dec=dec)
  }
```

# list to matrix

https://stackoverflow.com/questions/15201305/how-to-convert-a-list-consisting-of-vector-of-different-lengths-to-a-usable-data
```
word.list <- list(letters[1:4], letters[1:5], letters[1:2], letters[1:6])
n.obs <- sapply(word.list, length)
seq.max <- seq_len(max(n.obs))
mat <- t(sapply(word.list, "[", i = seq.max))
```

# loess outlier removal

```
wt.bisquare <- function(u, c=6) {
  ifelse( abs(u/c) < 1, (1-(u/c)^2)^2, 0)
}

xx<-sort(3*rnorm(100))
yy<-sin(xx)+rnorm(100,0,0.5)
yy[30]<-10

lo<-loess(yy~xx,span=1/3)

wt<-rep(1,length(xx))
for(i in 1:10){
  lo2<-loess(yy~xx,weights=wt,span=1/3)
  wt<-wt.bisquare(lo2$res/median(abs(lo2$res)),c=6)
}

# Plot the data
plot(yy~xx,pch=16)

# Add the robust loess
lines(xx,predict(lo2),col="red")
```

# lm outlier removal

```
calculate_fitted<-function(x,y){
  idx<-!(is.na(x)|is.na(y))
  if(sum(idx)>3){
    xsub<-x[idx]
    ysub<-y[idx]/100
    afit<-MASS::rlm(ysub~xsub,maxit=50,method="MM",psi=psi.bisquare)
    a<-coef(afit)[1]
    b<-coef(afit)[2]
    return((a+b*x)*100)
  }else if(sum(idx)==3){
    result<-rep(NA,length(x))
    result[idx]<-median(y,na.rm=TRUE)
    return(result)
  }else if(sum(idx)==2){
    result<-rep(NA,length(x))
    result[which(idx)[1]]<-y[which(idx)[2]]
    result[which(idx)[2]]<-y[which(idx)[1]]
    return(result)
  }else{
    return(y)
  }
}
```

# which function is called

```
fun_seeker <- function(obj,fun) {
  funs_to_check <- paste(fun,c(class(obj),"default"),sep=".")
  funs_exists <- funs_to_check %in% methods(fun)
  if (any(funs_exists)) funs_to_check[funs_exists][1] else stop("No applicable method")
}
fun_seeker(matrix(rnorm(100),10),"plot")
fun_seeker(matrix(rnorm(100),10),"summary")

fun_seeker(fit_tree,"plot")
```

# Rcpp for dplyr

```
cppFunction('
IntegerVector count_hits(LogicalVector x){
  int n=x.length();
  int count=0;
  IntegerVector y(n,NA_INTEGER);
  for(int i=0;i<n;i++){
    if(LogicalVector::is_na(x[i]))continue;
    if(!x[i])continue;
    count++;
    y[i]=count;
  }
  return(y);
}')

cppFunction('
NumericVector cumsum_skip_na(NumericVector x){
  int n=x.length();
  double sum=0.0;
  NumericVector y(n,NA_REAL);
  for(int i=0;i<n;i++){
    if(NumericVector::is_na(x[i]))continue;
    sum+=x[i];
    y[i]=sum;
  }
  return(y);
}')


cppFunction('
NumericVector lag_not_na_num(NumericVector x){
  int n=x.length();
  NumericVector y(n,NA_REAL);
  int i=0,j=0;
  for(i=0;i<n;i++){
    for(j=i-1;j>=0;j--){
      if(!NumericVector::is_na(x[j])){
        y[i]=x[j];
        break;
      }
    }
  }
  return(y);
}')

####################################
# first_num REPLACED BY first_true #
####################################
cppFunction('
double first_num(NumericVector x,LogicalVector filter,int n=1){
  int xlength=x.length();
  double y=R_NaReal;
  int i=0,count=0;
  for(i=0;i<xlength;i++){
    if(filter(i)){
      count++;
      if(count==n)y=x(i);
    }
  }
  return(y);
}')

cppFunction('
NumericVector lag_num(NumericVector x,LogicalVector filter,bool na_rm=false){
  int n=x.length();
  NumericVector y(n,NA_REAL);
  int i=0,j=0;
  if(na_rm){
    for(i=0;i<n;i++){
      for(j=i-1;j>=0;j--){
        if(LogicalVector::is_na(x[j]))continue;
        if(filter[j]){
          y[i]=x[j];
          break;
        }
      }
    }
  }else{
    for(i=0;i<n;i++){
      for(j=i-1;j>=0;j--){
        if(filter[j]){
          y[i]=x[j];
          break;
        }
      }
    }
  }
  return(y);
}')


cppFunction('
NumericVector lag_narm_num(NumericVector x){
  int n=x.length();
  NumericVector y(n,NA_REAL);
  int i=0,j=0;
  for(i=0;i<n;i++){
    for(j=i-1;j>=0;j--){
      if(!NumericVector::is_na(x[j])){
        y[i]=x[j];
        break;
      }
    }
  }
  return(y);
}')

Rcpp::cppFunction('
NumericVector lead_narm_num(NumericVector x) {
  int n = x.length();
  NumericVector y(n, NA_REAL);

  for (int i = 0; i < n; i++) {
    for (int j = i + 1; j < n; j++) {
      if (!NumericVector::is_na(x[j])) {
        y[i] = x[j];
        break;
      }
    }
  }

  return y;
}')


```



```

cppFunction('
LogicalVector flag_smallest_n_cpp(
    NumericVector x,
    int n,
    LogicalVector filter,
    bool allow_tie,
    NumericVector if_tie){
  
  int length=x.length();
  NumericVector x_sort=x[filter];
  x_sort=na_omit(x_sort).sort();
  double x_thres;
  LogicalVector result(length);
  
  if(x_sort.length()==0){
    result.fill(false);
    return(result);
  }else if(x_sort.length()<n){
    x_thres=x_sort(x_sort.length()-1);
  }else{
    x_thres=x_sort(n-1);
  }
  
  int count=0;
  int i;
  for(i=0;i<length;i++){
    if(x(i)<=x_thres&&filter(i)){
      result(i)=true;
      count++;
    }else{
      result(i)=false;
    }
  }
  
  if(count<=n)return(result);
  if(allow_tie)return(result);
  
  NumericVector if_tie_sort=if_tie[result];
  if_tie_sort=na_omit(if_tie_sort).sort();
  double if_tie_thres;
  LogicalVector result0(length);
  
  if(if_tie_sort.length()==0){
    if_tie.fill(0.0);
    if_tie_thres=0.0;
  }else if(if_tie_sort.length()<n){
    if_tie_thres=if_tie_sort(if_tie_sort.length()-1);
  }else{
    if_tie_thres=if_tie_sort(n-1);
  }
  
  count=0;
  for(i=0;i<length;i++){
    if(result(i)&&if_tie(i)<=if_tie_thres&&count<n){
      result0(i)=true;
      count++;
    }else{
      result0(i)=false;
    }
  }
  return(result0);
}')

flag_smallest_n(
  c(NA,NA,NA,0,1,2,1,1,2),n=2,allow_tie=T)
```
find the first true value
```
########################################
# value_at_true REPLACED BY first_true #
########################################
cppFunction('
double value_at_true(NumericVector x,LogicalVector filter){
  int n=x.length();
  int i=0;
  for(i=0;i<n;i++){
    if(filter[i]==TRUE){
      return(x[i]);
    }
  }
  return(NA_REAL);
}
')
```
example
```
df<-data.frame(
  id=c(1,1,1,1,1,2,2,2,2,2),
  value=as.Date(c(1:5,1:5)),
  filter=c(F,F,T,T,F,F,F,F,F,F))
df%>%
  group_by(id)%>%
  mutate(x=as.Date(value_at_true(value,filter)))
```


```
cppFunction('
NumericVector na_locf_within_window(
    NumericVector x, 
    NumericVector day,
    double window,
    double x_default=NA_REAL,
    bool safe=true) {

  if(safe){
    window=window+1e-7; // avoid rounding errors
  }

  int n=x.length();
  int i=0;
  double current_x=x_default;
  double current_day=NA_REAL;
  for(i=0;i<n;i++){
    if(NumericVector::is_na(x[i])){
      if(std::abs(day[i]-current_day)<=window){
        x[i]=current_x;
      }else{
        x[i]=x_default;
      }
    }else{
      current_x=x[i];
      current_day=day[i];
    }
  }
  return(x);
}')

cppFunction('
LogicalVector whether_percent_increase_within_window(
    NumericVector x, 
    NumericVector day,
    double percent,
    double window,
    bool safe=true) {

  if(safe){
    window=window+1e-7; // avoid rounding errors
    percent=percent-1e-7; // avoid rounding errors
  }

  int n=x.length();
  LogicalVector y(n,false);
  int i=0,j=0;
  
  double percent1=percent+1.0;
  for(i=0;i<n;i++){
    if(NumericVector::is_na(x[i])){
      y[i]=NA_LOGICAL;
      continue;
    }
    for(j=i-1;j>=0;j--){
      if(NumericVector::is_na(x[j]))continue;
      if(std::abs(day[i]-day[j])>window)break; // assume sorted day
      if(x[i]>=percent1*x[j]){
        y[i]=true;
        break;
      }
    }
  }
  return(y);
}')

cppFunction('
NumericVector max_percent_increase_within_window(
    NumericVector x, 
    NumericVector day,
    double window) {
  
  int n=x.length();
  NumericVector y(n,NA_REAL);
  int i=0,j=0;
  double percent=1.0;
  
  for(i=0;i<n;i++){
    if(NumericVector::is_na(x[i])){
      y[i]=NA_LOGICAL;
      continue;
    }
    percent=1.0;
    y[i]=percent;
    for(j=i-1;j>=0;j--){
      if(NumericVector::is_na(x[j]))continue;
      if(std::abs(day[i]-day[j])>window)break;
      if(x[i]/x[j]>=percent){
        percent=x[i]/x[j];
        y[i]=percent;
      }
    }
  }
  return(y);
}')
```



```
cppFunction('
NumericVector na_locf_num(
    NumericVector x,
    double x_default=NA_REAL) {
  
  int n=x.length();
  int i=0;
  double current=x_default;
  for(i=0;i<n;i++){
    if(NumericVector::is_na(x[i])){
      x[i]=current;
    }else{
      current=x[i];
    }
  }
  return(x);
}
')
```

```
cppFunction('
IntegerVector n_consecutively_confirmed(
    LogicalVector x) {
  
  int n=x.length();
  int i=0;
  int count=0;
  IntegerVector y(n,NA_REAL);
  for(i=0;i<n;i++){
    if(LogicalVector::is_na(x[i])){
      continue;
    }else if(x[i]){
      count++;
      y[i]=count;
    }else if(!x[i]){
      count=0;
      y[i]=count;
    }
  }
  return(y);
}
')
```

```
// [[Rcpp::export]]
IntegerVector confirmed_multiple_aab( // are the last two non_na positive?
    IntegerMatrix x) {
  
  int n=x.nrow();
  int k=x.ncol();
  int i,j;
  IntegerVector prev1(k,NA_INTEGER);
  IntegerVector prev2(k,NA_INTEGER);
  int count_prev1,count_prev2;
  IntegerVector multiple(n);
  
  for(i=0;i<n;i++){
    for(j=0;j<k;j++){
      if(!IntegerVector::is_na(x(i,j))){
        prev2(j)=prev1(j);
        prev1(j)=x(i,j);
      }
    }
    count_prev1=0;
    count_prev2=0;
    for(j=0;j<k;j++){
      if(prev1(j)>=1)count_prev1++;
      if(prev2(j)>=1)count_prev2++;
    }
    if(count_prev1>=2&&count_prev2>=2){
      multiple(i)=1;
    }else{
      multiple(i)=0;
    }
  }
  return(multiple);
}

// [[Rcpp::export]]
IntegerVector naab(
    IntegerMatrix x) {
  
  int n=x.nrow();
  int k=x.ncol();
  int i,j;
  IntegerVector prev1(k,NA_INTEGER);
  int count_prev1;
  IntegerVector multiple(n);
  
  for(i=0;i<n;i++){
    for(j=0;j<k;j++){
      if(!IntegerVector::is_na(x(i,j))){
        prev1(j)=x(i,j);
      }
    }
    count_prev1=0;
    for(j=0;j<k;j++)if(prev1(j)>=1)count_prev1++;
    multiple(i)=count_prev1;
  }
  return(multiple);
}
```



```
cppFunction('
double first_true(NumericVector x,LogicalVector filter,int n=1){
  int xlength=x.length();
  double y=R_NaReal;
  int i=0,count=0;
  for(i=0;i<xlength;i++){
    if(filter(i)==true){
      count++;
      if(count==n)y=x(i);
    }
  }
  return(y);
}')

cppFunction('
double last_true(NumericVector x,LogicalVector filter,int n=1){
  int xlength=x.length();
  double y=R_NaReal;
  int i=0,count=0;
  for(i=xlength-1;i>=0;i--){
    if(filter(i)==true){
      count++;
      if(count==n)y=x(i);
    }
  }
  return(y);
}')

```

```
cppFunction('
LogicalVector filter_first_true(LogicalVector filter,int n=1){
  int xlength=filter.length();
  LogicalVector y(xlength,false);
  int i=0,count=0;
  for(i=0;i<xlength;i++){
    if(filter(i)==true){
      count++;
      if(count==n)y[i]=true;
    }
  }
  return(y);
}')

cppFunction('
LogicalVector filter_last_true(LogicalVector filter,int n=1){
  int xlength=filter.length();
  LogicalVector y(xlength,false);
  int i=0,count=0;
  for(i=xlength-1;i>=0;i--){
    if(filter(i)==true){
      count++;
      if(count==n)y[i]=true;
    }
  }
  return(y);
}')
```



```cppFunction('
NumericVector max_within_window(
    NumericVector x, 
    NumericVector day,
    double window_from=0.0,
    double window_to=0.0,
    bool safe=true,
    bool inf_to_na=true) {

  if(safe){
    window_from=window_from-1e-7; // avoid rounding errors
    window_to=window_to+1e-7; // avoid rounding errors
  }

  int n=x.length();
  NumericVector y(n,R_NegInf);
  int i=0,j=0;
  
  for(i=0;i<n;i++){
    for(j=0;j<n;j++){
      if(NumericVector::is_na(x[j]))continue;
      if(day[j]-day[i]>window_to)continue;
      if(day[j]-day[i]<window_from)continue;
      if(x[j]>=y[i])y[i]=x[j];
    }
  }
  if(inf_to_na){
    for(i=0;i<n;i++){
      if(std::isinf(y[i]))y[i]=NA_REAL;
    }
  }
  return(y);
}')


cppFunction('
NumericVector min_within_window(
    NumericVector x,
    NumericVector day,
    double window_from=0.0,
    double window_to=0.0,
    bool safe=true,
    bool inf_to_na=true) {

  if(safe){
    window_from=window_from-1e-7; // avoid rounding errors
    window_to=window_to+1e-7; // avoid rounding errors
  }

  int n=x.length();
  NumericVector y(n,R_PosInf);
  int i=0,j=0;
  
  for(i=0;i<n;i++){
    for(j=0;j<n;j++){
      if(NumericVector::is_na(x[j]))continue;
      if(day[j]-day[i]>window_to)continue;
      if(day[j]-day[i]<window_from)continue;
      if(x[j]<=y[i])y[i]=x[j];
    }
  }
  if(inf_to_na){
    for(i=0;i<n;i++){
      if(std::isinf(y[i]))y[i]=NA_REAL;
    }
  }
  return(y);
}')
```


```
cppFunction('
IntegerVector seq_from_origin(LogicalVector cond){
  int n=cond.length();
  IntegerVector out(n, NA_INTEGER);
  int origin=-1;
  int i=0;
  for(i=0;i<n;++i){
    if(cond[i]==TRUE){origin=i;break;}
  }
  if(origin==-1) return out;
  for(i=0;i<n;++i)out[i]=i-origin;
  return(out);
}
')
```

```
cppFunction('
// !!! missing in v not allowed
NumericVector round_to_nearest(NumericVector x, NumericVector v) {
  int n = x.size();
  int m = v.size();
  if (m == 0) stop("v is empty");
  NumericVector out(n, NA_REAL);
  
  for (int i = 0; i < x.size(); i++) {
    if (NumericVector::is_na(x[i])) continue;
    double best = v[0], d0 = std::abs(x[i] - best);
    for (int j = 1; j < v.size(); j++) {
      double d = std::abs(x[i] - v[j]);
      if (d < d0) best = v[j], d0 = d;
    }
    out[i] = best;
  }
  return out;
}
')

cppFunction('
// !!! missing in v not allowed
NumericVector round_to_nearest_unique(NumericVector x,
                                      NumericVector v) {

  int n = x.size();
  int m = v.size();
  if (m == 0) stop("v is empty");

  IntegerVector idx(n, -1);
  NumericVector dist(n, NA_REAL);
  NumericVector out = clone(x);

  // Step 1: nearest v for each x
  for (int i = 0; i < n; i++) {
    if (NumericVector::is_na(x[i])) continue;

    int best_j = 0;
    double best_d = std::abs(x[i] - v[0]);

    for (int j = 1; j < m; j++) {
      double d = std::abs(x[i] - v[j]);
      if (d < best_d) {
        best_d = d;
        best_j = j;
      }
    }

    idx[i]  = best_j;
    dist[i] = best_d;
  }

  // Step 2: for each v, keep only the closest x
  IntegerVector keep(m, -1);
  for (int i = 0; i < n; i++) {
    if (idx[i] == -1) continue;
    int j = idx[i];
    if (keep[j] == -1 || dist[i] < dist[keep[j]]) {
      keep[j] = i;
    }
  }

  // Step 3: winners → v, others unchanged
  for (int j = 0; j < m; j++) {
    if (keep[j] != -1) {
      out[keep[j]] = v[j];
    }
  }

  return out;
}
')

cppFunction('
// v must contain only positive, non-missing values
NumericVector round_to_nearest_unique_baseline(
    NumericVector x,
    NumericVector v) {

  int n = x.size();
  int m = v.size();
  if (m == 0) stop("v is empty");

  IntegerVector idx(n, -1);
  NumericVector dist(n, NA_REAL);
  NumericVector out = clone(x);

  int keep_baseline = -1;

  // Step 1: identify baseline and nearest v for each x
  for (int i = 0; i < n; i++) {
    if (NumericVector::is_na(x[i])) continue;

    if (x[i] <= 0.0) {
      if (keep_baseline == -1 ||
          x[i] > x[keep_baseline]) {
        keep_baseline = i;
      }
      continue;
    }

    int best_j = 0;
    double best_d = std::abs(x[i] - v[0]);

    for (int j = 1; j < m; j++) {
      double d = std::abs(x[i] - v[j]);
      if (d < best_d) {
        best_d = d;
        best_j = j;
      }
    }

    idx[i]  = best_j;
    dist[i] = best_d;
  }

  // Step 2: for each v, keep only the closest x
  IntegerVector keep(m, -1);

  for (int i = 0; i < n; i++) {
    if (idx[i] < 0) continue;

    int j = idx[i];
    if (keep[j] == -1 || dist[i] < dist[keep[j]]) {
      keep[j] = i;
    }
  }

  // Step 3: winners → scheduled times, others unchanged
  if (keep_baseline != -1) {
    out[keep_baseline] = 0.0;
  }

  for (int j = 0; j < m; j++) {
    if (keep[j] != -1) {
      out[keep[j]] = v[j];
    }
  }

  return out;
}
')


Rcpp::cppFunction('
NumericVector round_to_nearest_NOT_unique_baseline(
    NumericVector x,
    NumericVector v) {

  int n = x.size();
  int m = v.size();
  if (m == 0) stop("v is empty");

  NumericVector out = clone(x);
  int keep_baseline = -1;

  // Step 1: identify baseline (largest x <= 0)
  for (int i = 0; i < n; i++) {
    if (NumericVector::is_na(x[i])) continue;
    if (x[i] <= 0.0 && (keep_baseline == -1 || x[i] > x[keep_baseline])) {
      keep_baseline = i;
    }
  }

  // Step 2: round positive observations after baseline
  for (int i = 0; i < n; i++) {
    if (NumericVector::is_na(x[i])) continue;
    if (i == keep_baseline) {
      out[i] = 0.0;
      continue;
    }
    if (x[i] <= 0.0) continue;
    int best_j = 0;
    double best_d = std::abs(x[i] - v[0]);
    for (int j = 1; j < m; j++) {
      double d = std::abs(x[i] - v[j]);
      if (d < best_d) {
        best_d = d;
        best_j = j;
      }
    }
    out[i] = v[best_j];
  }
  return out;
}
')


```


```
join_locf_rev <- function(df_a, df_b, by_id = "id", by_date = c("date" = "date"), suffix = c(".x", ".y")) {
  
  # 1. Standardize the 'by' arguments (handling named vectors like join_by)
  # Normalize by_id: c("id_a" = "id_b") -> id_a is key in A, id_b is key in B
  id_a <- if (!is.null(names(by_id))) names(by_id) else by_id
  id_b <- unname(by_id)
  
  # Normalize by_date: c("date_a" = "date_b")
  date_a <- if (!is.null(names(by_date))) names(by_date) else by_date
  date_b <- unname(by_date)
  
  # Determine what the B-date column will be called after suffixing
  # If by_date is c("date" = "date"), A's date remains "date", B's becomes "date_b"
  date_a_suffix <- if (date_a == date_b) paste0(date_a, suffix[1]) else date_a
  date_b_suffix <- if (date_a == date_b) paste0(date_b, suffix[2]) else date_b
  
  df_a <- df_a%>%rename(!!date_a_suffix:=!!date_a)
  df_b <- df_b%>%rename(!!date_b_suffix:=!!date_b)
  
  # 2. Primary Join: LOCF
  # Finds most recent B_date <= A_date
  step1 <- df_a %>% left_join(df_b, by = join_by(!!id_a == !!id_b, closest(!!date_a_suffix >= !!date_b_suffix)))
  
  # 3. Split based on match success
  # We use .data[[name]] for robust column referencing
  step1_found <- step1 %>% filter(!is.na(.data[[date_b_suffix]]))
  step1_notfound <- step1 %>% filter(is.na(.data[[date_b_suffix]]))
  
  # 4. Fallback: Identify the earliest record for every ID in B
  df_b_first <- df_b %>%
    group_by(.data[[id_b]]) %>%
    filter(.data[[date_b_suffix]] == min(.data[[date_b_suffix]], na.rm = TRUE)) %>%
    slice(1) %>%
    ungroup()
  
  # 5. Apply Fallback to the "not found" subset
  # We select only columns from A to avoid "duplicate column" errors during join
  step2_fallback <- 
    step1_notfound %>%
    select(all_of(names(df_a))) %>%
    left_join(
      df_b_first, 
      by = setNames(id_b, id_a))
  
  # 6. Recombine and return
  bind_rows(step1_found, step2_fallback)%>%
    arrange(!!id_a,!!date_a_suffix)
}
```

## Wilcoxon test with weights

```
cppFunction('
Rcpp::List wilcox_weighted_cpp(Rcpp::NumericVector y,
                               Rcpp::LogicalVector group,
                               Rcpp::NumericVector weight) {

  int n = y.size();

  if (group.size() != n || weight.size() != n)
    Rcpp::stop("y, group, and weight must have the same length.");

  std::vector<int> ord(n);
  for (int i = 0; i < n; ++i) ord[i] = i;

  std::sort(ord.begin(), ord.end(),
            [&](int a, int b) { return y[a] < y[b]; });

  double Wtot = 0.0, WA = 0.0, WB = 0.0;

  for (int i = 0; i < n; ++i) {
    if (weight[i] < 0)
      Rcpp::stop("Weights must be nonnegative.");

    Wtot += weight[i];

    if (group[i]) WA += weight[i];
    else          WB += weight[i];
  }

  if (Wtot <= 1.0 || WA <= 0.0 || WB <= 0.0)
    Rcpp::stop("Insufficient positive total weight.");

  Rcpp::NumericVector rank(n);
  double tie_sum = 0.0;
  double cum_w = 0.0;

  int start = 0;

  while (start < n) {

    int end = start;

    while (end + 1 < n &&
           y[ord[end + 1]] == y[ord[start]]) {
      ++end;
    }

    double tie_w = 0.0;

    for (int k = start; k <= end; ++k)
      tie_w += weight[ord[k]];

    // Weighted midrank:
    // tied group occupies positions cum_w + 1, ..., cum_w + tie_w
    double midrank =
      cum_w + (tie_w + 1.0) / 2.0;

    for (int k = start; k <= end; ++k)
      rank[ord[k]] = midrank;

    tie_sum += tie_w * (tie_w * tie_w - 1.0);

    cum_w += tie_w;
    start = end + 1;
  }

  double rank_sum_A = 0.0;

  for (int i = 0; i < n; ++i)
    if (group[i])
      rank_sum_A += weight[i] * rank[i];

  double expected =
    WA * (Wtot + 1.0) / 2.0;

  double variance =
    (WA * WB / 12.0) *
    ((Wtot + 1.0) -
     tie_sum / (Wtot * (Wtot - 1.0)));

  double z = NA_REAL;

  if (variance > 0.0)
    z = (rank_sum_A - expected) /
        std::sqrt(variance);

  double U =
    rank_sum_A -
    WA * (WA + 1.0) / 2.0;

  return Rcpp::List::create(
    Rcpp::_["rank_sum"] = rank_sum_A,
    Rcpp::_["U"] = U,
    Rcpp::_["expected"] = expected,
    Rcpp::_["variance"] = variance,
    Rcpp::_["z"] = z,
    Rcpp::_["WA"] = WA,
    Rcpp::_["WB"] = WB,
    Rcpp::_["Wtot"] = Wtot,
    Rcpp::_["tie_sum"] = tie_sum,
    Rcpp::_["ranks"] = rank
  );
}
')
```

```
## ever version 1
### keep trailing NA:
cppFunction('
LogicalVector ever(LogicalVector x) {
  int n = x.size();
  int i = 0;

  while (i < n && x[i] == NA_LOGICAL) i++;
  for (; i < n && x[i] != TRUE; i++) x[i] = FALSE;
  std::fill(x.begin() + i, x.end(), TRUE);
  return x;
}
')

## ever version 2
### only true and false
cppFunction('
LogicalVector ever(LogicalVector x) {
  R_xlen_t n = x.size();
  LogicalVector y(n, FALSE);
  for (R_xlen_t i = 0; i < n; i++) {
    if (x[i] == TRUE) {
      std::fill(y.begin() + i, y.end(), TRUE);
      break;
    }
  }
  return y;
}
')
```

## fast log rank test

```
cppFunction(
  includes = '
    #include <algorithm>
    #include <vector>
    #include <numeric>
    #include <cmath>
  ',
  plugins = "cpp11",
  code = '
double logrank_cpp(
    NumericVector time,
    IntegerVector event,
    IntegerVector treat,
    bool tie_correction = true) {

  int n = time.size();

  // ==========================================================
  // Sort indices by decreasing survival time
  // ==========================================================

  std::vector<int> idx(n);
  std::iota(idx.begin(), idx.end(), 0);

  std::sort(idx.begin(), idx.end(),
            [&](int a, int b) {
              return time[a] > time[b];
            });

  // ==========================================================
  // Calculate score and variance
  // ==========================================================

  double Y = 0.0;
  double Y1 = 0.0;
  double U = 0.0;
  double V = 0.0;

  int i = 0;

  while (i < n) {

    double current_time = time[idx[i]];

    double d = 0.0;
    double d1 = 0.0;

    // Process observations with identical survival times
    while (i < n && time[idx[i]] == current_time) {

      int k = idx[i];

      Y += 1.0;
      Y1 += treat[k];

      d += event[k];
      d1 += event[k] * treat[k];

      ++i;
    }

    if (d > 0.0) {

      double p = Y1 / Y;

      U += d1 - d * p;

      double v = d * p * (1.0 - p);

      if (tie_correction) {
        v *= (Y > 1.0) ? (Y - d) / (Y - 1.0) : 0.0;
      }

      V += v;
    }
  }

  // ==========================================================
  // Return signed Z-statistic
  // ==========================================================

  return V > 0.0 ? U / std::sqrt(V) : NA_REAL;
}
')
```

### verify log rank test behavior
```
df_check <- data.frame(
  time = sample(1:100, 200, replace = TRUE),
  status = rbinom(200, 1, 0.4),
  treat = sample(rep(0:1, each = 100)))

z_cpp <- logrank_cpp(
  df_check$time,
  df_check$status,
  df_check$treat,
  tie_correction = FALSE)

z_cpp2 <- logrank_cpp(
  df_check$time,
  df_check$status,
  df_check$treat,
  tie_correction = TRUE)

fit_c <- coxph(
  Surv(time, status) ~ treat,
  data = df_check,
  ties = "breslow")

fit_s <- survdiff(
  Surv(time, status) ~ treat,
  data = df_check,
  rho = 0)

z_survdiff <- (fit_s$obs[2] - fit_s$exp[2]) /sqrt(fit_s$var[2, 2])
z_cox_score <- sign(coef(fit_c)) * sqrt(fit_c$score)
z_cox_wald <- coef(fit_c) / sqrt(diag(vcov(fit_c)))

c(
  z_cpp = z_cpp,
  z_cox_score = unname(z_cox_score),
  z_cox_wald = unname(z_cox_wald),
  z_cpp2=z_cpp2,
  z_survdiff=z_survdiff)

```
