#include <Rcpp.h>
using namespace Rcpp;

// Cosine Similarity Function - to be used in the Similarity Matrix Function
// [[Rcpp::export]]
double cosineSimilarityOrdinal(NumericVector x, NumericVector y) {   // THIS FUNCTION WORKS!!
  
  int nx = x.size();            // size of the x vector
  int ny = y.size();            // size of the y vector (same size as x so this is redundant but w/e)
  NumericVector prod(nx);       // define prod to be the same size as the x vector
  
  // This for-loop is the replacement that me and Joel defined to take the "dot product" of ordinal vectors
  for(int i = 0; i < nx; i++) { 
    
    if (abs(x[i] - y[i]) == 0) { 
      prod[i] = 1;
    } else if ( abs(x[i] - y[i]) == 1) {
      prod[i] = 0.5;
    } else if ( abs(x[i] - y[i]) == 2) {
      prod[i] = 0;
    } else if (abs(x[i] - y[i]) == 3){
      prod[i] = -0.5; 
    } else { 
      prod[i] = -1;  
    }
  } 
  
  // The following chunk calculates the sum of the prod vector
  double sum_prod = 0; 
  for(int i = 0; i < nx; i++) { 
    
    sum_prod += prod[i];
  }  
  
  
  // The following chunk calculates the Euclidean norm of the x vector
  double xtotal = 0;
  for(int i = 0; i < nx; i++) { 
    
    xtotal += pow(x[i], 2.0); 
    
  } 
  double normx = sqrt(xtotal); 
  
  // The following chunk calculates the Euclidean norm of the y vector  
  double ytotal = 0;
  for(int i = 0; i < ny; i++) { 
    
    ytotal += pow(y[i], 2.0); 
    
  } 
  double normy = sqrt(ytotal); 
  
  // We now calculate the CSM
  double CSM = sum_prod/(normx*normy); 
  
  // Return the cosine similarity between the two vectors
  return CSM;
}

// Cosine Similarity Function for Continuous or Binary Data 
// [[Rcpp::export]]
double cosineSimilarity(NumericVector x, NumericVector y) { // This function works!!
  
  int nx = x.size();            // size of the x vector
  
  // The following chunk calculates the dot product of vector x with vector y
  double product = 0;
  for (int i = 0; i < nx; i++) {
    product += x[i] * y[i]; 
  } 
  
  // The following chunk calculates the Euclidean norm of the x vector
  double xtotal = 0;
  for(int i = 0; i < nx; i++) { 
    
    xtotal += pow(x[i], 2.0); 
    
  } 
  double normx = sqrt(xtotal); 
  
  // The following chunk calculates the Euclidean norm of the y vector  
  double ytotal = 0;
  for(int i = 0; i < nx; i++) { 
    
    ytotal += pow(y[i], 2.0); 
    
  } 
  double normy = sqrt(ytotal); 
  
  // We now calculate the CSM
  double CSM = product/(normx*normy); 
  
  return CSM;
  
} // End of cosineSimilarity Function


// Similarity Matrix Function for Ordinal Predictors

// define the train/test set outside the for-loop
// [[Rcpp::export]]
NumericMatrix SimilarityFunOrdinal(NumericMatrix train, NumericMatrix test) { // This function works!
  
  int ntrain = train.nrow(); 
  int ntest = test.nrow();   
  NumericVector index(ntrain);
  NumericMatrix Similarity(ntrain, ntest); 
  
  for(int i = 0; i < ntest; i++) { 
    for(int j = 0; j < ntrain; j++) {  
      Similarity(j,i) = cosineSimilarityOrdinal(test(i,_), train(j,_));  
    } 
  }
  
  return Similarity;
}

// Similarity Matrix Function for Continuous/Binary Predictors

// define the train/test set outside the for-loop
// [[Rcpp::export]]
NumericMatrix SimilarityFun(NumericMatrix train, NumericMatrix test) { // This function works!
  
  int ntrain = train.nrow(); 
  int ntest = test.nrow();   
  NumericVector index(ntrain);
  NumericMatrix Similarity(ntrain, ntest); 
  
  for(int i = 0; i < ntest; i++) { 
    for(int j = 0; j < ntrain; j++) {  
      Similarity(j,i) = cosineSimilarity(test(i,_), train(j,_));  
    } 
  }
  
  return Similarity;
}

// I will have to make another similarity function for the Mahalanobis distance which means I'll have to code Mahalanobis distance in Cpp 
// instead of R like I have it now