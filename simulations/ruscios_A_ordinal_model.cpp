// cumulative probit mixed model: random intercept and random phase effect per participant
#include <TMB.hpp>
template<class Type> Type objective_function<Type>::operator()() {
  DATA_IVECTOR(y); DATA_VECTOR(cond); DATA_IVECTOR(id); // y in 1..K
  PARAMETER(b); PARAMETER(th1); PARAMETER_VECTOR(lgap); PARAMETER_VECTOR(lsd); PARAMETER(rho_raw);
  PARAMETER_MATRIX(z); // 2 x N standard normal
  int K = lgap.size() + 2; vector<Type> th(K-1); th(0) = th1;
  for (int k = 1; k < K-1; k++) th(k) = th(k-1) + exp(lgap(k-1));
  Type s0 = exp(lsd(0)), s1 = exp(lsd(1)), rho = tanh(rho_raw), nll = 0;
  for (int j = 0; j < z.cols(); j++) nll -= dnorm(z(0,j), Type(0), Type(1), true) + dnorm(z(1,j), Type(0), Type(1), true);
  for (int i = 0; i < y.size(); i++) { int j = id(i);
    Type eta = s0*z(0,j) + cond(i)*(b + s1*(rho*z(0,j) + sqrt(1-rho*rho)*z(1,j)));
    Type hi = y(i) == K ? Type(1) : pnorm(th(y(i)-1) - eta), lo = y(i) == 1 ? Type(0) : pnorm(th(y(i)-2) - eta);
    nll -= log(hi - lo + Type(1e-10)); }
  // weak penalties keep the SDs and correlation off the boundary
  nll -= dnorm(lsd(0), Type(0), Type(1), true) + dnorm(lsd(1), Type(-0.7), Type(1), true) + dnorm(rho_raw, Type(0), Type(0.5), true);
  return nll; }
