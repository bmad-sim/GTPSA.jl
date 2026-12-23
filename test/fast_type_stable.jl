# The type stability of @FastTPSA with GTPSA's TPSs (moved from GTPSA's type_stable.jl in GTPSA 2)
function fast_type_stable_test()
  d = Descriptor(1, 5)
  t = TPS64(d)
  ct = ComplexTPS64(t)
  # Set scalar part so both TPSs are 1
  t[0] = 1
  ct[0] = 1
  # Now do operators
  t1 = t
  t1[0] = 1
  t2 = zero(t1)
  t2[0] = 2
  t3 = zero(t1)
  t3[0] = 3

  ct1 = ct
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im

  tol = 1e-14

  # TPS64:
  @FastTPSA(norm_tps(t1 + t2 - t3)) < tol
  @FastTPSA(norm_tps(t2 + t1 - t3)) < tol
  @FastTPSA(norm_tps(t1 + 2 - t3)) < tol
  @FastTPSA(norm_tps(2 + t1 - t3)) < tol
  @FastTPSA(norm_tps(t3 - t2 - t1)) < tol
  @FastTPSA(norm_tps(t2 - t3 - -t1)) < tol
  @FastTPSA(norm_tps(t3 - 2 - t1)) < tol
  @FastTPSA(norm_tps(2 - t3 - -t1)) < tol
  @FastTPSA(norm_tps(t2 * t3 - 6)) < tol
  @FastTPSA(norm_tps(t3 * t2 - 6)) < tol
  @FastTPSA(norm_tps(t2 * 5 - 10)) < tol
  @FastTPSA(norm_tps(5 * t2 - 10 * t1)) < tol
  @FastTPSA(norm_tps(t1 / t2 - 1/2)) < tol
  @FastTPSA(norm_tps(t2 / t1 - 2)) < tol
  @FastTPSA(norm_tps(1 / t2 - 1/2)) < tol
  @FastTPSA(norm_tps(t2 / 3 - 2/3)) < tol
  @FastTPSA(norm_tps(t2 / t2 - t1)) < tol
  @FastTPSA(norm_tps(t2 / t2 - 1)) < tol
  @FastTPSA(norm_tps(t2 ^ t3 - 8)) < tol
  @FastTPSA(norm_tps(t3 ^ t2 - 9)) < tol
  @FastTPSA(norm_tps(t2 ^ 3 - 8)) < tol
  @FastTPSA(norm_tps(t2 ^ (1/2) - sqrt(2))) < tol
  @FastTPSA(norm_tps(t2 ^ (1/2) - sqrt(t2))) < tol
  @FastTPSA(norm_tps(2 ^ t3 - 8)) < tol
  @FastTPSA(norm_tps(inv(t3) - 1/t3)) < tol
  @FastTPSA(norm_tps(inv(t3) - 1/3)) < tol

  # ComplexTPS64:
  @FastTPSA(norm_tps(ct1 + ct2 - ct3)) < tol
  @FastTPSA(norm_tps(ct2 + ct1 - ct3)) < tol
  @FastTPSA(norm_tps(ct1 + (2+2im) - ct3)) < tol
  @FastTPSA(norm_tps((2+2im) + ct1 - ct3)) < tol
  @FastTPSA(norm_tps(ct3 - ct2 - ct1)) < tol
  @FastTPSA(norm_tps(ct2 - ct3 - -ct1)) < tol
  @FastTPSA(norm_tps(ct3 - (2+2im) - ct1)) < tol
  @FastTPSA(norm_tps((2+2im) - ct3 - -ct1)) < tol
  @FastTPSA(norm_tps(ct2 * ct3 - (2+2im)*(3+3im))) < tol
  @FastTPSA(norm_tps(ct3 * ct2 - (2+2im)*(3+3im))) < tol
  @FastTPSA(norm_tps(ct2 * 5 - (10+10im))) < tol
  @FastTPSA(norm_tps(5 * ct2 - (10 * ct1))) < tol
  @FastTPSA(norm_tps(ct1 / ct2 - (1+im)/(2+2im))) < tol
  @FastTPSA(norm_tps(ct2 / ct1 - 2)) < tol
  @FastTPSA(norm_tps(1 / ct2 - 1/(2+2im))) < tol
  @FastTPSA(norm_tps(ct2 / 3 - (2+2im)/3)) < tol
  @FastTPSA(norm_tps(ct2 / ct2 - 1)) < tol
  @FastTPSA(norm_tps(ct2 ^ ct3 - (2+2im)^(3+3im))) < tol
  @FastTPSA(norm_tps(ct3 ^ ct2 - (3+3im)^(2+2im))) < tol
  @FastTPSA(norm_tps(ct2 ^ 3 - (2+2im)^3)) < tol
  @FastTPSA(norm_tps(ct2 ^ (1/2) - sqrt(2+2im))) < tol
  @FastTPSA(norm_tps(ct2 ^ (1/2) - sqrt(ct2))) < tol
  @FastTPSA(norm_tps(2 ^ ct3 - 2^(3+3im))) < tol
  @FastTPSA(norm_tps(inv(ct3) - 1/ct3)) < tol
  @FastTPSA(norm_tps(inv(ct3) - 1/(3+3im))) < tol

  # Promotion of TPS64 to ComplexTPS64
  @FastTPSA(norm_tps(t1 + ct2 - (1 + (2+2im)))) < tol
  @FastTPSA(norm_tps(ct2 + t1 - (1 + (2+2im)))) < tol
  @FastTPSA(norm_tps(t1 + (2+2im) - (1 + (2+2im)))) < tol
  @FastTPSA(norm_tps((2+2im) + t1 - (1 + (2+2im)))) < tol
  @FastTPSA(norm_tps(t3 - ct2 - (3 - (2+2im)))) < tol
  @FastTPSA(norm_tps(ct2 - t3 - ((2+2im) - 3))) < tol
  @FastTPSA(norm_tps(t3 - (2+2im) - (3 - (2+2im)))) < tol
  @FastTPSA(norm_tps((2+2im) - t3 - ((2+2im) - 3))) < tol
  @FastTPSA(norm_tps(t2 * ct3 - 2 * (3+3im))) < tol
  @FastTPSA(norm_tps(ct3 * t2 - 2 * (3+3im))) < tol
  @FastTPSA(norm_tps(t2 * (3+3im) - 2 * (3+3im))) < tol
  @FastTPSA(norm_tps((3+3im) * t2 - 2 * (3+3im))) < tol
  @FastTPSA(norm_tps(t2 / ct3 - 2/(3+3im))) < tol
  @FastTPSA(norm_tps(ct3 / t2 - (3+3im)/2)) < tol
  @FastTPSA(norm_tps(t2 / (3+3im) - 2/(3+3im))) < tol
  @FastTPSA(norm_tps((3+3im) / t2 - (3+3im)/2)) < tol
  @FastTPSA(norm_tps(t2 ^ ct3 - 2^(3+3im))) < tol
  @FastTPSA(norm_tps(ct3 ^ t2 - (3+3im)^2)) < tol
  @FastTPSA(norm_tps(t2 ^ (3+3im) - 2^(3+3im))) < tol
  @FastTPSA(norm_tps((3+3im)^t2 - (3+3im)^2)) < tol

  # No temporaries taken:
  GTPSA.checktemps(GTPSA.getdesc(t1))

  d = Descriptor(1, 5)
  t = TPS64(d)
  v = 0.5
  t[0] = v
  tol = 1e-14
  t1 = TPS64(t)
  t1[0] = 1
  t2 = zero(t1)
  t2[0] = 2
  t3 = zero(t1)
  t3[0] = 3


  @FastTPSA(norm_tps(abs(-t) - abs(-v) )) < tol
  @FastTPSA(norm_tps(sqrt(t) - sqrt(v))) < tol
  @FastTPSA(norm_tps(exp(t) - exp(v))) < tol
  @FastTPSA(norm_tps(log(t) - log(v))) < tol
  @FastTPSA(norm_tps(sin(t) - sin(v))) < tol
  @FastTPSA(norm_tps(cos(t) - cos(v))) < tol
  @FastTPSA(norm_tps(tan(t) - tan(v))) < tol
  @FastTPSA(norm_tps(csc(t) - csc(v))) < tol
  @FastTPSA(norm_tps(sec(t) - sec(v))) < tol
  @FastTPSA(norm_tps(cot(t) - cot(v))) < tol
  @FastTPSA(norm_tps(sinc(t) - sinc(v))) < tol
  @FastTPSA(norm_tps(sinh(t) - sinh(v))) < tol
  @FastTPSA(norm_tps(cosh(t) - cosh(v))) < tol
  @FastTPSA(norm_tps(tanh(t) - tanh(v))) < tol
  @FastTPSA(norm_tps(csch(t) - csch(v))) < tol
  @FastTPSA(norm_tps(sech(t) - sech(v))) < tol
  @FastTPSA(norm_tps(coth(t) - coth(v))) < tol
  @FastTPSA(norm_tps(asin(t) - asin(v))) < tol
  @FastTPSA(norm_tps(acos(t) - acos(v))) < tol
  @FastTPSA(norm_tps(atan(t) - atan(v))) < tol
  @FastTPSA(norm_tps(acsc(1/t) - acsc(1/v))) < tol
  @FastTPSA(norm_tps(asec(1/t) - asec(1/v))) < tol
  @FastTPSA(norm_tps(acot(1/t) - acot(1/v))) < tol
  @FastTPSA(norm_tps(asinh(t) - asinh(v))) < tol
  @FastTPSA(norm_tps(acosh(1/t) - acosh(1/v))) < tol
  @FastTPSA(norm_tps(atanh(t) - atanh(v))) < tol
  @FastTPSA(norm_tps(acsch(1/t) - acsch(1/v))) < tol
  @FastTPSA(norm_tps(asech(t) - asech(v))) < tol
  @FastTPSA(norm_tps(acoth(1/t) - acoth(1/v))) < tol
  @FastTPSA(norm_tps(asinc(t/pi) - asin(v)/(v))) < tol
  @FastTPSA(norm_tps(asinhc(t/pi) - asinh(v)/(v))) < tol
  @FastTPSA(norm_tps(zero(t) - zero(v))) < tol
  @FastTPSA(norm_tps(real(t) - real(v))) < tol
  @FastTPSA(norm_tps(imag(t) - imag(v))) < tol
  @FastTPSA(norm_tps(conj(t) - conj(v))) < tol
  @FastTPSA(norm_tps(sinhc(t/pi) - sinh(v)/v)) < tol
  @FastTPSA(norm_tps(erf(t) - erf(v))) < tol
  @FastTPSA(norm_tps(erfc(t) - erfc(v))) < tol
  @FastTPSA(norm_tps(-im*erf(t*im) - erfi(v))) < tol
  @FastTPSA(norm_tps(atan(t3,t2) - atan(3,2))) < tol
  @FastTPSA(norm_tps(atan(t3,2) - atan(3,2))) < tol
  @FastTPSA(norm_tps(atan(3,t2) - atan(3,2))) < tol
  @FastTPSA(norm_tps(atan(t3,-t2) - atan(3,-2))) < tol
  @FastTPSA(norm_tps(atan(t3,-2) - atan(3,-2))) < tol
  @FastTPSA(norm_tps(atan(3,-t2) - atan(3,-2))) < tol
  @FastTPSA(norm_tps(atan(-t3,-t2) - atan(-3,-2))) < tol
  @FastTPSA(norm_tps(atan(-t3,-2) - atan(-3,-2))) < tol
  @FastTPSA(norm_tps(atan(-3,-t2) - atan(-3,-2))) < tol
  @FastTPSA(norm_tps(atan(-t3,t2) - atan(-3,2))) < tol
  @FastTPSA(norm_tps(atan(-t3,2) - atan(-3,2))) < tol
  @FastTPSA(norm_tps(atan(-3,t2) - atan(-3,2))) < tol
  #=
  @FastTPSA(norm_tps(hypot(t2,t3) - hypot(2,3))) < tol
  @FastTPSA(norm_tps(hypot(2,t3) - hypot(2,3))) < tol
  @FastTPSA(norm_tps(hypot(t2,3) - hypot(2,3))) < tol
  @FastTPSA(norm_tps(hypot(t1,t2,t3) - hypot(1,2,3))) < tol
  @FastTPSA(norm_tps(hypot(1, t2, t3) - hypot(1,2,3))) < tol
  @FastTPSA(norm_tps(hypot(t1, 2, t3) - hypot(1,2,3))) < tol
  @FastTPSA(norm_tps(hypot(t1, t2, 3) - hypot(1,2,3))) < tol
  @FastTPSA(norm_tps(hypot(1, 2, t3) - hypot(1,2,3))) < tol
  @FastTPSA(norm_tps(hypot(1, t2, 3) - hypot(1,2,3))) < tol
  @FastTPSA(norm_tps(hypot(t1, 2, 3) - hypot(1,2,3))) < tol
  =#
  @FastTPSA(norm_tps(angle(t2) - angle(2))) < tol
  @FastTPSA(norm_tps(angle(-t2) - angle(-2))) < tol
  @FastTPSA(norm_tps(complex(t3) - complex(3))) < tol
  @FastTPSA(norm_tps(complex(t2,t3) - complex(2,3))) < tol
  @FastTPSA(norm_tps(polar(t2) - (abs(2)+im*atan(0,2)))) < tol
  @FastTPSA(norm_tps(polar(-t1) - (abs(-1)+im*atan(0,-1)))) < tol
  @FastTPSA(norm_tps(rect(t2) - (2*cos(0) + im*2*sin(0)))) < tol
  @FastTPSA(norm_tps(rect(-t1) - (-1*cos(0) + im*-1*sin(0)))) < tol
  

  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @FastTPSA(norm_tps(abs(-t) - abs(-v) )) < tol
  @FastTPSA(norm_tps(sqrt(t) - sqrt(v))) < tol
  @FastTPSA(norm_tps(exp(t) - exp(v))) < tol
  @FastTPSA(norm_tps(log(t) - log(v))) < tol
  @FastTPSA(norm_tps(sin(t) - sin(v))) < tol
  @FastTPSA(norm_tps(cos(t) - cos(v))) < tol
  @FastTPSA(norm_tps(tan(t) - tan(v))) < tol
  @FastTPSA(norm_tps(csc(t) - csc(v))) < tol
  @FastTPSA(norm_tps(sec(t) - sec(v))) < tol
  @FastTPSA(norm_tps(cot(t) - cot(v))) < tol
  @FastTPSA(norm_tps(sinc(t) - sinc(v))) < tol
  @FastTPSA(norm_tps(sinh(t) - sinh(v))) < tol
  @FastTPSA(norm_tps(cosh(t) - cosh(v))) < tol
  @FastTPSA(norm_tps(tanh(t) - tanh(v))) < tol
  @FastTPSA(norm_tps(csch(t) - csch(v))) < tol
  @FastTPSA(norm_tps(sech(t) - sech(v))) < tol
  @FastTPSA(norm_tps(coth(t) - coth(v))) < tol

  @FastTPSA(norm_tps(asin(t) - asin(v))) < tol
  @FastTPSA(norm_tps(acos(t) - acos(v))) < tol
  @FastTPSA(norm_tps(atan(t) - atan(v))) < tol
  @FastTPSA(norm_tps(acsc(t) - acsc(v))) < tol
  @FastTPSA(norm_tps(asec(t) - asec(v))) < tol
  @FastTPSA(norm_tps(acot(t) - acot(v))) < tol
  @FastTPSA(norm_tps(asinh(t) - asinh(v))) < tol
  @FastTPSA(norm_tps(acosh(t) - acosh(v))) < tol
  @FastTPSA(norm_tps(atanh(t) - atanh(v))) < tol
  @FastTPSA(norm_tps(acsch(t) - acsch(v))) < tol
  @FastTPSA(norm_tps(asech(t) - asech(v))) < tol
  @FastTPSA(norm_tps(acoth(t) - acoth(v))) < tol
  @FastTPSA(norm_tps(asinc(t/pi) - asin(v)/v)) < tol
  @FastTPSA(norm_tps(asinhc(t/pi) - asinh(v)/v)) < tol
  
  @FastTPSA(norm_tps(zero(t) - zero(v))) < tol
  @FastTPSA(norm_tps(real(t) - real(v))) < tol
  @FastTPSA(norm_tps(imag(t) - imag(v))) < tol
  @FastTPSA(norm_tps(conj(t) - conj(v))) < tol
  @FastTPSA(norm_tps(sinhc(t/pi) - sinh(v)/v)) < tol
  @FastTPSA(norm_tps(erf(t) - erf(v))) < tol
  @FastTPSA(norm_tps(erfc(t) - erfc(v))) < tol
  @FastTPSA(norm_tps(-im*erf(t*im) - erfi(v))) < tol
  #=
  @FastTPSA(norm_tps(hypot(ct2,ct3) - hypot(2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(2+2im,ct3) - hypot(2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct2,3+3im) - hypot(2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  =#
  @FastTPSA(norm_tps(angle(t2+im*t3) - angle(2+3im))) < tol
  @FastTPSA(norm_tps(angle(t2-im*t3) - angle(2-3im))) < tol
  @FastTPSA(norm_tps(angle(-t2-im*t3) - angle(-2-3im))) < tol
  @FastTPSA(norm_tps(angle(-t2+im*t3) - angle(-2+3im))) < tol
  @FastTPSA(norm_tps(angle(ct2) - angle(2+2im))) < tol
  @FastTPSA(norm_tps(angle(-ct2) - angle(-2-2im))) < tol
  @FastTPSA(norm_tps(complex(ct3) - complex(3+3im))) < tol
  @FastTPSA(norm_tps(polar(ct2) - (abs(2+2im)+im*angle(2+2im)))) < tol
  @FastTPSA(norm_tps(polar(-ct1) - (abs(-1-im)+im*angle(-1-im)))) < tol
  @FastTPSA(norm_tps(rect(ct2) - (2*cos(2) + im*2*sin(2)))) < tol
  @FastTPSA(norm_tps(rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1)))) < tol
  #=
  # Hypot, mixing TPS64 with ComplexTPS64
  @FastTPSA(norm_tps(hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3))) < tol
  @FastTPSA(norm_tps(hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1, t2, t3) - hypot(1+1im,2,3))) < tol
  @FastTPSA(norm_tps(hypot(t1, ct2, t3) - hypot(1,2+2im,3))) < tol
  @FastTPSA(norm_tps(hypot(t1, t2, ct3) - hypot(1,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3))) < tol
  @FastTPSA(norm_tps(hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3))) < tol
  @FastTPSA(norm_tps(hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(t1,t2,3+3im) - hypot(1,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(t1,2+2im,t3) - hypot(1,2+2im,3))) < tol
  @FastTPSA(norm_tps(hypot(1+1im,t2,t3) - hypot(1+1im,2,3))) < tol
  @FastTPSA(norm_tps(hypot(t1,2,3+3im) - hypot(1,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(1,t2,3+3im) - hypot(1,2,3+3im))) < tol
  @FastTPSA(norm_tps(hypot(1+1im,2,t3) - hypot(1+1im,2,3))) < tol
=#
  # No temporaries taken:
  GTPSA.checktemps(GTPSA.getdesc(t1))

  d = Descriptor(1, 5)
  t = TPS64(d)
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10

  @FastTPSA(norm_tps(sin(t)^2+cos(t)^2 - 1)) < tol
  @FastTPSA(norm_tps(1/sin(t) - csc(t))) < tol
  @FastTPSA(norm_tps(1/cos(t) - sec(t))) < tol
  @FastTPSA(norm_tps(1/tan(t) - cot(t))) < tol
  @FastTPSA(norm_tps(sin(t)/cos(t) - tan(t))) < tol
  @FastTPSA(norm_tps(cos(2*t) - cos(t)^2 + sin(t)^2)) < tol
  @FastTPSA(norm_tps(sec(t)^2 - 1 - tan(t)^2)) < tol
  @FastTPSA(norm_tps(sin(t/2) - sqrt((1-cos(t))/2))) < tol
  @FastTPSA(norm_tps(cos(t/2) - sqrt((1+cos(t))/2))) < tol
  @FastTPSA(norm_tps(sqrt(t^2) - abs(t))) < tol
  @FastTPSA(norm_tps(csc(t)^2 - cot(t)^2 - 1)) < tol
  @FastTPSA(norm_tps(exp(log(t)) - t)) < tol
  @FastTPSA(norm_tps(log(exp(t)) - t)) < tol
  @FastTPSA(norm_tps(log(exp(t)) - exp(log(t)))) < tol
  @FastTPSA(norm_tps(log(t^2) - 2*log(t))) < tol
  @FastTPSA(norm_tps(5*log(t) - log(t^5))) < tol
  @FastTPSA(norm_tps(t*log(5) - log(5^t))) < tol
  @FastTPSA(norm_tps(sinc(t) - sin(pi*t)/(pi*t))) < tol
  @FastTPSA(norm_tps(sinhc(t/pi) - sinh(t)/t)) < tol
  @FastTPSA(norm_tps(exp(im*t) - cos(t) - im*sin(t))) < tol
  @FastTPSA(norm_tps(real(exp(im*t)) - cos(t))) < tol
  @FastTPSA(norm_tps(imag(exp(im*t)) - sin(t))) < tol
  @FastTPSA(norm_tps(sinh(t) - (exp(t) - exp(-t))/2)) < tol
  @FastTPSA(norm_tps(cosh(t) - (exp(t) + exp(-t))/2)) < tol
  @FastTPSA(norm_tps(tanh(t) - sinh(t)/cosh(t))) < tol
  @FastTPSA(norm_tps(csch(t) - 1/sinh(t))) < tol
  @FastTPSA(norm_tps(sech(t) - 1/cosh(t))) < tol
  @FastTPSA(norm_tps(coth(t) - cosh(t)/sinh(t))) < tol
  @FastTPSA(norm_tps(coth(t) - 1/tanh(t))) < tol
  @FastTPSA(norm_tps(cosh(t)^2 - sinh(t)^2 - 1)) < tol
  @FastTPSA(norm_tps(1 - tanh(t)^2 - sech(t)^2)) < tol
  @FastTPSA(norm_tps(coth(t)^2 - 1 - csch(t)^2)) < tol
  @FastTPSA(norm_tps(asin(sin(t)) - t)) < tol
  @FastTPSA(norm_tps(acos(cos(t)) - t)) < tol
  @FastTPSA(norm_tps(atan(tan(t)) - t)) < tol
  @FastTPSA(norm_tps(acsc(1/t) - asin(t))) < tol
  @FastTPSA(norm_tps(asec(1/t) - acos(t))) < tol
  @FastTPSA(norm_tps(acot(1/t) - atan(t))) < tol
  @FastTPSA(norm_tps(asinh(sinh(t)) - t)) < tol
  @FastTPSA(norm_tps(acosh(cosh(t)) - t)) < tol
  @FastTPSA(norm_tps(atanh(tanh(t)) - t)) < tol
  @FastTPSA(norm_tps(acsch(t) - asinh(1/t))) < tol
  @FastTPSA(norm_tps(asech(t) - acosh(1/t))) < tol
  @FastTPSA(norm_tps(acoth(1/t) - atanh(t))) < tol
  @FastTPSA(norm_tps(asinc(t/pi) - asin(t)/t)) < tol
  @FastTPSA(norm_tps(asinhc(t/pi) - asinh(t)/t)) < tol
  @FastTPSA(norm_tps(erfc(t) - 1 + erf(t))) < tol
  @FastTPSA(norm_tps(erf(-t) + erf(t))) < tol
  @FastTPSA(norm_tps(angle(t))) < tol
  @FastTPSA(norm_tps(complex(t) - t)) < tol
  @FastTPSA(norm_tps(complex(t,t) - (t+im*t))) < tol

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @FastTPSA(norm_tps(sin(t)^2+cos(t)^2 - 1)) < tol
  @FastTPSA(norm_tps(1/sin(t) - csc(t))) < tol
  @FastTPSA(norm_tps(1/cos(t) - sec(t))) < tol
  @FastTPSA(norm_tps(1/tan(t) - cot(t))) < tol
  @FastTPSA(norm_tps(sin(t)/cos(t) - tan(t))) < tol
  @FastTPSA(norm_tps(cos(2*t) - cos(t)^2 + sin(t)^2)) < tol
  @FastTPSA(norm_tps(sec(t)^2 - 1 - tan(t)^2)) < tol
  @FastTPSA(norm_tps(sin(t/2) - sqrt((1-cos(t))/2))) < tol
  @FastTPSA(norm_tps(cos(t/2) - sqrt((1+cos(t))/2))) < tol
  @FastTPSA(norm_tps(sqrt(t^2) - t)) < tol
  @FastTPSA(norm_tps(csc(t)^2 - cot(t)^2 - 1)) < tol
  @FastTPSA(norm_tps(exp(log(t)) - t)) < tol
  @FastTPSA(norm_tps(log(exp(t)) - t)) < tol
  @FastTPSA(norm_tps(log(exp(t)) - exp(log(t)))) < tol
  @FastTPSA(norm_tps(log(t^2) - 2*log(t))) < tol
  @FastTPSA(norm_tps(5*log(t) - log(t^5) - 2*pi*im)) < tol
  @FastTPSA(norm_tps(t*log(5) - log(5^t))) < tol
  @FastTPSA(norm_tps(sinc(t/pi) - sin(t)/t)) < tol
  @FastTPSA(norm_tps(sinhc(t/pi) - sinh(t)/t)) < tol
  @FastTPSA(norm_tps(exp(im*t) - cos(t) - im*sin(t))) < tol
  @FastTPSA(norm_tps(sinh(t) - (exp(t) - exp(-t))/2)) < tol
  @FastTPSA(norm_tps(cosh(t) - (exp(t) + exp(-t))/2)) < tol
  @FastTPSA(norm_tps(tanh(t) - sinh(t)/cosh(t))) < tol
  @FastTPSA(norm_tps(csch(t) - 1/sinh(t))) < tol
  @FastTPSA(norm_tps(sech(t) - 1/cosh(t))) < tol
  @FastTPSA(norm_tps(coth(t) - cosh(t)/sinh(t))) < tol
  @FastTPSA(norm_tps(coth(t) - 1/tanh(t))) < tol
  @FastTPSA(norm_tps(cosh(t)^2 - sinh(t)^2 - 1)) < tol
  @FastTPSA(norm_tps(1 - tanh(t)^2 - sech(t)^2)) < tol
  @FastTPSA(norm_tps(coth(t)^2 - 1 - csch(t)^2)) < tol
  
  @FastTPSA(norm_tps(asin(sin(t)) - t)) < tol
  @FastTPSA(norm_tps(acos(cos(t)) - t)) < tol
  @FastTPSA(norm_tps(atan(tan(t)) - t)) < tol
  @FastTPSA(norm_tps(acsc(t) - asin(1/t))) < tol
  @FastTPSA(norm_tps(asec(t) - acos(1/t))) < tol
  @FastTPSA(norm_tps(acot(t) - atan(1/t))) < tol
  @FastTPSA(norm_tps(asinh(sinh(t)) - t)) < tol
  @FastTPSA(norm_tps(acosh(cosh(t)) - t)) < tol
  @FastTPSA(norm_tps(atanh(tanh(t)) - t)) < tol
  @FastTPSA(norm_tps(acsch(t) - asinh(1/t))) < tol
  @FastTPSA(norm_tps(asech(t) - acosh(1/t))) < tol
  @FastTPSA(norm_tps(acoth(t) - atanh(1/t))) < tol
  @FastTPSA(norm_tps(asinc(t/pi) - asin(t)/t)) < tol
  @FastTPSA(norm_tps(asinhc(t/pi) - asinh(t)/t)) < tol
  
  @FastTPSA(norm_tps(erfc(t) - 1 + erf(t))) < tol
  @FastTPSA(norm_tps(erf(-t) + erf(t))) < tol
  @FastTPSA(norm_tps(angle(t) - atan(imag(t),real(t)))) < tol
  @FastTPSA(norm_tps(complex(t) - t)) < tol

  # No temporaries taken:
  GTPSA.checktemps(GTPSA.getdesc(t))
  return
end
