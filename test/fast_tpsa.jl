# @FastTPSA (of TPSAInterface, exported by GTPSA) with GTPSA's TPSs: the tests of @FastGTPSA of 
# GTPSA 1, from test_dynamic.jl and test_static.jl (without the broadcasting testsets: @FastTPSA
# leaves broadcasting as written)
import TPSAInterface as TI
using TPSAInterface: norm_tps

@testset "Dynamic: @FastTPSA - Arithmetic operators" begin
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

  # TPS:
  @test @FastTPSA(norm_tps(t1 + t2 - t3)) < tol
  @test @FastTPSA(norm_tps(t2 + t1 - t3)) < tol
  @test @FastTPSA(norm_tps(t1 + 2 - t3)) < tol
  @test @FastTPSA(norm_tps(2 + t1 - t3)) < tol
  @test @FastTPSA(norm_tps(t3 - t2 - t1)) < tol
  @test @FastTPSA(norm_tps(t2 - t3 - -t1)) < tol
  @test @FastTPSA(norm_tps(t3 - 2 - t1)) < tol
  @test @FastTPSA(norm_tps(2 - t3 - -t1)) < tol
  @test @FastTPSA(norm_tps(t2 * t3 - 6)) < tol
  @test @FastTPSA(norm_tps(t3 * t2 - 6)) < tol
  @test @FastTPSA(norm_tps(t2 * 5 - 10)) < tol
  @test @FastTPSA(norm_tps(5 * t2 - 10 * t1)) < tol
  @test @FastTPSA(norm_tps(t1 / t2 - 1/2)) < tol
  @test @FastTPSA(norm_tps(t2 / t1 - 2)) < tol
  @test @FastTPSA(norm_tps(1 / t2 - 1/2)) < tol
  @test @FastTPSA(norm_tps(t2 / 3 - 2/3)) < tol
  @test @FastTPSA(norm_tps(t2 / t2 - t1)) < tol
  @test @FastTPSA(norm_tps(t2 / t2 - 1)) < tol
  @test @FastTPSA(norm_tps(t2 ^ t3 - 8)) < tol
  @test @FastTPSA(norm_tps(t3 ^ t2 - 9)) < tol
  @test @FastTPSA(norm_tps(t2 ^ 3 - 8)) < tol
  @test @FastTPSA(norm_tps(t2 ^ (1/2) - sqrt(2))) < tol
  @test @FastTPSA(norm_tps(t2 ^ (1/2) - sqrt(t2))) < tol
  @test @FastTPSA(norm_tps(2 ^ t3 - 8)) < tol
  @test @FastTPSA(norm_tps(inv(t3) - 1/t3)) < tol
  @test @FastTPSA(norm_tps(inv(t3) - 1/3)) < tol

  # ComplexTPS64:
  @test @FastTPSA(norm_tps(ct1 + ct2 - ct3)) < tol
  @test @FastTPSA(norm_tps(ct2 + ct1 - ct3)) < tol
  @test @FastTPSA(norm_tps(ct1 + (2+2im) - ct3)) < tol
  @test @FastTPSA(norm_tps((2+2im) + ct1 - ct3)) < tol
  @test @FastTPSA(norm_tps(ct3 - ct2 - ct1)) < tol
  @test @FastTPSA(norm_tps(ct2 - ct3 - -ct1)) < tol
  @test @FastTPSA(norm_tps(ct3 - (2+2im) - ct1)) < tol
  @test @FastTPSA(norm_tps((2+2im) - ct3 - -ct1)) < tol
  @test @FastTPSA(norm_tps(ct2 * ct3 - (2+2im)*(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 * ct2 - (2+2im)*(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct2 * 5 - (10+10im))) < tol
  @test @FastTPSA(norm_tps(5 * ct2 - (10 * ct1))) < tol
  @test @FastTPSA(norm_tps(ct1 / ct2 - (1+im)/(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 / ct1 - 2)) < tol
  @test @FastTPSA(norm_tps(1 / ct2 - 1/(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 / 3 - (2+2im)/3)) < tol
  @test @FastTPSA(norm_tps(ct2 / ct2 - 1)) < tol
  @test @FastTPSA(norm_tps(ct2 ^ ct3 - (2+2im)^(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 ^ ct2 - (3+3im)^(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 ^ 3 - (2+2im)^3)) < tol
  @test @FastTPSA(norm_tps(ct2 ^ (1/2) - sqrt(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 ^ (1/2) - sqrt(ct2))) < tol
  @test @FastTPSA(norm_tps(2 ^ ct3 - 2^(3+3im))) < tol
  @test @FastTPSA(norm_tps(inv(ct3) - 1/ct3)) < tol
  @test @FastTPSA(norm_tps(inv(ct3) - 1/(3+3im))) < tol

  # Promotion of TPS to ComplexTPS64
  @test @FastTPSA(norm_tps(t1 + ct2 - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps(ct2 + t1 - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps(t1 + (2+2im) - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps((2+2im) + t1 - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps(t3 - ct2 - (3 - (2+2im)))) < tol
  @test @FastTPSA(norm_tps(ct2 - t3 - ((2+2im) - 3))) < tol
  @test @FastTPSA(norm_tps(t3 - (2+2im) - (3 - (2+2im)))) < tol
  @test @FastTPSA(norm_tps((2+2im) - t3 - ((2+2im) - 3))) < tol
  @test @FastTPSA(norm_tps(t2 * ct3 - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 * t2 - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps(t2 * (3+3im) - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps((3+3im) * t2 - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps(t2 / ct3 - 2/(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 / t2 - (3+3im)/2)) < tol
  @test @FastTPSA(norm_tps(t2 / (3+3im) - 2/(3+3im))) < tol
  @test @FastTPSA(norm_tps((3+3im) / t2 - (3+3im)/2)) < tol
  @test @FastTPSA(norm_tps(t2 ^ ct3 - 2^(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 ^ t2 - (3+3im)^2)) < tol
  @test @FastTPSA(norm_tps(t2 ^ (3+3im) - 2^(3+3im))) < tol
  @test @FastTPSA(norm_tps((3+3im)^t2 - (3+3im)^2)) < tol

  out = ComplexTPS64()
  # TPS:
  @test (@FastTPSA!(out = t1 + t2 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 + t1 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 + 2 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 + t1 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - t2 - t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 - t3 - -t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - 2 - t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 - t3 - -t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * t3 - 6); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 * t2 - 6); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * 5 - 10); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5 * t2 - 10 * t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 / t2 - 1/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / t1 - 2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 / t2 - 1/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / 3 - 2/3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / t2 - t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / t2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ t3 - 8); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 ^ t2 - 9); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ 3 - 8); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ (1/2) - sqrt(2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ (1/2) - sqrt(t2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 ^ t3 - 8); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(t3) - 1/t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(t3) - 1/3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct1 + ct2 - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 + ct1 - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct1 + (2+2im) - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) + ct1 - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 - ct2 - ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 - ct3 - -ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 - (2+2im) - ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) - ct3 - -ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 * ct3 - (2+2im)*(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 * ct2 - (2+2im)*(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 * 5 - (10+10im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5 * ct2 - (10 * ct1)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct1 / ct2 - (1+im)/(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 / ct1 - 2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 / ct2 - 1/(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 / 3 - (2+2im)/3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 / ct2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ ct3 - (2+2im)^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 ^ ct2 - (3+3im)^(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ 3 - (2+2im)^3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ (1/2) - sqrt(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ (1/2) - sqrt(ct2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 ^ ct3 - 2^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(ct3) - 1/ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(ct3) - 1/(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 + ct2 - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 + t1 - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 + (2+2im) - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) + t1 - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - ct2 - (3 - (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 - t3 - ((2+2im) - 3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - (2+2im) - (3 - (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) - t3 - ((2+2im) - 3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * ct3 - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 * t2 - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * (3+3im) - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (3+3im) * t2 - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / ct3 - 2/(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 / t2 - (3+3im)/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / (3+3im) - 2/(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (3+3im) / t2 - (3+3im)/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ ct3 - 2^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 ^ t2 - (3+3im)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ (3+3im) - 2^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (3+3im)^t2 - (3+3im)^2); norm_tps(out)) < tol

  # Make sure stack is 0:
  @test GTPSA.checktemps()
end

@testset "Dynamic: @FastTPSA - Functions: scalar TPSs vs. Julia scalars" begin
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


  @test @FastTPSA(norm_tps(abs(-t) - abs(-v) )) < tol
  @test @FastTPSA(norm_tps(sqrt(t) - sqrt(v))) < tol
  @test @FastTPSA(norm_tps(exp(t) - exp(v))) < tol
  @test @FastTPSA(norm_tps(log(t) - log(v))) < tol
  @test @FastTPSA(norm_tps(sin(t) - sin(v))) < tol
  @test @FastTPSA(norm_tps(cos(t) - cos(v))) < tol
  @test @FastTPSA(norm_tps(tan(t) - tan(v))) < tol
  @test @FastTPSA(norm_tps(csc(t) - csc(v))) < tol
  @test @FastTPSA(norm_tps(sec(t) - sec(v))) < tol
  @test @FastTPSA(norm_tps(cot(t) - cot(v))) < tol
  @test @FastTPSA(norm_tps(sinc(t) - sinc(v))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - sinh(v))) < tol
  @test @FastTPSA(norm_tps(cosh(t) - cosh(v))) < tol
  @test @FastTPSA(norm_tps(tanh(t) - tanh(v))) < tol
  @test @FastTPSA(norm_tps(csch(t) - csch(v))) < tol
  @test @FastTPSA(norm_tps(sech(t) - sech(v))) < tol
  @test @FastTPSA(norm_tps(coth(t) - coth(v))) < tol
  @test @FastTPSA(norm_tps(asin(t) - asin(v))) < tol
  @test @FastTPSA(norm_tps(acos(t) - acos(v))) < tol
  @test @FastTPSA(norm_tps(atan(t) - atan(v))) < tol
  @test @FastTPSA(norm_tps(acsc(1/t) - acsc(1/v))) < tol
  @test @FastTPSA(norm_tps(asec(1/t) - asec(1/v))) < tol
  @test @FastTPSA(norm_tps(acot(1/t) - acot(1/v))) < tol
  @test @FastTPSA(norm_tps(asinh(t) - asinh(v))) < tol
  @test @FastTPSA(norm_tps(acosh(1/t) - acosh(1/v))) < tol
  @test @FastTPSA(norm_tps(atanh(t) - atanh(v))) < tol
  @test @FastTPSA(norm_tps(acsch(1/t) - acsch(1/v))) < tol
  @test @FastTPSA(norm_tps(asech(t) - asech(v))) < tol
  @test @FastTPSA(norm_tps(acoth(1/t) - acoth(1/v))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(v)/(v))) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(v)/(v))) < tol
  @test @FastTPSA(norm_tps(zero(t) - zero(v))) < tol
  @test @FastTPSA(norm_tps(real(t) - real(v))) < tol
  @test @FastTPSA(norm_tps(imag(t) - imag(v))) < tol
  @test @FastTPSA(norm_tps(conj(t) - conj(v))) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(v)/v)) < tol
  @test @FastTPSA(norm_tps(erf(t) - erf(v))) < tol
  @test @FastTPSA(norm_tps(erfc(t) - erfc(v))) < tol
  @test @FastTPSA(norm_tps(-im*erf(t*im) - erfi(v))) < tol
  @test @FastTPSA(norm_tps(atan(t3,t2) - atan(3,2))) < tol
  @test @FastTPSA(norm_tps(atan(t3,2) - atan(3,2))) < tol
  @test @FastTPSA(norm_tps(atan(3,t2) - atan(3,2))) < tol
  @test @FastTPSA(norm_tps(atan(t3,-t2) - atan(3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(t3,-2) - atan(3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(3,-t2) - atan(3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,-t2) - atan(-3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,-2) - atan(-3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-3,-t2) - atan(-3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,t2) - atan(-3,2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,2) - atan(-3,2))) < tol
  @test @FastTPSA(norm_tps(atan(-3,t2) - atan(-3,2))) < tol
  
  @test @FastTPSA(norm_tps(hypot(t2,t3) - hypot(2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(2,t3) - hypot(2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t2,3) - hypot(2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,t2,t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1, t2, t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, 2, t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, t2, 3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1, 2, t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1, t2, 3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, 2, 3) - hypot(1,2,3))) < tol
  
  @test @FastTPSA(norm_tps(angle(t2) - angle(2))) < tol
  @test @FastTPSA(norm_tps(angle(-t2) - angle(-2))) < tol
  @test @FastTPSA(norm_tps(complex(t3) - complex(3))) < tol
  @test @FastTPSA(norm_tps(complex(t2,t3) - complex(2,3))) < tol
  @test @FastTPSA(norm_tps(polar(t2) - (abs(2)+im*atan(0,2)))) < tol
  @test @FastTPSA(norm_tps(polar(-t1) - (abs(-1)+im*atan(0,-1)))) < tol
  @test @FastTPSA(norm_tps(rect(t2) - (2*cos(0) + im*2*sin(0)))) < tol
  @test @FastTPSA(norm_tps(rect(-t1) - (-1*cos(0) + im*-1*sin(0)))) < tol
  

  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test @FastTPSA(norm_tps(abs(-t) - abs(-v) )) < tol
  @test @FastTPSA(norm_tps(sqrt(t) - sqrt(v))) < tol
  @test @FastTPSA(norm_tps(exp(t) - exp(v))) < tol
  @test @FastTPSA(norm_tps(log(t) - log(v))) < tol
  @test @FastTPSA(norm_tps(sin(t) - sin(v))) < tol
  @test @FastTPSA(norm_tps(cos(t) - cos(v))) < tol
  @test @FastTPSA(norm_tps(tan(t) - tan(v))) < tol
  @test @FastTPSA(norm_tps(csc(t) - csc(v))) < tol
  @test @FastTPSA(norm_tps(sec(t) - sec(v))) < tol
  @test @FastTPSA(norm_tps(cot(t) - cot(v))) < tol
  @test @FastTPSA(norm_tps(sinc(t) - sinc(v))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - sinh(v))) < tol
  @test @FastTPSA(norm_tps(cosh(t) - cosh(v))) < tol
  @test @FastTPSA(norm_tps(tanh(t) - tanh(v))) < tol
  @test @FastTPSA(norm_tps(csch(t) - csch(v))) < tol
  @test @FastTPSA(norm_tps(sech(t) - sech(v))) < tol
  @test @FastTPSA(norm_tps(coth(t) - coth(v))) < tol

  @test @FastTPSA(norm_tps(asin(t) - asin(v))) < tol
  @test @FastTPSA(norm_tps(acos(t) - acos(v))) < tol
  @test @FastTPSA(norm_tps(atan(t) - atan(v))) < tol
  @test @FastTPSA(norm_tps(acsc(t) - acsc(v))) < tol
  @test @FastTPSA(norm_tps(asec(t) - asec(v))) < tol
  @test @FastTPSA(norm_tps(acot(t) - acot(v))) < tol
  @test @FastTPSA(norm_tps(asinh(t) - asinh(v))) < tol
  @test @FastTPSA(norm_tps(acosh(t) - acosh(v))) < tol
  @test @FastTPSA(norm_tps(atanh(t) - atanh(v))) < tol
  @test @FastTPSA(norm_tps(acsch(t) - acsch(v))) < tol
  @test @FastTPSA(norm_tps(asech(t) - asech(v))) < tol
  @test @FastTPSA(norm_tps(acoth(t) - acoth(v))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(v)/v)) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(v)/v)) < tol
  
  @test @FastTPSA(norm_tps(zero(t) - zero(v))) < tol
  @test @FastTPSA(norm_tps(real(t) - real(v))) < tol
  @test @FastTPSA(norm_tps(imag(t) - imag(v))) < tol
  @test @FastTPSA(norm_tps(conj(t) - conj(v))) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(v)/v)) < tol
  @test @FastTPSA(norm_tps(erf(t) - erf(v))) < tol
  @test @FastTPSA(norm_tps(erfc(t) - erfc(v))) < tol
  @test @FastTPSA(norm_tps(-im*erf(t*im) - erfi(v))) < tol
  @test @FastTPSA(norm_tps(hypot(ct2,ct3) - hypot(2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(2+2im,ct3) - hypot(2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct2,3+3im) - hypot(2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  
  @test @FastTPSA(norm_tps(angle(t2+im*t3) - angle(2+3im))) < tol
  @test @FastTPSA(norm_tps(angle(t2-im*t3) - angle(2-3im))) < tol
  @test @FastTPSA(norm_tps(angle(-t2-im*t3) - angle(-2-3im))) < tol
  @test @FastTPSA(norm_tps(angle(-t2+im*t3) - angle(-2+3im))) < tol
  @test @FastTPSA(norm_tps(angle(ct2) - angle(2+2im))) < tol
  @test @FastTPSA(norm_tps(angle(-ct2) - angle(-2-2im))) < tol
  @test @FastTPSA(norm_tps(complex(ct3) - complex(3+3im))) < tol
  @test @FastTPSA(norm_tps(polar(ct2) - (abs(2+2im)+im*angle(2+2im)))) < tol
  @test @FastTPSA(norm_tps(polar(-ct1) - (abs(-1-im)+im*angle(-1-im)))) < tol
  @test @FastTPSA(norm_tps(rect(ct2) - (2*cos(2) + im*2*sin(2)))) < tol
  @test @FastTPSA(norm_tps(rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1)))) < tol
  
  # Hypot, mixing TPS with ComplexTPS64
  @test @FastTPSA(norm_tps(hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, t2, t3) - hypot(1+1im,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, ct2, t3) - hypot(1,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, t2, ct3) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,t2,3+3im) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,2+2im,t3) - hypot(1,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im,t2,t3) - hypot(1+1im,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,2,3+3im) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1,t2,3+3im) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im,2,t3) - hypot(1+1im,2,3))) < tol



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
  out = ComplexTPS64()

  @test (@FastTPSA!(out = abs(-t) - abs(-v) ); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t) - sqrt(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(t) - exp(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t) - log(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t) - sin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t) - cos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tan(t) - tan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t) - csc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t) - sec(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cot(t) - cot(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t) - sinc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - sinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - cosh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - tanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - csch(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - sech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - coth(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(t) - asin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(t) - acos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t) - atan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(1/t) - acsc(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(1/t) - asec(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(1/t) - acot(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(t) - asinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(1/t) - acosh(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(t) - atanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(1/t) - acsch(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - asech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(1/t) - acoth(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(v)/(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(v)/(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = zero(t) - zero(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = real(t) - real(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = imag(t) - imag(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = conj(t) - conj(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(t) - erf(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - erfc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = -im*erf(t*im) - erfi(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,t2) - atan(3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,2) - atan(3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(3,t2) - atan(3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,-t2) - atan(3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,-2) - atan(3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(3,-t2) - atan(3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,-t2) - atan(-3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,-2) - atan(-3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-3,-t2) - atan(-3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,t2) - atan(-3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,2) - atan(-3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-3,t2) - atan(-3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t2,t3) - hypot(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(2,t3) - hypot(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t2,3) - hypot(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,t2,t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1, t2, t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, 2, t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, t2, 3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1, 2, t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1, t2, 3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, 2, 3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t2) - angle(2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-t2) - angle(-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t3) - complex(3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t2,t3) - complex(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(t2) - (abs(2)+im*atan(0,2))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(-t1) - (abs(-1)+im*atan(0,-1))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(t2) - (2*cos(0) + im*2*sin(0))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(-t1) - (-1*cos(0) + im*-1*sin(0))); norm_tps(out)) < tol


  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test (@FastTPSA!(out = abs(-t) - abs(-v) ); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t) - sqrt(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(t) - exp(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t) - log(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t) - sin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t) - cos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tan(t) - tan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t) - csc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t) - sec(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cot(t) - cot(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t) - sinc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - sinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - cosh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - tanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - csch(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - sech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - coth(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(t) - asin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(t) - acos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t) - atan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(t) - acsc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(t) - asec(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(t) - acot(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(t) - asinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(t) - acosh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(t) - atanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(t) - acsch(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - asech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(t) - acoth(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = zero(t) - zero(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = real(t) - real(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = imag(t) - imag(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = conj(t) - conj(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(t) - erf(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - erfc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = -im*erf(t*im) - erfi(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct2,ct3) - hypot(2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(2+2im,ct3) - hypot(2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct2,3+3im) - hypot(2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t2+im*t3) - angle(2+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t2-im*t3) - angle(2-3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-t2-im*t3) - angle(-2-3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-t2+im*t3) - angle(-2+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(ct2) - angle(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-ct2) - angle(-2-2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(ct3) - complex(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(ct2) - (abs(2+2im)+im*angle(2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(-ct1) - (abs(-1-im)+im*angle(-1-im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(ct2) - (2*cos(2) + im*2*sin(2))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, t2, t3) - hypot(1+1im,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, ct2, t3) - hypot(1,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, t2, ct3) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,t2,3+3im) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,2+2im,t3) - hypot(1,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im,t2,t3) - hypot(1+1im,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,2,3+3im) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1,t2,3+3im) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im,2,t3) - hypot(1+1im,2,3)); norm_tps(out)) < tol

  # Make sure stack is 0:
  @test GTPSA.checktemps()
end

@testset "Dynamic: @FastTPSA - Functions: identities, using TPSs" begin
  d = Descriptor(1, 5)
  t = TPS64(d)
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10

  @test @FastTPSA(norm_tps(sin(t)^2+cos(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1/sin(t) - csc(t))) < tol
  @test @FastTPSA(norm_tps(1/cos(t) - sec(t))) < tol
  @test @FastTPSA(norm_tps(1/tan(t) - cot(t))) < tol
  @test @FastTPSA(norm_tps(sin(t)/cos(t) - tan(t))) < tol
  @test @FastTPSA(norm_tps(cos(2*t) - cos(t)^2 + sin(t)^2)) < tol
  @test @FastTPSA(norm_tps(sec(t)^2 - 1 - tan(t)^2)) < tol
  @test @FastTPSA(norm_tps(sin(t/2) - sqrt((1-cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(cos(t/2) - sqrt((1+cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(sqrt(t^2) - abs(t))) < tol
  @test @FastTPSA(norm_tps(csc(t)^2 - cot(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(exp(log(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - exp(log(t)))) < tol
  @test @FastTPSA(norm_tps(log(t^2) - 2*log(t))) < tol
  @test @FastTPSA(norm_tps(5*log(t) - log(t^5))) < tol
  @test @FastTPSA(norm_tps(t*log(5) - log(5^t))) < tol
  @test @FastTPSA(norm_tps(sinc(t) - sin(pi*t)/(pi*t))) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(t)/t)) < tol
  @test @FastTPSA(norm_tps(exp(im*t) - cos(t) - im*sin(t))) < tol
  @test @FastTPSA(norm_tps(real(exp(im*t)) - cos(t))) < tol
  @test @FastTPSA(norm_tps(imag(exp(im*t)) - sin(t))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - (exp(t) - exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(cosh(t) - (exp(t) + exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(tanh(t) - sinh(t)/cosh(t))) < tol
  @test @FastTPSA(norm_tps(csch(t) - 1/sinh(t))) < tol
  @test @FastTPSA(norm_tps(sech(t) - 1/cosh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - cosh(t)/sinh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - 1/tanh(t))) < tol
  @test @FastTPSA(norm_tps(cosh(t)^2 - sinh(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1 - tanh(t)^2 - sech(t)^2)) < tol
  @test @FastTPSA(norm_tps(coth(t)^2 - 1 - csch(t)^2)) < tol
  @test @FastTPSA(norm_tps(asin(sin(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acos(cos(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atan(tan(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsc(1/t) - asin(t))) < tol
  @test @FastTPSA(norm_tps(asec(1/t) - acos(t))) < tol
  @test @FastTPSA(norm_tps(acot(1/t) - atan(t))) < tol
  @test @FastTPSA(norm_tps(asinh(sinh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acosh(cosh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atanh(tanh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsch(t) - asinh(1/t))) < tol
  @test @FastTPSA(norm_tps(asech(t) - acosh(1/t))) < tol
  @test @FastTPSA(norm_tps(acoth(1/t) - atanh(t))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(t)/t)) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(t)/t)) < tol
  @test @FastTPSA(norm_tps(erfc(t) - 1 + erf(t))) < tol
  @test @FastTPSA(norm_tps(erf(-t) + erf(t))) < tol
  @test @FastTPSA(norm_tps(angle(t))) < tol
  @test @FastTPSA(norm_tps(complex(t) - t)) < tol
  @test @FastTPSA(norm_tps(complex(t,t) - (t+im*t))) < tol

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test @FastTPSA(norm_tps(sin(t)^2+cos(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1/sin(t) - csc(t))) < tol
  @test @FastTPSA(norm_tps(1/cos(t) - sec(t))) < tol
  @test @FastTPSA(norm_tps(1/tan(t) - cot(t))) < tol
  @test @FastTPSA(norm_tps(sin(t)/cos(t) - tan(t))) < tol
  @test @FastTPSA(norm_tps(cos(2*t) - cos(t)^2 + sin(t)^2)) < tol
  @test @FastTPSA(norm_tps(sec(t)^2 - 1 - tan(t)^2)) < tol
  @test @FastTPSA(norm_tps(sin(t/2) - sqrt((1-cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(cos(t/2) - sqrt((1+cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(sqrt(t^2) - t)) < tol
  @test @FastTPSA(norm_tps(csc(t)^2 - cot(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(exp(log(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - exp(log(t)))) < tol
  @test @FastTPSA(norm_tps(log(t^2) - 2*log(t))) < tol
  @test @FastTPSA(norm_tps(5*log(t) - log(t^5) - 2*pi*im)) < tol
  @test @FastTPSA(norm_tps(t*log(5) - log(5^t))) < tol
  @test @FastTPSA(norm_tps(sinc(t/pi) - sin(t)/t)) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(t)/t)) < tol
  @test @FastTPSA(norm_tps(exp(im*t) - cos(t) - im*sin(t))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - (exp(t) - exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(cosh(t) - (exp(t) + exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(tanh(t) - sinh(t)/cosh(t))) < tol
  @test @FastTPSA(norm_tps(csch(t) - 1/sinh(t))) < tol
  @test @FastTPSA(norm_tps(sech(t) - 1/cosh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - cosh(t)/sinh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - 1/tanh(t))) < tol
  @test @FastTPSA(norm_tps(cosh(t)^2 - sinh(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1 - tanh(t)^2 - sech(t)^2)) < tol
  @test @FastTPSA(norm_tps(coth(t)^2 - 1 - csch(t)^2)) < tol
  
  @test @FastTPSA(norm_tps(asin(sin(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acos(cos(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atan(tan(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsc(t) - asin(1/t))) < tol
  @test @FastTPSA(norm_tps(asec(t) - acos(1/t))) < tol
  @test @FastTPSA(norm_tps(acot(t) - atan(1/t))) < tol
  @test @FastTPSA(norm_tps(asinh(sinh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acosh(cosh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atanh(tanh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsch(t) - asinh(1/t))) < tol
  @test @FastTPSA(norm_tps(asech(t) - acosh(1/t))) < tol
  @test @FastTPSA(norm_tps(acoth(t) - atanh(1/t))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(t)/t)) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(t)/t)) < tol
  
  @test @FastTPSA(norm_tps(erfc(t) - 1 + erf(t))) < tol
  @test @FastTPSA(norm_tps(erf(-t) + erf(t))) < tol
  @test @FastTPSA(norm_tps(angle(t) - atan(imag(t),real(t)))) < tol
  @test @FastTPSA(norm_tps(complex(t) - t)) < tol



  d = Descriptor(1, 5)
  t = TPS64(d)
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10
  out = ComplexTPS64()
  @test (@FastTPSA!(out = sin(t)^2+cos(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/sin(t) - csc(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/cos(t) - sec(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/tan(t) - cot(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t)/cos(t) - tan(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(2*t) - cos(t)^2 + sin(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t)^2 - 1 - tan(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t/2) - sqrt((1-cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t/2) - sqrt((1+cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t^2) - abs(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t)^2 - cot(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(log(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - exp(log(t))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t^2) - 2*log(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5*log(t) - log(t^5)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t*log(5) - log(5^t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t) - sin(pi*t)/(pi*t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(im*t) - cos(t) - im*sin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = real(exp(im*t)) - cos(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = imag(exp(im*t)) - sin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - (exp(t) - exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - (exp(t) + exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - sinh(t)/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - 1/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - 1/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - cosh(t)/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - 1/tanh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t)^2 - sinh(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 - tanh(t)^2 - sech(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t)^2 - 1 - csch(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(sin(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(cos(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(tan(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(1/t) - asin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(1/t) - acos(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(1/t) - atan(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(sinh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(cosh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(tanh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(t) - asinh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - acosh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(1/t) - atanh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - 1 + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(-t) + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t,t) - (t+im*t)); norm_tps(out)) < tol

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test (@FastTPSA!(out = sin(t)^2+cos(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/sin(t) - csc(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/cos(t) - sec(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/tan(t) - cot(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t)/cos(t) - tan(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(2*t) - cos(t)^2 + sin(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t)^2 - 1 - tan(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t/2) - sqrt((1-cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t/2) - sqrt((1+cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t^2) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t)^2 - cot(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(log(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - exp(log(t))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t^2) - 2*log(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5*log(t) - log(t^5) - 2*pi*im); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t*log(5) - log(5^t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t/pi) - sin(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(im*t) - cos(t) - im*sin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - (exp(t) - exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - (exp(t) + exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - sinh(t)/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - 1/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - 1/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - cosh(t)/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - 1/tanh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t)^2 - sinh(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 - tanh(t)^2 - sech(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t)^2 - 1 - csch(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(sin(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(cos(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(tan(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(t) - asin(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(t) - acos(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(t) - atan(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(sinh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(cosh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(tanh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(t) - asinh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - acosh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(t) - atanh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - 1 + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(-t) + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t) - atan(imag(t),real(t))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t) - t); norm_tps(out)) < tol

  # Make sure stack is 0:
  @test GTPSA.checktemps()
end

@testset "Dynamic: @FastTPSA - Allocations" begin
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
  out = ComplexTPS64()

  # TPS:
  @test @benchmark(@FastTPSA(norm_tps($t1 + $t2 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 + $t1 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 + 2 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 + $t1 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - $t2 - $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 - $t3 - -$t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - 2 - $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 - $t3 - -$t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * $t3 - 6))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 * $t2 - 6))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * 5 - 10))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5 * $t2 - 10 * $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 / $t2 - 1/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $t1 - 2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 / $t2 - 1/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / 3 - 2/3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $t2 - $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $t2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ $t3 - 8))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 ^ $t2 - 9))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ 3 - 8))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ (1/2) - sqrt(2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ (1/2) - sqrt($t2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 ^ $t3 - 8))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($t3) - 1/$t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($t3) - 1/3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct1 + $ct2 - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 + $ct1 - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct1 + (2+2im) - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) + $ct1 - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 - $ct2 - $ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 - $ct3 - -$ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 - (2+2im) - $ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) - $ct3 - -$ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 * $ct3 - (2+2im)*(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 * $ct2 - (2+2im)*(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 * 5 - (10+10im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5 * $ct2 - (10 * $ct1)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct1 / $ct2 - (1+im)/(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 / $ct1 - 2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 / $ct2 - 1/(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 / 3 - (2+2im)/3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 / $ct2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ $ct3 - (2+2im)^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 ^ $ct2 - (3+3im)^(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ 3 - (2+2im)^3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ (1/2) - sqrt(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ (1/2) - sqrt($ct2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 ^ $ct3 - 2^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($ct3) - 1/$ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($ct3) - 1/(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 + $ct2 - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 + $t1 - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 + (2+2im) - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) + $t1 - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - $ct2 - (3 - (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 - $t3 - ((2+2im) - 3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - (2+2im) - (3 - (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) - $t3 - ((2+2im) - 3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * $ct3 - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 * $t2 - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * (3+3im) - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((3+3im) * $t2 - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $ct3 - 2/(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 / $t2 - (3+3im)/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / (3+3im) - 2/(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((3+3im) / $t2 - (3+3im)/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ $ct3 - 2^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 ^ $t2 - (3+3im)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ (3+3im) - 2^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((3+3im)^$t2 - (3+3im)^2))).allocs == 0

  @test @benchmark(@FastTPSA!($out = $t1 + $t2 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 + $t1 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 + 2 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 + $t1 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - $t2 - $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 - $t3 - -$t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - 2 - $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 - $t3 - -$t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * $t3 - 6)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 * $t2 - 6)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * 5 - 10)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5 * $t2 - 10 * $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 / $t2 - 1/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $t1 - 2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 / $t2 - 1/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / 3 - 2/3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $t2 - $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $t2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ $t3 - 8)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 ^ $t2 - 9)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ 3 - 8)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ (1/2) - sqrt(2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ (1/2) - sqrt($t2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 ^ $t3 - 8)).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($t3) - 1/$t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($t3) - 1/3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct1 + $ct2 - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 + $ct1 - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct1 + (2+2im) - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) + $ct1 - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 - $ct2 - $ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 - $ct3 - -$ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 - (2+2im) - $ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) - $ct3 - -$ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 * $ct3 - (2+2im)*(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 * $ct2 - (2+2im)*(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 * 5 - (10+10im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5 * $ct2 - (10 * $ct1))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct1 / $ct2 - (1+im)/(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 / $ct1 - 2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 / $ct2 - 1/(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 / 3 - (2+2im)/3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 / $ct2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ $ct3 - (2+2im)^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 ^ $ct2 - (3+3im)^(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ 3 - (2+2im)^3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ (1/2) - sqrt(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ (1/2) - sqrt($ct2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 ^ $ct3 - 2^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($ct3) - 1/$ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($ct3) - 1/(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 + $ct2 - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 + $t1 - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 + (2+2im) - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) + $t1 - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - $ct2 - (3 - (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 - $t3 - ((2+2im) - 3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - (2+2im) - (3 - (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) - $t3 - ((2+2im) - 3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * $ct3 - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 * $t2 - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * (3+3im) - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (3+3im) * $t2 - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $ct3 - 2/(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 / $t2 - (3+3im)/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / (3+3im) - 2/(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (3+3im) / $t2 - (3+3im)/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ $ct3 - 2^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 ^ $t2 - (3+3im)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ (3+3im) - 2^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (3+3im)^$t2 - (3+3im)^2)).allocs == 0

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


  @test @benchmark(@FastTPSA(norm_tps(abs(-$t) - abs(-$v) ))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t) - sqrt($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp($t) - exp($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t) - log($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t) - sin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t) - cos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tan($t) - tan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t) - csc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t) - sec($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cot($t) - cot($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t) - sinc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - sinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - cosh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - tanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - csch($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - sech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - coth($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin($t) - asin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos($t) - acos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t) - atan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc(1/$t) - acsc(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec(1/$t) - asec(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot(1/$t) - acot(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh($t) - asinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh(1/$t) - acosh(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh($t) - atanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch(1/$t) - acsch(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - asech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth(1/$t) - acoth(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($v)/($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($v)/($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(zero($t) - zero($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(one($t) + one($t) - zero($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(real($t) - real($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(imag($t) - imag($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(conj($t) - conj($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf($t) - erf($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - erfc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(-im*erf($t*im) - erfi($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,$t2) - atan(3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,2) - atan(3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(3,$t2) - atan(3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,-$t2) - atan(3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,-2) - atan(3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(3,-$t2) - atan(3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,-$t2) - atan(-3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,-2) - atan(-3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-3,-$t2) - atan(-3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,$t2) - atan(-3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,2) - atan(-3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-3,$t2) - atan(-3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t2) - angle(2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$t2) - angle(-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t3) - complex(3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t2,$t3) - complex(2,3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar($t2) - (abs(2)+im*atan(0,2))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar(-$t1) - (abs(-1)+im*atan(0,-1))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect($t2) - (2*cos(0) + im*2*sin(0))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect(-$t1) - (-1*cos(0) + im*-1*sin(0))))).allocs == 0

  
  @test @benchmark(@FastTPSA!($out = abs(-$t) - abs(-$v) )).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t) - sqrt($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp($t) - exp($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t) - log($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t) - sin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t) - cos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tan($t) - tan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t) - csc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t) - sec($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cot($t) - cot($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t) - sinc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - sinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - cosh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - tanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - csch($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - sech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - coth($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin($t) - asin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos($t) - acos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t) - atan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc(1/$t) - acsc(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec(1/$t) - asec(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot(1/$t) - acot(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh($t) - asinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh(1/$t) - acosh(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh($t) - atanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch(1/$t) - acsch(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - asech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth(1/$t) - acoth(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($v)/($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($v)/($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = zero($t) - zero($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = one($t) + one($t) - zero($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = real($t) - real($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = imag($t) - imag($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = conj($t) - conj($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf($t) - erf($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - erfc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = -im*erf($t*im) - erfi($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,$t2) - atan(3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,2) - atan(3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(3,$t2) - atan(3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,-$t2) - atan(3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,-2) - atan(3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(3,-$t2) - atan(3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,-$t2) - atan(-3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,-2) - atan(-3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-3,-$t2) - atan(-3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,$t2) - atan(-3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,2) - atan(-3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-3,$t2) - atan(-3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t2) - angle(2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$t2) - angle(-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t3) - complex(3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t2,$t3) - complex(2,3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar($t2) - (abs(2)+im*atan(0,2)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar(-$t1) - (abs(-1)+im*atan(0,-1)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect($t2) - (2*cos(0) + im*2*sin(0)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect(-$t1) - (-1*cos(0) + im*-1*sin(0)))).allocs == 0
  

  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test @benchmark(@FastTPSA(norm_tps(abs(-$t) - abs(-$v) ))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t) - sqrt($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp($t) - exp($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t) - log($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t) - sin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t) - cos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tan($t) - tan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t) - csc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t) - sec($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cot($t) - cot($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t) - sinc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - sinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - cosh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - tanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - csch($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - sech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - coth($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin($t) - asin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos($t) - acos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t) - atan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc($t) - acsc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec($t) - asec($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot($t) - acot($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh($t) - asinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh($t) - acosh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh($t) - atanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch($t) - acsch($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - asech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth($t) - acoth($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(zero($t) - zero($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(real($t) - real($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(imag($t) - imag($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(conj($t) - conj($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf($t) - erf($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - erfc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(-im*erf($t*im) - erfi($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t2+im*$t3) - angle(2+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t2-im*$t3) - angle(2-3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$t2-im*$t3) - angle(-2-3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$t2+im*$t3) - angle(-2+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($ct2) - angle(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$ct2) - angle(-2-2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($ct3) - complex(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar($ct2) - (abs(2+2im)+im*angle(2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar(-$ct1) - (abs(-1-im)+im*angle(-1-im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect($ct2) - (2*cos(2) + im*2*sin(2))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect(-$ct1) - (-1*cos(-1) + im*-1*sin(-1))))).allocs == 0

  @test @benchmark(@FastTPSA!($out = abs(-$t) - abs(-$v) )).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t) - sqrt($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp($t) - exp($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t) - log($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t) - sin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t) - cos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tan($t) - tan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t) - csc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t) - sec($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cot($t) - cot($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t) - sinc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - sinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - cosh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - tanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - csch($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - sech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - coth($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin($t) - asin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos($t) - acos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t) - atan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc($t) - acsc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec($t) - asec($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot($t) - acot($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh($t) - asinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh($t) - acosh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh($t) - atanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch($t) - acsch($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - asech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth($t) - acoth($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = zero($t) - zero($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = real($t) - real($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = imag($t) - imag($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = conj($t) - conj($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf($t) - erf($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - erfc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = -im*erf($t*im) - erfi($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t2+im*$t3) - angle(2+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t2-im*$t3) - angle(2-3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$t2-im*$t3) - angle(-2-3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$t2+im*$t3) - angle(-2+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($ct2) - angle(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$ct2) - angle(-2-2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($ct3) - complex(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar($ct2) - (abs(2+2im)+im*angle(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar(-$ct1) - (abs(-1-im)+im*angle(-1-im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect($ct2) - (2*cos(2) + im*2*sin(2)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect(-$ct1) - (-1*cos(-1) + im*-1*sin(-1)))).allocs == 0

  d = Descriptor(1, 5)
  t = TPS64(d)
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10

  @test @benchmark(@FastTPSA(norm_tps(sin($t)^2+cos($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/sin($t) - csc($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/cos($t) - sec($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/tan($t) - cot($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t)/cos($t) - tan($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos(2*$t) - cos($t)^2 + sin($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t)^2 - 1 - tan($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t/2) - sqrt((1-cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t/2) - sqrt((1+cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t^2) - abs($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t)^2 - cot($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(log($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - exp(log($t))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t^2) - 2*log($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5*log($t) - log($t^5)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t*log(5) - log(5^$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t) - sin(pi*$t)/(pi*$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(im*$t) - cos($t) - im*sin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(real(exp(im*$t)) - cos($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(imag(exp(im*$t)) - sin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - (exp($t) - exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - (exp($t) + exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - sinh($t)/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - 1/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - 1/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - cosh($t)/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - 1/tanh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t)^2 - sinh($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 - tanh($t)^2 - sech($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t)^2 - 1 - csch($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin(sin($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos(cos($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(tan($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc(1/$t) - asin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec(1/$t) - acos($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot(1/$t) - atan($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh(sinh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh(cosh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh(tanh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch($t) - asinh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - acosh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth(1/$t) - atanh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - 1 + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf(-$t) + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t,$t) - ($t+im*$t)))).allocs == 0

  @test @benchmark(@FastTPSA!($out = sin($t)^2+cos($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/sin($t) - csc($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/cos($t) - sec($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/tan($t) - cot($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t)/cos($t) - tan($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos(2*$t) - cos($t)^2 + sin($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t)^2 - 1 - tan($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t/2) - sqrt((1-cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t/2) - sqrt((1+cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t^2) - abs($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t)^2 - cot($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(log($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - exp(log($t)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t^2) - 2*log($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5*log($t) - log($t^5))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t*log(5) - log(5^$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t) - sin(pi*$t)/(pi*$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(im*$t) - cos($t) - im*sin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = real(exp(im*$t)) - cos($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = imag(exp(im*$t)) - sin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - (exp($t) - exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - (exp($t) + exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - sinh($t)/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - 1/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - 1/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - cosh($t)/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - 1/tanh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t)^2 - sinh($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 - tanh($t)^2 - sech($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t)^2 - 1 - csch($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin(sin($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos(cos($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(tan($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc(1/$t) - asin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec(1/$t) - acos($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot(1/$t) - atan($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh(sinh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh(cosh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh(tanh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch($t) - asinh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - acosh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth(1/$t) - atanh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - 1 + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf(-$t) + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t,$t) - ($t+im*$t))).allocs == 0

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test @benchmark(@FastTPSA(norm_tps(sin($t)^2+cos($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/sin($t) - csc($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/cos($t) - sec($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/tan($t) - cot($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t)/cos($t) - tan($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos(2*$t) - cos($t)^2 + sin($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t)^2 - 1 - tan($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t/2) - sqrt((1-cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t/2) - sqrt((1+cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t^2) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t)^2 - cot($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(log($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - exp(log($t))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t^2) - 2*log($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5*log($t) - log($t^5) - 2*pi*im))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t*log(5) - log(5^$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t/pi) - sin($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(im*$t) - cos($t) - im*sin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - (exp($t) - exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - (exp($t) + exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - sinh($t)/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - 1/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - 1/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - cosh($t)/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - 1/tanh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t)^2 - sinh($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 - tanh($t)^2 - sech($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t)^2 - 1 - csch($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin(sin($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos(cos($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(tan($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc($t) - asin(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec($t) - acos(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot($t) - atan(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh(sinh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh(cosh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh(tanh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch($t) - asinh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - acosh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth($t) - atanh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - 1 + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf(-$t) + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t) - atan(imag($t),real($t))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t) - $t))).allocs == 0

  @test @benchmark(@FastTPSA!($out = sin($t)^2+cos($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/sin($t) - csc($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/cos($t) - sec($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/tan($t) - cot($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t)/cos($t) - tan($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos(2*$t) - cos($t)^2 + sin($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t)^2 - 1 - tan($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t/2) - sqrt((1-cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t/2) - sqrt((1+cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t^2) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t)^2 - cot($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(log($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - exp(log($t)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t^2) - 2*log($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5*log($t) - log($t^5) - 2*pi*im)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t*log(5) - log(5^$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t/pi) - sin($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(im*$t) - cos($t) - im*sin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - (exp($t) - exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - (exp($t) + exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - sinh($t)/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - 1/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - 1/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - cosh($t)/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - 1/tanh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t)^2 - sinh($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 - tanh($t)^2 - sech($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t)^2 - 1 - csch($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin(sin($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos(cos($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(tan($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc($t) - asin(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec($t) - acos(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot($t) - atan(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh(sinh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh(cosh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh(tanh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch($t) - asinh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - acosh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth($t) - atanh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - 1 + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf(-$t) + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t) - atan(imag($t),real($t)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t) - $t)).allocs == 0

  @test GTPSA.checktemps()
end

# The first evaluations of @FastTPSA in a task allocate the temporaries it needs

function block_allocations()
  d = Descriptor(3, 7); x = vars(d); y= rand(3)
  tol = 1e-14
  @FastTPSA begin
    t1 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    t2 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    z  = y[1]^3*sin(y[2])/log(2+y[3])-exp(y[1]*y[2])*im;
  end

  begin
    tt1 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    tt2 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    tz  = y[1]^3*sin(y[2])/log(2+y[3])-exp(y[1]*y[2])*im;
  end
  @test norm_tps(tt1-t1) < tol
  @test norm_tps(tt2-t2) < tol
  @test norm(tz-z) < tol

  y = TPS64.(y)
  z = rand(3)
  w = rand(3)
  @FastTPSA begin
    t1 = @. x+sin(y)/log(2+x)*exp(y)*im+7*y
    t2 = @. y+sin(x)/log(2+y)*exp(x)*im+7*x
    a  = @. z+sin(w)/log(2+z)*exp(w)*im+7*w
  end

  begin
    tt1 = @. x+sin(y)/log(2+x)*exp(y)*im+7*y
    tt2 = @. y+sin(x)/log(2+y)*exp(x)*im+7*x
    ta  = @. z+sin(w)/log(2+z)*exp(w)*im+7*w
  end
  @test norm(norm_tps.(tt1-t1)) < tol
  @test norm(norm_tps.(tt2-t2)) < tol
  @test norm(ta-a) < tol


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

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  v = 0.5+0.5im
  tol = 1e-10

  x = zeros(ComplexTPS64,248)

  warmtemps(t1); warmtemps(ct1)
  a1 = @allocations @FastTPSA begin
    y1 = t1 + t2 - t3
    y2 = t2 + t1 - t3
    y3 = t1 + 2 - t3
    y4 = 2 + t1 - t3
    y5 = t3 - t2 - t1
    y6 = t2 - t3 - -t1
    y7 = t3 - 2 - t1
    y8 = 2 - t3 - -t1
    y9 = t2 * t3 - 6
    y10 = t3 * t2 - 6
    y11 = t2 * 5 - 10
    y12 = 5 * t2 - 10 * t1
    y13 = t1 / t2 - 1/2
    y14 = t2 / t1 - 2
    y15 = 1 / t2 - 1/2
    y16 = t2 / 3 - 2/3
    y17 = t2 / t2 - t1
    y18 = t2 / t2 - 1
    y19 = t2 ^ t3 - 8
    y20 = t3 ^ t2 - 9
    y21 = t2 ^ 3 - 8
    y22 = t2 ^ (1/2) - sqrt(2)
    y23 = t2 ^ (1/2) - sqrt(t2)
    y24 = 2 ^ t3 - 8
    y25 = inv(t3) - 1/t3
    y26 = inv(t3) - 1/3
    y27 = ct1 + ct2 - ct3
    y28 = ct2 + ct1 - ct3
    y29 = ct1 + (2+2im) - ct3
    y30 = (2+2im) + ct1 - ct3
    y31 = ct3 - ct2 - ct1
    y32 = ct2 - ct3 - -ct1
    y33 = ct3 - (2+2im) - ct1
    y34 = (2+2im) - ct3 - -ct1
    y35 = ct2 * ct3 - (2+2im)*(3+3im)
    y36 = ct3 * ct2 - (2+2im)*(3+3im)
    y37 = ct2 * 5 - (10+10im)
    y38 = 5 * ct2 - (10 * ct1)
    y39 = ct1 / ct2 - (1+im)/(2+2im)
    y40 = ct2 / ct1 - 2
    y41 = 1 / ct2 - 1/(2+2im)
    y42 = ct2 / 3 - (2+2im)/3
    y43 = ct2 / ct2 - 1
    y44 = ct2 ^ ct3 - (2+2im)^(3+3im)
    y45 = ct3 ^ ct2 - (3+3im)^(2+2im)
    y46 = ct2 ^ 3 - (2+2im)^3
    y47 = ct2 ^ (1/2) - sqrt(2+2im)
    y48 = ct2 ^ (1/2) - sqrt(ct2)
    y49 = 2 ^ ct3 - 2^(3+3im)
    y50 = inv(ct3) - 1/ct3
    y51 = inv(ct3) - 1/(3+3im)
    y52 = t1 + ct2 - (1 + (2+2im))
    y53 = ct2 + t1 - (1 + (2+2im))
    y54 = t1 + (2+2im) - (1 + (2+2im))
    y55 = (2+2im) + t1 - (1 + (2+2im))
    y56 = t3 - ct2 - (3 - (2+2im))
    y57 = ct2 - t3 - ((2+2im) - 3)
    y58 = t3 - (2+2im) - (3 - (2+2im))
    y59 = (2+2im) - t3 - ((2+2im) - 3)
    y60 = t2 * ct3 - 2 * (3+3im)
    y61 = ct3 * t2 - 2 * (3+3im)
    y62 = t2 * (3+3im) - 2 * (3+3im)
    y63 = (3+3im) * t2 - 2 * (3+3im)
    y64 = t2 / ct3 - 2/(3+3im)
    y65 = ct3 / t2 - (3+3im)/2
    y66 = t2 / (3+3im) - 2/(3+3im)
    y67 = (3+3im) / t2 - (3+3im)/2
    y68 = t2 ^ ct3 - 2^(3+3im)
    y69 = ct3 ^ t2 - (3+3im)^2
    y70 = t2 ^ (3+3im) - 2^(3+3im)
    y71 = (3+3im)^t2 - (3+3im)^2
    y72 = sin(t)^2+cos(t)^2 - 1
    y73 = 1/sin(t) - csc(t)
    y74 = 1/cos(t) - sec(t)
    y75 = 1/tan(t) - cot(t)
    y76 = sin(t)/cos(t) - tan(t)
    y77 = cos(2*t) - cos(t)^2 + sin(t)^2
    y78 = sec(t)^2 - 1 - tan(t)^2
    y79 = sin(t/2) - sqrt((1-cos(t))/2)
    y80 = cos(t/2) - sqrt((1+cos(t))/2)
    y81 = sqrt(real(t)^2) - abs(real(t))
    y82 = csc(t)^2 - cot(t)^2 - 1
    y83 = exp(log(t)) - t
    y84 = log(exp(t)) - t
    y85 = log(exp(t)) - exp(log(t))
    y86 = log(t^2) - 2*log(t)
    y87 = 5*log(real(t)) - log(real(t)^5)
    y88 = t*log(5) - log(5^t)
    y89 = sinc(t) - sin(pi*t)/(pi*t)
    y90 = sinhc(t/pi) - sinh(t)/t
    y91 = exp(im*t) - cos(t) - im*sin(t)
    y92 = real(exp(im*real(t))) - cos(real(t))
    y93 = imag(exp(im*real(t))) - sin(real(t))
    y94 = sinh(t) - (exp(t) - exp(-t))/2
    y95 = cosh(t) - (exp(t) + exp(-t))/2
    y96 = tanh(t) - sinh(t)/cosh(t)
    y97 = csch(t) - 1/sinh(t)
    y98 = sech(t) - 1/cosh(t)
    y99 = coth(t) - cosh(t)/sinh(t)
    y100 = coth(t) - 1/tanh(t)
    y101 = cosh(t)^2 - sinh(t)^2 - 1
    y102 = 1 - tanh(t)^2 - sech(t)^2
    y103 = coth(t)^2 - 1 - csch(t)^2
    y104 = asin(sin(t)) - t
    y105 = acos(cos(t)) - t
    y106 = atan(tan(t)) - t
    y107 = acsc(1/t) - asin(t)
    y108 = asec(1/t) - acos(t)
    y109 = acot(1/t) - atan(t)
    y110 = asinh(sinh(t)) - t
    y111 = acosh(cosh(t)) - t
    y112 = atanh(tanh(t)) - t
    y113 = acsch(t) - asinh(1/t)
    y114 = asech(t) - acosh(1/t)
    y115 = acoth(1/t) - atanh(t)
    y116 = asinc(t/pi) - asin(t)/t
    y117 = asinhc(t/pi) - asinh(t)/t
    y118 = erfc(t) - 1 + erf(t)
    y119 = erf(-t) + erf(t)
    y120 = angle(real(t))
    y121 = complex(t) - t
    y122 = complex(real(t),real(t)) - (real(t)+im*real(t))
    y123 = sin(t)^2+cos(t)^2 - 1
    y124 = 1/sin(t) - csc(t)
    y125 = 1/cos(t) - sec(t)
    y126 = 1/tan(t) - cot(t)
    y127 = sin(t)/cos(t) - tan(t)
    y128 = cos(2*t) - cos(t)^2 + sin(t)^2
    y129 = sec(t)^2 - 1 - tan(t)^2
    y130 = sin(t/2) - sqrt((1-cos(t))/2)
    y131 = cos(t/2) - sqrt((1+cos(t))/2)
    y132 = sqrt(t^2) - t
    y133 = csc(t)^2 - cot(t)^2 - 1
    y134 = exp(log(t)) - t
    y135 = log(exp(t)) - t
    y136 = log(exp(t)) - exp(log(t))
    y137 = log(t^2) - 2*log(t)
    y138 = 5*log(t) - log(t^5) - 2*pi*im
    y139 = t*log(5) - log(5^t)
    y140 = sinc(t/pi) - sin(t)/t
    y141 = sinhc(t/pi) - sinh(t)/t
    y142 = exp(im*t) - cos(t) - im*sin(t)
    y143 = sinh(t) - (exp(t) - exp(-t))/2
    y144 = cosh(t) - (exp(t) + exp(-t))/2
    y145 = tanh(t) - sinh(t)/cosh(t)
    y146 = csch(t) - 1/sinh(t)
    y147 = sech(t) - 1/cosh(t)
    y148 = coth(t) - cosh(t)/sinh(t)
    y149 = coth(t) - 1/tanh(t)
    y150 = cosh(t)^2 - sinh(t)^2 - 1
    y151 = 1 - tanh(t)^2 - sech(t)^2
    y152 = coth(t)^2 - 1 - csch(t)^2
    y153 = asin(sin(t)) - t
    y154 = acos(cos(t)) - t
    y155 = atan(tan(t)) - t
    y156 = acsc(t) - asin(1/t)
    y157 = asec(t) - acos(1/t)
    y158 = acot(t) - atan(1/t)
    y159 = asinh(sinh(t)) - t
    y160 = acosh(cosh(t)) - t
    y161 = atanh(tanh(t)) - t
    y162 = acsch(t) - asinh(1/t)
    y163 = asech(t) - acosh(1/t)
    y164 = acoth(t) - atanh(1/t)
    y165 = asinc(t/pi) - asin(t)/t
    y166 = asinhc(t/pi) - asinh(t)/t
    y167 = erfc(t) - 1 + erf(t)
    y168 = erf(-t) + erf(t)
    y169 = angle(t) - atan(imag(t),real(t))
    y170 = complex(t) - t
  end

  @test a1 == 170  # one allocation per TPS
  a2 = @allocations @FastTPSA! begin
    x[1  ]= t1 + t2 - t3
    x[2  ]= t2 + t1 - t3
    x[3  ]= t1 + 2 - t3
    x[4  ]= 2 + t1 - t3
    x[5  ]= t3 - t2 - t1
    x[6  ]= t2 - t3 - -t1
    x[7  ]= t3 - 2 - t1
    x[8  ]= 2 - t3 - -t1
    x[9  ]=t2 * t3 - 6
    x[10 ]= t3 * t2 - 6
    x[11 ]= t2 * 5 - 10
    x[12 ]= 5 * t2 - 10 * t1
    x[13 ]= t1 / t2 - 1/2
    x[14 ]= t2 / t1 - 2
    x[15 ]= 1 / t2 - 1/2
    x[16 ]= t2 / 3 - 2/3
    x[17 ]= t2 / t2 - t1
    x[18 ]= t2 / t2 - 1
    x[19 ]= t2 ^ t3 - 8
    x[20 ]= t3 ^ t2 - 9
    x[21 ]= t2 ^ 3 - 8
    x[22 ]= t2 ^ (1/2) - sqrt(2)
    x[23 ]= t2 ^ (1/2) - sqrt(t2)
    x[24 ]= 2 ^ t3 - 8
    x[25 ]= inv(t3) - 1/t3
    x[26 ]= inv(t3) - 1/3
    x[27 ]= ct1 + ct2 - ct3
    x[28 ]= ct2 + ct1 - ct3
    x[29 ]= ct1 + (2+2im) - ct3
    x[30 ]= (2+2im) + ct1 - ct3
    x[31 ]= ct3 - ct2 - ct1
    x[32 ]= ct2 - ct3 - -ct1
    x[33 ]= ct3 - (2+2im) - ct1
    x[34 ]= (2+2im) - ct3 - -ct1
    x[35 ]= ct2 * ct3 - (2+2im)*(3+3im)
    x[36 ]= ct3 * ct2 - (2+2im)*(3+3im)
    x[37 ]= ct2 * 5 - (10+10im)
    x[38 ]= 5 * ct2 - (10 * ct1)
    x[39 ]= ct1 / ct2 - (1+im)/(2+2im)
    x[40 ]= ct2 / ct1 - 2
    x[41 ]= 1 / ct2 - 1/(2+2im)
    x[42 ]= ct2 / 3 - (2+2im)/3
    x[43 ]= ct2 / ct2 - 1
    x[44 ]= ct2 ^ ct3 - (2+2im)^(3+3im)
    x[45 ]= ct3 ^ ct2 - (3+3im)^(2+2im)
    x[46 ]= ct2 ^ 3 - (2+2im)^3
    x[47 ]= ct2 ^ (1/2) - sqrt(2+2im)
    x[48 ]= ct2 ^ (1/2) - sqrt(ct2)
    x[49 ]= 2 ^ ct3 - 2^(3+3im)
    x[50 ]= inv(ct3) - 1/ct3
    x[51 ]= inv(ct3) - 1/(3+3im)
    x[52 ]= t1 + ct2 - (1 + (2+2im))
    x[53 ]= ct2 + t1 - (1 + (2+2im))
    x[54 ]= t1 + (2+2im) - (1 + (2+2im))
    x[55 ]= (2+2im) + t1 - (1 + (2+2im))
    x[56 ]= t3 - ct2 - (3 - (2+2im))
    x[57 ]= ct2 - t3 - ((2+2im) - 3)
    x[58 ]= t3 - (2+2im) - (3 - (2+2im))
    x[59 ]= (2+2im) - t3 - ((2+2im) - 3)
    x[60 ]= t2 * ct3 - 2 * (3+3im)
    x[61 ]= ct3 * t2 - 2 * (3+3im)
    x[62 ]= t2 * (3+3im) - 2 * (3+3im)
    x[63 ]= (3+3im) * t2 - 2 * (3+3im)
    x[64 ]= t2 / ct3 - 2/(3+3im)
    x[65 ]= ct3 / t2 - (3+3im)/2
    x[66 ]= t2 / (3+3im) - 2/(3+3im)
    x[67 ]= (3+3im) / t2 - (3+3im)/2
    x[68 ]= t2 ^ ct3 - 2^(3+3im)
    x[69 ]= ct3 ^ t2 - (3+3im)^2
    x[70 ]= t2 ^ (3+3im) - 2^(3+3im)
    x[71 ]= (3+3im)^t2 - (3+3im)^2
    x[72 ]= sin(t)^2+cos(t)^2 - 1
    x[73 ]= 1/sin(t) - csc(t)
    x[74 ]= 1/cos(t) - sec(t)
    x[75 ]= 1/tan(t) - cot(t)
    x[76 ]= sin(t)/cos(t) - tan(t)
    x[77 ]= cos(2*t) - cos(t)^2 + sin(t)^2
    x[78 ]= sec(t)^2 - 1 - tan(t)^2
    x[79 ]= sin(t/2) - sqrt((1-cos(t))/2)
    x[80 ]= cos(t/2) - sqrt((1+cos(t))/2)
    x[81 ]= sqrt(real(t)^2) - abs(real(t))
    x[82 ]= csc(t)^2 - cot(t)^2 - 1
    x[83 ]= exp(log(t)) - t
    x[84 ]= log(exp(t)) - t
    x[85 ]= log(exp(t)) - exp(log(t))
    x[86 ]= log(t^2) - 2*log(t)
    x[87 ]= 5*log(real(t)) - log(real(t)^5)
    x[88 ]= t*log(5) - log(5^t)
    x[89 ]= sinc(t) - sin(pi*t)/(pi*t)
    x[90 ]= sinhc(t/pi) - sinh(t)/t
    x[91 ]= exp(im*t) - cos(t) - im*sin(t)
    x[92 ]= real(exp(im*real(t))) - cos(real(t))
    x[93 ]= imag(exp(im*real(t))) - sin(real(t))
    x[94 ]= sinh(t) - (exp(t) - exp(-t))/2
    x[95 ]= cosh(t) - (exp(t) + exp(-t))/2
    x[96 ]= tanh(t) - sinh(t)/cosh(t)
    x[97 ]= csch(t) - 1/sinh(t)
    x[98 ]= sech(t) - 1/cosh(t)
    x[99 ]= coth(t) - cosh(t)/sinh(t)
    x[100] = coth(t) - 1/tanh(t)
    x[101] = cosh(t)^2 - sinh(t)^2 - 1
    x[102] = 1 - tanh(t)^2 - sech(t)^2
    x[103] = coth(t)^2 - 1 - csch(t)^2
    x[104] = asin(sin(t)) - t
    x[105] = acos(cos(t)) - t
    x[106] = atan(tan(t)) - t
    x[107] = acsc(1/t) - asin(t)
    x[108] = asec(1/t) - acos(t)
    x[109] = acot(1/t) - atan(t)
    x[110] = asinh(sinh(t)) - t
    x[111] = acosh(cosh(t)) - t
    x[112] = atanh(tanh(t)) - t
    x[113] = acsch(t) - asinh(1/t)
    x[114] = asech(t) - acosh(1/t)
    x[115] = acoth(1/t) - atanh(t)
    x[116] = asinc(t/pi) - asin(t)/t
    x[117] = asinhc(t/pi) - asinh(t)/t
    x[118] = erfc(t) - 1 + erf(t)
    x[119] = erf(-t) + erf(t)
    x[120] = angle(real(t))
    x[121] = complex(t) - t
    x[122] = complex(real(t),real(t)) - (real(t)+im*real(t))
    x[123] = sin(t)^2+cos(t)^2 - 1
    x[124] = 1/sin(t) - csc(t)
    x[125] = 1/cos(t) - sec(t)
    x[126] = 1/tan(t) - cot(t)
    x[127] = sin(t)/cos(t) - tan(t)
    x[128] = cos(2*t) - cos(t)^2 + sin(t)^2
    x[129] = sec(t)^2 - 1 - tan(t)^2
    x[130] = sin(t/2) - sqrt((1-cos(t))/2)
    x[131] = cos(t/2) - sqrt((1+cos(t))/2)
    x[132] = sqrt(t^2) - t
    x[133] = csc(t)^2 - cot(t)^2 - 1
    x[134] = exp(log(t)) - t
    x[135] = log(exp(t)) - t
    x[136] = log(exp(t)) - exp(log(t))
    x[137] = log(t^2) - 2*log(t)
    x[138] = 5*log(t) - log(t^5) - 2*pi*im
    x[139] = t*log(5) - log(5^t)
    x[140] = sinc(t/pi) - sin(t)/t
    x[141] = sinhc(t/pi) - sinh(t)/t
    x[142] = exp(im*t) - cos(t) - im*sin(t)
    x[143] = sinh(t) - (exp(t) - exp(-t))/2
    x[144] = cosh(t) - (exp(t) + exp(-t))/2
    x[145] = tanh(t) - sinh(t)/cosh(t)
    x[146] = csch(t) - 1/sinh(t)
    x[147] = sech(t) - 1/cosh(t)
    x[148] = coth(t) - cosh(t)/sinh(t)
    x[149] = coth(t) - 1/tanh(t)
    x[150] = cosh(t)^2 - sinh(t)^2 - 1
    x[151] = 1 - tanh(t)^2 - sech(t)^2
    x[152] = coth(t)^2 - 1 - csch(t)^2
    x[153] = asin(sin(t)) - t
    x[154] = acos(cos(t)) - t
    x[155] = atan(tan(t)) - t
    x[156] = acsc(t) - asin(1/t)
    x[157] = asec(t) - acos(1/t)
    x[158] = acot(t) - atan(1/t)
    x[159] = asinh(sinh(t)) - t
    x[160] = acosh(cosh(t)) - t
    x[161] = atanh(tanh(t)) - t
    x[162] = acsch(t) - asinh(1/t)
    x[163] = asech(t) - acosh(1/t)
    x[164] = acoth(t) - atanh(1/t)
    x[165] = asinc(t/pi) - asin(t)/t
    x[166] = asinhc(t/pi) - asinh(t)/t
    x[167] = erfc(t) - 1 + erf(t)
    x[168] = erf(-t) + erf(t)
    x[169] = angle(t) - atan(imag(t),real(t))
    x[170] = complex(t) - t
  end
  @test a2 == 0

  t = ComplexTPS64()
  t[0] = 0.5+0.5im
  v = 0.5+0.5im
  warmtemps(t)
  a1 = @allocations @FastTPSA begin
    y171 = sqrt(t) - sqrt(v)
    y172 = exp(t) - exp(v)
    y173 = log(t) - log(v)
    y174 = sin(t) - sin(v)
    y175 = cos(t) - cos(v)
    y176 = tan(t) - tan(v)
    y177 = csc(t) - csc(v)
    y178 = sec(t) - sec(v)
    y179 = cot(t) - cot(v)
    y180 = sinc(t) - sinc(v)
    y181 = sinh(t) - sinh(v)
    y182 = cosh(t) - cosh(v)
    y183 = tanh(t) - tanh(v)
    y184 = csch(t) - csch(v)
    y185 = sech(t) - sech(v)
    y186 = coth(t) - coth(v)
    y187 = asin(t) - asin(v)
    y188 = acos(t) - acos(v)
    y189 = atan(t) - atan(v)
    y190 = acsc(t) - acsc(v)
    y191 = asec(t) - asec(v)
    y192 = acot(t) - acot(v)
    y193 = asinh(t) - asinh(v)
    y194 = acosh(t) - acosh(v)
    y195 = atanh(t) - atanh(v)
    y196 = acsch(t) - acsch(v)
    y197 = asech(t) - asech(v)
    y198 = acoth(t) - acoth(v)
    y199 = asinc(t/pi) - asin(v)/v
    y200 = asinhc(t/pi) - asinh(v)/v
    y201 = zero(t) - zero(v)
    y202 = real(t) - real(v)
    y203 = imag(t) - imag(v)
    y204 = conj(t) - conj(v)
    y205 = sinhc(t/pi) - sinh(v)/v
    y206 = erf(t) - erf(v)
    y207 = erfc(t) - erfc(v)
    y208 = -im*erf(t*im) - erfi(v)
    y219 = angle(t2+im*t3) - angle(2+3im)
    y220 = angle(t2-im*t3) - angle(2-3im)
    y221 = angle(-t2-im*t3) - angle(-2-3im)
    y222 = angle(-t2+im*t3) - angle(-2+3im)
    y223 = angle(ct2) - angle(2+2im)
    y224 = angle(-ct2) - angle(-2-2im)
    y225 = complex(ct3) - complex(3+3im)
    y226 = polar(ct2) - (abs(2+2im)+im*angle(2+2im))
    y227 = polar(-ct1) - (abs(-1-im)+im*angle(-1-im))
    y228 = rect(ct2) - (2*cos(2) + im*2*sin(2))
    y229 = rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1))
    y248 = abs(-t) - abs(-v) 
  end
  @FastTPSA begin
    y209 = hypot(ct2,ct3) - hypot(2+2im,3+3im)
    y210 = hypot(2+2im,ct3) - hypot(2+2im,3+3im)
    y211 = hypot(ct2,3+3im) - hypot(2+2im,3+3im)
    y212 = hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)
    y213 = hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)
    y214 = hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    y215 = hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    y216 = hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    y217 = hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    y218 = hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)
    y230 = hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)
    y231 = hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)
    y232 = hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)
    y233 = hypot(ct1, t2, t3) - hypot(1+1im,2,3)
    y234 = hypot(t1, ct2, t3) - hypot(1,2+2im,3)
    y235 = hypot(t1, t2, ct3) - hypot(1,2,3+3im)
    y236 = hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)
    y237 = hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)
    y238 = hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)
    y239 = hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)
    y240 = hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)
    y241 = hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)
    y242 = hypot(t1,t2,3+3im) - hypot(1,2,3+3im)
    y243 = hypot(t1,2+2im,t3) - hypot(1,2+2im,3)
    y244 = hypot(1+1im,t2,t3) - hypot(1+1im,2,3)
    y245 = hypot(t1,2,3+3im) - hypot(1,2,3+3im)
    y246 = hypot(1,t2,3+3im) - hypot(1,2,3+3im)
    y247 = hypot(1+1im,2,t3) - hypot(1+1im,2,3)
  end
  @test a1 == 50  # one allocation per TPS

  a2 = @allocations @FastTPSA! begin
    x[171] = sqrt(t) - sqrt(v)
    x[172] = exp(t) - exp(v)
    x[173] = log(t) - log(v)
    x[174] = sin(t) - sin(v)
    x[175] = cos(t) - cos(v)
    x[176] = tan(t) - tan(v)
    x[177] = csc(t) - csc(v)
    x[178] = sec(t) - sec(v)
    x[179] = cot(t) - cot(v)
    x[180] = sinc(t) - sinc(v)
    x[181] = sinh(t) - sinh(v)
    x[182] = cosh(t) - cosh(v)
    x[183] = tanh(t) - tanh(v)
    x[184] = csch(t) - csch(v)
    x[185] = sech(t) - sech(v)
    x[186] = coth(t) - coth(v)
    x[187] = asin(t) - asin(v)
    x[188] = acos(t) - acos(v)
    x[189] = atan(t) - atan(v)
    x[190] = acsc(t) - acsc(v)
    x[191] = asec(t) - asec(v)
    x[192] = acot(t) - acot(v)
    x[193] = asinh(t) - asinh(v)
    x[194] = acosh(t) - acosh(v)
    x[195] = atanh(t) - atanh(v)
    x[196] = acsch(t) - acsch(v)
    x[197] = asech(t) - asech(v)
    x[198] = acoth(t) - acoth(v)
    x[199] = asinc(t/pi) - asin(v)/v
    x[200] = asinhc(t/pi) - asinh(v)/v
    x[201] = zero(t) - zero(v)
    x[202] = real(t) - real(v)
    x[203] = imag(t) - imag(v)
    x[204] = conj(t) - conj(v)
    x[205] = sinhc(t/pi) - sinh(v)/v
    x[206] = erf(t) - erf(v)
    x[207] = erfc(t) - erfc(v)
    x[208] = -im*erf(t*im) - erfi(v)
    x[219] = angle(t2+im*t3) - angle(2+3im)
    x[220] = angle(t2-im*t3) - angle(2-3im)
    x[221] = angle(-t2-im*t3) - angle(-2-3im)
    x[222] = angle(-t2+im*t3) - angle(-2+3im)
    x[223] = angle(ct2) - angle(2+2im)
    x[224] = angle(-ct2) - angle(-2-2im)
    x[225] = complex(ct3) - complex(3+3im)
    x[226] = polar(ct2) - (abs(2+2im)+im*angle(2+2im))
    x[227] = polar(-ct1) - (abs(-1-im)+im*angle(-1-im))
    x[228] = rect(ct2) - (2*cos(2) + im*2*sin(2))
    x[229] = rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1))
    x[248] = abs(-t) - abs(-v) 
  end

  @FastTPSA! begin
    x[209] = hypot(ct2,ct3) - hypot(2+2im,3+3im)
    x[210] = hypot(2+2im,ct3) - hypot(2+2im,3+3im)
    x[211] = hypot(ct2,3+3im) - hypot(2+2im,3+3im)
    x[212] = hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)
    x[213] = hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)
    x[214] = hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    x[215] = hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    x[216] = hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    x[217] = hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    x[218] = hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)
    x[230] = hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)
    x[231] = hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)
    x[232] = hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)
    x[233] = hypot(ct1, t2, t3) - hypot(1+1im,2,3)
    x[234] = hypot(t1, ct2, t3) - hypot(1,2+2im,3)
    x[235] = hypot(t1, t2, ct3) - hypot(1,2,3+3im)
    x[236] = hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)
    x[237] = hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)
    x[238] = hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)
    x[239] = hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)
    x[240] = hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)
    x[241] = hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)
    x[242] = hypot(t1,t2,3+3im) - hypot(1,2,3+3im)
    x[243] = hypot(t1,2+2im,t3) - hypot(1,2+2im,3)
    x[244] = hypot(1+1im,t2,t3) - hypot(1+1im,2,3)
    x[245] = hypot(t1,2,3+3im) - hypot(1,2,3+3im)
    x[246] = hypot(1,t2,3+3im) - hypot(1,2,3+3im)
    x[247] = hypot(1+1im,2,t3) - hypot(1+1im,2,3)
  end

  @test a2 == 0

  @test norm_tps(y1 ) < tol
  @test norm_tps(y2 ) < tol
  @test norm_tps(y3 ) < tol
  @test norm_tps(y4 ) < tol
  @test norm_tps(y5 ) < tol
  @test norm_tps(y6 ) < tol
  @test norm_tps(y7 ) < tol
  @test norm_tps(y8 ) < tol
  @test norm_tps(y9 ) < tol
  @test norm_tps(y10) < tol
  @test norm_tps(y11) < tol
  @test norm_tps(y12) < tol
  @test norm_tps(y13) < tol
  @test norm_tps(y14) < tol
  @test norm_tps(y15) < tol
  @test norm_tps(y16) < tol
  @test norm_tps(y17) < tol
  @test norm_tps(y18) < tol
  @test norm_tps(y19) < tol
  @test norm_tps(y20) < tol
  @test norm_tps(y21) < tol
  @test norm_tps(y22) < tol
  @test norm_tps(y23) < tol
  @test norm_tps(y24) < tol
  @test norm_tps(y25) < tol
  @test norm_tps(y26) < tol
  @test norm_tps(y27) < tol
  @test norm_tps(y28) < tol
  @test norm_tps(y29) < tol
  @test norm_tps(y30) < tol
  @test norm_tps(y31) < tol
  @test norm_tps(y32) < tol
  @test norm_tps(y33) < tol
  @test norm_tps(y34) < tol
  @test norm_tps(y35) < tol
  @test norm_tps(y36) < tol
  @test norm_tps(y37) < tol
  @test norm_tps(y38) < tol
  @test norm_tps(y39) < tol
  @test norm_tps(y40) < tol
  @test norm_tps(y41) < tol
  @test norm_tps(y42) < tol
  @test norm_tps(y43) < tol
  @test norm_tps(y44) < tol
  @test norm_tps(y45) < tol
  @test norm_tps(y46) < tol
  @test norm_tps(y47) < tol
  @test norm_tps(y48) < tol
  @test norm_tps(y49) < tol
  @test norm_tps(y50) < tol
  @test norm_tps(y51) < tol
  @test norm_tps(y52) < tol
  @test norm_tps(y53) < tol
  @test norm_tps(y54) < tol
  @test norm_tps(y55) < tol
  @test norm_tps(y56) < tol
  @test norm_tps(y57) < tol
  @test norm_tps(y58) < tol
  @test norm_tps(y59) < tol
  @test norm_tps(y60) < tol
  @test norm_tps(y61) < tol
  @test norm_tps(y62) < tol
  @test norm_tps(y63) < tol
  @test norm_tps(y64) < tol
  @test norm_tps(y65) < tol
  @test norm_tps(y66) < tol
  @test norm_tps(y67) < tol
  @test norm_tps(y68) < tol
  @test norm_tps(y69) < tol
  @test norm_tps(y70) < tol
  @test norm_tps(y71) < tol
  @test norm_tps(y72 ) < tol
  @test norm_tps(y73 ) < tol
  @test norm_tps(y74 ) < tol
  @test norm_tps(y75 ) < tol
  @test norm_tps(y76 ) < tol
  @test norm_tps(y77 ) < tol
  @test norm_tps(y78 ) < tol
  @test norm_tps(y79 ) < tol
  @test norm_tps(y80 ) < tol
  @test norm_tps(y81 ) < tol
  @test norm_tps(y82 ) < tol
  @test norm_tps(y83 ) < tol
  @test norm_tps(y84 ) < tol
  @test norm_tps(y85 ) < tol
  @test norm_tps(y86 ) < tol
  @test norm_tps(y87 ) < tol
  @test norm_tps(y88 ) < tol
  @test norm_tps(y89 ) < tol
  @test norm_tps(y90 ) < tol
  @test norm_tps(y91 ) < tol
  @test norm_tps(y92 ) < tol
  @test norm_tps(y93 ) < tol
  @test norm_tps(y94 ) < tol
  @test norm_tps(y95 ) < tol
  @test norm_tps(y96 ) < tol
  @test norm_tps(y97 ) < tol
  @test norm_tps(y98 ) < tol
  @test norm_tps(y99 ) < tol
  @test norm_tps(y100) < tol
  @test norm_tps(y101) < tol
  @test norm_tps(y102) < tol
  @test norm_tps(y103) < tol
  @test norm_tps(y104) < tol
  @test norm_tps(y105) < tol
  @test norm_tps(y106) < tol
  @test norm_tps(y107) < tol
  @test norm_tps(y108) < tol
  @test norm_tps(y109) < tol
  @test norm_tps(y110) < tol
  @test norm_tps(y111) < tol
  @test norm_tps(y112) < tol
  @test norm_tps(y113) < tol
  @test norm_tps(y114) < tol
  @test norm_tps(y115) < tol
  @test norm_tps(y116) < tol
  @test norm_tps(y117) < tol
  @test norm_tps(y118) < tol
  @test norm_tps(y119) < tol
  @test norm_tps(y120) < tol
  @test norm_tps(y121) < tol
  @test norm_tps(y122) < tol
  @test norm_tps(y123) < tol
  @test norm_tps(y124) < tol
  @test norm_tps(y125) < tol
  @test norm_tps(y126) < tol
  @test norm_tps(y127) < tol
  @test norm_tps(y128) < tol
  @test norm_tps(y129) < tol
  @test norm_tps(y130) < tol
  @test norm_tps(y131) < tol
  @test norm_tps(y132) < tol
  @test norm_tps(y133) < tol
  @test norm_tps(y134) < tol
  @test norm_tps(y135) < tol
  @test norm_tps(y136) < tol
  @test norm_tps(y137) < tol
  @test norm_tps(y138) < tol
  @test norm_tps(y139) < tol
  @test norm_tps(y140) < tol
  @test norm_tps(y141) < tol
  @test norm_tps(y142) < tol
  @test norm_tps(y143) < tol
  @test norm_tps(y144) < tol
  @test norm_tps(y145) < tol
  @test norm_tps(y146) < tol
  @test norm_tps(y147) < tol
  @test norm_tps(y148) < tol
  @test norm_tps(y149) < tol
  @test norm_tps(y150) < tol
  @test norm_tps(y151) < tol
  @test norm_tps(y152) < tol
  @test norm_tps(y153) < tol
  @test norm_tps(y154) < tol
  @test norm_tps(y155) < tol
  @test norm_tps(y156) < tol
  @test norm_tps(y157) < tol
  @test norm_tps(y158) < tol
  @test norm_tps(y159) < tol
  @test norm_tps(y160) < tol
  @test norm_tps(y161) < tol
  @test norm_tps(y162) < tol
  @test norm_tps(y163) < tol
  @test norm_tps(y164) < tol
  @test norm_tps(y165) < tol
  @test norm_tps(y166) < tol
  @test norm_tps(y167) < tol
  @test norm_tps(y168) < tol
  @test norm_tps(y169) < tol
  @test norm_tps(y170) < tol
  @test norm_tps(y171) < tol
  @test norm_tps(y172) < tol
  @test norm_tps(y173) < tol
  @test norm_tps(y174) < tol
  @test norm_tps(y175) < tol
  @test norm_tps(y176) < tol
  @test norm_tps(y177) < tol
  @test norm_tps(y178) < tol
  @test norm_tps(y179) < tol
  @test norm_tps(y180) < tol
  @test norm_tps(y181) < tol
  @test norm_tps(y182) < tol
  @test norm_tps(y183) < tol
  @test norm_tps(y184) < tol
  @test norm_tps(y185) < tol
  @test norm_tps(y186) < tol
  @test norm_tps(y187) < tol
  @test norm_tps(y188) < tol
  @test norm_tps(y189) < tol
  @test norm_tps(y190) < tol
  @test norm_tps(y191) < tol
  @test norm_tps(y192) < tol
  @test norm_tps(y193) < tol
  @test norm_tps(y194) < tol
  @test norm_tps(y195) < tol
  @test norm_tps(y196) < tol
  @test norm_tps(y197) < tol
  @test norm_tps(y198) < tol
  @test norm_tps(y199) < tol
  @test norm_tps(y200) < tol
  @test norm_tps(y201) < tol
  @test norm_tps(y202) < tol
  @test norm_tps(y203) < tol
  @test norm_tps(y204) < tol
  @test norm_tps(y205) < tol
  @test norm_tps(y206) < tol
  @test norm_tps(y207) < tol
  @test norm_tps(y208) < tol
  @test norm_tps(y209) < tol
  @test norm_tps(y210) < tol
  @test norm_tps(y211) < tol
  @test norm_tps(y212) < tol
  @test norm_tps(y213) < tol
  @test norm_tps(y214) < tol
  @test norm_tps(y215) < tol
  @test norm_tps(y216) < tol
  @test norm_tps(y217) < tol
  @test norm_tps(y218) < tol
  @test norm_tps(y219) < tol
  @test norm_tps(y220) < tol
  @test norm_tps(y221) < tol
  @test norm_tps(y222) < tol
  @test norm_tps(y223) < tol
  @test norm_tps(y224) < tol
  @test norm_tps(y225) < tol
  @test norm_tps(y226) < tol
  @test norm_tps(y227) < tol
  @test norm_tps(y228) < tol
  @test norm_tps(y229) < tol
  @test norm_tps(y230) < tol
  @test norm_tps(y231) < tol
  @test norm_tps(y232) < tol
  @test norm_tps(y233) < tol
  @test norm_tps(y234) < tol
  @test norm_tps(y235) < tol
  @test norm_tps(y236) < tol
  @test norm_tps(y237) < tol
  @test norm_tps(y238) < tol
  @test norm_tps(y239) < tol
  @test norm_tps(y240) < tol
  @test norm_tps(y241) < tol
  @test norm_tps(y242) < tol
  @test norm_tps(y243) < tol
  @test norm_tps(y244) < tol
  @test norm_tps(y245) < tol
  @test norm_tps(y246) < tol
  @test norm_tps(y247) < tol
  @test norm_tps(y248) < tol


  @test norm_tps(x[1  ]) < tol
  @test norm_tps(x[2  ]) < tol
  @test norm_tps(x[3  ]) < tol
  @test norm_tps(x[4  ]) < tol
  @test norm_tps(x[5  ]) < tol
  @test norm_tps(x[6  ]) < tol
  @test norm_tps(x[7  ]) < tol
  @test norm_tps(x[8  ]) < tol
  @test norm_tps(x[9  ]) < tol
  @test norm_tps(x[10 ]) < tol
  @test norm_tps(x[11 ]) < tol
  @test norm_tps(x[12 ]) < tol
  @test norm_tps(x[13 ]) < tol
  @test norm_tps(x[14 ]) < tol
  @test norm_tps(x[15 ]) < tol
  @test norm_tps(x[16 ]) < tol
  @test norm_tps(x[17 ]) < tol
  @test norm_tps(x[18 ]) < tol
  @test norm_tps(x[19 ]) < tol
  @test norm_tps(x[20 ]) < tol
  @test norm_tps(x[21 ]) < tol
  @test norm_tps(x[22 ]) < tol
  @test norm_tps(x[23 ]) < tol
  @test norm_tps(x[24 ]) < tol
  @test norm_tps(x[25 ]) < tol
  @test norm_tps(x[26 ]) < tol
  @test norm_tps(x[27 ]) < tol
  @test norm_tps(x[28 ]) < tol
  @test norm_tps(x[29 ]) < tol
  @test norm_tps(x[30 ]) < tol
  @test norm_tps(x[31 ]) < tol
  @test norm_tps(x[32 ]) < tol
  @test norm_tps(x[33 ]) < tol
  @test norm_tps(x[34 ]) < tol
  @test norm_tps(x[35 ]) < tol
  @test norm_tps(x[36 ]) < tol
  @test norm_tps(x[37 ]) < tol
  @test norm_tps(x[38 ]) < tol
  @test norm_tps(x[39 ]) < tol
  @test norm_tps(x[40 ]) < tol
  @test norm_tps(x[41 ]) < tol
  @test norm_tps(x[42 ]) < tol
  @test norm_tps(x[43 ]) < tol
  @test norm_tps(x[44 ]) < tol
  @test norm_tps(x[45 ]) < tol
  @test norm_tps(x[46 ]) < tol
  @test norm_tps(x[47 ]) < tol
  @test norm_tps(x[48 ]) < tol
  @test norm_tps(x[49 ]) < tol
  @test norm_tps(x[50 ]) < tol
  @test norm_tps(x[51 ]) < tol
  @test norm_tps(x[52 ]) < tol
  @test norm_tps(x[53 ]) < tol
  @test norm_tps(x[54 ]) < tol
  @test norm_tps(x[55 ]) < tol
  @test norm_tps(x[56 ]) < tol
  @test norm_tps(x[57 ]) < tol
  @test norm_tps(x[58 ]) < tol
  @test norm_tps(x[59 ]) < tol
  @test norm_tps(x[60 ]) < tol
  @test norm_tps(x[61 ]) < tol
  @test norm_tps(x[62 ]) < tol
  @test norm_tps(x[63 ]) < tol
  @test norm_tps(x[64 ]) < tol
  @test norm_tps(x[65 ]) < tol
  @test norm_tps(x[66 ]) < tol
  @test norm_tps(x[67 ]) < tol
  @test norm_tps(x[68 ]) < tol
  @test norm_tps(x[69 ]) < tol
  @test norm_tps(x[70 ]) < tol
  @test norm_tps(x[71 ]) < tol
  @test norm_tps(x[72 ]) < tol
  @test norm_tps(x[73 ]) < tol
  @test norm_tps(x[74 ]) < tol
  @test norm_tps(x[75 ]) < tol
  @test norm_tps(x[76 ]) < tol
  @test norm_tps(x[77 ]) < tol
  @test norm_tps(x[78 ]) < tol
  @test norm_tps(x[79 ]) < tol
  @test norm_tps(x[80 ]) < tol
  @test norm_tps(x[81 ]) < tol
  @test norm_tps(x[82 ]) < tol
  @test norm_tps(x[83 ]) < tol
  @test norm_tps(x[84 ]) < tol
  @test norm_tps(x[85 ]) < tol
  @test norm_tps(x[86 ]) < tol
  @test norm_tps(x[87 ]) < tol
  @test norm_tps(x[88 ]) < tol
  @test norm_tps(x[89 ]) < tol
  @test norm_tps(x[90 ]) < tol
  @test norm_tps(x[91 ]) < tol
  @test norm_tps(x[92 ]) < tol
  @test norm_tps(x[93 ]) < tol
  @test norm_tps(x[94 ]) < tol
  @test norm_tps(x[95 ]) < tol
  @test norm_tps(x[96 ]) < tol
  @test norm_tps(x[97 ]) < tol
  @test norm_tps(x[98 ]) < tol
  @test norm_tps(x[99 ]) < tol
  @test norm_tps(x[100]) < tol
  @test norm_tps(x[101]) < tol
  @test norm_tps(x[102]) < tol
  @test norm_tps(x[103]) < tol
  @test norm_tps(x[104]) < tol
  @test norm_tps(x[105]) < tol
  @test norm_tps(x[106]) < tol
  @test norm_tps(x[107]) < tol
  @test norm_tps(x[108]) < tol
  @test norm_tps(x[109]) < tol
  @test norm_tps(x[110]) < tol
  @test norm_tps(x[111]) < tol
  @test norm_tps(x[112]) < tol
  @test norm_tps(x[113]) < tol
  @test norm_tps(x[114]) < tol
  @test norm_tps(x[115]) < tol
  @test norm_tps(x[116]) < tol
  @test norm_tps(x[117]) < tol
  @test norm_tps(x[118]) < tol
  @test norm_tps(x[119]) < tol
  @test norm_tps(x[120]) < tol
  @test norm_tps(x[121]) < tol
  @test norm_tps(x[122]) < tol
  @test norm_tps(x[123]) < tol
  @test norm_tps(x[124]) < tol
  @test norm_tps(x[125]) < tol
  @test norm_tps(x[126]) < tol
  @test norm_tps(x[127]) < tol
  @test norm_tps(x[128]) < tol
  @test norm_tps(x[129]) < tol
  @test norm_tps(x[130]) < tol
  @test norm_tps(x[131]) < tol
  @test norm_tps(x[132]) < tol
  @test norm_tps(x[133]) < tol
  @test norm_tps(x[134]) < tol
  @test norm_tps(x[135]) < tol
  @test norm_tps(x[136]) < tol
  @test norm_tps(x[137]) < tol
  @test norm_tps(x[138]) < tol
  @test norm_tps(x[139]) < tol
  @test norm_tps(x[140]) < tol
  @test norm_tps(x[141]) < tol
  @test norm_tps(x[142]) < tol
  @test norm_tps(x[143]) < tol
  @test norm_tps(x[144]) < tol
  @test norm_tps(x[145]) < tol
  @test norm_tps(x[146]) < tol
  @test norm_tps(x[147]) < tol
  @test norm_tps(x[148]) < tol
  @test norm_tps(x[149]) < tol
  @test norm_tps(x[150]) < tol
  @test norm_tps(x[151]) < tol
  @test norm_tps(x[152]) < tol
  @test norm_tps(x[153]) < tol
  @test norm_tps(x[154]) < tol
  @test norm_tps(x[155]) < tol
  @test norm_tps(x[156]) < tol
  @test norm_tps(x[157]) < tol
  @test norm_tps(x[158]) < tol
  @test norm_tps(x[159]) < tol
  @test norm_tps(x[160]) < tol
  @test norm_tps(x[161]) < tol
  @test norm_tps(x[162]) < tol
  @test norm_tps(x[163]) < tol
  @test norm_tps(x[164]) < tol
  @test norm_tps(x[165]) < tol
  @test norm_tps(x[166]) < tol
  @test norm_tps(x[167]) < tol
  @test norm_tps(x[168]) < tol
  @test norm_tps(x[169]) < tol
  @test norm_tps(x[170]) < tol
  @test norm_tps(x[171]) < tol
  @test norm_tps(x[172]) < tol
  @test norm_tps(x[173]) < tol
  @test norm_tps(x[174]) < tol
  @test norm_tps(x[175]) < tol
  @test norm_tps(x[176]) < tol
  @test norm_tps(x[177]) < tol
  @test norm_tps(x[178]) < tol
  @test norm_tps(x[179]) < tol
  @test norm_tps(x[180]) < tol
  @test norm_tps(x[181]) < tol
  @test norm_tps(x[182]) < tol
  @test norm_tps(x[183]) < tol
  @test norm_tps(x[184]) < tol
  @test norm_tps(x[185]) < tol
  @test norm_tps(x[186]) < tol
  @test norm_tps(x[187]) < tol
  @test norm_tps(x[188]) < tol
  @test norm_tps(x[189]) < tol
  @test norm_tps(x[190]) < tol
  @test norm_tps(x[191]) < tol
  @test norm_tps(x[192]) < tol
  @test norm_tps(x[193]) < tol
  @test norm_tps(x[194]) < tol
  @test norm_tps(x[195]) < tol
  @test norm_tps(x[196]) < tol
  @test norm_tps(x[197]) < tol
  @test norm_tps(x[198]) < tol
  @test norm_tps(x[199]) < tol
  @test norm_tps(x[200]) < tol
  @test norm_tps(x[201]) < tol
  @test norm_tps(x[202]) < tol
  @test norm_tps(x[203]) < tol
  @test norm_tps(x[204]) < tol
  @test norm_tps(x[205]) < tol
  @test norm_tps(x[206]) < tol
  @test norm_tps(x[207]) < tol
  @test norm_tps(x[208]) < tol
  @test norm_tps(x[209]) < tol
  @test norm_tps(x[210]) < tol
  @test norm_tps(x[211]) < tol
  @test norm_tps(x[212]) < tol
  @test norm_tps(x[213]) < tol
  @test norm_tps(x[214]) < tol
  @test norm_tps(x[215]) < tol
  @test norm_tps(x[216]) < tol
  @test norm_tps(x[217]) < tol
  @test norm_tps(x[218]) < tol
  @test norm_tps(x[219]) < tol
  @test norm_tps(x[220]) < tol
  @test norm_tps(x[221]) < tol
  @test norm_tps(x[222]) < tol
  @test norm_tps(x[223]) < tol
  @test norm_tps(x[224]) < tol
  @test norm_tps(x[225]) < tol
  @test norm_tps(x[226]) < tol
  @test norm_tps(x[227]) < tol
  @test norm_tps(x[228]) < tol
  @test norm_tps(x[229]) < tol
  @test norm_tps(x[230]) < tol
  @test norm_tps(x[231]) < tol
  @test norm_tps(x[232]) < tol
  @test norm_tps(x[233]) < tol
  @test norm_tps(x[234]) < tol
  @test norm_tps(x[235]) < tol
  @test norm_tps(x[236]) < tol
  @test norm_tps(x[237]) < tol
  @test norm_tps(x[238]) < tol
  @test norm_tps(x[239]) < tol
  @test norm_tps(x[240]) < tol
  @test norm_tps(x[241]) < tol
  @test norm_tps(x[242]) < tol
  @test norm_tps(x[243]) < tol
  @test norm_tps(x[244]) < tol
  @test norm_tps(x[245]) < tol
  @test norm_tps(x[246]) < tol
  @test norm_tps(x[247]) < tol
  @test norm_tps(x[248]) < tol
end

@testset "Dynamic: @FastTPSA - Block + Block Allocations" begin
  block_allocations()
end

@testset "Dynamic: @FastTPSA - Tasks" begin
  # Each task has its own temporaries, also if it yields (and so may change thread) in the 
  # middle of an expression
  d = Descriptor(4, 3)
  x = vars(d)
  g(y) = (yield(); 2*y)
  ref = sin(x[1])*g(x[2]) + cos(x[3])*g(x[4])/(2 + x[1])
  ok = fill(false, 50)
  @sync for i in 1:50
    Threads.@spawn begin
      ok[i] = all(1:10) do j
        (@FastTPSA sin(x[1])*g(x[2]) + cos(x[3])*g(x[4])/(2 + x[1])) == ref
      end && GTPSA.checktemps(d)
    end
  end
  @test all(ok)
end

@testset "Static: @FastTPSA - Arithmetic operators" begin
  d = Descriptor(1, 5)
  t = TPS64{d}()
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

  # TPS:
  @test @FastTPSA(norm_tps(t1 + t2 - t3)) < tol
  @test @FastTPSA(norm_tps(t2 + t1 - t3)) < tol
  @test @FastTPSA(norm_tps(t1 + 2 - t3)) < tol
  @test @FastTPSA(norm_tps(2 + t1 - t3)) < tol
  @test @FastTPSA(norm_tps(t3 - t2 - t1)) < tol
  @test @FastTPSA(norm_tps(t2 - t3 - -t1)) < tol
  @test @FastTPSA(norm_tps(t3 - 2 - t1)) < tol
  @test @FastTPSA(norm_tps(2 - t3 - -t1)) < tol
  @test @FastTPSA(norm_tps(t2 * t3 - 6)) < tol
  @test @FastTPSA(norm_tps(t3 * t2 - 6)) < tol
  @test @FastTPSA(norm_tps(t2 * 5 - 10)) < tol
  @test @FastTPSA(norm_tps(5 * t2 - 10 * t1)) < tol
  @test @FastTPSA(norm_tps(t1 / t2 - 1/2)) < tol
  @test @FastTPSA(norm_tps(t2 / t1 - 2)) < tol
  @test @FastTPSA(norm_tps(1 / t2 - 1/2)) < tol
  @test @FastTPSA(norm_tps(t2 / 3 - 2/3)) < tol
  @test @FastTPSA(norm_tps(t2 / t2 - t1)) < tol
  @test @FastTPSA(norm_tps(t2 / t2 - 1)) < tol
  @test @FastTPSA(norm_tps(t2 ^ t3 - 8)) < tol
  @test @FastTPSA(norm_tps(t3 ^ t2 - 9)) < tol
  @test @FastTPSA(norm_tps(t2 ^ 3 - 8)) < tol
  @test @FastTPSA(norm_tps(t2 ^ (1/2) - sqrt(2))) < tol
  @test @FastTPSA(norm_tps(t2 ^ (1/2) - sqrt(t2))) < tol
  @test @FastTPSA(norm_tps(2 ^ t3 - 8)) < tol
  @test @FastTPSA(norm_tps(inv(t3) - 1/t3)) < tol
  @test @FastTPSA(norm_tps(inv(t3) - 1/3)) < tol

  # ComplexTPS64:
  @test @FastTPSA(norm_tps(ct1 + ct2 - ct3)) < tol
  @test @FastTPSA(norm_tps(ct2 + ct1 - ct3)) < tol
  @test @FastTPSA(norm_tps(ct1 + (2+2im) - ct3)) < tol
  @test @FastTPSA(norm_tps((2+2im) + ct1 - ct3)) < tol
  @test @FastTPSA(norm_tps(ct3 - ct2 - ct1)) < tol
  @test @FastTPSA(norm_tps(ct2 - ct3 - -ct1)) < tol
  @test @FastTPSA(norm_tps(ct3 - (2+2im) - ct1)) < tol
  @test @FastTPSA(norm_tps((2+2im) - ct3 - -ct1)) < tol
  @test @FastTPSA(norm_tps(ct2 * ct3 - (2+2im)*(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 * ct2 - (2+2im)*(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct2 * 5 - (10+10im))) < tol
  @test @FastTPSA(norm_tps(5 * ct2 - (10 * ct1))) < tol
  @test @FastTPSA(norm_tps(ct1 / ct2 - (1+im)/(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 / ct1 - 2)) < tol
  @test @FastTPSA(norm_tps(1 / ct2 - 1/(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 / 3 - (2+2im)/3)) < tol
  @test @FastTPSA(norm_tps(ct2 / ct2 - 1)) < tol
  @test @FastTPSA(norm_tps(ct2 ^ ct3 - (2+2im)^(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 ^ ct2 - (3+3im)^(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 ^ 3 - (2+2im)^3)) < tol
  @test @FastTPSA(norm_tps(ct2 ^ (1/2) - sqrt(2+2im))) < tol
  @test @FastTPSA(norm_tps(ct2 ^ (1/2) - sqrt(ct2))) < tol
  @test @FastTPSA(norm_tps(2 ^ ct3 - 2^(3+3im))) < tol
  @test @FastTPSA(norm_tps(inv(ct3) - 1/ct3)) < tol
  @test @FastTPSA(norm_tps(inv(ct3) - 1/(3+3im))) < tol

  # Promotion of TPS to ComplexTPS64
  @test @FastTPSA(norm_tps(t1 + ct2 - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps(ct2 + t1 - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps(t1 + (2+2im) - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps((2+2im) + t1 - (1 + (2+2im)))) < tol
  @test @FastTPSA(norm_tps(t3 - ct2 - (3 - (2+2im)))) < tol
  @test @FastTPSA(norm_tps(ct2 - t3 - ((2+2im) - 3))) < tol
  @test @FastTPSA(norm_tps(t3 - (2+2im) - (3 - (2+2im)))) < tol
  @test @FastTPSA(norm_tps((2+2im) - t3 - ((2+2im) - 3))) < tol
  @test @FastTPSA(norm_tps(t2 * ct3 - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 * t2 - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps(t2 * (3+3im) - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps((3+3im) * t2 - 2 * (3+3im))) < tol
  @test @FastTPSA(norm_tps(t2 / ct3 - 2/(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 / t2 - (3+3im)/2)) < tol
  @test @FastTPSA(norm_tps(t2 / (3+3im) - 2/(3+3im))) < tol
  @test @FastTPSA(norm_tps((3+3im) / t2 - (3+3im)/2)) < tol
  @test @FastTPSA(norm_tps(t2 ^ ct3 - 2^(3+3im))) < tol
  @test @FastTPSA(norm_tps(ct3 ^ t2 - (3+3im)^2)) < tol
  @test @FastTPSA(norm_tps(t2 ^ (3+3im) - 2^(3+3im))) < tol
  @test @FastTPSA(norm_tps((3+3im)^t2 - (3+3im)^2)) < tol

  out = ComplexTPS64{d}()
  # TPS:
  @test (@FastTPSA!(out = t1 + t2 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 + t1 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 + 2 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 + t1 - t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - t2 - t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 - t3 - -t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - 2 - t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 - t3 - -t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * t3 - 6); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 * t2 - 6); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * 5 - 10); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5 * t2 - 10 * t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 / t2 - 1/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / t1 - 2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 / t2 - 1/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / 3 - 2/3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / t2 - t1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / t2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ t3 - 8); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 ^ t2 - 9); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ 3 - 8); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ (1/2) - sqrt(2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ (1/2) - sqrt(t2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 ^ t3 - 8); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(t3) - 1/t3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(t3) - 1/3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct1 + ct2 - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 + ct1 - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct1 + (2+2im) - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) + ct1 - ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 - ct2 - ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 - ct3 - -ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 - (2+2im) - ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) - ct3 - -ct1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 * ct3 - (2+2im)*(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 * ct2 - (2+2im)*(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 * 5 - (10+10im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5 * ct2 - (10 * ct1)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct1 / ct2 - (1+im)/(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 / ct1 - 2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 / ct2 - 1/(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 / 3 - (2+2im)/3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 / ct2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ ct3 - (2+2im)^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 ^ ct2 - (3+3im)^(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ 3 - (2+2im)^3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ (1/2) - sqrt(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 ^ (1/2) - sqrt(ct2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 2 ^ ct3 - 2^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(ct3) - 1/ct3); norm_tps(out)) < tol
  @test (@FastTPSA!(out = inv(ct3) - 1/(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 + ct2 - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 + t1 - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t1 + (2+2im) - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) + t1 - (1 + (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - ct2 - (3 - (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct2 - t3 - ((2+2im) - 3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t3 - (2+2im) - (3 - (2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (2+2im) - t3 - ((2+2im) - 3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * ct3 - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 * t2 - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 * (3+3im) - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (3+3im) * t2 - 2 * (3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / ct3 - 2/(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 / t2 - (3+3im)/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 / (3+3im) - 2/(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (3+3im) / t2 - (3+3im)/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ ct3 - 2^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = ct3 ^ t2 - (3+3im)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t2 ^ (3+3im) - 2^(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = (3+3im)^t2 - (3+3im)^2); norm_tps(out)) < tol

  # Make sure stack is 0:
  @test GTPSA.checktemps()
end

@testset "Static: @FastTPSA - Functions: scalar TPSs vs. Julia scalars" begin
  d = Descriptor(1, 5)
  t = TPS64{d}()
  v = 0.5
  t[0] = v
  tol = 1e-14
  t1 = TPS64(t)
  t1[0] = 1
  t2 = zero(t1)
  t2[0] = 2
  t3 = zero(t1)
  t3[0] = 3


  @test @FastTPSA(norm_tps(abs(-t) - abs(-v) )) < tol
  @test @FastTPSA(norm_tps(sqrt(t) - sqrt(v))) < tol
  @test @FastTPSA(norm_tps(exp(t) - exp(v))) < tol
  @test @FastTPSA(norm_tps(log(t) - log(v))) < tol
  @test @FastTPSA(norm_tps(sin(t) - sin(v))) < tol
  @test @FastTPSA(norm_tps(cos(t) - cos(v))) < tol
  @test @FastTPSA(norm_tps(tan(t) - tan(v))) < tol
  @test @FastTPSA(norm_tps(csc(t) - csc(v))) < tol
  @test @FastTPSA(norm_tps(sec(t) - sec(v))) < tol
  @test @FastTPSA(norm_tps(cot(t) - cot(v))) < tol
  @test @FastTPSA(norm_tps(sinc(t) - sinc(v))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - sinh(v))) < tol
  @test @FastTPSA(norm_tps(cosh(t) - cosh(v))) < tol
  @test @FastTPSA(norm_tps(tanh(t) - tanh(v))) < tol
  @test @FastTPSA(norm_tps(csch(t) - csch(v))) < tol
  @test @FastTPSA(norm_tps(sech(t) - sech(v))) < tol
  @test @FastTPSA(norm_tps(coth(t) - coth(v))) < tol
  @test @FastTPSA(norm_tps(asin(t) - asin(v))) < tol
  @test @FastTPSA(norm_tps(acos(t) - acos(v))) < tol
  @test @FastTPSA(norm_tps(atan(t) - atan(v))) < tol
  @test @FastTPSA(norm_tps(acsc(1/t) - acsc(1/v))) < tol
  @test @FastTPSA(norm_tps(asec(1/t) - asec(1/v))) < tol
  @test @FastTPSA(norm_tps(acot(1/t) - acot(1/v))) < tol
  @test @FastTPSA(norm_tps(asinh(t) - asinh(v))) < tol
  @test @FastTPSA(norm_tps(acosh(1/t) - acosh(1/v))) < tol
  @test @FastTPSA(norm_tps(atanh(t) - atanh(v))) < tol
  @test @FastTPSA(norm_tps(acsch(1/t) - acsch(1/v))) < tol
  @test @FastTPSA(norm_tps(asech(t) - asech(v))) < tol
  @test @FastTPSA(norm_tps(acoth(1/t) - acoth(1/v))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(v)/(v))) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(v)/(v))) < tol
  @test @FastTPSA(norm_tps(zero(t) - zero(v))) < tol
  @test @FastTPSA(norm_tps(real(t) - real(v))) < tol
  @test @FastTPSA(norm_tps(imag(t) - imag(v))) < tol
  @test @FastTPSA(norm_tps(conj(t) - conj(v))) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(v)/v)) < tol
  @test @FastTPSA(norm_tps(erf(t) - erf(v))) < tol
  @test @FastTPSA(norm_tps(erfc(t) - erfc(v))) < tol
  @test @FastTPSA(norm_tps(-im*erf(t*im) - erfi(v))) < tol
  @test @FastTPSA(norm_tps(atan(t3,t2) - atan(3,2))) < tol
  @test @FastTPSA(norm_tps(atan(t3,2) - atan(3,2))) < tol
  @test @FastTPSA(norm_tps(atan(3,t2) - atan(3,2))) < tol
  @test @FastTPSA(norm_tps(atan(t3,-t2) - atan(3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(t3,-2) - atan(3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(3,-t2) - atan(3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,-t2) - atan(-3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,-2) - atan(-3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-3,-t2) - atan(-3,-2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,t2) - atan(-3,2))) < tol
  @test @FastTPSA(norm_tps(atan(-t3,2) - atan(-3,2))) < tol
  @test @FastTPSA(norm_tps(atan(-3,t2) - atan(-3,2))) < tol
  
  @test @FastTPSA(norm_tps(hypot(t2,t3) - hypot(2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(2,t3) - hypot(2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t2,3) - hypot(2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,t2,t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1, t2, t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, 2, t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, t2, 3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1, 2, t3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1, t2, 3) - hypot(1,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, 2, 3) - hypot(1,2,3))) < tol
  
  @test @FastTPSA(norm_tps(angle(t2) - angle(2))) < tol
  @test @FastTPSA(norm_tps(angle(-t2) - angle(-2))) < tol
  @test @FastTPSA(norm_tps(complex(t3) - complex(3))) < tol
  @test @FastTPSA(norm_tps(complex(t2,t3) - complex(2,3))) < tol
  @test @FastTPSA(norm_tps(polar(t2) - (abs(2)+im*atan(0,2)))) < tol
  @test @FastTPSA(norm_tps(polar(-t1) - (abs(-1)+im*atan(0,-1)))) < tol
  @test @FastTPSA(norm_tps(rect(t2) - (2*cos(0) + im*2*sin(0)))) < tol
  @test @FastTPSA(norm_tps(rect(-t1) - (-1*cos(0) + im*-1*sin(0)))) < tol
  

  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test @FastTPSA(norm_tps(abs(-t) - abs(-v) )) < tol
  @test @FastTPSA(norm_tps(sqrt(t) - sqrt(v))) < tol
  @test @FastTPSA(norm_tps(exp(t) - exp(v))) < tol
  @test @FastTPSA(norm_tps(log(t) - log(v))) < tol
  @test @FastTPSA(norm_tps(sin(t) - sin(v))) < tol
  @test @FastTPSA(norm_tps(cos(t) - cos(v))) < tol
  @test @FastTPSA(norm_tps(tan(t) - tan(v))) < tol
  @test @FastTPSA(norm_tps(csc(t) - csc(v))) < tol
  @test @FastTPSA(norm_tps(sec(t) - sec(v))) < tol
  @test @FastTPSA(norm_tps(cot(t) - cot(v))) < tol
  @test @FastTPSA(norm_tps(sinc(t) - sinc(v))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - sinh(v))) < tol
  @test @FastTPSA(norm_tps(cosh(t) - cosh(v))) < tol
  @test @FastTPSA(norm_tps(tanh(t) - tanh(v))) < tol
  @test @FastTPSA(norm_tps(csch(t) - csch(v))) < tol
  @test @FastTPSA(norm_tps(sech(t) - sech(v))) < tol
  @test @FastTPSA(norm_tps(coth(t) - coth(v))) < tol

  @test @FastTPSA(norm_tps(asin(t) - asin(v))) < tol
  @test @FastTPSA(norm_tps(acos(t) - acos(v))) < tol
  @test @FastTPSA(norm_tps(atan(t) - atan(v))) < tol
  @test @FastTPSA(norm_tps(acsc(t) - acsc(v))) < tol
  @test @FastTPSA(norm_tps(asec(t) - asec(v))) < tol
  @test @FastTPSA(norm_tps(acot(t) - acot(v))) < tol
  @test @FastTPSA(norm_tps(asinh(t) - asinh(v))) < tol
  @test @FastTPSA(norm_tps(acosh(t) - acosh(v))) < tol
  @test @FastTPSA(norm_tps(atanh(t) - atanh(v))) < tol
  @test @FastTPSA(norm_tps(acsch(t) - acsch(v))) < tol
  @test @FastTPSA(norm_tps(asech(t) - asech(v))) < tol
  @test @FastTPSA(norm_tps(acoth(t) - acoth(v))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(v)/v)) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(v)/v)) < tol
  
  @test @FastTPSA(norm_tps(zero(t) - zero(v))) < tol
  @test @FastTPSA(norm_tps(real(t) - real(v))) < tol
  @test @FastTPSA(norm_tps(imag(t) - imag(v))) < tol
  @test @FastTPSA(norm_tps(conj(t) - conj(v))) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(v)/v)) < tol
  @test @FastTPSA(norm_tps(erf(t) - erf(v))) < tol
  @test @FastTPSA(norm_tps(erfc(t) - erfc(v))) < tol
  @test @FastTPSA(norm_tps(-im*erf(t*im) - erfi(v))) < tol
  @test @FastTPSA(norm_tps(hypot(ct2,ct3) - hypot(2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(2+2im,ct3) - hypot(2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct2,3+3im) - hypot(2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im))) < tol
  
  @test @FastTPSA(norm_tps(angle(t2+im*t3) - angle(2+3im))) < tol
  @test @FastTPSA(norm_tps(angle(t2-im*t3) - angle(2-3im))) < tol
  @test @FastTPSA(norm_tps(angle(-t2-im*t3) - angle(-2-3im))) < tol
  @test @FastTPSA(norm_tps(angle(-t2+im*t3) - angle(-2+3im))) < tol
  @test @FastTPSA(norm_tps(angle(ct2) - angle(2+2im))) < tol
  @test @FastTPSA(norm_tps(angle(-ct2) - angle(-2-2im))) < tol
  @test @FastTPSA(norm_tps(complex(ct3) - complex(3+3im))) < tol
  @test @FastTPSA(norm_tps(polar(ct2) - (abs(2+2im)+im*angle(2+2im)))) < tol
  @test @FastTPSA(norm_tps(polar(-ct1) - (abs(-1-im)+im*angle(-1-im)))) < tol
  @test @FastTPSA(norm_tps(rect(ct2) - (2*cos(2) + im*2*sin(2)))) < tol
  @test @FastTPSA(norm_tps(rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1)))) < tol
  
  # Hypot, mixing TPS with ComplexTPS64
  @test @FastTPSA(norm_tps(hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1, t2, t3) - hypot(1+1im,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, ct2, t3) - hypot(1,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, t2, ct3) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,t2,3+3im) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,2+2im,t3) - hypot(1,2+2im,3))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im,t2,t3) - hypot(1+1im,2,3))) < tol
  @test @FastTPSA(norm_tps(hypot(t1,2,3+3im) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1,t2,3+3im) - hypot(1,2,3+3im))) < tol
  @test @FastTPSA(norm_tps(hypot(1+1im,2,t3) - hypot(1+1im,2,3))) < tol



  d = Descriptor(1, 5)
  t = TPS64{d}()
  v = 0.5
  t[0] = v
  tol = 1e-14
  t1 = TPS64(t)
  t1[0] = 1
  t2 = zero(t1)
  t2[0] = 2
  t3 = zero(t1)
  t3[0] = 3
  out = ComplexTPS64{d}()

  @test (@FastTPSA!(out = abs(-t) - abs(-v) ); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t) - sqrt(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(t) - exp(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t) - log(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t) - sin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t) - cos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tan(t) - tan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t) - csc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t) - sec(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cot(t) - cot(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t) - sinc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - sinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - cosh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - tanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - csch(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - sech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - coth(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(t) - asin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(t) - acos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t) - atan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(1/t) - acsc(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(1/t) - asec(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(1/t) - acot(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(t) - asinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(1/t) - acosh(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(t) - atanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(1/t) - acsch(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - asech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(1/t) - acoth(1/v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(v)/(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(v)/(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = zero(t) - zero(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = real(t) - real(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = imag(t) - imag(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = conj(t) - conj(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(t) - erf(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - erfc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = -im*erf(t*im) - erfi(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,t2) - atan(3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,2) - atan(3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(3,t2) - atan(3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,-t2) - atan(3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t3,-2) - atan(3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(3,-t2) - atan(3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,-t2) - atan(-3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,-2) - atan(-3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-3,-t2) - atan(-3,-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,t2) - atan(-3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-t3,2) - atan(-3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(-3,t2) - atan(-3,2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t2,t3) - hypot(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(2,t3) - hypot(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t2,3) - hypot(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,t2,t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1, t2, t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, 2, t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, t2, 3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1, 2, t3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1, t2, 3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, 2, 3) - hypot(1,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t2) - angle(2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-t2) - angle(-2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t3) - complex(3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t2,t3) - complex(2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(t2) - (abs(2)+im*atan(0,2))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(-t1) - (abs(-1)+im*atan(0,-1))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(t2) - (2*cos(0) + im*2*sin(0))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(-t1) - (-1*cos(0) + im*-1*sin(0))); norm_tps(out)) < tol


  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test (@FastTPSA!(out = abs(-t) - abs(-v) ); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t) - sqrt(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(t) - exp(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t) - log(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t) - sin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t) - cos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tan(t) - tan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t) - csc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t) - sec(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cot(t) - cot(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t) - sinc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - sinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - cosh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - tanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - csch(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - sech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - coth(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(t) - asin(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(t) - acos(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(t) - atan(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(t) - acsc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(t) - asec(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(t) - acot(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(t) - asinh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(t) - acosh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(t) - atanh(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(t) - acsch(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - asech(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(t) - acoth(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = zero(t) - zero(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = real(t) - real(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = imag(t) - imag(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = conj(t) - conj(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(v)/v); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(t) - erf(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - erfc(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = -im*erf(t*im) - erfi(v)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct2,ct3) - hypot(2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(2+2im,ct3) - hypot(2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct2,3+3im) - hypot(2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t2+im*t3) - angle(2+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t2-im*t3) - angle(2-3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-t2-im*t3) - angle(-2-3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-t2+im*t3) - angle(-2+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(ct2) - angle(2+2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(-ct2) - angle(-2-2im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(ct3) - complex(3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(ct2) - (abs(2+2im)+im*angle(2+2im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = polar(-ct1) - (abs(-1-im)+im*angle(-1-im))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(ct2) - (2*cos(2) + im*2*sin(2))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1, t2, t3) - hypot(1+1im,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, ct2, t3) - hypot(1,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, t2, ct3) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,t2,3+3im) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,2+2im,t3) - hypot(1,2+2im,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im,t2,t3) - hypot(1+1im,2,3)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(t1,2,3+3im) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1,t2,3+3im) - hypot(1,2,3+3im)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = hypot(1+1im,2,t3) - hypot(1+1im,2,3)); norm_tps(out)) < tol

  # Make sure stack is 0:
  @test GTPSA.checktemps()
end

@testset "Static: @FastTPSA - Functions: identities, using TPSs" begin
  d = Descriptor(1, 5)
  t = TPS64{d}()
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10

  @test @FastTPSA(norm_tps(sin(t)^2+cos(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1/sin(t) - csc(t))) < tol
  @test @FastTPSA(norm_tps(1/cos(t) - sec(t))) < tol
  @test @FastTPSA(norm_tps(1/tan(t) - cot(t))) < tol
  @test @FastTPSA(norm_tps(sin(t)/cos(t) - tan(t))) < tol
  @test @FastTPSA(norm_tps(cos(2*t) - cos(t)^2 + sin(t)^2)) < tol
  @test @FastTPSA(norm_tps(sec(t)^2 - 1 - tan(t)^2)) < tol
  @test @FastTPSA(norm_tps(sin(t/2) - sqrt((1-cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(cos(t/2) - sqrt((1+cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(sqrt(t^2) - abs(t))) < tol
  @test @FastTPSA(norm_tps(csc(t)^2 - cot(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(exp(log(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - exp(log(t)))) < tol
  @test @FastTPSA(norm_tps(log(t^2) - 2*log(t))) < tol
  @test @FastTPSA(norm_tps(5*log(t) - log(t^5))) < tol
  @test @FastTPSA(norm_tps(t*log(5) - log(5^t))) < tol
  @test @FastTPSA(norm_tps(sinc(t) - sin(pi*t)/(pi*t))) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(t)/t)) < tol
  @test @FastTPSA(norm_tps(exp(im*t) - cos(t) - im*sin(t))) < tol
  @test @FastTPSA(norm_tps(real(exp(im*t)) - cos(t))) < tol
  @test @FastTPSA(norm_tps(imag(exp(im*t)) - sin(t))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - (exp(t) - exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(cosh(t) - (exp(t) + exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(tanh(t) - sinh(t)/cosh(t))) < tol
  @test @FastTPSA(norm_tps(csch(t) - 1/sinh(t))) < tol
  @test @FastTPSA(norm_tps(sech(t) - 1/cosh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - cosh(t)/sinh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - 1/tanh(t))) < tol
  @test @FastTPSA(norm_tps(cosh(t)^2 - sinh(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1 - tanh(t)^2 - sech(t)^2)) < tol
  @test @FastTPSA(norm_tps(coth(t)^2 - 1 - csch(t)^2)) < tol
  @test @FastTPSA(norm_tps(asin(sin(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acos(cos(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atan(tan(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsc(1/t) - asin(t))) < tol
  @test @FastTPSA(norm_tps(asec(1/t) - acos(t))) < tol
  @test @FastTPSA(norm_tps(acot(1/t) - atan(t))) < tol
  @test @FastTPSA(norm_tps(asinh(sinh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acosh(cosh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atanh(tanh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsch(t) - asinh(1/t))) < tol
  @test @FastTPSA(norm_tps(asech(t) - acosh(1/t))) < tol
  @test @FastTPSA(norm_tps(acoth(1/t) - atanh(t))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(t)/t)) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(t)/t)) < tol
  @test @FastTPSA(norm_tps(erfc(t) - 1 + erf(t))) < tol
  @test @FastTPSA(norm_tps(erf(-t) + erf(t))) < tol
  @test @FastTPSA(norm_tps(angle(t))) < tol
  @test @FastTPSA(norm_tps(complex(t) - t)) < tol
  @test @FastTPSA(norm_tps(complex(t,t) - (t+im*t))) < tol

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test @FastTPSA(norm_tps(sin(t)^2+cos(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1/sin(t) - csc(t))) < tol
  @test @FastTPSA(norm_tps(1/cos(t) - sec(t))) < tol
  @test @FastTPSA(norm_tps(1/tan(t) - cot(t))) < tol
  @test @FastTPSA(norm_tps(sin(t)/cos(t) - tan(t))) < tol
  @test @FastTPSA(norm_tps(cos(2*t) - cos(t)^2 + sin(t)^2)) < tol
  @test @FastTPSA(norm_tps(sec(t)^2 - 1 - tan(t)^2)) < tol
  @test @FastTPSA(norm_tps(sin(t/2) - sqrt((1-cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(cos(t/2) - sqrt((1+cos(t))/2))) < tol
  @test @FastTPSA(norm_tps(sqrt(t^2) - t)) < tol
  @test @FastTPSA(norm_tps(csc(t)^2 - cot(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(exp(log(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - t)) < tol
  @test @FastTPSA(norm_tps(log(exp(t)) - exp(log(t)))) < tol
  @test @FastTPSA(norm_tps(log(t^2) - 2*log(t))) < tol
  @test @FastTPSA(norm_tps(5*log(t) - log(t^5) - 2*pi*im)) < tol
  @test @FastTPSA(norm_tps(t*log(5) - log(5^t))) < tol
  @test @FastTPSA(norm_tps(sinc(t/pi) - sin(t)/t)) < tol
  @test @FastTPSA(norm_tps(sinhc(t/pi) - sinh(t)/t)) < tol
  @test @FastTPSA(norm_tps(exp(im*t) - cos(t) - im*sin(t))) < tol
  @test @FastTPSA(norm_tps(sinh(t) - (exp(t) - exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(cosh(t) - (exp(t) + exp(-t))/2)) < tol
  @test @FastTPSA(norm_tps(tanh(t) - sinh(t)/cosh(t))) < tol
  @test @FastTPSA(norm_tps(csch(t) - 1/sinh(t))) < tol
  @test @FastTPSA(norm_tps(sech(t) - 1/cosh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - cosh(t)/sinh(t))) < tol
  @test @FastTPSA(norm_tps(coth(t) - 1/tanh(t))) < tol
  @test @FastTPSA(norm_tps(cosh(t)^2 - sinh(t)^2 - 1)) < tol
  @test @FastTPSA(norm_tps(1 - tanh(t)^2 - sech(t)^2)) < tol
  @test @FastTPSA(norm_tps(coth(t)^2 - 1 - csch(t)^2)) < tol
  
  @test @FastTPSA(norm_tps(asin(sin(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acos(cos(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atan(tan(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsc(t) - asin(1/t))) < tol
  @test @FastTPSA(norm_tps(asec(t) - acos(1/t))) < tol
  @test @FastTPSA(norm_tps(acot(t) - atan(1/t))) < tol
  @test @FastTPSA(norm_tps(asinh(sinh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acosh(cosh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(atanh(tanh(t)) - t)) < tol
  @test @FastTPSA(norm_tps(acsch(t) - asinh(1/t))) < tol
  @test @FastTPSA(norm_tps(asech(t) - acosh(1/t))) < tol
  @test @FastTPSA(norm_tps(acoth(t) - atanh(1/t))) < tol
  @test @FastTPSA(norm_tps(asinc(t/pi) - asin(t)/t)) < tol
  @test @FastTPSA(norm_tps(asinhc(t/pi) - asinh(t)/t)) < tol
  
  @test @FastTPSA(norm_tps(erfc(t) - 1 + erf(t))) < tol
  @test @FastTPSA(norm_tps(erf(-t) + erf(t))) < tol
  @test @FastTPSA(norm_tps(angle(t) - atan(imag(t),real(t)))) < tol
  @test @FastTPSA(norm_tps(complex(t) - t)) < tol



  d = Descriptor(1, 5)
  t = TPS64{d}()
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10
  out = ComplexTPS64{d}()
  @test (@FastTPSA!(out = sin(t)^2+cos(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/sin(t) - csc(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/cos(t) - sec(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/tan(t) - cot(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t)/cos(t) - tan(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(2*t) - cos(t)^2 + sin(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t)^2 - 1 - tan(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t/2) - sqrt((1-cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t/2) - sqrt((1+cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t^2) - abs(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t)^2 - cot(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(log(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - exp(log(t))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t^2) - 2*log(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5*log(t) - log(t^5)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t*log(5) - log(5^t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t) - sin(pi*t)/(pi*t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(im*t) - cos(t) - im*sin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = real(exp(im*t)) - cos(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = imag(exp(im*t)) - sin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - (exp(t) - exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - (exp(t) + exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - sinh(t)/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - 1/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - 1/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - cosh(t)/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - 1/tanh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t)^2 - sinh(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 - tanh(t)^2 - sech(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t)^2 - 1 - csch(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(sin(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(cos(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(tan(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(1/t) - asin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(1/t) - acos(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(1/t) - atan(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(sinh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(cosh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(tanh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(t) - asinh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - acosh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(1/t) - atanh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - 1 + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(-t) + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t,t) - (t+im*t)); norm_tps(out)) < tol

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test (@FastTPSA!(out = sin(t)^2+cos(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/sin(t) - csc(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/cos(t) - sec(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1/tan(t) - cot(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t)/cos(t) - tan(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(2*t) - cos(t)^2 + sin(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sec(t)^2 - 1 - tan(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sin(t/2) - sqrt((1-cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cos(t/2) - sqrt((1+cos(t))/2)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sqrt(t^2) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csc(t)^2 - cot(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(log(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(exp(t)) - exp(log(t))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = log(t^2) - 2*log(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 5*log(t) - log(t^5) - 2*pi*im); norm_tps(out)) < tol
  @test (@FastTPSA!(out = t*log(5) - log(5^t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinc(t/pi) - sin(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinhc(t/pi) - sinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = exp(im*t) - cos(t) - im*sin(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sinh(t) - (exp(t) - exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t) - (exp(t) + exp(-t))/2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = tanh(t) - sinh(t)/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = csch(t) - 1/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = sech(t) - 1/cosh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - cosh(t)/sinh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t) - 1/tanh(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = cosh(t)^2 - sinh(t)^2 - 1); norm_tps(out)) < tol
  @test (@FastTPSA!(out = 1 - tanh(t)^2 - sech(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = coth(t)^2 - 1 - csch(t)^2); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asin(sin(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acos(cos(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atan(tan(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsc(t) - asin(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asec(t) - acos(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acot(t) - atan(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinh(sinh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acosh(cosh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = atanh(tanh(t)) - t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acsch(t) - asinh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asech(t) - acosh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = acoth(t) - atanh(1/t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinc(t/pi) - asin(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = asinhc(t/pi) - asinh(t)/t); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erfc(t) - 1 + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = erf(-t) + erf(t)); norm_tps(out)) < tol
  @test (@FastTPSA!(out = angle(t) - atan(imag(t),real(t))); norm_tps(out)) < tol
  @test (@FastTPSA!(out = complex(t) - t); norm_tps(out)) < tol

  # Make sure stack is 0:
  @test GTPSA.checktemps()
end

@testset "Static: @FastTPSA - Allocations" begin
  d = Descriptor(1, 5)
  t = TPS64{d}()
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
  out = ComplexTPS64{d}()

  # TPS:
  @test @benchmark(@FastTPSA(norm_tps($t1 + $t2 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 + $t1 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 + 2 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 + $t1 - $t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - $t2 - $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 - $t3 - -$t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - 2 - $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 - $t3 - -$t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * $t3 - 6))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 * $t2 - 6))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * 5 - 10))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5 * $t2 - 10 * $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 / $t2 - 1/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $t1 - 2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 / $t2 - 1/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / 3 - 2/3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $t2 - $t1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $t2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ $t3 - 8))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 ^ $t2 - 9))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ 3 - 8))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ (1/2) - sqrt(2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ (1/2) - sqrt($t2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 ^ $t3 - 8))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($t3) - 1/$t3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($t3) - 1/3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct1 + $ct2 - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 + $ct1 - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct1 + (2+2im) - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) + $ct1 - $ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 - $ct2 - $ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 - $ct3 - -$ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 - (2+2im) - $ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) - $ct3 - -$ct1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 * $ct3 - (2+2im)*(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 * $ct2 - (2+2im)*(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 * 5 - (10+10im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5 * $ct2 - (10 * $ct1)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct1 / $ct2 - (1+im)/(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 / $ct1 - 2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 / $ct2 - 1/(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 / 3 - (2+2im)/3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 / $ct2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ $ct3 - (2+2im)^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 ^ $ct2 - (3+3im)^(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ 3 - (2+2im)^3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ (1/2) - sqrt(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 ^ (1/2) - sqrt($ct2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(2 ^ $ct3 - 2^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($ct3) - 1/$ct3))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(inv($ct3) - 1/(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 + $ct2 - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 + $t1 - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t1 + (2+2im) - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) + $t1 - (1 + (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - $ct2 - (3 - (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct2 - $t3 - ((2+2im) - 3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t3 - (2+2im) - (3 - (2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((2+2im) - $t3 - ((2+2im) - 3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * $ct3 - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 * $t2 - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 * (3+3im) - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((3+3im) * $t2 - 2 * (3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / $ct3 - 2/(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 / $t2 - (3+3im)/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 / (3+3im) - 2/(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((3+3im) / $t2 - (3+3im)/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ $ct3 - 2^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($ct3 ^ $t2 - (3+3im)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t2 ^ (3+3im) - 2^(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps((3+3im)^$t2 - (3+3im)^2))).allocs == 0

  @test @benchmark(@FastTPSA!($out = $t1 + $t2 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 + $t1 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 + 2 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 + $t1 - $t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - $t2 - $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 - $t3 - -$t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - 2 - $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 - $t3 - -$t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * $t3 - 6)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 * $t2 - 6)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * 5 - 10)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5 * $t2 - 10 * $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 / $t2 - 1/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $t1 - 2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 / $t2 - 1/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / 3 - 2/3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $t2 - $t1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $t2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ $t3 - 8)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 ^ $t2 - 9)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ 3 - 8)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ (1/2) - sqrt(2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ (1/2) - sqrt($t2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 ^ $t3 - 8)).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($t3) - 1/$t3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($t3) - 1/3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct1 + $ct2 - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 + $ct1 - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct1 + (2+2im) - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) + $ct1 - $ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 - $ct2 - $ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 - $ct3 - -$ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 - (2+2im) - $ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) - $ct3 - -$ct1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 * $ct3 - (2+2im)*(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 * $ct2 - (2+2im)*(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 * 5 - (10+10im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5 * $ct2 - (10 * $ct1))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct1 / $ct2 - (1+im)/(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 / $ct1 - 2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 / $ct2 - 1/(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 / 3 - (2+2im)/3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 / $ct2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ $ct3 - (2+2im)^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 ^ $ct2 - (3+3im)^(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ 3 - (2+2im)^3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ (1/2) - sqrt(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 ^ (1/2) - sqrt($ct2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 2 ^ $ct3 - 2^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($ct3) - 1/$ct3)).allocs == 0
  @test @benchmark(@FastTPSA!($out = inv($ct3) - 1/(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 + $ct2 - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 + $t1 - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t1 + (2+2im) - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) + $t1 - (1 + (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - $ct2 - (3 - (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct2 - $t3 - ((2+2im) - 3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t3 - (2+2im) - (3 - (2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (2+2im) - $t3 - ((2+2im) - 3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * $ct3 - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 * $t2 - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 * (3+3im) - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (3+3im) * $t2 - 2 * (3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / $ct3 - 2/(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 / $t2 - (3+3im)/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 / (3+3im) - 2/(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (3+3im) / $t2 - (3+3im)/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ $ct3 - 2^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $ct3 ^ $t2 - (3+3im)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t2 ^ (3+3im) - 2^(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = (3+3im)^$t2 - (3+3im)^2)).allocs == 0

  d = Descriptor(1, 5)
  t = TPS64{d}()
  v = 0.5
  t[0] = v
  tol = 1e-14
  t1 = TPS64(t)
  t1[0] = 1
  t2 = zero(t1)
  t2[0] = 2
  t3 = zero(t1)
  t3[0] = 3


  @test @benchmark(@FastTPSA(norm_tps(abs(-$t) - abs(-$v) ))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t) - sqrt($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp($t) - exp($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t) - log($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t) - sin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t) - cos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tan($t) - tan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t) - csc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t) - sec($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cot($t) - cot($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t) - sinc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - sinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - cosh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - tanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - csch($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - sech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - coth($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin($t) - asin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos($t) - acos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t) - atan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc(1/$t) - acsc(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec(1/$t) - asec(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot(1/$t) - acot(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh($t) - asinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh(1/$t) - acosh(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh($t) - atanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch(1/$t) - acsch(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - asech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth(1/$t) - acoth(1/$v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($v)/($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($v)/($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(zero($t) - zero($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(one($t) + one($t) - zero($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(real($t) - real($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(imag($t) - imag($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(conj($t) - conj($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf($t) - erf($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - erfc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(-im*erf($t*im) - erfi($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,$t2) - atan(3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,2) - atan(3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(3,$t2) - atan(3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,-$t2) - atan(3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t3,-2) - atan(3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(3,-$t2) - atan(3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,-$t2) - atan(-3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,-2) - atan(-3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-3,-$t2) - atan(-3,-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,$t2) - atan(-3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-$t3,2) - atan(-3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(-3,$t2) - atan(-3,2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t2) - angle(2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$t2) - angle(-2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t3) - complex(3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t2,$t3) - complex(2,3)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar($t2) - (abs(2)+im*atan(0,2))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar(-$t1) - (abs(-1)+im*atan(0,-1))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect($t2) - (2*cos(0) + im*2*sin(0))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect(-$t1) - (-1*cos(0) + im*-1*sin(0))))).allocs == 0

  
  @test @benchmark(@FastTPSA!($out = abs(-$t) - abs(-$v) )).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t) - sqrt($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp($t) - exp($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t) - log($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t) - sin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t) - cos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tan($t) - tan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t) - csc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t) - sec($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cot($t) - cot($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t) - sinc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - sinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - cosh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - tanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - csch($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - sech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - coth($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin($t) - asin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos($t) - acos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t) - atan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc(1/$t) - acsc(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec(1/$t) - asec(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot(1/$t) - acot(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh($t) - asinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh(1/$t) - acosh(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh($t) - atanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch(1/$t) - acsch(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - asech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth(1/$t) - acoth(1/$v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($v)/($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($v)/($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = zero($t) - zero($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = one($t) + one($t) - zero($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = real($t) - real($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = imag($t) - imag($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = conj($t) - conj($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf($t) - erf($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - erfc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = -im*erf($t*im) - erfi($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,$t2) - atan(3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,2) - atan(3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(3,$t2) - atan(3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,-$t2) - atan(3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t3,-2) - atan(3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(3,-$t2) - atan(3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,-$t2) - atan(-3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,-2) - atan(-3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-3,-$t2) - atan(-3,-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,$t2) - atan(-3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-$t3,2) - atan(-3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(-3,$t2) - atan(-3,2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t2) - angle(2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$t2) - angle(-2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t3) - complex(3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t2,$t3) - complex(2,3))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar($t2) - (abs(2)+im*atan(0,2)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar(-$t1) - (abs(-1)+im*atan(0,-1)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect($t2) - (2*cos(0) + im*2*sin(0)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect(-$t1) - (-1*cos(0) + im*-1*sin(0)))).allocs == 0
  

  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test @benchmark(@FastTPSA(norm_tps(abs(-$t) - abs(-$v) ))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t) - sqrt($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp($t) - exp($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t) - log($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t) - sin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t) - cos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tan($t) - tan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t) - csc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t) - sec($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cot($t) - cot($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t) - sinc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - sinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - cosh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - tanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - csch($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - sech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - coth($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin($t) - asin($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos($t) - acos($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan($t) - atan($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc($t) - acsc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec($t) - asec($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot($t) - acot($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh($t) - asinh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh($t) - acosh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh($t) - atanh($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch($t) - acsch($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - asech($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth($t) - acoth($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(zero($t) - zero($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(real($t) - real($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(imag($t) - imag($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(conj($t) - conj($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($v)/$v))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf($t) - erf($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - erfc($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(-im*erf($t*im) - erfi($v)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t2+im*$t3) - angle(2+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t2-im*$t3) - angle(2-3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$t2-im*$t3) - angle(-2-3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$t2+im*$t3) - angle(-2+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($ct2) - angle(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle(-$ct2) - angle(-2-2im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($ct3) - complex(3+3im)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar($ct2) - (abs(2+2im)+im*angle(2+2im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(polar(-$ct1) - (abs(-1-im)+im*angle(-1-im))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect($ct2) - (2*cos(2) + im*2*sin(2))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(rect(-$ct1) - (-1*cos(-1) + im*-1*sin(-1))))).allocs == 0

  @test @benchmark(@FastTPSA!($out = abs(-$t) - abs(-$v) )).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t) - sqrt($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp($t) - exp($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t) - log($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t) - sin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t) - cos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tan($t) - tan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t) - csc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t) - sec($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cot($t) - cot($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t) - sinc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - sinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - cosh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - tanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - csch($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - sech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - coth($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin($t) - asin($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos($t) - acos($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan($t) - atan($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc($t) - acsc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec($t) - asec($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot($t) - acot($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh($t) - asinh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh($t) - acosh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh($t) - atanh($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch($t) - acsch($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - asech($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth($t) - acoth($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = zero($t) - zero($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = real($t) - real($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = imag($t) - imag($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = conj($t) - conj($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($v)/$v)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf($t) - erf($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - erfc($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = -im*erf($t*im) - erfi($v))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t2+im*$t3) - angle(2+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t2-im*$t3) - angle(2-3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$t2-im*$t3) - angle(-2-3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$t2+im*$t3) - angle(-2+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($ct2) - angle(2+2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle(-$ct2) - angle(-2-2im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($ct3) - complex(3+3im))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar($ct2) - (abs(2+2im)+im*angle(2+2im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = polar(-$ct1) - (abs(-1-im)+im*angle(-1-im)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect($ct2) - (2*cos(2) + im*2*sin(2)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = rect(-$ct1) - (-1*cos(-1) + im*-1*sin(-1)))).allocs == 0

  d = Descriptor(1, 5)
  t = TPS64{d}()
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10

  @test @benchmark(@FastTPSA(norm_tps(sin($t)^2+cos($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/sin($t) - csc($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/cos($t) - sec($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/tan($t) - cot($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t)/cos($t) - tan($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos(2*$t) - cos($t)^2 + sin($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t)^2 - 1 - tan($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t/2) - sqrt((1-cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t/2) - sqrt((1+cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t^2) - abs($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t)^2 - cot($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(log($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - exp(log($t))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t^2) - 2*log($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5*log($t) - log($t^5)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t*log(5) - log(5^$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t) - sin(pi*$t)/(pi*$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(im*$t) - cos($t) - im*sin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(real(exp(im*$t)) - cos($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(imag(exp(im*$t)) - sin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - (exp($t) - exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - (exp($t) + exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - sinh($t)/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - 1/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - 1/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - cosh($t)/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - 1/tanh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t)^2 - sinh($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 - tanh($t)^2 - sech($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t)^2 - 1 - csch($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin(sin($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos(cos($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(tan($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc(1/$t) - asin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec(1/$t) - acos($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot(1/$t) - atan($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh(sinh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh(cosh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh(tanh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch($t) - asinh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - acosh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth(1/$t) - atanh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - 1 + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf(-$t) + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t,$t) - ($t+im*$t)))).allocs == 0

  @test @benchmark(@FastTPSA!($out = sin($t)^2+cos($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/sin($t) - csc($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/cos($t) - sec($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/tan($t) - cot($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t)/cos($t) - tan($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos(2*$t) - cos($t)^2 + sin($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t)^2 - 1 - tan($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t/2) - sqrt((1-cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t/2) - sqrt((1+cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t^2) - abs($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t)^2 - cot($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(log($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - exp(log($t)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t^2) - 2*log($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5*log($t) - log($t^5))).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t*log(5) - log(5^$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t) - sin(pi*$t)/(pi*$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(im*$t) - cos($t) - im*sin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = real(exp(im*$t)) - cos($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = imag(exp(im*$t)) - sin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - (exp($t) - exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - (exp($t) + exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - sinh($t)/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - 1/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - 1/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - cosh($t)/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - 1/tanh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t)^2 - sinh($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 - tanh($t)^2 - sech($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t)^2 - 1 - csch($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin(sin($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos(cos($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(tan($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc(1/$t) - asin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec(1/$t) - acos($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot(1/$t) - atan($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh(sinh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh(cosh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh(tanh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch($t) - asinh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - acosh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth(1/$t) - atanh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - 1 + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf(-$t) + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t,$t) - ($t+im*$t))).allocs == 0

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test @benchmark(@FastTPSA(norm_tps(sin($t)^2+cos($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/sin($t) - csc($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/cos($t) - sec($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1/tan($t) - cot($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t)/cos($t) - tan($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos(2*$t) - cos($t)^2 + sin($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sec($t)^2 - 1 - tan($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sin($t/2) - sqrt((1-cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cos($t/2) - sqrt((1+cos($t))/2)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sqrt($t^2) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csc($t)^2 - cot($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(log($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log(exp($t)) - exp(log($t))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(log($t^2) - 2*log($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(5*log($t) - log($t^5) - 2*pi*im))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps($t*log(5) - log(5^$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinc($t/pi) - sin($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinhc($t/pi) - sinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(exp(im*$t) - cos($t) - im*sin($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sinh($t) - (exp($t) - exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t) - (exp($t) + exp(-$t))/2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(tanh($t) - sinh($t)/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(csch($t) - 1/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(sech($t) - 1/cosh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - cosh($t)/sinh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t) - 1/tanh($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(cosh($t)^2 - sinh($t)^2 - 1))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(1 - tanh($t)^2 - sech($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(coth($t)^2 - 1 - csch($t)^2))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asin(sin($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acos(cos($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atan(tan($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsc($t) - asin(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asec($t) - acos(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acot($t) - atan(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinh(sinh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acosh(cosh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(atanh(tanh($t)) - $t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acsch($t) - asinh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asech($t) - acosh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(acoth($t) - atanh(1/$t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinc($t/pi) - asin($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(asinhc($t/pi) - asinh($t)/$t))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erfc($t) - 1 + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(erf(-$t) + erf($t)))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(angle($t) - atan(imag($t),real($t))))).allocs == 0
  @test @benchmark(@FastTPSA(norm_tps(complex($t) - $t))).allocs == 0

  @test @benchmark(@FastTPSA!($out = sin($t)^2+cos($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/sin($t) - csc($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/cos($t) - sec($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1/tan($t) - cot($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t)/cos($t) - tan($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos(2*$t) - cos($t)^2 + sin($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sec($t)^2 - 1 - tan($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sin($t/2) - sqrt((1-cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cos($t/2) - sqrt((1+cos($t))/2))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sqrt($t^2) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = csc($t)^2 - cot($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(log($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = log(exp($t)) - exp(log($t)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = log($t^2) - 2*log($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = 5*log($t) - log($t^5) - 2*pi*im)).allocs == 0
  @test @benchmark(@FastTPSA!($out = $t*log(5) - log(5^$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinc($t/pi) - sin($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinhc($t/pi) - sinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = exp(im*$t) - cos($t) - im*sin($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sinh($t) - (exp($t) - exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t) - (exp($t) + exp(-$t))/2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = tanh($t) - sinh($t)/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = csch($t) - 1/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = sech($t) - 1/cosh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - cosh($t)/sinh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t) - 1/tanh($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = cosh($t)^2 - sinh($t)^2 - 1)).allocs == 0
  @test @benchmark(@FastTPSA!($out = 1 - tanh($t)^2 - sech($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = coth($t)^2 - 1 - csch($t)^2)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asin(sin($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acos(cos($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atan(tan($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsc($t) - asin(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asec($t) - acos(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acot($t) - atan(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinh(sinh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acosh(cosh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = atanh(tanh($t)) - $t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = acsch($t) - asinh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asech($t) - acosh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = acoth($t) - atanh(1/$t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinc($t/pi) - asin($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = asinhc($t/pi) - asinh($t)/$t)).allocs == 0
  @test @benchmark(@FastTPSA!($out = erfc($t) - 1 + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = erf(-$t) + erf($t))).allocs == 0
  @test @benchmark(@FastTPSA!($out = angle($t) - atan(imag($t),real($t)))).allocs == 0
  @test @benchmark(@FastTPSA!($out = complex($t) - $t)).allocs == 0

  @test GTPSA.checktemps()
end

@testset "Static: @FastTPSA - Block + Block Allocations" begin
  d = Descriptor(3, 7); x = vars(Val(d)); y= rand(3)
  tol = 1e-14
  @FastTPSA begin
    t1 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    t2 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    z  = y[1]^3*sin(y[2])/log(2+y[3])-exp(y[1]*y[2])*im;
  end

  begin
    tt1 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    tt2 = x[1]^3*sin(x[2])/log(2+x[3])-exp(x[1]*x[2])*im;
    tz  = y[1]^3*sin(y[2])/log(2+y[3])-exp(y[1]*y[2])*im;
  end
  @test norm_tps(tt1-t1) < tol
  @test norm_tps(tt2-t2) < tol
  @test norm(tz-z) < tol

  y = TPS64{d}.(y)
  z = rand(3)
  w = rand(3)
  @FastTPSA begin
    t1 = @. x+sin(y)/log(2+x)*exp(y)*im+7*y
    t2 = @. y+sin(x)/log(2+y)*exp(x)*im+7*x
    a  = @. z+sin(w)/log(2+z)*exp(w)*im+7*w
  end

  begin
    tt1 = @. x+sin(y)/log(2+x)*exp(y)*im+7*y
    tt2 = @. y+sin(x)/log(2+y)*exp(x)*im+7*x
    ta  = @. z+sin(w)/log(2+z)*exp(w)*im+7*w
  end
  @test norm(norm_tps.(tt1-t1)) < tol
  @test norm(norm_tps.(tt2-t2)) < tol
  @test norm(ta-a) < tol


  d = Descriptor(1, 5)
  t = TPS64{d}()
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

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  v = 0.5+0.5im
  tol = 1e-10

  x = zeros(ComplexTPS64,248)

  @FastTPSA begin
    y1 =  t1 + t2 - t3
    y2 =  t2 + t1 - t3
    y3 =  t1 + 2 - t3
    y4 =  2 + t1 - t3
    y5 =  t3 - t2 - t1
    y6 =  t2 - t3 - -t1
    y7 =  t3 - 2 - t1
    y8 =  2 - t3 - -t1
    y9 =  t2 * t3 - 6
    y10 =  t3 * t2 - 6
    y11 =  t2 * 5 - 10
    y12 =  5 * t2 - 10 * t1
    y13 =  t1 / t2 - 1/2
    y14 =  t2 / t1 - 2
    y15 =  1 / t2 - 1/2
    y16 =  t2 / 3 - 2/3
    y17 =  t2 / t2 - t1
    y18 =  t2 / t2 - 1
    y19 =  t2 ^ t3 - 8
    y20 =  t3 ^ t2 - 9
    y21 =  t2 ^ 3 - 8
    y22 =  t2 ^ (1/2) - sqrt(2)
    y23 =  t2 ^ (1/2) - sqrt(t2)
    y24 =  2 ^ t3 - 8
    y25 =  inv(t3) - 1/t3
    y26 =  inv(t3) - 1/3
    y27 =  ct1 + ct2 - ct3
    y28 =  ct2 + ct1 - ct3
    y29 =  ct1 + (2+2im) - ct3
    y30 =  (2+2im) + ct1 - ct3
    y31 =  ct3 - ct2 - ct1
    y32 =  ct2 - ct3 - -ct1
    y33 =  ct3 - (2+2im) - ct1
    y34 =  (2+2im) - ct3 - -ct1
    y35 =  ct2 * ct3 - (2+2im)*(3+3im)
    y36 =  ct3 * ct2 - (2+2im)*(3+3im)
    y37 =  ct2 * 5 - (10+10im)
    y38 =  5 * ct2 - (10 * ct1)
    y39 =  ct1 / ct2 - (1+im)/(2+2im)
    y40 =  ct2 / ct1 - 2
    y41 =  1 / ct2 - 1/(2+2im)
    y42 =  ct2 / 3 - (2+2im)/3
    y43 =  ct2 / ct2 - 1
    y44 =  ct2 ^ ct3 - (2+2im)^(3+3im)
    y45 =  ct3 ^ ct2 - (3+3im)^(2+2im)
    y46 =  ct2 ^ 3 - (2+2im)^3
    y47 =  ct2 ^ (1/2) - sqrt(2+2im)
    y48 =  ct2 ^ (1/2) - sqrt(ct2)
    y49 =  2 ^ ct3 - 2^(3+3im)
    y50 =  inv(ct3) - 1/ct3
    y51 =  inv(ct3) - 1/(3+3im)
    y52 =  t1 + ct2 - (1 + (2+2im))
    y53 =  ct2 + t1 - (1 + (2+2im))
    y54 =  t1 + (2+2im) - (1 + (2+2im))
    y55 =  (2+2im) + t1 - (1 + (2+2im))
    y56 =  t3 - ct2 - (3 - (2+2im))
    y57 =  ct2 - t3 - ((2+2im) - 3)
    y58 =  t3 - (2+2im) - (3 - (2+2im))
    y59 =  (2+2im) - t3 - ((2+2im) - 3)
    y60 =  t2 * ct3 - 2 * (3+3im)
    y61 =  ct3 * t2 - 2 * (3+3im)
    y62 =  t2 * (3+3im) - 2 * (3+3im)
    y63 =  (3+3im) * t2 - 2 * (3+3im)
    y64 =  t2 / ct3 - 2/(3+3im)
    y65 =  ct3 / t2 - (3+3im)/2
    y66 =  t2 / (3+3im) - 2/(3+3im)
    y67 =  (3+3im) / t2 - (3+3im)/2
    y68 =  t2 ^ ct3 - 2^(3+3im)
    y69 =  ct3 ^ t2 - (3+3im)^2
    y70 =  t2 ^ (3+3im) - 2^(3+3im)
    y71 =  (3+3im)^t2 - (3+3im)^2
    y72 =  sin(t)^2+cos(t)^2 - 1
    y73 =  1/sin(t) - csc(t)
    y74 =  1/cos(t) - sec(t)
    y75 =  1/tan(t) - cot(t)
    y76 =  sin(t)/cos(t) - tan(t)
    y77 =  cos(2*t) - cos(t)^2 + sin(t)^2
    y78 =  sec(t)^2 - 1 - tan(t)^2
    y79 =  sin(t/2) - sqrt((1-cos(t))/2)
    y80 =  cos(t/2) - sqrt((1+cos(t))/2)
    y81 =  sqrt(real(t)^2) - abs(real(t))
    y82 =  csc(t)^2 - cot(t)^2 - 1
    y83 =  exp(log(t)) - t
    y84 =  log(exp(t)) - t
    y85 =  log(exp(t)) - exp(log(t))
    y86 =  log(t^2) - 2*log(t)
    y87 =  5*log(real(t)) - log(real(t)^5)
    y88 =  t*log(5) - log(5^t)
    y89 =  sinc(t) - sin(pi*t)/(pi*t)
    y90 =  sinhc(t/pi) - sinh(t)/t
    y91 =  exp(im*t) - cos(t) - im*sin(t)
    y92 =  real(exp(im*real(t))) - cos(real(t))
    y93 =  imag(exp(im*real(t))) - sin(real(t))
    y94 =  sinh(t) - (exp(t) - exp(-t))/2
    y95 =  cosh(t) - (exp(t) + exp(-t))/2
    y96 =  tanh(t) - sinh(t)/cosh(t)
    y97 =  csch(t) - 1/sinh(t)
    y98 =  sech(t) - 1/cosh(t)
    y99 =  coth(t) - cosh(t)/sinh(t)
    y100 = coth(t) - 1/tanh(t)
    y101 = cosh(t)^2 - sinh(t)^2 - 1
    y102 = 1 - tanh(t)^2 - sech(t)^2
    y103 = coth(t)^2 - 1 - csch(t)^2
    y104 = asin(sin(t)) - t
    y105 = acos(cos(t)) - t
    y106 = atan(tan(t)) - t
    y107 = acsc(1/t) - asin(t)
    y108 = asec(1/t) - acos(t)
    y109 = acot(1/t) - atan(t)
    y110 = asinh(sinh(t)) - t
    y111 = acosh(cosh(t)) - t
    y112 = atanh(tanh(t)) - t
    y113 = acsch(t) - asinh(1/t)
    y114 = asech(t) - acosh(1/t)
    y115 = acoth(1/t) - atanh(t)
    y116 = asinc(t/pi) - asin(t)/t
    y117 = asinhc(t/pi) - asinh(t)/t
    y118 = erfc(t) - 1 + erf(t)
    y119 = erf(-t) + erf(t)
    y120 = angle(real(t))
    y121 = complex(t) - t
    y122 = complex(real(t),real(t)) - (real(t)+im*real(t))
    y123 = sin(t)^2+cos(t)^2 - 1
    y124 = 1/sin(t) - csc(t)
    y125 = 1/cos(t) - sec(t)
    y126 = 1/tan(t) - cot(t)
    y127 = sin(t)/cos(t) - tan(t)
    y128 = cos(2*t) - cos(t)^2 + sin(t)^2
    y129 = sec(t)^2 - 1 - tan(t)^2
    y130 = sin(t/2) - sqrt((1-cos(t))/2)
    y131 = cos(t/2) - sqrt((1+cos(t))/2)
    y132 = sqrt(t^2) - t
    y133 = csc(t)^2 - cot(t)^2 - 1
    y134 = exp(log(t)) - t
    y135 = log(exp(t)) - t
    y136 = log(exp(t)) - exp(log(t))
    y137 = log(t^2) - 2*log(t)
    y138 = 5*log(t) - log(t^5) - 2*pi*im
    y139 = t*log(5) - log(5^t)
    y140 = sinc(t/pi) - sin(t)/t
    y141 = sinhc(t/pi) - sinh(t)/t
    y142 = exp(im*t) - cos(t) - im*sin(t)
    y143 = sinh(t) - (exp(t) - exp(-t))/2
    y144 = cosh(t) - (exp(t) + exp(-t))/2
    y145 = tanh(t) - sinh(t)/cosh(t)
    y146 = csch(t) - 1/sinh(t)
    y147 = sech(t) - 1/cosh(t)
    y148 = coth(t) - cosh(t)/sinh(t)
    y149 = coth(t) - 1/tanh(t)
    y150 = cosh(t)^2 - sinh(t)^2 - 1
    y151 = 1 - tanh(t)^2 - sech(t)^2
    y152 = coth(t)^2 - 1 - csch(t)^2
    y153 = asin(sin(t)) - t
    y154 = acos(cos(t)) - t
    y155 = atan(tan(t)) - t
    y156 = acsc(t) - asin(1/t)
    y157 = asec(t) - acos(1/t)
    y158 = acot(t) - atan(1/t)
    y159 = asinh(sinh(t)) - t
    y160 = acosh(cosh(t)) - t
    y161 = atanh(tanh(t)) - t
    y162 = acsch(t) - asinh(1/t)
    y163 = asech(t) - acosh(1/t)
    y164 = acoth(t) - atanh(1/t)
    y165 = asinc(t/pi) - asin(t)/t
    y166 = asinhc(t/pi) - asinh(t)/t
    y167 = erfc(t) - 1 + erf(t)
    y168 = erf(-t) + erf(t)
    y169 = angle(t) - atan(imag(t),real(t))
    y170 = complex(t) - t
  end

  a1 = @benchmark @FastTPSA begin
    y1 =  $t1 + $t2 - $t3
    y2 =  $t2 + $t1 - $t3
    y3 =  $t1 + 2 - $t3
    y4 =  2 + $t1 - $t3
    y5 =  $t3 - $t2 - $t1
    y6 =  $t2 - $t3 - -$t1
    y7 =  $t3 - 2 - $t1
    y8 =  2 - $t3 - -$t1
    y9 =  $t2 * $t3 - 6
    y10 =  $t3 * $t2 - 6
    y11 =  $t2 * 5 - 10
    y12 =  5 * $t2 - 10 * $t1
    y13 =  $t1 / $t2 - 1/2
    y14 =  $t2 / $t1 - 2
    y15 =  1 / $t2 - 1/2
    y16 =  $t2 / 3 - 2/3
    y17 =  $t2 / $t2 - $t1
    y18 =  $t2 / $t2 - 1
    y19 =  $t2 ^ $t3 - 8
    y20 =  $t3 ^ $t2 - 9
    y21 =  $t2 ^ 3 - 8
    y22 =  $t2 ^ (1/2) - sqrt(2)
    y23 =  $t2 ^ (1/2) - sqrt($t2)
    y24 =  2 ^ $t3 - 8
    y25 =  inv($t3) - 1/$t3
    y26 =  inv($t3) - 1/3
    y27 =  $ct1 + $ct2 - $ct3
    y28 =  $ct2 + $ct1 - $ct3
    y29 =  $ct1 + (2+2im) - $ct3
    y30 =  (2+2im) + $ct1 - $ct3
    y31 =  $ct3 - $ct2 - $ct1
    y32 =  $ct2 - $ct3 - -$ct1
    y33 =  $ct3 - (2+2im) - $ct1
    y34 =  (2+2im) - $ct3 - -$ct1
    y35 =  $ct2 * $ct3 - (2+2im)*(3+3im)
    y36 =  $ct3 * $ct2 - (2+2im)*(3+3im)
    y37 =  $ct2 * 5 - (10+10im)
    y38 =  5 * $ct2 - (10 * $ct1)
    y39 =  $ct1 / $ct2 - (1+im)/(2+2im)
    y40 =  $ct2 / $ct1 - 2
    y41 =  1 / $ct2 - 1/(2+2im)
    y42 =  $ct2 / 3 - (2+2im)/3
    y43 =  $ct2 / $ct2 - 1
    y44 =  $ct2 ^ $ct3 - (2+2im)^(3+3im)
    y45 =  $ct3 ^ $ct2 - (3+3im)^(2+2im)
    y46 =  $ct2 ^ 3 - (2+2im)^3
    y47 =  $ct2 ^ (1/2) - sqrt(2+2im)
    y48 =  $ct2 ^ (1/2) - sqrt($ct2)
    y49 =  2 ^ $ct3 - 2^(3+3im)
    y50 =  inv($ct3) - 1/$ct3
    y51 =  inv($ct3) - 1/(3+3im)
    y52 =  $t1 + $ct2 - (1 + (2+2im))
    y53 =  $ct2 + $t1 - (1 + (2+2im))
    y54 =  $t1 + (2+2im) - (1 + (2+2im))
    y55 =  (2+2im) + $t1 - (1 + (2+2im))
    y56 =  $t3 - $ct2 - (3 - (2+2im))
    y57 =  $ct2 - $t3 - ((2+2im) - 3)
    y58 =  $t3 - (2+2im) - (3 - (2+2im))
    y59 =  (2+2im) - $t3 - ((2+2im) - 3)
    y60 =  $t2 * $ct3 - 2 * (3+3im)
    y61 =  $ct3 * $t2 - 2 * (3+3im)
    y62 =  $t2 * (3+3im) - 2 * (3+3im)
    y63 =  (3+3im) * $t2 - 2 * (3+3im)
    y64 =  $t2 / $ct3 - 2/(3+3im)
    y65 =  $ct3 / $t2 - (3+3im)/2
    y66 =  $t2 / (3+3im) - 2/(3+3im)
    y67 =  (3+3im) / $t2 - (3+3im)/2
    y68 =  $t2 ^ $ct3 - 2^(3+3im)
    y69 =  $ct3 ^ $t2 - (3+3im)^2
    y70 =  $t2 ^ (3+3im) - 2^(3+3im)
    y71 =  (3+3im)^$t2 - (3+3im)^2
    y72 =  sin($t)^2+cos($t)^2 - 1
    y73 =  1/sin($t) - csc($t)
    y74 =  1/cos($t) - sec($t)
    y75 =  1/tan($t) - cot($t)
    y76 =  sin($t)/cos($t) - tan($t)
    y77 =  cos(2*$t) - cos($t)^2 + sin($t)^2
    y78 =  sec($t)^2 - 1 - tan($t)^2
    y79 =  sin($t/2) - sqrt((1-cos($t))/2)
    y80 =  cos($t/2) - sqrt((1+cos($t))/2)
    y81 =  sqrt(real($t)^2) - abs(real($t))
    y82 =  csc($t)^2 - cot($t)^2 - 1
    y83 =  exp(log($t)) - $t
    y84 =  log(exp($t)) - $t
    y85 =  log(exp($t)) - exp(log($t))
    y86 =  log($t^2) - 2*log($t)
    y87 =  5*log(real($t)) - log(real($t)^5)
    y88 =  $t*log(5) - log(5^$t)
    y89 =  sinc($t) - sin(pi*$t)/(pi*$t)
    y90 =  sinhc($t/pi) - sinh($t)/$t
    y91 =  exp(im*$t) - cos($t) - im*sin($t)
    y92 =  real(exp(im*real($t))) - cos(real($t))
    y93 =  imag(exp(im*real($t))) - sin(real($t))
    y94 =  sinh($t) - (exp($t) - exp(-$t))/2
    y95 =  cosh($t) - (exp($t) + exp(-$t))/2
    y96 =  tanh($t) - sinh($t)/cosh($t)
    y97 =  csch($t) - 1/sinh($t)
    y98 =  sech($t) - 1/cosh($t)
    y99 =  coth($t) - cosh($t)/sinh($t)
    y100 = coth($t) - 1/tanh($t)
    y101 = cosh($t)^2 - sinh($t)^2 - 1
    y102 = 1 - tanh($t)^2 - sech($t)^2
    y103 = coth($t)^2 - 1 - csch($t)^2
    y104 = asin(sin($t)) - $t
    y105 = acos(cos($t)) - $t
    y106 = atan(tan($t)) - $t
    y107 = acsc(1/$t) - asin($t)
    y108 = asec(1/$t) - acos($t)
    y109 = acot(1/$t) - atan($t)
    y110 = asinh(sinh($t)) - $t
    y111 = acosh(cosh($t)) - $t
    y112 = atanh(tanh($t)) - $t
    y113 = acsch($t) - asinh(1/$t)
    y114 = asech($t) - acosh(1/$t)
    y115 = acoth(1/$t) - atanh($t)
    y116 = asinc($t/pi) - asin($t)/$t
    y117 = asinhc($t/pi) - asinh($t)/$t
    y118 = erfc($t) - 1 + erf($t)
    y119 = erf(-$t) + erf($t)
    y120 = angle(real($t))
    y121 = complex($t) - $t
    y122 = complex(real($t),real($t)) - (real($t)+im*real($t))
    y123 = sin($t)^2+cos($t)^2 - 1
    y124 = 1/sin($t) - csc($t)
    y125 = 1/cos($t) - sec($t)
    y126 = 1/tan($t) - cot($t)
    y127 = sin($t)/cos($t) - tan($t)
    y128 = cos(2*$t) - cos($t)^2 + sin($t)^2
    y129 = sec($t)^2 - 1 - tan($t)^2
    y130 = sin($t/2) - sqrt((1-cos($t))/2)
    y131 = cos($t/2) - sqrt((1+cos($t))/2)
    y132 = sqrt($t^2) - $t
    y133 = csc($t)^2 - cot($t)^2 - 1
    y134 = exp(log($t)) - $t
    y135 = log(exp($t)) - $t
    y136 = log(exp($t)) - exp(log($t))
    y137 = log($t^2) - 2*log($t)
    y138 = 5*log($t) - log($t^5) - 2*pi*im
    y139 = $t*log(5) - log(5^$t)
    y140 = sinc($t/pi) - sin($t)/$t
    y141 = sinhc($t/pi) - sinh($t)/$t
    y142 = exp(im*$t) - cos($t) - im*sin($t)
    y143 = sinh($t) - (exp($t) - exp(-$t))/2
    y144 = cosh($t) - (exp($t) + exp(-$t))/2
    y145 = tanh($t) - sinh($t)/cosh($t)
    y146 = csch($t) - 1/sinh($t)
    y147 = sech($t) - 1/cosh($t)
    y148 = coth($t) - cosh($t)/sinh($t)
    y149 = coth($t) - 1/tanh($t)
    y150 = cosh($t)^2 - sinh($t)^2 - 1
    y151 = 1 - tanh($t)^2 - sech($t)^2
    y152 = coth($t)^2 - 1 - csch($t)^2
    y153 = asin(sin($t)) - $t
    y154 = acos(cos($t)) - $t
    y155 = atan(tan($t)) - $t
    y156 = acsc($t) - asin(1/$t)
    y157 = asec($t) - acos(1/$t)
    y158 = acot($t) - atan(1/$t)
    y159 = asinh(sinh($t)) - $t
    y160 = acosh(cosh($t)) - $t
    y161 = atanh(tanh($t)) - $t
    y162 = acsch($t) - asinh(1/$t)
    y163 = asech($t) - acosh(1/$t)
    y164 = acoth($t) - atanh(1/$t)
    y165 = asinc($t/pi) - asin($t)/$t
    y166 = asinhc($t/pi) - asinh($t)/$t
    y167 = erfc($t) - 1 + erf($t)
    y168 = erf(-$t) + erf($t)
    y169 = angle($t) - atan(imag($t),real($t))
    y170 = complex($t) - $t
  end

  @test a1.allocs == 170  # one allocation per TPS
  a2 = @benchmark @FastTPSA! begin
    $x[1  ]= $t1 + $t2 - $t3
    $x[2  ]= $t2 + $t1 - $t3
    $x[3  ]= $t1 + 2 - $t3
    $x[4  ]= 2 + $t1 - $t3
    $x[5  ]= $t3 - $t2 - $t1
    $x[6  ]= $t2 - $t3 - -$t1
    $x[7  ]= $t3 - 2 - $t1
    $x[8  ]= 2 - $t3 - -$t1
    $x[9  ]=$t2 * $t3 - 6
    $x[10 ]= $t3 * $t2 - 6
    $x[11 ]= $t2 * 5 - 10
    $x[12 ]= 5 * $t2 - 10 * $t1
    $x[13 ]= $t1 / $t2 - 1/2
    $x[14 ]= $t2 / $t1 - 2
    $x[15 ]= 1 / $t2 - 1/2
    $x[16 ]= $t2 / 3 - 2/3
    $x[17 ]= $t2 / $t2 - $t1
    $x[18 ]= $t2 / $t2 - 1
    $x[19 ]= $t2 ^ $t3 - 8
    $x[20 ]= $t3 ^ $t2 - 9
    $x[21 ]= $t2 ^ 3 - 8
    $x[22 ]= $t2 ^ (1/2) - sqrt(2)
    $x[23 ]= $t2 ^ (1/2) - sqrt($t2)
    $x[24 ]= 2 ^ $t3 - 8
    $x[25 ]= inv($t3) - 1/$t3
    $x[26 ]= inv($t3) - 1/3
    $x[27 ]= $ct1 + $ct2 - $ct3
    $x[28 ]= $ct2 + $ct1 - $ct3
    $x[29 ]= $ct1 + (2+2im) - $ct3
    $x[30 ]= (2+2im) + $ct1 - $ct3
    $x[31 ]= $ct3 - $ct2 - $ct1
    $x[32 ]= $ct2 - $ct3 - -$ct1
    $x[33 ]= $ct3 - (2+2im) - $ct1
    $x[34 ]= (2+2im) - $ct3 - -$ct1
    $x[35 ]= $ct2 * $ct3 - (2+2im)*(3+3im)
    $x[36 ]= $ct3 * $ct2 - (2+2im)*(3+3im)
    $x[37 ]= $ct2 * 5 - (10+10im)
    $x[38 ]= 5 * $ct2 - (10 * $ct1)
    $x[39 ]= $ct1 / $ct2 - (1+im)/(2+2im)
    $x[40 ]= $ct2 / $ct1 - 2
    $x[41 ]= 1 / $ct2 - 1/(2+2im)
    $x[42 ]= $ct2 / 3 - (2+2im)/3
    $x[43 ]= $ct2 / $ct2 - 1
    $x[44 ]= $ct2 ^ $ct3 - (2+2im)^(3+3im)
    $x[45 ]= $ct3 ^ $ct2 - (3+3im)^(2+2im)
    $x[46 ]= $ct2 ^ 3 - (2+2im)^3
    $x[47 ]= $ct2 ^ (1/2) - sqrt(2+2im)
    $x[48 ]= $ct2 ^ (1/2) - sqrt($ct2)
    $x[49 ]= 2 ^ $ct3 - 2^(3+3im)
    $x[50 ]= inv($ct3) - 1/$ct3
    $x[51 ]= inv($ct3) - 1/(3+3im)
    $x[52 ]= $t1 + $ct2 - (1 + (2+2im))
    $x[53 ]= $ct2 + $t1 - (1 + (2+2im))
    $x[54 ]= $t1 + (2+2im) - (1 + (2+2im))
    $x[55 ]= (2+2im) + $t1 - (1 + (2+2im))
    $x[56 ]= $t3 - $ct2 - (3 - (2+2im))
    $x[57 ]= $ct2 - $t3 - ((2+2im) - 3)
    $x[58 ]= $t3 - (2+2im) - (3 - (2+2im))
    $x[59 ]= (2+2im) - $t3 - ((2+2im) - 3)
    $x[60 ]= $t2 * $ct3 - 2 * (3+3im)
    $x[61 ]= $ct3 * $t2 - 2 * (3+3im)
    $x[62 ]= $t2 * (3+3im) - 2 * (3+3im)
    $x[63 ]= (3+3im) * $t2 - 2 * (3+3im)
    $x[64 ]= $t2 / $ct3 - 2/(3+3im)
    $x[65 ]= $ct3 / $t2 - (3+3im)/2
    $x[66 ]= $t2 / (3+3im) - 2/(3+3im)
    $x[67 ]= (3+3im) / $t2 - (3+3im)/2
    $x[68 ]= $t2 ^ $ct3 - 2^(3+3im)
    $x[69 ]= $ct3 ^ $t2 - (3+3im)^2
    $x[70 ]= $t2 ^ (3+3im) - 2^(3+3im)
    $x[71 ]= (3+3im)^$t2 - (3+3im)^2
    $x[72 ]= sin($t)^2+cos($t)^2 - 1
    $x[73 ]= 1/sin($t) - csc($t)
    $x[74 ]= 1/cos($t) - sec($t)
    $x[75 ]= 1/tan($t) - cot($t)
    $x[76 ]= sin($t)/cos($t) - tan($t)
    $x[77 ]= cos(2*$t) - cos($t)^2 + sin($t)^2
    $x[78 ]= sec($t)^2 - 1 - tan($t)^2
    $x[79 ]= sin($t/2) - sqrt((1-cos($t))/2)
    $x[80 ]= cos($t/2) - sqrt((1+cos($t))/2)
    $x[81 ]= sqrt(real($t)^2) - abs(real($t))
    $x[82 ]= csc($t)^2 - cot($t)^2 - 1
    $x[83 ]= exp(log($t)) - $t
    $x[84 ]= log(exp($t)) - $t
    $x[85 ]= log(exp($t)) - exp(log($t))
    $x[86 ]= log($t^2) - 2*log($t)
    $x[87 ]= 5*log(real($t)) - log(real($t)^5)
    $x[88 ]= $t*log(5) - log(5^$t)
    $x[89 ]= sinc($t) - sin(pi*$t)/(pi*$t)
    $x[90 ]= sinhc($t/pi) - sinh($t)/$t
    $x[91 ]= exp(im*$t) - cos($t) - im*sin($t)
    $x[92 ]= real(exp(im*real($t))) - cos(real($t))
    $x[93 ]= imag(exp(im*real($t))) - sin(real($t))
    $x[94 ]= sinh($t) - (exp($t) - exp(-$t))/2
    $x[95 ]= cosh($t) - (exp($t) + exp(-$t))/2
    $x[96 ]= tanh($t) - sinh($t)/cosh($t)
    $x[97 ]= csch($t) - 1/sinh($t)
    $x[98 ]= sech($t) - 1/cosh($t)
    $x[99 ]= coth($t) - cosh($t)/sinh($t)
    $x[100] = coth($t) - 1/tanh($t)
    $x[101] = cosh($t)^2 - sinh($t)^2 - 1
    $x[102] = 1 - tanh($t)^2 - sech($t)^2
    $x[103] = coth($t)^2 - 1 - csch($t)^2
    $x[104] = asin(sin($t)) - $t
    $x[105] = acos(cos($t)) - $t
    $x[106] = atan(tan($t)) - $t
    $x[107] = acsc(1/$t) - asin($t)
    $x[108] = asec(1/$t) - acos($t)
    $x[109] = acot(1/$t) - atan($t)
    $x[110] = asinh(sinh($t)) - $t
    $x[111] = acosh(cosh($t)) - $t
    $x[112] = atanh(tanh($t)) - $t
    $x[113] = acsch($t) - asinh(1/$t)
    $x[114] = asech($t) - acosh(1/$t)
    $x[115] = acoth(1/$t) - atanh($t)
    $x[116] = asinc($t/pi) - asin($t)/$t
    $x[117] = asinhc($t/pi) - asinh($t)/$t
    $x[118] = erfc($t) - 1 + erf($t)
    $x[119] = erf(-$t) + erf($t)
    $x[120] = angle(real($t))
    $x[121] = complex($t) - $t
    $x[122] = complex(real($t),real($t)) - (real($t)+im*real($t))
    $x[123] = sin($t)^2+cos($t)^2 - 1
    $x[124] = 1/sin($t) - csc($t)
    $x[125] = 1/cos($t) - sec($t)
    $x[126] = 1/tan($t) - cot($t)
    $x[127] = sin($t)/cos($t) - tan($t)
    $x[128] = cos(2*$t) - cos($t)^2 + sin($t)^2
    $x[129] = sec($t)^2 - 1 - tan($t)^2
    $x[130] = sin($t/2) - sqrt((1-cos($t))/2)
    $x[131] = cos($t/2) - sqrt((1+cos($t))/2)
    $x[132] = sqrt($t^2) - $t
    $x[133] = csc($t)^2 - cot($t)^2 - 1
    $x[134] = exp(log($t)) - $t
    $x[135] = log(exp($t)) - $t
    $x[136] = log(exp($t)) - exp(log($t))
    $x[137] = log($t^2) - 2*log($t)
    $x[138] = 5*log($t) - log($t^5) - 2*pi*im
    $x[139] = $t*log(5) - log(5^$t)
    $x[140] = sinc($t/pi) - sin($t)/$t
    $x[141] = sinhc($t/pi) - sinh($t)/$t
    $x[142] = exp(im*$t) - cos($t) - im*sin($t)
    $x[143] = sinh($t) - (exp($t) - exp(-$t))/2
    $x[144] = cosh($t) - (exp($t) + exp(-$t))/2
    $x[145] = tanh($t) - sinh($t)/cosh($t)
    $x[146] = csch($t) - 1/sinh($t)
    $x[147] = sech($t) - 1/cosh($t)
    $x[148] = coth($t) - cosh($t)/sinh($t)
    $x[149] = coth($t) - 1/tanh($t)
    $x[150] = cosh($t)^2 - sinh($t)^2 - 1
    $x[151] = 1 - tanh($t)^2 - sech($t)^2
    $x[152] = coth($t)^2 - 1 - csch($t)^2
    $x[153] = asin(sin($t)) - $t
    $x[154] = acos(cos($t)) - $t
    $x[155] = atan(tan($t)) - $t
    $x[156] = acsc($t) - asin(1/$t)
    $x[157] = asec($t) - acos(1/$t)
    $x[158] = acot($t) - atan(1/$t)
    $x[159] = asinh(sinh($t)) - $t
    $x[160] = acosh(cosh($t)) - $t
    $x[161] = atanh(tanh($t)) - $t
    $x[162] = acsch($t) - asinh(1/$t)
    $x[163] = asech($t) - acosh(1/$t)
    $x[164] = acoth($t) - atanh(1/$t)
    $x[165] = asinc($t/pi) - asin($t)/$t
    $x[166] = asinhc($t/pi) - asinh($t)/$t
    $x[167] = erfc($t) - 1 + erf($t)
    $x[168] = erf(-$t) + erf($t)
    $x[169] = angle($t) - atan(imag($t),real($t))
    $x[170] = complex($t) - $t
  end
  @test a2.allocs == 0

  t = ComplexTPS64{d}()
  t[0] = 0.5+0.5im
  v = 0.5+0.5im
  @FastTPSA begin
    y171 = sqrt(t) - sqrt(v)
    y172 = exp(t) - exp(v)
    y173 = log(t) - log(v)
    y174 = sin(t) - sin(v)
    y175 = cos(t) - cos(v)
    y176 = tan(t) - tan(v)
    y177 = csc(t) - csc(v)
    y178 = sec(t) - sec(v)
    y179 = cot(t) - cot(v)
    y180 = sinc(t) - sinc(v)
    y181 = sinh(t) - sinh(v)
    y182 = cosh(t) - cosh(v)
    y183 = tanh(t) - tanh(v)
    y184 = csch(t) - csch(v)
    y185 = sech(t) - sech(v)
    y186 = coth(t) - coth(v)
    y187 = asin(t) - asin(v)
    y188 = acos(t) - acos(v)
    y189 = atan(t) - atan(v)
    y190 = acsc(t) - acsc(v)
    y191 = asec(t) - asec(v)
    y192 = acot(t) - acot(v)
    y193 = asinh(t) - asinh(v)
    y194 = acosh(t) - acosh(v)
    y195 = atanh(t) - atanh(v)
    y196 = acsch(t) - acsch(v)
    y197 = asech(t) - asech(v)
    y198 = acoth(t) - acoth(v)
    y199 = asinc(t/pi) - asin(v)/v
    y200 = asinhc(t/pi) - asinh(v)/v
    y201 = zero(t) - zero(v)
    y202 = real(t) - real(v)
    y203 = imag(t) - imag(v)
    y204 = conj(t) - conj(v)
    y205 = sinhc(t/pi) - sinh(v)/v
    y206 = erf(t) - erf(v)
    y207 = erfc(t) - erfc(v)
    y208 = -im*erf(t*im) - erfi(v)
    y219 = angle(t2+im*t3) - angle(2+3im)
    y220 = angle(t2-im*t3) - angle(2-3im)
    y221 = angle(-t2-im*t3) - angle(-2-3im)
    y222 = angle(-t2+im*t3) - angle(-2+3im)
    y223 = angle(ct2) - angle(2+2im)
    y224 = angle(-ct2) - angle(-2-2im)
    y225 = complex(ct3) - complex(3+3im)
    y226 = polar(ct2) - (abs(2+2im)+im*angle(2+2im))
    y227 = polar(-ct1) - (abs(-1-im)+im*angle(-1-im))
    y228 = rect(ct2) - (2*cos(2) + im*2*sin(2))
    y229 = rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1))
    y248 = abs(-t) - abs(-v) 
  end
  a1 = @benchmark @FastTPSA begin
    y171 = sqrt($t) - sqrt($v)
    y172 = exp($t) - exp($v)
    y173 = log($t) - log($v)
    y174 = sin($t) - sin($v)
    y175 = cos($t) - cos($v)
    y176 = tan($t) - tan($v)
    y177 = csc($t) - csc($v)
    y178 = sec($t) - sec($v)
    y179 = cot($t) - cot($v)
    y180 = sinc($t) - sinc($v)
    y181 = sinh($t) - sinh($v)
    y182 = cosh($t) - cosh($v)
    y183 = tanh($t) - tanh($v)
    y184 = csch($t) - csch($v)
    y185 = sech($t) - sech($v)
    y186 = coth($t) - coth($v)
    y187 = asin($t) - asin($v)
    y188 = acos($t) - acos($v)
    y189 = atan($t) - atan($v)
    y190 = acsc($t) - acsc($v)
    y191 = asec($t) - asec($v)
    y192 = acot($t) - acot($v)
    y193 = asinh($t) - asinh($v)
    y194 = acosh($t) - acosh($v)
    y195 = atanh($t) - atanh($v)
    y196 = acsch($t) - acsch($v)
    y197 = asech($t) - asech($v)
    y198 = acoth($t) - acoth($v)
    y199 = asinc($t/pi) - asin($v)/$v
    y200 = asinhc($t/pi) - asinh($v)/$v
    y201 = zero($t) - zero($v)
    y202 = real($t) - real($v)
    y203 = imag($t) - imag($v)
    y204 = conj($t) - conj($v)
    y205 = sinhc($t/pi) - sinh($v)/$v
    y206 = erf($t) - erf($v)
    y207 = erfc($t) - erfc($v)
    y208 = -im*erf($t*im) - erfi($v)
    y219 = angle($t2+im*$t3) - angle(2+3im)
    y220 = angle($t2-im*$t3) - angle(2-3im)
    y221 = angle(-$t2-im*$t3) - angle(-2-3im)
    y222 = angle(-$t2+im*$t3) - angle(-2+3im)
    y223 = angle($ct2) - angle(2+2im)
    y224 = angle(-$ct2) - angle(-2-2im)
    y225 = complex($ct3) - complex(3+3im)
    y226 = polar($ct2) - (abs(2+2im)+im*angle(2+2im))
    y227 = polar(-$ct1) - (abs(-1-im)+im*angle(-1-im))
    y228 = rect($ct2) - (2*cos(2) + im*2*sin(2))
    y229 = rect(-$ct1) - (-1*cos(-1) + im*-1*sin(-1))
    y248 = abs(-$t) - abs(-$v) 
  end
  @FastTPSA begin
    y209 = hypot(ct2,ct3) - hypot(2+2im,3+3im)
    y210 = hypot(2+2im,ct3) - hypot(2+2im,3+3im)
    y211 = hypot(ct2,3+3im) - hypot(2+2im,3+3im)
    y212 = hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)
    y213 = hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)
    y214 = hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    y215 = hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    y216 = hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    y217 = hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    y218 = hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)
    y230 = hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)
    y231 = hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)
    y232 = hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)
    y233 = hypot(ct1, t2, t3) - hypot(1+1im,2,3)
    y234 = hypot(t1, ct2, t3) - hypot(1,2+2im,3)
    y235 = hypot(t1, t2, ct3) - hypot(1,2,3+3im)
    y236 = hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)
    y237 = hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)
    y238 = hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)
    y239 = hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)
    y240 = hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)
    y241 = hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)
    y242 = hypot(t1,t2,3+3im) - hypot(1,2,3+3im)
    y243 = hypot(t1,2+2im,t3) - hypot(1,2+2im,3)
    y244 = hypot(1+1im,t2,t3) - hypot(1+1im,2,3)
    y245 = hypot(t1,2,3+3im) - hypot(1,2,3+3im)
    y246 = hypot(1,t2,3+3im) - hypot(1,2,3+3im)
    y247 = hypot(1+1im,2,t3) - hypot(1+1im,2,3)
  end
  @test a1.allocs == 50  # one allocation per TPS

  a2 = @benchmark @FastTPSA! begin
    $x[171] = sqrt($t) - sqrt($v)
    $x[172] = exp($t) - exp($v)
    $x[173] = log($t) - log($v)
    $x[174] = sin($t) - sin($v)
    $x[175] = cos($t) - cos($v)
    $x[176] = tan($t) - tan($v)
    $x[177] = csc($t) - csc($v)
    $x[178] = sec($t) - sec($v)
    $x[179] = cot($t) - cot($v)
    $x[180] = sinc($t) - sinc($v)
    $x[181] = sinh($t) - sinh($v)
    $x[182] = cosh($t) - cosh($v)
    $x[183] = tanh($t) - tanh($v)
    $x[184] = csch($t) - csch($v)
    $x[185] = sech($t) - sech($v)
    $x[186] = coth($t) - coth($v)
    $x[187] = asin($t) - asin($v)
    $x[188] = acos($t) - acos($v)
    $x[189] = atan($t) - atan($v)
    $x[190] = acsc($t) - acsc($v)
    $x[191] = asec($t) - asec($v)
    $x[192] = acot($t) - acot($v)
    $x[193] = asinh($t) - asinh($v)
    $x[194] = acosh($t) - acosh($v)
    $x[195] = atanh($t) - atanh($v)
    $x[196] = acsch($t) - acsch($v)
    $x[197] = asech($t) - asech($v)
    $x[198] = acoth($t) - acoth($v)
    $x[199] = asinc($t/pi) - asin($v)/$v
    $x[200] = asinhc($t/pi) - asinh($v)/$v
    $x[201] = zero($t) - zero($v)
    $x[202] = real($t) - real($v)
    $x[203] = imag($t) - imag($v)
    $x[204] = conj($t) - conj($v)
    $x[205] = sinhc($t/pi) - sinh($v)/$v
    $x[206] = erf($t) - erf($v)
    $x[207] = erfc($t) - erfc($v)
    $x[208] = -im*erf($t*im) - erfi($v)
    $x[219] = angle($t2+im*$t3) - angle(2+3im)
    $x[220] = angle($t2-im*$t3) - angle(2-3im)
    $x[221] = angle(-$t2-im*$t3) - angle(-2-3im)
    $x[222] = angle(-$t2+im*$t3) - angle(-2+3im)
    $x[223] = angle($ct2) - angle(2+2im)
    $x[224] = angle(-$ct2) - angle(-2-2im)
    $x[225] = complex($ct3) - complex(3+3im)
    $x[226] = polar($ct2) - (abs(2+2im)+im*angle(2+2im))
    $x[227] = polar(-$ct1) - (abs(-1-im)+im*angle(-1-im))
    $x[228] = rect($ct2) - (2*cos(2) + im*2*sin(2))
    $x[229] = rect(-$ct1) - (-1*cos(-1) + im*-1*sin(-1))
    $x[248] = abs(-$t) - abs(-$v) 
  end
  @FastTPSA! begin
    x[209] = hypot(ct2,ct3) - hypot(2+2im,3+3im)
    x[210] = hypot(2+2im,ct3) - hypot(2+2im,3+3im)
    x[211] = hypot(ct2,3+3im) - hypot(2+2im,3+3im)
    x[212] = hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)
    x[213] = hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)
    x[214] = hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    x[215] = hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    x[216] = hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)
    x[217] = hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)
    x[218] = hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)
    x[230] = hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)
    x[231] = hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)
    x[232] = hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)
    x[233] = hypot(ct1, t2, t3) - hypot(1+1im,2,3)
    x[234] = hypot(t1, ct2, t3) - hypot(1,2+2im,3)
    x[235] = hypot(t1, t2, ct3) - hypot(1,2,3+3im)
    x[236] = hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)
    x[237] = hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)
    x[238] = hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)
    x[239] = hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)
    x[240] = hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)
    x[241] = hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)
    x[242] = hypot(t1,t2,3+3im) - hypot(1,2,3+3im)
    x[243] = hypot(t1,2+2im,t3) - hypot(1,2+2im,3)
    x[244] = hypot(1+1im,t2,t3) - hypot(1+1im,2,3)
    x[245] = hypot(t1,2,3+3im) - hypot(1,2,3+3im)
    x[246] = hypot(1,t2,3+3im) - hypot(1,2,3+3im)
    x[247] = hypot(1+1im,2,t3) - hypot(1+1im,2,3)
  end
  @test a2.allocs == 0

  @test norm_tps(y1 ) < tol
  @test norm_tps(y2 ) < tol
  @test norm_tps(y3 ) < tol
  @test norm_tps(y4 ) < tol
  @test norm_tps(y5 ) < tol
  @test norm_tps(y6 ) < tol
  @test norm_tps(y7 ) < tol
  @test norm_tps(y8 ) < tol
  @test norm_tps(y9 ) < tol
  @test norm_tps(y10) < tol
  @test norm_tps(y11) < tol
  @test norm_tps(y12) < tol
  @test norm_tps(y13) < tol
  @test norm_tps(y14) < tol
  @test norm_tps(y15) < tol
  @test norm_tps(y16) < tol
  @test norm_tps(y17) < tol
  @test norm_tps(y18) < tol
  @test norm_tps(y19) < tol
  @test norm_tps(y20) < tol
  @test norm_tps(y21) < tol
  @test norm_tps(y22) < tol
  @test norm_tps(y23) < tol
  @test norm_tps(y24) < tol
  @test norm_tps(y25) < tol
  @test norm_tps(y26) < tol
  @test norm_tps(y27) < tol
  @test norm_tps(y28) < tol
  @test norm_tps(y29) < tol
  @test norm_tps(y30) < tol
  @test norm_tps(y31) < tol
  @test norm_tps(y32) < tol
  @test norm_tps(y33) < tol
  @test norm_tps(y34) < tol
  @test norm_tps(y35) < tol
  @test norm_tps(y36) < tol
  @test norm_tps(y37) < tol
  @test norm_tps(y38) < tol
  @test norm_tps(y39) < tol
  @test norm_tps(y40) < tol
  @test norm_tps(y41) < tol
  @test norm_tps(y42) < tol
  @test norm_tps(y43) < tol
  @test norm_tps(y44) < tol
  @test norm_tps(y45) < tol
  @test norm_tps(y46) < tol
  @test norm_tps(y47) < tol
  @test norm_tps(y48) < tol
  @test norm_tps(y49) < tol
  @test norm_tps(y50) < tol
  @test norm_tps(y51) < tol
  @test norm_tps(y52) < tol
  @test norm_tps(y53) < tol
  @test norm_tps(y54) < tol
  @test norm_tps(y55) < tol
  @test norm_tps(y56) < tol
  @test norm_tps(y57) < tol
  @test norm_tps(y58) < tol
  @test norm_tps(y59) < tol
  @test norm_tps(y60) < tol
  @test norm_tps(y61) < tol
  @test norm_tps(y62) < tol
  @test norm_tps(y63) < tol
  @test norm_tps(y64) < tol
  @test norm_tps(y65) < tol
  @test norm_tps(y66) < tol
  @test norm_tps(y67) < tol
  @test norm_tps(y68) < tol
  @test norm_tps(y69) < tol
  @test norm_tps(y70) < tol
  @test norm_tps(y71) < tol
  @test norm_tps(y72 ) < tol
  @test norm_tps(y73 ) < tol
  @test norm_tps(y74 ) < tol
  @test norm_tps(y75 ) < tol
  @test norm_tps(y76 ) < tol
  @test norm_tps(y77 ) < tol
  @test norm_tps(y78 ) < tol
  @test norm_tps(y79 ) < tol
  @test norm_tps(y80 ) < tol
  @test norm_tps(y81 ) < tol
  @test norm_tps(y82 ) < tol
  @test norm_tps(y83 ) < tol
  @test norm_tps(y84 ) < tol
  @test norm_tps(y85 ) < tol
  @test norm_tps(y86 ) < tol
  @test norm_tps(y87 ) < tol
  @test norm_tps(y88 ) < tol
  @test norm_tps(y89 ) < tol
  @test norm_tps(y90 ) < tol
  @test norm_tps(y91 ) < tol
  @test norm_tps(y92 ) < tol
  @test norm_tps(y93 ) < tol
  @test norm_tps(y94 ) < tol
  @test norm_tps(y95 ) < tol
  @test norm_tps(y96 ) < tol
  @test norm_tps(y97 ) < tol
  @test norm_tps(y98 ) < tol
  @test norm_tps(y99 ) < tol
  @test norm_tps(y100) < tol
  @test norm_tps(y101) < tol
  @test norm_tps(y102) < tol
  @test norm_tps(y103) < tol
  @test norm_tps(y104) < tol
  @test norm_tps(y105) < tol
  @test norm_tps(y106) < tol
  @test norm_tps(y107) < tol
  @test norm_tps(y108) < tol
  @test norm_tps(y109) < tol
  @test norm_tps(y110) < tol
  @test norm_tps(y111) < tol
  @test norm_tps(y112) < tol
  @test norm_tps(y113) < tol
  @test norm_tps(y114) < tol
  @test norm_tps(y115) < tol
  @test norm_tps(y116) < tol
  @test norm_tps(y117) < tol
  @test norm_tps(y118) < tol
  @test norm_tps(y119) < tol
  @test norm_tps(y120) < tol
  @test norm_tps(y121) < tol
  @test norm_tps(y122) < tol
  @test norm_tps(y123) < tol
  @test norm_tps(y124) < tol
  @test norm_tps(y125) < tol
  @test norm_tps(y126) < tol
  @test norm_tps(y127) < tol
  @test norm_tps(y128) < tol
  @test norm_tps(y129) < tol
  @test norm_tps(y130) < tol
  @test norm_tps(y131) < tol
  @test norm_tps(y132) < tol
  @test norm_tps(y133) < tol
  @test norm_tps(y134) < tol
  @test norm_tps(y135) < tol
  @test norm_tps(y136) < tol
  @test norm_tps(y137) < tol
  @test norm_tps(y138) < tol
  @test norm_tps(y139) < tol
  @test norm_tps(y140) < tol
  @test norm_tps(y141) < tol
  @test norm_tps(y142) < tol
  @test norm_tps(y143) < tol
  @test norm_tps(y144) < tol
  @test norm_tps(y145) < tol
  @test norm_tps(y146) < tol
  @test norm_tps(y147) < tol
  @test norm_tps(y148) < tol
  @test norm_tps(y149) < tol
  @test norm_tps(y150) < tol
  @test norm_tps(y151) < tol
  @test norm_tps(y152) < tol
  @test norm_tps(y153) < tol
  @test norm_tps(y154) < tol
  @test norm_tps(y155) < tol
  @test norm_tps(y156) < tol
  @test norm_tps(y157) < tol
  @test norm_tps(y158) < tol
  @test norm_tps(y159) < tol
  @test norm_tps(y160) < tol
  @test norm_tps(y161) < tol
  @test norm_tps(y162) < tol
  @test norm_tps(y163) < tol
  @test norm_tps(y164) < tol
  @test norm_tps(y165) < tol
  @test norm_tps(y166) < tol
  @test norm_tps(y167) < tol
  @test norm_tps(y168) < tol
  @test norm_tps(y169) < tol
  @test norm_tps(y170) < tol
  @test norm_tps(y171) < tol
  @test norm_tps(y172) < tol
  @test norm_tps(y173) < tol
  @test norm_tps(y174) < tol
  @test norm_tps(y175) < tol
  @test norm_tps(y176) < tol
  @test norm_tps(y177) < tol
  @test norm_tps(y178) < tol
  @test norm_tps(y179) < tol
  @test norm_tps(y180) < tol
  @test norm_tps(y181) < tol
  @test norm_tps(y182) < tol
  @test norm_tps(y183) < tol
  @test norm_tps(y184) < tol
  @test norm_tps(y185) < tol
  @test norm_tps(y186) < tol
  @test norm_tps(y187) < tol
  @test norm_tps(y188) < tol
  @test norm_tps(y189) < tol
  @test norm_tps(y190) < tol
  @test norm_tps(y191) < tol
  @test norm_tps(y192) < tol
  @test norm_tps(y193) < tol
  @test norm_tps(y194) < tol
  @test norm_tps(y195) < tol
  @test norm_tps(y196) < tol
  @test norm_tps(y197) < tol
  @test norm_tps(y198) < tol
  @test norm_tps(y199) < tol
  @test norm_tps(y200) < tol
  @test norm_tps(y201) < tol
  @test norm_tps(y202) < tol
  @test norm_tps(y203) < tol
  @test norm_tps(y204) < tol
  @test norm_tps(y205) < tol
  @test norm_tps(y206) < tol
  @test norm_tps(y207) < tol
  @test norm_tps(y208) < tol
  @test norm_tps(y209) < tol
  @test norm_tps(y210) < tol
  @test norm_tps(y211) < tol
  @test norm_tps(y212) < tol
  @test norm_tps(y213) < tol
  @test norm_tps(y214) < tol
  @test norm_tps(y215) < tol
  @test norm_tps(y216) < tol
  @test norm_tps(y217) < tol
  @test norm_tps(y218) < tol
  @test norm_tps(y219) < tol
  @test norm_tps(y220) < tol
  @test norm_tps(y221) < tol
  @test norm_tps(y222) < tol
  @test norm_tps(y223) < tol
  @test norm_tps(y224) < tol
  @test norm_tps(y225) < tol
  @test norm_tps(y226) < tol
  @test norm_tps(y227) < tol
  @test norm_tps(y228) < tol
  @test norm_tps(y229) < tol
  @test norm_tps(y230) < tol
  @test norm_tps(y231) < tol
  @test norm_tps(y232) < tol
  @test norm_tps(y233) < tol
  @test norm_tps(y234) < tol
  @test norm_tps(y235) < tol
  @test norm_tps(y236) < tol
  @test norm_tps(y237) < tol
  @test norm_tps(y238) < tol
  @test norm_tps(y239) < tol
  @test norm_tps(y240) < tol
  @test norm_tps(y241) < tol
  @test norm_tps(y242) < tol
  @test norm_tps(y243) < tol
  @test norm_tps(y244) < tol
  @test norm_tps(y245) < tol
  @test norm_tps(y246) < tol
  @test norm_tps(y247) < tol
  @test norm_tps(y248) < tol


  @test norm_tps(x[1  ]) < tol
  @test norm_tps(x[2  ]) < tol
  @test norm_tps(x[3  ]) < tol
  @test norm_tps(x[4  ]) < tol
  @test norm_tps(x[5  ]) < tol
  @test norm_tps(x[6  ]) < tol
  @test norm_tps(x[7  ]) < tol
  @test norm_tps(x[8  ]) < tol
  @test norm_tps(x[9  ]) < tol
  @test norm_tps(x[10 ]) < tol
  @test norm_tps(x[11 ]) < tol
  @test norm_tps(x[12 ]) < tol
  @test norm_tps(x[13 ]) < tol
  @test norm_tps(x[14 ]) < tol
  @test norm_tps(x[15 ]) < tol
  @test norm_tps(x[16 ]) < tol
  @test norm_tps(x[17 ]) < tol
  @test norm_tps(x[18 ]) < tol
  @test norm_tps(x[19 ]) < tol
  @test norm_tps(x[20 ]) < tol
  @test norm_tps(x[21 ]) < tol
  @test norm_tps(x[22 ]) < tol
  @test norm_tps(x[23 ]) < tol
  @test norm_tps(x[24 ]) < tol
  @test norm_tps(x[25 ]) < tol
  @test norm_tps(x[26 ]) < tol
  @test norm_tps(x[27 ]) < tol
  @test norm_tps(x[28 ]) < tol
  @test norm_tps(x[29 ]) < tol
  @test norm_tps(x[30 ]) < tol
  @test norm_tps(x[31 ]) < tol
  @test norm_tps(x[32 ]) < tol
  @test norm_tps(x[33 ]) < tol
  @test norm_tps(x[34 ]) < tol
  @test norm_tps(x[35 ]) < tol
  @test norm_tps(x[36 ]) < tol
  @test norm_tps(x[37 ]) < tol
  @test norm_tps(x[38 ]) < tol
  @test norm_tps(x[39 ]) < tol
  @test norm_tps(x[40 ]) < tol
  @test norm_tps(x[41 ]) < tol
  @test norm_tps(x[42 ]) < tol
  @test norm_tps(x[43 ]) < tol
  @test norm_tps(x[44 ]) < tol
  @test norm_tps(x[45 ]) < tol
  @test norm_tps(x[46 ]) < tol
  @test norm_tps(x[47 ]) < tol
  @test norm_tps(x[48 ]) < tol
  @test norm_tps(x[49 ]) < tol
  @test norm_tps(x[50 ]) < tol
  @test norm_tps(x[51 ]) < tol
  @test norm_tps(x[52 ]) < tol
  @test norm_tps(x[53 ]) < tol
  @test norm_tps(x[54 ]) < tol
  @test norm_tps(x[55 ]) < tol
  @test norm_tps(x[56 ]) < tol
  @test norm_tps(x[57 ]) < tol
  @test norm_tps(x[58 ]) < tol
  @test norm_tps(x[59 ]) < tol
  @test norm_tps(x[60 ]) < tol
  @test norm_tps(x[61 ]) < tol
  @test norm_tps(x[62 ]) < tol
  @test norm_tps(x[63 ]) < tol
  @test norm_tps(x[64 ]) < tol
  @test norm_tps(x[65 ]) < tol
  @test norm_tps(x[66 ]) < tol
  @test norm_tps(x[67 ]) < tol
  @test norm_tps(x[68 ]) < tol
  @test norm_tps(x[69 ]) < tol
  @test norm_tps(x[70 ]) < tol
  @test norm_tps(x[71 ]) < tol
  @test norm_tps(x[72 ]) < tol
  @test norm_tps(x[73 ]) < tol
  @test norm_tps(x[74 ]) < tol
  @test norm_tps(x[75 ]) < tol
  @test norm_tps(x[76 ]) < tol
  @test norm_tps(x[77 ]) < tol
  @test norm_tps(x[78 ]) < tol
  @test norm_tps(x[79 ]) < tol
  @test norm_tps(x[80 ]) < tol
  @test norm_tps(x[81 ]) < tol
  @test norm_tps(x[82 ]) < tol
  @test norm_tps(x[83 ]) < tol
  @test norm_tps(x[84 ]) < tol
  @test norm_tps(x[85 ]) < tol
  @test norm_tps(x[86 ]) < tol
  @test norm_tps(x[87 ]) < tol
  @test norm_tps(x[88 ]) < tol
  @test norm_tps(x[89 ]) < tol
  @test norm_tps(x[90 ]) < tol
  @test norm_tps(x[91 ]) < tol
  @test norm_tps(x[92 ]) < tol
  @test norm_tps(x[93 ]) < tol
  @test norm_tps(x[94 ]) < tol
  @test norm_tps(x[95 ]) < tol
  @test norm_tps(x[96 ]) < tol
  @test norm_tps(x[97 ]) < tol
  @test norm_tps(x[98 ]) < tol
  @test norm_tps(x[99 ]) < tol
  @test norm_tps(x[100]) < tol
  @test norm_tps(x[101]) < tol
  @test norm_tps(x[102]) < tol
  @test norm_tps(x[103]) < tol
  @test norm_tps(x[104]) < tol
  @test norm_tps(x[105]) < tol
  @test norm_tps(x[106]) < tol
  @test norm_tps(x[107]) < tol
  @test norm_tps(x[108]) < tol
  @test norm_tps(x[109]) < tol
  @test norm_tps(x[110]) < tol
  @test norm_tps(x[111]) < tol
  @test norm_tps(x[112]) < tol
  @test norm_tps(x[113]) < tol
  @test norm_tps(x[114]) < tol
  @test norm_tps(x[115]) < tol
  @test norm_tps(x[116]) < tol
  @test norm_tps(x[117]) < tol
  @test norm_tps(x[118]) < tol
  @test norm_tps(x[119]) < tol
  @test norm_tps(x[120]) < tol
  @test norm_tps(x[121]) < tol
  @test norm_tps(x[122]) < tol
  @test norm_tps(x[123]) < tol
  @test norm_tps(x[124]) < tol
  @test norm_tps(x[125]) < tol
  @test norm_tps(x[126]) < tol
  @test norm_tps(x[127]) < tol
  @test norm_tps(x[128]) < tol
  @test norm_tps(x[129]) < tol
  @test norm_tps(x[130]) < tol
  @test norm_tps(x[131]) < tol
  @test norm_tps(x[132]) < tol
  @test norm_tps(x[133]) < tol
  @test norm_tps(x[134]) < tol
  @test norm_tps(x[135]) < tol
  @test norm_tps(x[136]) < tol
  @test norm_tps(x[137]) < tol
  @test norm_tps(x[138]) < tol
  @test norm_tps(x[139]) < tol
  @test norm_tps(x[140]) < tol
  @test norm_tps(x[141]) < tol
  @test norm_tps(x[142]) < tol
  @test norm_tps(x[143]) < tol
  @test norm_tps(x[144]) < tol
  @test norm_tps(x[145]) < tol
  @test norm_tps(x[146]) < tol
  @test norm_tps(x[147]) < tol
  @test norm_tps(x[148]) < tol
  @test norm_tps(x[149]) < tol
  @test norm_tps(x[150]) < tol
  @test norm_tps(x[151]) < tol
  @test norm_tps(x[152]) < tol
  @test norm_tps(x[153]) < tol
  @test norm_tps(x[154]) < tol
  @test norm_tps(x[155]) < tol
  @test norm_tps(x[156]) < tol
  @test norm_tps(x[157]) < tol
  @test norm_tps(x[158]) < tol
  @test norm_tps(x[159]) < tol
  @test norm_tps(x[160]) < tol
  @test norm_tps(x[161]) < tol
  @test norm_tps(x[162]) < tol
  @test norm_tps(x[163]) < tol
  @test norm_tps(x[164]) < tol
  @test norm_tps(x[165]) < tol
  @test norm_tps(x[166]) < tol
  @test norm_tps(x[167]) < tol
  @test norm_tps(x[168]) < tol
  @test norm_tps(x[169]) < tol
  @test norm_tps(x[170]) < tol
  @test norm_tps(x[171]) < tol
  @test norm_tps(x[172]) < tol
  @test norm_tps(x[173]) < tol
  @test norm_tps(x[174]) < tol
  @test norm_tps(x[175]) < tol
  @test norm_tps(x[176]) < tol
  @test norm_tps(x[177]) < tol
  @test norm_tps(x[178]) < tol
  @test norm_tps(x[179]) < tol
  @test norm_tps(x[180]) < tol
  @test norm_tps(x[181]) < tol
  @test norm_tps(x[182]) < tol
  @test norm_tps(x[183]) < tol
  @test norm_tps(x[184]) < tol
  @test norm_tps(x[185]) < tol
  @test norm_tps(x[186]) < tol
  @test norm_tps(x[187]) < tol
  @test norm_tps(x[188]) < tol
  @test norm_tps(x[189]) < tol
  @test norm_tps(x[190]) < tol
  @test norm_tps(x[191]) < tol
  @test norm_tps(x[192]) < tol
  @test norm_tps(x[193]) < tol
  @test norm_tps(x[194]) < tol
  @test norm_tps(x[195]) < tol
  @test norm_tps(x[196]) < tol
  @test norm_tps(x[197]) < tol
  @test norm_tps(x[198]) < tol
  @test norm_tps(x[199]) < tol
  @test norm_tps(x[200]) < tol
  @test norm_tps(x[201]) < tol
  @test norm_tps(x[202]) < tol
  @test norm_tps(x[203]) < tol
  @test norm_tps(x[204]) < tol
  @test norm_tps(x[205]) < tol
  @test norm_tps(x[206]) < tol
  @test norm_tps(x[207]) < tol
  @test norm_tps(x[208]) < tol
  @test norm_tps(x[209]) < tol
  @test norm_tps(x[210]) < tol
  @test norm_tps(x[211]) < tol
  @test norm_tps(x[212]) < tol
  @test norm_tps(x[213]) < tol
  @test norm_tps(x[214]) < tol
  @test norm_tps(x[215]) < tol
  @test norm_tps(x[216]) < tol
  @test norm_tps(x[217]) < tol
  @test norm_tps(x[218]) < tol
  @test norm_tps(x[219]) < tol
  @test norm_tps(x[220]) < tol
  @test norm_tps(x[221]) < tol
  @test norm_tps(x[222]) < tol
  @test norm_tps(x[223]) < tol
  @test norm_tps(x[224]) < tol
  @test norm_tps(x[225]) < tol
  @test norm_tps(x[226]) < tol
  @test norm_tps(x[227]) < tol
  @test norm_tps(x[228]) < tol
  @test norm_tps(x[229]) < tol
  @test norm_tps(x[230]) < tol
  @test norm_tps(x[231]) < tol
  @test norm_tps(x[232]) < tol
  @test norm_tps(x[233]) < tol
  @test norm_tps(x[234]) < tol
  @test norm_tps(x[235]) < tol
  @test norm_tps(x[236]) < tol
  @test norm_tps(x[237]) < tol
  @test norm_tps(x[238]) < tol
  @test norm_tps(x[239]) < tol
  @test norm_tps(x[240]) < tol
  @test norm_tps(x[241]) < tol
  @test norm_tps(x[242]) < tol
  @test norm_tps(x[243]) < tol
  @test norm_tps(x[244]) < tol
  @test norm_tps(x[245]) < tol
  @test norm_tps(x[246]) < tol
  @test norm_tps(x[247]) < tol
  @test norm_tps(x[248]) < tol
end

@testset "@FastTPSA: Type stability, temporaries with tasks, errors, aliases" begin
  include("fast_type_stable.jl")
  @test_opt fast_type_stable_test()
  d = Descriptor(4, 3)
  x = vars(d)
  # Each task has its own temporaries, also if it yields (and so may change thread) holding some:
  # in @FastTPSA leaves are evaluated first, so here with the operations of the TPS branch
  g(y) = (yield(); 2*y)
  ref = sin(x[1])*g(x[2]) + cos(x[3])*g(x[4])/(2 + x[1])
  ok = fill(false, 50)
  @sync for i in 1:50
    Threads.@spawn begin
      ok[i] = all(1:10) do j
        local t, u
        t = TI.fast(sin, x[1])
        t = TI.fast(*, t, (yield(); 2*x[2]))
        u = TI.fast(/, TI.fast(*, TI.fast(cos, x[3]), (yield(); 2*x[4])), TI.fast(+, 2, x[1]))
        TI.fast_result(TI.fast(+, t, u)) == ref && (@FastTPSA sin(x[1])*g(x[2]) + cos(x[3])*g(x[4])/(2 + x[1])) == ref
      end && GTPSA.checktemps(d)
    end
  end
  @test all(ok)
  # An error of the C library: the temporaries are given back
  f = sin(x[1])*exp(x[2]) + x[3]^2
  @test_throws GTPSA.GTPSAError @FastTPSA sin(x[1]) + 1/x[2]
  @test GTPSA.checktemps(d)
  @test (@FastTPSA sin(x[1])*exp(x[2]) + x[3]^2) == f
  for a in (x[1], 2.0), b in (x[2], 3.0)
    a isa TPS || b isa TPS || continue
    @test (@FastTPSA complex(a, b)) == a + im*b
  end
  # @FastGTPSA and @FastGTPSA! are aliases
  @test (@FastGTPSA sin(x[1])*exp(x[2]) + x[3]^2) == f
  ta = zero(f); @FastGTPSA! ta = sin(x[1])*exp(x[2]) + x[3]^2
  @test ta == f
  # Broadcasting is left as written
  y = [x[1], x[2]]
  @test (@FastTPSA y .* 2 .+ sin.(y)) == y .* 2 .+ sin.(y)
end
