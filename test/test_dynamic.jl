@testset "Dynamic: Arithmetic operators" begin
  d = Descriptor(1, 5)
  t = TPS64(d)
  ct = ComplexTPS64(t)

  # Basics
  @test isequal(t , 0)
  @test isequal(0 , t)
  @test isequal(ct , 0)
  @test isequal(0 , ct)
  @test isequal(ct , t)
  @test isequal(t , ct)
  @test !(t === ct)
  @test isequal(t , zero(t))
  @test isequal(ct , zero(ct))
  @test t == 0
  @test 0 == t
  @test ct == 0
  @test 0 == ct
  @test t == ct
  @test ct == t
  @test t == zero(t)
  @test ct == zero(t)

  # Set scalar part so both TPSs are 1
  t[0] = 1
  ct[0] = 1

  @test isequal(t, 1)
  @test isequal(1, t)
  @test isequal(ct, 1)
  @test isequal(1, ct)
  @test t == 1
  @test 1 == t
  @test ct == 1
  @test 1 == ct

  # Check +, - unary functions and real, imag
  @test isequal(t, +t)
  @test t == +t
  @test (t === +t)
  @test isequal(-1, -t)
  @test -1 == -t
  @test !(t === -t)

  @test isequal(ct, +ct)
  @test ct == +ct
  @test (ct === +ct)
  @test isequal(-1, -ct)
  @test -t == -ct
  @test !(ct === -ct)

  @test isequal(t, real(t))
  @test isequal(real(t), ct)
  @test isequal(ct, real(ct))
  @test isequal(real(ct),1)
  @test isequal(imag(t), imag(ct))
  @test isequal(imag(ct), 0)
  @test !isequal(t,im) && !isequal(im, ct)
  @test t == real(t)
  @test real(t) == ct
  @test ct == real(ct)
  @test real(ct) == 1
  @test imag(t) == imag(ct)
  @test imag(ct) == 0
  @test t != im && ct != im

  @test ct == t
  @test t == ct
  @test ct+im != t
  @test t != ct+im
  @test ct+im == t+im
  @test t+im == ct+im
  
  # Set ct = im
  ct[0] = im
  @test isequal(ct, im)
  @test isequal(im, ct)
  @test isequal(real(ct), 0)
  @test isequal(imag(ct), t)
  @test isequal(t, 1)


  t1 = t
  t1[0] = 1
  t2 = zero(t1)
  t2[0] = 2
  t3 = zero(t1)
  t3[0] = 3

  @test t1 == 1
  @test 1 == t1
  @test t1 != 2
  @test 2 != t1
  @test t1 != t2
  @test t2 == 2
  @test 2 == t2
  @test t3 == t2+t1
  @test t2 < t3
  @test t2 < 3
  @test t2 <= t3
  @test t2 <= 3
  @test t2+t1 <= t3
  @test 3 <= t3

  @test !(t2 > t3)
  @test !(t2 > 3)
  @test !(t2 >= t3)
  @test !(t2 >= 3)

  @test t3 > t2
  @test t3 > 2
  @test t3 >= t2
  @test t3 >= 2
  @test t3 >= t1+t2
  @test t3 >= 3

  @test !(t3 < t2)
  @test !(t3 < 2)
  @test !(t3 <= t2)
  @test !(t3 <= 2)

  ct1 = ct
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im

  tol = 1e-14
  # Now do operators
  # Test definition of 1-norm:
  tn = zero(t1)
  tn[0] = 1; tn[[1]] = 2; tn[[2]] = 3; tn[[3]] = 4; tn[[4]] = 5; tn[[5]] = 6
  tcn = zero(ct1)
  tcn[0] = 1+1im; tcn[[1]] = 2+2im; tcn[[2]] = 3+3im; tcn[[3]] = 4+4im; tcn[[4]] = 5+5im; tcn[[5]] = 6+6im

  @test normTPS(tn) == sum([i for i in 1:6])
  @test normTPS(tcn) == sum([abs(i+i*im) for i in 1:6])

  # TPS:
  @test normTPS(t1 + t2 - t3) < tol
  @test normTPS(t2 + t1 - t3) < tol
  @test normTPS(t1 + 2 - t3) < tol
  @test normTPS(2 + t1 - t3) < tol
  @test normTPS(t3 - t2 - t1) < tol
  @test normTPS(t2 - t3 - -t1) < tol
  @test normTPS(t3 - 2 - t1) < tol
  @test normTPS(2 - t3 - -t1) < tol
  @test normTPS(t2 * t3 - 6) < tol
  @test normTPS(t3 * t2 - 6) < tol
  @test normTPS(t2 * 5 - 10) < tol
  @test normTPS(5 * t2 - 10 * t1) < tol
  @test normTPS(t1 / t2 - 1/2) < tol
  @test normTPS(t2 / t1 - 2) < tol
  @test normTPS(1 / t2 - 1/2) < tol
  @test normTPS(t2 / 3 - 2/3) < tol
  @test normTPS(t2 / t2 - t1) < tol
  @test normTPS(t2 / t2 - 1) < tol
  @test normTPS(t2 ^ t3 - 8) < tol
  @test normTPS(t3 ^ t2 - 9) < tol
  @test normTPS(t2 ^ 3 - 8) < tol
  @test normTPS(t2 ^ (1/2) - sqrt(2)) < tol
  @test normTPS(t2 ^ (1/2) - sqrt(t2)) < tol
  @test normTPS(2 ^ t3 - 8) < tol
  @test normTPS(inv(t3) - 1/t3) < tol
  @test normTPS(inv(t3) - 1/3) < tol

  # ComplexTPS64:
  @test normTPS(ct1 + ct2 - ct3) < tol
  @test normTPS(ct2 + ct1 - ct3) < tol
  @test normTPS(ct1 + (2+2im) - ct3) < tol
  @test normTPS((2+2im) + ct1 - ct3) < tol
  @test normTPS(ct3 - ct2 - ct1) < tol
  @test normTPS(ct2 - ct3 - -ct1) < tol
  @test normTPS(ct3 - (2+2im) - ct1) < tol
  @test normTPS((2+2im) - ct3 - -ct1) < tol
  @test normTPS(ct2 * ct3 - (2+2im)*(3+3im)) < tol
  @test normTPS(ct3 * ct2 - (2+2im)*(3+3im)) < tol
  @test normTPS(ct2 * 5 - (10+10im)) < tol
  @test normTPS(5 * ct2 - (10 * ct1)) < tol
  @test normTPS(ct1 / ct2 - (1+im)/(2+2im)) < tol
  @test normTPS(ct2 / ct1 - 2) < tol
  @test normTPS(1 / ct2 - 1/(2+2im)) < tol
  @test normTPS(ct2 / 3 - (2+2im)/3) < tol
  @test normTPS(ct2 / ct2 - 1) < tol
  @test normTPS(ct2 ^ ct3 - (2+2im)^(3+3im)) < tol
  @test normTPS(ct3 ^ ct2 - (3+3im)^(2+2im)) < tol
  @test normTPS(ct2 ^ 3 - (2+2im)^3) < tol
  @test normTPS(ct2 ^ (1/2) - sqrt(2+2im)) < tol
  @test normTPS(ct2 ^ (1/2) - sqrt(ct2)) < tol
  @test normTPS(2 ^ ct3 - 2^(3+3im)) < tol
  @test normTPS(inv(ct3) - 1/ct3) < tol
  @test normTPS(inv(ct3) - 1/(3+3im)) < tol

  # Promotion of TPS to ComplexTPS64
  @test normTPS(t1 + ct2 - (1 + (2+2im))) < tol
  @test normTPS(ct2 + t1 - (1 + (2+2im))) < tol
  @test normTPS(t1 + (2+2im) - (1 + (2+2im))) < tol
  @test normTPS((2+2im) + t1 - (1 + (2+2im))) < tol
  @test normTPS(t3 - ct2 - (3 - (2+2im))) < tol
  @test normTPS(ct2 - t3 - ((2+2im) - 3)) < tol
  @test normTPS(t3 - (2+2im) - (3 - (2+2im))) < tol
  @test normTPS((2+2im) - t3 - ((2+2im) - 3)) < tol
  @test normTPS(t2 * ct3 - 2 * (3+3im)) < tol
  @test normTPS(ct3 * t2 - 2 * (3+3im)) < tol
  @test normTPS(t2 * (3+3im) - 2 * (3+3im)) < tol
  @test normTPS((3+3im) * t2 - 2 * (3+3im)) < tol
  @test normTPS(t2 / ct3 - 2/(3+3im)) < tol
  @test normTPS(ct3 / t2 - (3+3im)/2) < tol
  @test normTPS(t2 / (3+3im) - 2/(3+3im)) < tol
  @test normTPS((3+3im) / t2 - (3+3im)/2) < tol
  @test normTPS(t2 ^ ct3 - 2^(3+3im)) < tol
  @test normTPS(ct3 ^ t2 - (3+3im)^2) < tol
  @test normTPS(t2 ^ (3+3im) - 2^(3+3im)) < tol
  @test normTPS((3+3im)^t2 - (3+3im)^2) < tol
end

@testset "Dynamic: Functions: scalar TPSs vs. Julia scalars" begin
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


  @test normTPS(abs(-t) - abs(-v) ) < tol
  @test normTPS(sqrt(t) - sqrt(v)) < tol
  @test normTPS(exp(t) - exp(v)) < tol
  @test normTPS(log(t) - log(v)) < tol
  @test normTPS(sin(t) - sin(v)) < tol
  @test normTPS(cos(t) - cos(v)) < tol
  @test normTPS(tan(t) - tan(v)) < tol
  @test normTPS(csc(t) - csc(v)) < tol
  @test normTPS(sec(t) - sec(v)) < tol
  @test normTPS(cot(t) - cot(v)) < tol
  @test normTPS(sinc(t) - sinc(v)) < tol
  @test normTPS(sinh(t) - sinh(v)) < tol
  @test normTPS(cosh(t) - cosh(v)) < tol
  @test normTPS(tanh(t) - tanh(v)) < tol
  @test normTPS(csch(t) - csch(v)) < tol
  @test normTPS(sech(t) - sech(v)) < tol
  @test normTPS(coth(t) - coth(v)) < tol
  @test normTPS(asin(t) - asin(v)) < tol
  @test normTPS(acos(t) - acos(v)) < tol
  @test normTPS(atan(t) - atan(v)) < tol
  @test normTPS(acsc(1/t) - acsc(1/v)) < tol
  @test normTPS(asec(1/t) - asec(1/v)) < tol
  @test normTPS(acot(1/t) - acot(1/v)) < tol
  @test normTPS(asinh(t) - asinh(v)) < tol
  @test normTPS(acosh(1/t) - acosh(1/v)) < tol
  @test normTPS(atanh(t) - atanh(v)) < tol
  @test normTPS(acsch(1/t) - acsch(1/v)) < tol
  @test normTPS(asech(t) - asech(v)) < tol
  @test normTPS(acoth(1/t) - acoth(1/v)) < tol
  @test normTPS(asinc(t/pi) - asin(v)/(v)) < tol
  @test normTPS(asinhc(t/pi) - asinh(v)/(v)) < tol
  @test normTPS(zero(t) - zero(v)) < tol
  @test normTPS(real(t) - real(v)) < tol
  @test normTPS(imag(t) - imag(v)) < tol
  @test normTPS(conj(t) - conj(v)) < tol
  @test normTPS(sinhc(t/pi) - sinh(v)/v) < tol
  @test normTPS(erf(t) - erf(v)) < tol
  @test normTPS(erfc(t) - erfc(v)) < tol
  @test normTPS(-im*erf(t*im) - erfi(v)) < tol
  
  @test normTPS(atan(t3,t2) - atan(3,2)) < tol
  @test normTPS(atan(t3,2) - atan(3,2)) < tol
  @test normTPS(atan(3,t2) - atan(3,2)) < tol
  @test normTPS(atan(t3,-t2) - atan(3,-2)) < tol
  @test normTPS(atan(t3,-2) - atan(3,-2)) < tol
  @test normTPS(atan(3,-t2) - atan(3,-2)) < tol
  @test normTPS(atan(-t3,-t2) - atan(-3,-2)) < tol
  @test normTPS(atan(-t3,-2) - atan(-3,-2)) < tol
  @test normTPS(atan(-3,-t2) - atan(-3,-2)) < tol
  @test normTPS(atan(-t3,t2) - atan(-3,2)) < tol
  @test normTPS(atan(-t3,2) - atan(-3,2)) < tol
  @test normTPS(atan(-3,t2) - atan(-3,2)) < tol
  
  @test normTPS(hypot(t2,t3) - hypot(2,3)) < tol
  @test normTPS(hypot(2,t3) - hypot(2,3)) < tol
  @test normTPS(hypot(t2,3) - hypot(2,3)) < tol
  @test normTPS(hypot(t1,t2,t3) - hypot(1,2,3)) < tol
  @test normTPS(hypot(1, t2, t3) - hypot(1,2,3)) < tol
  @test normTPS(hypot(t1, 2, t3) - hypot(1,2,3)) < tol
  @test normTPS(hypot(t1, t2, 3) - hypot(1,2,3)) < tol
  @test normTPS(hypot(1, 2, t3) - hypot(1,2,3)) < tol
  @test normTPS(hypot(1, t2, 3) - hypot(1,2,3)) < tol
  @test normTPS(hypot(t1, 2, 3) - hypot(1,2,3)) < tol
  @test normTPS(angle(t2) - angle(2)) < tol
  @test normTPS(angle(-t2) - angle(-2)) < tol
  @test normTPS(complex(t3) - complex(3)) < tol
  @test normTPS(complex(t2,t3) - complex(2,3)) < tol
  @test normTPS(polar(t2) - (abs(2)+im*atan(0,2))) < tol
  @test normTPS(polar(-t1) - (abs(-1)+im*atan(0,-1))) < tol
  @test normTPS(rect(t2) - (2*cos(0) + im*2*sin(0))) < tol
  @test normTPS(rect(-t1) - (-1*cos(0) + im*-1*sin(0))) < tol
  

  v = 0.5+0.5im
  t = ComplexTPS64(t)
  t[0] = v
  ct1 = ComplexTPS64(t)
  ct1[0] = 1 + 1im
  ct2 = zero(ct1)
  ct2[0] = 2 + 2im
  ct3 = zero(ct1)
  ct3[0] = 3 + 3im
  @test normTPS(abs(-t) - abs(-v) ) < tol
  @test normTPS(sqrt(t) - sqrt(v)) < tol
  @test normTPS(exp(t) - exp(v)) < tol
  @test normTPS(log(t) - log(v)) < tol
  @test normTPS(sin(t) - sin(v)) < tol
  @test normTPS(cos(t) - cos(v)) < tol
  @test normTPS(tan(t) - tan(v)) < tol
  @test normTPS(csc(t) - csc(v)) < tol
  @test normTPS(sec(t) - sec(v)) < tol
  @test normTPS(cot(t) - cot(v)) < tol
  @test normTPS(sinc(t) - sinc(v)) < tol
  @test normTPS(sinh(t) - sinh(v)) < tol
  @test normTPS(cosh(t) - cosh(v)) < tol
  @test normTPS(tanh(t) - tanh(v)) < tol
  @test normTPS(csch(t) - csch(v)) < tol
  @test normTPS(sech(t) - sech(v)) < tol
  @test normTPS(coth(t) - coth(v)) < tol

  @test normTPS(asin(t) - asin(v)) < tol
  @test normTPS(acos(t) - acos(v)) < tol
  @test normTPS(atan(t) - atan(v)) < tol
  @test normTPS(acsc(t) - acsc(v)) < tol
  @test normTPS(asec(t) - asec(v)) < tol
  @test normTPS(acot(t) - acot(v)) < tol
  @test normTPS(asinh(t) - asinh(v)) < tol
  @test normTPS(acosh(t) - acosh(v)) < tol
  @test normTPS(atanh(t) - atanh(v)) < tol
  @test normTPS(acsch(t) - acsch(v)) < tol
  @test normTPS(asech(t) - asech(v)) < tol
  @test normTPS(acoth(t) - acoth(v)) < tol
  @test normTPS(asinc(t/pi) - asin(v)/v) < tol
  @test normTPS(asinhc(t/pi) - asinh(v)/v) < tol

  @test normTPS(zero(t) - zero(v)) < tol
  @test normTPS(real(t) - real(v)) < tol
  @test normTPS(imag(t) - imag(v)) < tol
  @test normTPS(conj(t) - conj(v)) < tol
  @test normTPS(sinhc(t/pi) - sinh(v)/v) < tol
  @test normTPS(erf(t) - erf(v)) < tol
  @test normTPS(erfc(t) - erfc(v)) < tol
  @test normTPS(-im*erf(t*im) - erfi(v)) < tol
  @test normTPS(hypot(ct2,ct3) - hypot(2+2im,3+3im)) < tol
  @test normTPS(hypot(2+2im,ct3) - hypot(2+2im,3+3im)) < tol
  @test normTPS(hypot(ct2,3+3im) - hypot(2+2im,3+3im)) < tol
  @test normTPS(hypot(ct1,ct2,ct3) - hypot(1+1im,2+2im,3+3im)) < tol
  @test normTPS(hypot(1+1im, ct2, ct3) - hypot(1+1im,2+2im,3+3im)) < tol
  @test normTPS(hypot(ct1, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)) < tol
  @test normTPS(hypot(ct1, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)) < tol
  @test normTPS(hypot(1+1im, 2+2im, ct3) - hypot(1+1im,2+2im,3+3im)) < tol
  @test normTPS(hypot(1+1im, ct2, 3+3im) - hypot(1+1im,2+2im,3+3im)) < tol
  @test normTPS(hypot(ct1, 2+2im, 3+3im) - hypot(1+1im,2+2im,3+3im)) < tol
  
  @test normTPS(angle(t2+im*t3) - angle(2+3im)) < tol
  @test normTPS(angle(t2-im*t3) - angle(2-3im)) < tol
  @test normTPS(angle(-t2-im*t3) - angle(-2-3im)) < tol
  @test normTPS(angle(-t2+im*t3) - angle(-2+3im)) < tol
  @test normTPS(angle(ct2) - angle(2+2im)) < tol
  @test normTPS(angle(-ct2) - angle(-2-2im)) < tol
  @test normTPS(complex(ct3) - complex(3+3im)) < tol
  @test normTPS(polar(ct2) - (abs(2+2im)+im*angle(2+2im))) < tol
  @test normTPS(polar(-ct1) - (abs(-1-im)+im*angle(-1-im))) < tol
  @test normTPS(rect(ct2) - (2*cos(2) + im*2*sin(2))) < tol
  @test normTPS(rect(-ct1) - (-1*cos(-1) + im*-1*sin(-1))) < tol
  
  # Hypot, mixing TPS with ComplexTPS64
  @test normTPS(hypot(ct1, ct2, t3) - hypot(1+1im,2+2im,3)) < tol
  @test normTPS(hypot(ct1, t2, ct3) - hypot(1+1im,2,3+3im)) < tol
  @test normTPS(hypot(t1, ct2, ct3) - hypot(1,2+2im,3+3im)) < tol
  @test normTPS(hypot(ct1, t2, t3) - hypot(1+1im,2,3)) < tol
  @test normTPS(hypot(t1, ct2, t3) - hypot(1,2+2im,3)) < tol
  @test normTPS(hypot(t1, t2, ct3) - hypot(1,2,3+3im)) < tol
  @test normTPS(hypot(ct1,t2,3+3im) - hypot(1+1im,2,3+3im)) < tol
  @test normTPS(hypot(t1, ct2, 3+3im) - hypot(1,2+2im,3+3im)) < tol
  @test normTPS(hypot(ct1,2+2im,t3) - hypot(1+1im,2+2im,3)) < tol
  @test normTPS(hypot(t1,2+2im,ct3) - hypot(1,2+2im,3+3im)) < tol
  @test normTPS(hypot(1+1im,ct2,t3) - hypot(1+1im,2+2im,3)) < tol
  @test normTPS(hypot(1+1im, t2, ct3) - hypot(1+1im,2,3+3im)) < tol
  @test normTPS(hypot(t1,t2,3+3im) - hypot(1,2,3+3im)) < tol
  @test normTPS(hypot(t1,2+2im,t3) - hypot(1,2+2im,3)) < tol
  @test normTPS(hypot(1+1im,t2,t3) - hypot(1+1im,2,3)) < tol
  @test normTPS(hypot(t1,2,3+3im) - hypot(1,2,3+3im)) < tol
  @test normTPS(hypot(1,t2,3+3im) - hypot(1,2,3+3im)) < tol
  @test normTPS(hypot(1+1im,2,t3) - hypot(1+1im,2,3)) < tol
end

@testset "Dynamic: Functions: identities, using TPSs" begin
  d = Descriptor(1, 5)
  t = TPS64(d)
  t[0] = 0.5; t[[1]] = 2; t[[2]] = 3; t[[3]] = 4; t[[4]] = 5; t[[5]] = 6

  tol = 1e-10

  @test normTPS(sin(t)^2+cos(t)^2 - 1) < tol
  @test normTPS(1/sin(t) - csc(t)) < tol
  @test normTPS(1/cos(t) - sec(t)) < tol
  @test normTPS(1/tan(t) - cot(t)) < tol
  @test normTPS(sin(t)/cos(t) - tan(t)) < tol
  @test normTPS(cos(2*t) - cos(t)^2 + sin(t)^2) < tol
  @test normTPS(sec(t)^2 - 1 - tan(t)^2) < tol
  @test normTPS(sin(t/2) - sqrt((1-cos(t))/2)) < tol
  @test normTPS(cos(t/2) - sqrt((1+cos(t))/2)) < tol
  @test normTPS(sqrt(t^2) - abs(t)) < tol
  @test normTPS(csc(t)^2 - cot(t)^2 - 1) < tol
  @test normTPS(exp(log(t)) - t) < tol
  @test normTPS(log(exp(t)) - t) < tol
  @test normTPS(log(exp(t)) - exp(log(t))) < tol
  @test normTPS(log(t^2) - 2*log(t)) < tol
  @test normTPS(5*log(t) - log(t^5)) < tol
  @test normTPS(t*log(5) - log(5^t)) < tol
  @test normTPS(sinc(t) - sin(pi*t)/(pi*t)) < tol
  @test normTPS(sinhc(t/pi) - sinh(t)/t) < tol
  @test normTPS(exp(im*t) - cos(t) - im*sin(t)) < tol
  @test normTPS(real(exp(im*t)) - cos(t)) < tol
  @test normTPS(imag(exp(im*t)) - sin(t)) < tol
  @test normTPS(sinh(t) - (exp(t) - exp(-t))/2) < tol
  @test normTPS(cosh(t) - (exp(t) + exp(-t))/2) < tol
  @test normTPS(tanh(t) - sinh(t)/cosh(t)) < tol
  @test normTPS(csch(t) - 1/sinh(t)) < tol
  @test normTPS(sech(t) - 1/cosh(t)) < tol
  @test normTPS(coth(t) - cosh(t)/sinh(t)) < tol
  @test normTPS(coth(t) - 1/tanh(t)) < tol
  @test normTPS(cosh(t)^2 - sinh(t)^2 - 1) < tol
  @test normTPS(1 - tanh(t)^2 - sech(t)^2) < tol
  @test normTPS(coth(t)^2 - 1 - csch(t)^2) < tol
  @test normTPS(asin(sin(t)) - t) < tol
  @test normTPS(acos(cos(t)) - t) < tol
  @test normTPS(atan(tan(t)) - t) < tol
  @test normTPS(acsc(1/t) - asin(t)) < tol
  @test normTPS(asec(1/t) - acos(t)) < tol
  @test normTPS(acot(1/t) - atan(t)) < tol
  @test normTPS(asinh(sinh(t)) - t) < tol
  @test normTPS(acosh(cosh(t)) - t) < tol
  @test normTPS(atanh(tanh(t)) - t) < tol
  @test normTPS(acsch(t) - asinh(1/t)) < tol
  @test normTPS(asech(t) - acosh(1/t)) < tol
  @test normTPS(acoth(1/t) - atanh(t)) < tol
  @test normTPS(asinc(t/pi) - asin(t)/t) < tol
  @test normTPS(asinhc(t/pi) - asinh(t)/t) < tol
  @test normTPS(erfc(t) - 1 + erf(t)) < tol
  @test normTPS(erf(-t) + erf(t)) < tol
  @test normTPS(angle(t)) < tol
  @test normTPS(complex(t) - t) < tol
  @test normTPS(complex(t,t) - (t+im*t)) < tol

  s, c = sincos(t)
  @test normTPS(s - sin(t)) < tol
  @test normTPS(c - cos(t)) < tol
  
  sh, ch = sinhcosh(t)
  @test normTPS(sh - sinh(t)) < tol
  @test normTPS(ch - cosh(t)) < tol
  
  sq, cq = sincosq(t)
  @test normTPS(sq - sincu(sqrt(t))) < tol
  @test normTPS(cq - cos(sqrt(t))) < tol

  shq, chq = sinhcoshq(t)
  @test normTPS(shq - sinhcu(sqrt(t))) < tol
  @test normTPS(chq - cosh(sqrt(t))) < tol

  smq, cmq = sincosmq(t)
  @test normTPS(smq - (sincu(sqrt(t))-1)/t) < tol
  @test normTPS(cmq - (cos(sqrt(t))-1)/t) < tol

  shmq, chmq = sinhcoshmq(t)
  @test normTPS(shmq - (sinhcu(sqrt(t))-1)/t) < tol
  @test normTPS(chmq - (cosh(sqrt(t))-1)/t) < tol

  t = ComplexTPS64(t)
  t[0] = 0.5+0.5im; t[[1]] = 2+2im; t[[2]] = 3+3im; t[[3]] = 4+4im; t[[4]] = 5+5im; t[[5]] = 6+6im
  @test normTPS(sin(t)^2+cos(t)^2 - 1) < tol
  @test normTPS(1/sin(t) - csc(t)) < tol
  @test normTPS(1/cos(t) - sec(t)) < tol
  @test normTPS(1/tan(t) - cot(t)) < tol
  @test normTPS(sin(t)/cos(t) - tan(t)) < tol
  @test normTPS(cos(2*t) - cos(t)^2 + sin(t)^2) < tol
  @test normTPS(sec(t)^2 - 1 - tan(t)^2) < tol
  @test normTPS(sin(t/2) - sqrt((1-cos(t))/2)) < tol
  @test normTPS(cos(t/2) - sqrt((1+cos(t))/2)) < tol
  @test normTPS(sqrt(t^2) - t) < tol
  @test normTPS(csc(t)^2 - cot(t)^2 - 1) < tol
  @test normTPS(exp(log(t)) - t) < tol
  @test normTPS(log(exp(t)) - t) < tol
  @test normTPS(log(exp(t)) - exp(log(t))) < tol
  @test normTPS(log(t^2) - 2*log(t)) < tol
  @test normTPS(5*log(t) - log(t^5) - 2*pi*im) < tol
  @test normTPS(t*log(5) - log(5^t)) < tol
  @test normTPS(sinc(t/pi) - sin(t)/t) < tol
  @test normTPS(sinhc(t/pi) - sinh(t)/t) < tol
  @test normTPS(exp(im*t) - cos(t) - im*sin(t)) < tol
  @test normTPS(sinh(t) - (exp(t) - exp(-t))/2) < tol
  @test normTPS(cosh(t) - (exp(t) + exp(-t))/2) < tol
  @test normTPS(tanh(t) - sinh(t)/cosh(t)) < tol
  @test normTPS(csch(t) - 1/sinh(t)) < tol
  @test normTPS(sech(t) - 1/cosh(t)) < tol
  @test normTPS(coth(t) - cosh(t)/sinh(t)) < tol
  @test normTPS(coth(t) - 1/tanh(t)) < tol
  @test normTPS(cosh(t)^2 - sinh(t)^2 - 1) < tol
  @test normTPS(1 - tanh(t)^2 - sech(t)^2) < tol
  @test normTPS(coth(t)^2 - 1 - csch(t)^2) < tol
  
  @test normTPS(asin(sin(t)) - t) < tol
  @test normTPS(acos(cos(t)) - t) < tol
  @test normTPS(atan(tan(t)) - t) < tol
  @test normTPS(acsc(t) - asin(1/t)) < tol
  @test normTPS(asec(t) - acos(1/t)) < tol
  @test normTPS(acot(t) - atan(1/t)) < tol
  @test normTPS(asinh(sinh(t)) - t) < tol
  @test normTPS(acosh(cosh(t)) - t) < tol
  @test normTPS(atanh(tanh(t)) - t) < tol
  @test normTPS(acsch(t) - asinh(1/t)) < tol
  @test normTPS(asech(t) - acosh(1/t)) < tol
  @test normTPS(acoth(t) - atanh(1/t)) < tol
  @test normTPS(asinc(t/pi) - asin(t)/t) < tol
  @test normTPS(asinhc(t/pi) - asinh(t)/t) < tol
  
  @test normTPS(erfc(t) - 1 + erf(t)) < tol
  @test normTPS(erf(-t) + erf(t)) < tol
  @test normTPS(angle(t) - atan(imag(t),real(t))) < tol
  @test normTPS(complex(t) - t) < tol

  s, c = sincos(t)
  @test normTPS(s - sin(t)) < tol
  @test normTPS(c - cos(t)) < tol
  
  sh, ch = sinhcosh(t)
  @test normTPS(sh - sinh(t)) < tol
  @test normTPS(ch - cosh(t)) < tol
  
  sq, cq = sincosq(t)
  @test normTPS(sq - sincu(sqrt(t))) < tol
  @test normTPS(cq - cos(sqrt(t))) < tol

  shq, chq = sinhcoshq(t)
  @test normTPS(shq - sinhcu(sqrt(t))) < tol
  @test normTPS(chq - cosh(sqrt(t))) < tol

  smq, cmq = sincosmq(t)
  @test normTPS(smq - (sincu(sqrt(t))-1)/t) < tol
  @test normTPS(cmq - (cos(sqrt(t))-1)/t) < tol

  shmq, chmq = sinhcoshmq(t)
  @test normTPS(shmq - (sinhcu(sqrt(t))-1)/t) < tol
  @test normTPS(chmq - (cosh(sqrt(t))-1)/t) < tol
end

@testset "Dynamic: Indexing" begin
  d = Descriptor(3, 10; np=2, po=10, ko=10, to=10)
  v = vars(d)
  p = prms(d)
  tol = 1e-18

  f = sin(v[1])
  @test abs(f[[0]] - 0) < tol
  @test abs(f[[1]] - 1) < tol
  @test abs(f[[2]] - 0) < tol
  @test abs(f[[3]] - -1/factorial(3)) < tol
  @test abs(f[[4]] - 0) < tol
  @test abs(f[[5]] - 1/factorial(5)) < tol
  @test abs(f[[6]] - 0) < tol
  @test abs(f[[7]] - -1/factorial(7)) < tol
  @test abs(f[[8]] - 0) < tol
  @test abs(f[[9]] - 1/factorial(9)) < tol
  @test abs(f[[10]] - 0) < tol

  @test abs(f[1=>1] - f[[1]]) < tol
  @test abs(f[1=>2] - f[[2]]) < tol
  @test abs(f[1=>3] - f[[3]]) < tol
  @test abs(f[1=>4] - f[[4]]) < tol
  @test abs(f[1=>5] - f[[5]]) < tol
  @test abs(f[1=>6] - f[[6]]) < tol
  @test abs(f[1=>7] - f[[7]]) < tol
  @test abs(f[1=>8] - f[[8]]) < tol
  @test abs(f[1=>9] - f[[9]]) < tol
  @test abs(f[1=>10] - f[[10]]) < tol

  fc = complex(f)
  @test abs(fc[[0]] - 0) < tol
  @test abs(fc[[1]] - 1) < tol
  @test abs(fc[[2]] - 0) < tol
  @test abs(fc[[3]] - -1/factorial(3)) < tol
  @test abs(fc[[4]] - 0) < tol
  @test abs(fc[[5]] - 1/factorial(5)) < tol
  @test abs(fc[[6]] - 0) < tol
  @test abs(fc[[7]] - -1/factorial(7)) < tol
  @test abs(fc[[8]] - 0) < tol
  @test abs(fc[[9]] - 1/factorial(9)) < tol
  @test abs(fc[[10]] - 0) < tol

  @test abs(fc[1=>1] - f[[1]]) < tol
  @test abs(fc[1=>2] - f[[2]]) < tol
  @test abs(fc[1=>3] - f[[3]]) < tol
  @test abs(fc[1=>4] - f[[4]]) < tol
  @test abs(fc[1=>5] - f[[5]]) < tol
  @test abs(fc[1=>6] - f[[6]]) < tol
  @test abs(fc[1=>7] - f[[7]]) < tol
  @test abs(fc[1=>8] - f[[8]]) < tol
  @test abs(fc[1=>9] - f[[9]]) < tol
  @test abs(fc[1=>10] - f[[10]]) < tol

  f2 = sin(v[1]) + cos(v[2])
  @test abs(f2[[0]] - 1) < tol
  @test abs(f2[[1]] - 1) < tol
  @test abs(f2[[2]] - 0) < tol
  @test abs(f2[[3]] - -1/factorial(3)) < tol
  @test abs(f2[[4]] - 0) < tol
  @test abs(f2[[5]] - 1/factorial(5)) < tol
  @test abs(f2[[6]] - 0) < tol
  @test abs(f2[[7]] - -1/factorial(7)) < tol
  @test abs(f2[[8]] - 0) < tol
  @test abs(f2[[9]] - 1/factorial(9)) < tol
  @test abs(f2[[10]] - 0) < tol

  @test abs(f2[[0,0]] - 1) < tol
  @test abs(f2[[0,1]] - 0) < tol
  @test abs(f2[[0,2]] - -1/factorial(2)) < tol
  @test abs(f2[[0,3]] - 0) < tol
  @test abs(f2[[0,4]] - 1/factorial(4)) < tol
  @test abs(f2[[0,5]] - 0) < tol
  @test abs(f2[[0,6]] - -1/factorial(6)) < tol
  @test abs(f2[[0,7]] - 0) < tol
  @test abs(f2[[0,8]] - 1/factorial(8)) < tol
  @test abs(f2[[0,9]] - 0) < tol
  @test abs(f2[[0,10]] - -1/factorial(10)) < tol

  @test abs(f2[1=>1] - f2[[1]]) < tol
  @test abs(f2[1=>2] - f2[[2]]) < tol
  @test abs(f2[1=>3] - f2[[3]]) < tol
  @test abs(f2[1=>4] - f2[[4]]) < tol
  @test abs(f2[1=>5] - f2[[5]]) < tol
  @test abs(f2[1=>6] - f2[[6]]) < tol
  @test abs(f2[1=>7] - f2[[7]]) < tol
  @test abs(f2[1=>8] - f2[[8]]) < tol
  @test abs(f2[1=>9] - f2[[9]]) < tol
  @test abs(f2[1=>10] - f2[[10]]) < tol

  @test abs(f2[2=>1] - f2[[0,1]]) < tol
  @test abs(f2[2=>2] - f2[[0,2]]) < tol
  @test abs(f2[2=>3] - f2[[0,3]]) < tol
  @test abs(f2[2=>4] - f2[[0,4]]) < tol
  @test abs(f2[2=>5] - f2[[0,5]]) < tol
  @test abs(f2[2=>6] - f2[[0,6]]) < tol
  @test abs(f2[2=>7] - f2[[0,7]]) < tol
  @test abs(f2[2=>8] - f2[[0,8]]) < tol
  @test abs(f2[2=>9] - f2[[0,9]]) < tol
  @test abs(f2[2=>10] - f2[[0,10]]) < tol

  f2c = complex(sin(v[1]) + cos(v[2]))
  @test abs(f2c[[0]] - 1) < tol
  @test abs(f2c[[1]] - 1) < tol
  @test abs(f2c[[2]] - 0) < tol
  @test abs(f2c[[3]] - -1/factorial(3)) < tol
  @test abs(f2c[[4]] - 0) < tol
  @test abs(f2c[[5]] - 1/factorial(5)) < tol
  @test abs(f2c[[6]] - 0) < tol
  @test abs(f2c[[7]] - -1/factorial(7)) < tol
  @test abs(f2c[[8]] - 0) < tol
  @test abs(f2c[[9]] - 1/factorial(9)) < tol
  @test abs(f2c[[10]] - 0) < tol

  @test abs(f2c[[0,0]] - 1) < tol
  @test abs(f2c[[0,1]] - 0) < tol
  @test abs(f2c[[0,2]] - -1/factorial(2)) < tol
  @test abs(f2c[[0,3]] - 0) < tol
  @test abs(f2c[[0,4]] - 1/factorial(4)) < tol
  @test abs(f2c[[0,5]] - 0) < tol
  @test abs(f2c[[0,6]] - -1/factorial(6)) < tol
  @test abs(f2c[[0,7]] - 0) < tol
  @test abs(f2c[[0,8]] - 1/factorial(8)) < tol
  @test abs(f2c[[0,9]] - 0) < tol
  @test abs(f2c[[0,10]] - -1/factorial(10)) < tol

  @test abs(f2c[1=>1] - f2c[[1]]) < tol
  @test abs(f2c[1=>2] - f2c[[2]]) < tol
  @test abs(f2c[1=>3] - f2c[[3]]) < tol
  @test abs(f2c[1=>4] - f2c[[4]]) < tol
  @test abs(f2c[1=>5] - f2c[[5]]) < tol
  @test abs(f2c[1=>6] - f2c[[6]]) < tol
  @test abs(f2c[1=>7] - f2c[[7]]) < tol
  @test abs(f2c[1=>8] - f2c[[8]]) < tol
  @test abs(f2c[1=>9] - f2c[[9]]) < tol
  @test abs(f2c[1=>10] - f2c[[10]]) < tol

  @test abs(f2c[2=>1] - f2c[[0,1]]) < tol
  @test abs(f2c[2=>2] - f2c[[0,2]]) < tol
  @test abs(f2c[2=>3] - f2c[[0,3]]) < tol
  @test abs(f2c[2=>4] - f2c[[0,4]]) < tol
  @test abs(f2c[2=>5] - f2c[[0,5]]) < tol
  @test abs(f2c[2=>6] - f2c[[0,6]]) < tol
  @test abs(f2c[2=>7] - f2c[[0,7]]) < tol
  @test abs(f2c[2=>8] - f2c[[0,8]]) < tol
  @test abs(f2c[2=>9] - f2c[[0,9]]) < tol
  @test abs(f2c[2=>10] - f2c[[0,10]]) < tol

  f3 = sin(v[1]) + cos(v[2]) + exp(p[1])
  @test abs(f3[[0]] - 2) < tol
  @test abs(f3[[1]] - 1) < tol
  @test abs(f3[[2]] - 0) < tol
  @test abs(f3[[3]] - -1/factorial(3)) < tol
  @test abs(f3[[4]] - 0) < tol
  @test abs(f3[[5]] - 1/factorial(5)) < tol
  @test abs(f3[[6]] - 0) < tol
  @test abs(f3[[7]] - -1/factorial(7)) < tol
  @test abs(f3[[8]] - 0) < tol
  @test abs(f3[[9]] - 1/factorial(9)) < tol
  @test abs(f3[[10]] - 0) < tol

  @test abs(f3[[0,0]] - 2) < tol
  @test abs(f3[[0,1]] - 0) < tol
  @test abs(f3[[0,2]] - -1/factorial(2)) < tol
  @test abs(f3[[0,3]] - 0) < tol
  @test abs(f3[[0,4]] - 1/factorial(4)) < tol
  @test abs(f3[[0,5]] - 0) < tol
  @test abs(f3[[0,6]] - -1/factorial(6)) < tol
  @test abs(f3[[0,7]] - 0) < tol
  @test abs(f3[[0,8]] - 1/factorial(8)) < tol
  @test abs(f3[[0,9]] - 0) < tol
  @test abs(f3[[0,10]] - -1/factorial(10)) < tol

  @test abs(f3[[0,0,0,0]] - 2) < tol
  @test abs(f3[[0,0,0,1]] - 1/factorial(1)) < tol
  @test abs(f3[[0,0,0,2]] - 1/factorial(2)) < tol
  @test abs(f3[[0,0,0,3]] - 1/factorial(3)) < tol
  @test abs(f3[[0,0,0,4]] - 1/factorial(4)) < tol
  @test abs(f3[[0,0,0,5]] - 1/factorial(5)) < tol
  @test abs(f3[[0,0,0,6]] - 1/factorial(6)) < tol
  @test abs(f3[[0,0,0,7]] - 1/factorial(7)) < tol
  @test abs(f3[[0,0,0,8]] - 1/factorial(8)) < tol
  @test abs(f3[[0,0,0,9]] - 1/factorial(9)) < tol
  @test abs(f3[[0,0,0,10]] - 1/factorial(10)) < tol

  @test abs(f3[1=>1] - f3[[1]]) < tol
  @test abs(f3[1=>2] - f3[[2]]) < tol
  @test abs(f3[1=>3] - f3[[3]]) < tol
  @test abs(f3[1=>4] - f3[[4]]) < tol
  @test abs(f3[1=>5] - f3[[5]]) < tol
  @test abs(f3[1=>6] - f3[[6]]) < tol
  @test abs(f3[1=>7] - f3[[7]]) < tol
  @test abs(f3[1=>8] - f3[[8]]) < tol
  @test abs(f3[1=>9] - f3[[9]]) < tol
  @test abs(f3[1=>10] - f3[[10]]) < tol

  @test abs(f3[2=>1]- f3[[0,1]]) < tol
  @test abs(f3[2=>2]- f3[[0,2]]) < tol
  @test abs(f3[2=>3]- f3[[0,3]]) < tol
  @test abs(f3[2=>4]- f3[[0,4]]) < tol
  @test abs(f3[2=>5]- f3[[0,5]]) < tol
  @test abs(f3[2=>6]- f3[[0,6]]) < tol
  @test abs(f3[2=>7]- f3[[0,7]]) < tol
  @test abs(f3[2=>8]- f3[[0,8]]) < tol
  @test abs(f3[2=>9]- f3[[0,9]]) < tol
  @test abs(f3[2=>10]- f3[[0,10]]) < tol

  @test abs(f3[prms=1=>1] - f3[[0,0,0,1]]) < tol
  @test abs(f3[prms=1=>2] - f3[[0,0,0,2]]) < tol
  @test abs(f3[prms=1=>3] - f3[[0,0,0,3]]) < tol
  @test abs(f3[prms=1=>4] - f3[[0,0,0,4]]) < tol
  @test abs(f3[prms=1=>5] - f3[[0,0,0,5]]) < tol
  @test abs(f3[prms=1=>6] - f3[[0,0,0,6]]) < tol
  @test abs(f3[prms=1=>7] - f3[[0,0,0,7]]) < tol
  @test abs(f3[prms=1=>8] - f3[[0,0,0,8]]) < tol
  @test abs(f3[prms=1=>9] - f3[[0,0,0,9]]) < tol
  @test abs(f3[prms=1=>10] - f3[[0,0,0,10]]) < tol



end





@testset "Dynamic: Type stability" begin
  include("type_stable.jl")
  include("../benchmark/track.jl")
  @test_opt type_stable_test()
  @test_opt benchmark_GTPSA3()
  # Functions of arrays of TPSs (their pointers are checked): no runtime dispatch either
  d = Descriptor(3, 2)
  x = vars(Val(d))
  m1 = [x[1] + x[2]^2, x[2] + 2*x[1], x[3] + x[1]*x[3]]
  arrays_test(m, m1) = (GTPSA.pminv!(3, m1, 3, m, [1, 1, 0]); GTPSA.compose!(m, m1, m1);
                        GTPSA.inv!(m, m1); m)
  @test_opt arrays_test(zero.(m1), m1)
end



warmtemps(t, n=10) =
  (ts = [GTPSA.TempTPS{GTPSA.numtype(t)}(t) for i in 1:n]; foreach(GTPSA.rel_temp!, reverse(ts)))

# In a function: for a large block of top-level code, @allocations also counts allocations of
# Julia itself on Julia 1.13 (not on 1.10)



@testset "Dynamic: Taylor map benchmark against ForwardDiff" begin
  include("../benchmark/track.jl")
  map = benchmark_GTPSA2()
  jFD, hFD = benchmark_ForwardDiff2()
  tol = 1e-10
  
  h1FD = reshape(hFD,6,58,58)[1,:,:]
  h2FD = reshape(hFD,6,58,58)[2,:,:]
  h3FD = reshape(hFD,6,58,58)[3,:,:]
  h4FD = reshape(hFD,6,58,58)[4,:,:]
  h5FD = reshape(hFD,6,58,58)[5,:,:]
  h6FD = reshape(hFD,6,58,58)[6,:,:]

  j = GTPSA.jacobian(map,include_prms=true)
  h1 = GTPSA.hessian(map[1],include_prms=true)
  h2 = GTPSA.hessian(map[2],include_prms=true)
  h3 = GTPSA.hessian(map[3],include_prms=true)
  h4 = GTPSA.hessian(map[4],include_prms=true)
  h5 = GTPSA.hessian(map[5],include_prms=true)
  h6 = GTPSA.hessian(map[6],include_prms=true)


  @test all(abs.(j - jFD) .< tol)
  @test all(abs.(h1 - h1FD) .< tol)
  @test all(abs.(h2 - h2FD) .< tol)
  @test all(abs.(h3 - h3FD) .< tol)
  @test all(abs.(h4 - h4FD) .< tol)
  @test all(abs.(h5 - h5FD) .< tol)
  @test all(abs.(h6 - h6FD) .< tol)
end

@testset "Multiple descriptors" begin
  d2 = Descriptor(6, 2; np=2, po=1, to=2)
  d1 = Descriptor(6, 1; np=2, po=1, to=1)
  p = prms(d2)[1]
  p2 = TPS64(p)
  @test GTPSA.getdesc(p2) == GTPSA.getdesc(p)
end
@testset "Dynamic: Promotion of Union eltypes" begin
  T = TPS64{GTPSA.Dynamic}
  CT = ComplexTPS64{GTPSA.Dynamic}
  # e.g. the eltype of [1.0, tps]: component-wise, not complex
  @test promote_type(Union{Float64,T}, T) == T
  @test promote_type(T, Union{Float64,T}) == T
  @test promote_type(Union{Float64,Float32,T}, T) == T
  @test promote_type(Union{Float64,Int}, T) == T
  @test promote_type(Union{Float64,CT}, T) == CT
  @test promote_type(Union{Float64,ComplexF64}, T) == CT
  @test promote_type(ComplexF64, T) == CT
  # inferred, also for the TempTPS (the temporaries of TPSAInterface's @FastTPSA)
  TT = GTPSA.TempTPS{Float64,GTPSA.Dynamic}
  CTT = GTPSA.TempTPS{ComplexF64,GTPSA.Dynamic}
  @test @inferred(promote_type(Union{Float64,T}, T)) == T
  @test @inferred(promote_type(T, Union{Float64,Float32,T})) == T
  @test @inferred(promote_type(Union{Float64,CT}, T)) == CT
  @test @inferred(promote_type(Union{Float64,ComplexF64}, T)) == CT
  @test @inferred(promote_type(Union{Float32,ComplexF32}, TT)) == CTT
  @test @inferred(promote_type(Union{Float64,ComplexF64}, TT)) == CTT
  d = Descriptor(2, 2)
  x = vars(d)
  @test eltype(promote(1.0, x[1])) == T
  @test eltype([Union{Float64,T}[1.0, x[1]]; x[2]]) == T
end
@testset "Dynamic: Descriptor truncation orders" begin
  # Number of monomials (x1^a1 x2^a2 k1^b1 k2^b2) satisfying the rules of the docstring
  function nmonos(mo, po, ko, to, no)
    count(Iterators.product((0:n for n in no)...)) do m
      a, b = sum(m[1:2]), sum(m[3:4])
      a <= mo && b <= po && (count(>(0), m[3:4]) < 2 || b <= ko) && a+b <= to
    end
  end
  d = Descriptor(2, 3; np=2, po=2)
  ds = unsafe_load(d.desc)
  @test (ds.vo, ds.po, ds.ko, ds.mo) == (3, 2, 1, 5)
  @test (GTPSA.varsord(d), GTPSA.prmsord(d), GTPSA.totalord(d)) == (3, 2, 5)
  @test (GTPSA.varsord(TPS64(d)), GTPSA.totalord(TPS64{d}())) == (3, 5)
  @test GTPSA.numcoefs(TPS64(d)) == nmonos(3, 2, 1, 5, (3, 3, 2, 2))
  x = vars(d)
  k = prms(d)
  @test normTPS(k[1]*k[2]) == 0
  @test normTPS(k[1]^2) == 1
  @test normTPS(x[1]^3*k[2]^2) == 1
  @test normTPS(x[1]^3*k[1]*k[2]) == 0
  d = Descriptor(2, 3; np=2, po=2, ko=2, to=3)
  @test GTPSA.numcoefs(TPS64(d)) == nmonos(3, 2, 2, 3, (3, 3, 2, 2)) == 31
  @test normTPS(prms(d)[1]*prms(d)[2]) == 1
  d = Descriptor(2, 2; np=2, po=1, no=[1, 2, 3, 1])
  ds = unsafe_load(d.desc)
  @test (ds.vo, ds.po, ds.mo) == (2, 3, 5)
  @test GTPSA.numcoefs(TPS64(d)) == nmonos(2, 3, 1, 5, (1, 2, 3, 1))
  @test sprint(show, d) == "Descriptor(2, 2; np=2, po=3, ko=1, to=5, no=[1, 2, 3, 1])"
  @test sprint(show, Descriptor(2, 3; np=2, po=2, ko=2, to=3)) == "Descriptor(2, 3; np=2, po=2, ko=2, to=3)"
  # show is the call of the constructor that gives the same Descriptor
  for d1 in (Descriptor(4, 3), Descriptor(6, 2; np=2), Descriptor(6, 2; np=1, po=3), d,
             Descriptor(2, 2; np=3, po=3, ko=2, to=4), Descriptor(3, 3; no=[3, 1, 2]))
    @test eval(Meta.parse(sprint(show, d1))).desc == d1.desc
  end
  @test sprint(show, Descriptor(6, 2; np=2)) == "Descriptor(6, 2; np=2, po=1, ko=1, to=3)"
  # a vector of TPSs in a limited display of any height (no line of a TPS fits below 9 rows)
  v = vars(d)
  shown(r) = sprint(show, MIME"text/plain"(), [v[1] + v[2]^2, v[2]];
                    context=IOContext(devnull, :limit=>true, :displaysize=>(r, 80)))
  @test endswith(shown(5), "... (Output truncated)") && occursin("Output truncated", shown(10))
  @test all(r->shown(r) isa String, 1:30) && !occursin("truncated", shown(30))
  @test_throws ErrorException Descriptor(2, 3; np=1, to=2)
  @test_throws ErrorException Descriptor(2, 3; np=1, no=[1, 2])
  @test_throws ErrorException Descriptor(2, 3; np=1, no=[1, 0, 1])
end

@testset "Dynamic: TPS64, ComplexTPS64 constructors" begin
  d1 = Descriptor(2, 3)
  d2 = Descriptor(2, 4)
  @test TPS64 <: Real && !(ComplexTPS64 <: Real) && ComplexTPS64 <: Number
  @test TPS64(d1) isa TPS64{GTPSA.Dynamic} && GTPSA.getdesc(TPS64(d1)) == d1
  @test GTPSA.getdesc(TPS64()) == d2  # GTPSA.desc_current
  @test TPS64(2.5, d1)[0] == 2.5 && GTPSA.getdesc(TPS64(2.5, d1)) == d1
  @test ComplexTPS64(1im, d1)[0] == 1im
  x = vars(d1)
  t = x[1] + x[1]^3
  @test TPS64(t) == t && TPS64(t) !== t
  t2 = TPS64(t, d2)
  @test GTPSA.getdesc(t2) == d2 && t2[[3]] == 1
  @test ComplexTPS64(t) isa ComplexTPS64{GTPSA.Dynamic} && ComplexTPS64(t)[[3]] == 1
  s = TPS64{d1}(3.0)
  @test s isa TPS64{d1} && s[0] == 3
  @test TPS64(s) isa TPS64{d1} && ComplexTPS64(s) isa ComplexTPS64{d1}
  @test GTPSA.getdesc(TPS64{d2}(s)) == d2
  @test_throws ErrorException TPS64{d1}(d2)
  @test GTPSA.tpstype(Float64, d1) == TPS64{d1}
  @test GTPSA.tpstype(ComplexF64, GTPSA.Dynamic) == ComplexTPS64{GTPSA.Dynamic}
  @test typeof(zeros(TPS64, 2)) == Vector{TPS64{GTPSA.Dynamic}}
  # vars, prms, mono
  d = Descriptor(2, 2; np=1, po=1)
  @test typeof(vars(d)) == Vector{TPS64{GTPSA.Dynamic}}
  @test typeof(vars(Val(d))) == Vector{TPS64{d}}
  @test typeof(prms(Val(d))) == Vector{TPS64{d}}
  @test typeof(complex.(vars(Val(d)))) == Vector{ComplexTPS64{d}}
  @test vars() == vars(d) && prms() == prms(d)  # GTPSA.desc_current
  @test vars(d)[2][[0,1]] == 1 && length(vars(d)) == 2
  @test prms(d)[1][[0,0,1]] == 1 && length(prms(d)) == 1
  @test mono(d, [1,1]) == vars(d)[1]*vars(d)[2]
  @test mono(Val(d), 2) == vars(Val(d))[2] && mono(Val(d), 2) isa TPS64{d}
  @test mono(Val(d), prms=1=>1) == prms(Val(d))[1]
  @test mono(d, 1=>1, prms=1=>1) == vars(d)[1]*prms(d)[1]
  @test mono(d, prms=1=>1) == prms(d)[1] && mono(d, prms=1=>1) isa TPS64{GTPSA.Dynamic}
  @test mono(2) == mono(d, 2) && mono(prms=1=>1) == mono(d, prms=1=>1)  # GTPSA.desc_current
  @test GTPSA.getdesc(mono(d1, 1)) == d1 && GTPSA.getdesc(vars(d1)[1]) == d1
  for f in (vars, prms, x->mono(x, 1))
    @test_throws "Expected a `Descriptor`" f(Val(3))
  end
  @test mono(d) == 0 && mono(d) isa TPS64{GTPSA.Dynamic} && mono(Val(d)) == 0 && mono() == 0
  static(::Val{D}) where {D} = (vars(Val(D)), prms(Val(D)), mono(Val(D), 1), mono(Val(D), prms=1=>1))
  @test (@inferred static(Val(d))) isa Tuple{Vector{TPS64{d}},Vector{TPS64{d}},TPS64{d},TPS64{d}}
  # deriv without index is wrt the first variable
  @test deriv(x[1]*x[2]) == x[2]
  # changing the Descriptor of a non-zero TPS in place
  t3 = 5 + vars(d1)[2]
  setTPS!(t3, 1 + vars(d2)[1]^3, change=true)
  @test t3 == 1 + vars(d1)[1]^3
end

@testset "Dynamic: Changing the Descriptor" begin
  ds = (Descriptor(3, 4), Descriptor(3, 2), Descriptor(2, 4; np=1, po=2), Descriptor(5, 3), 
        Descriptor(2, 5), Descriptor(1, 2; np=4, po=1), Descriptor(3, 4; no=[1,4,2]))
  for T1 in (TPS64, ComplexTPS64), T in (TPS64, ComplexTPS64), d1 in ds, d in ds
    T1 == ComplexTPS64 && T == TPS64 && continue
    t1 = T1(d1)
    for i in 0:numcoefs(t1)-1
      i % 5 != 3 && (t1[i] = T1 == TPS64 ? randn() : randn(ComplexF64))
    end
    n1, n = GTPSA.numnn(d1), GTPSA.numnn(d)
    r = T(d)
    m = zeros(UInt8, n1)
    for i in 0:numcoefs(t1)-1
      GTPSA.mad_desc_mono!(d1.desc, Cint(i), Cint(n1), m, C_NULL)
      all(==(0), m[n+1:end]) || continue
      m1 = [m[1:min(n, n1)]; zeros(UInt8, max(n-n1, 0))]
      GTPSA.mad_desc_isvalidm(d.desc, Cint(n), m1) && (r[m1] = t1[i])
    end
    t = T(5, d)
    @test setTPS!(t, t1, change=true) === t && t == r
    @test T(t1, d) == r && GTPSA.getdesc(T(t1, d)) == d
    @test GTPSA.tpstype(GTPSA.numtype(T), d)(t1) == r
  end
end

@testset "Dynamic: complex, hypot of numbers and aliased TPSs" begin
  d = Descriptor(2, 3)
  x = vars(d)
  t = 2 + x[1] + x[1]*x[2]
  u = 3 - x[2] + x[1]^2
  for a in (1.5, 2, t), b in (2.5, 3, u)
    a isa TPS || b isa TPS || continue
    @test complex(a, b) == a + im*b
  end
  c = ComplexTPS64(d)
  for (kw, r) in (((tre=1.5,), 1.5), ((tim=2.5,), 2.5im), ((tre=t,), t), ((tim=u,), im*u), ((;), 0))
    copy!(c, t + im*u)
    GTPSA.complex!(c; kw...)
    @test c == r
  end
  # the output may be one of the arguments
  for args in ((t, u), (t, u, t), (t, u, 2.0), (t, 2.0), (complex(t, u), complex(u)), 
               (complex(t), complex(u, t), 2im))
    h = zero(args[1])
    GTPSA.hypot!(h, args...)
    @test h ≈ sqrt(sum(a->abs(a)^2, args))
    @test normTPS(h - sqrt(sum(a->abs(a)^2, args))) < 1e-13
    for i in 1:2
      args[i] isa TPS || continue
      t1 = copy(args[i])
      GTPSA.hypot!(t1, ntuple(j->j == i ? t1 : args[j], length(args))...)
      @test t1 == h
    end
  end
end

@testset "Dynamic: Monomial indices, slices and par" begin
  d = Descriptor(3, 4; np=2, po=2, ko=2, to=5)
  nn = 5
  monos = [(m = zeros(UInt8, nn); GTPSA.mad_desc_mono!(d.desc, Cint(i), Cint(nn), m, C_NULL); Int.(m))
           for i in 0:numcoefs(TPS64(d))-1]
  for T in (TPS64, ComplexTPS64)
    t = T(d)
    for i in 0:length(monos)-1
      i % 4 != 1 && (t[i] = T == TPS64 ? randn() : randn(ComplexF64))
    end
    # Coefficients: every way to specify a monomial
    for (i, m) in enumerate(monos)
      c = t[i-1]
      p = Tuple(j=>m[j] for j in 1:nn if m[j] > 0)
      pv = Tuple(j=>m[j] for j in 1:3 if m[j] > 0)
      pp = Tuple(j=>m[3+j] for j in 1:2 if m[3+j] > 0)
      n = something(findlast(>(0), m), 0)  # (trailing zeros can be left out)
      @test t[Tuple(m)] == t[m] == t[UInt8.(m)] == t[Any[m...]] == t[view(m, 1:nn)] == c
      @test t[Tuple(m[1:n])] == t[m[1:n]] == c
      isempty(p) && continue
      @test t[p...] == t[reverse(p)...] == t[pv..., prms=pp] == t[reverse(pv)..., prms=[reverse(pp)...]] == c
      @test t[m[1:3], prms=pp] == t[Tuple(m[1:3]), prms=pp] == c
      length(pp) == 1 && @test t[pv..., prms=first(pp)] == c
      @test mono(d, m) == mono(d, p...) == mono(d, pv..., prms=pp) == mono(d, i-1)
      t2 = zero(t); t2[m] = c; t3 = zero(t); t3[reverse(p)...] = c; t4 = zero(t); t4[pv..., prms=pp] = c
      @test t2 == t3 == t4 && t2[i-1] == c
      if sum(m) > 1
        @test deriv(t, m) == deriv(t, Tuple(m)) == deriv(t, p...) == deriv(t, pv..., prms=pp)
        @test deriv(t, m) == foldl((f, j)->deriv(f, j), [j for j in 1:nn for _ in 1:m[j]]; init=t) ||
              normTPS(deriv(t, m) - foldl(deriv, [j for j in 1:nn for _ in 1:m[j]]; init=t)) < 1e-12
      end
    end
    # Slices and par: the orders (: for any) and the same slice specified in every way
    reference(o, par) = (r = zero(t); for (i, m) in enumerate(monos)
      all(j->o[j] isa Colon || m[j] == o[j], 1:nn) || continue
      r[[par && !(o[j] isa Colon) ? 0 : m[j] for j in 1:nn]] = t[i-1]
    end; r)
    for (o, slices, pars) in (
        ((2,:,1,0,0), (t->t[(2,:,1)], t->t[[2,:,1]], t->t[1=>2, 2=>:, 3=>1], t->t[3=>1, 2=>:, 1=>2],
                       t->t[(2,:,1), prms=(1=>0, 2=>0)]),
                      (t->par(t, (2,:,1,0,0)), t->par(t, [2,:,1,0,0]), t->par(t, 1=>2, 3=>1, prms=(1=>0, 2=>0)))),
        ((2,:,1,:,:), (t->t[(2,:,1,:)], t->t[[2,:,1,:]], t->t[1=>2, 3=>1, :], t->t[:, 3=>1, 1=>2],
                       t->t[(2,:,1), prms=:], t->t[(2,:,1), prms=(1=>:, 2=>:)]),
                      (t->par(t, (2,:,1)), t->par(t, [2,:,1]), t->par(t, 1=>2, 3=>1), t->par(t, 1=>2, 3=>1, :))),
        ((:,:,1,:,:), (t->t[3,:], t->t[3=>1, :], t->t[(:,:,1,:)]), 
                      (t->par(t, 3), t->par(t, 3=>1), t->par(t, (:,:,1)))),
        ((:,:,:,1,:), (t->t[:, prms=1=>1], t->t[4,:], t->t[4=>1, :]), 
                      (t->par(t, prms=1=>1), t->par(t, 4))),
        ((0,1,0,:,:), (t->t[2=>1, prms=:], t->t[(0,1,0,:)], t->t[(0,1,0), prms=:]),
                      (t->par(t, (0,1,0)), t->par(t, [0,1,0,:]))),
        ((:,:,:,:,:), (t->t[:], t->t[(:,)], t->t[[:]], t->t[:, prms=:]), (t->par(t, :),)),
        ((2,1,0,1,:), (t->t[1=>2, 2=>1, prms=(1=>1, 2=>:)], t->t[(2,1,0), prms=[1=>1, 2=>:]]),
                      (t->par(t, (2,1,0), prms=1=>1),)),
        ((2,1,0,1,0), (t->t[(2,1,0,1,0,:)], t->t[[2,1,0,1,0,:]]), (t->par(t, (2,1,0,1,0,:)),)),
        ((4,4,4,:,:), (t->t[(4,4,4,:)],), (t->par(t, (4,4,4)),)))  # (no such terms)
      for f in slices
        @test f(t) == reference(o, false)
      end
      for f in pars
        @test f(t) == reference(o, true)
      end
    end
    r = t + 1
    @test GTPSA.slice!(r, t, 1=>2, :) === r && r == t[1=>2, :]
    @test GTPSA.slice!(r, t, 3, :) == t[3,:] && GTPSA.par!(r, t, 3) == par(t, 3)
    @test GTPSA.par!(r, t, (2,:,1), prms=1=>1) == par(t, (2,:,1), prms=1=>1)
    @test_throws ErrorException GTPSA.slice!(t, t, 3, :)
    @test_throws ErrorException GTPSA.slice!(T(Descriptor(5, 4)), t, 3, :)
    @test GTPSA.getdesc(r) == d
    # Type stability, and no allocations for coefficients
    for f in (t->t[3], t->t[(2,0,1)], t->t[3=>1, 1=>2], t->t[1=>2, prms=1=>1], t->t[[2,0,1]], 
              t->t[(2,:,1)], t->t[1=>2, :], t->t[3,:], t->par(t, 3), t->par(t, (2,:,1)), t->deriv(t, (1,1)))
      @test (@inferred f(t)) isa Union{GTPSA.numtype(t),T}
    end
    getcoefs(t, m) = t[3] + t[(2,0,1)] + t[3=>1, 1=>2] + t[3=>1, 2=>1, 1=>1] + t[1=>2, prms=1=>1] + t[m]
    setcoefs!(t, m) = (t[(2,0,1)] = 1; t[3=>1, 1=>2] = 2; t[m] = 3; nothing)
    m = UInt8[2,0,1]
    allocs(f::F, t, m) where {F} = (f(t, m); @allocated f(t, m))
    @test allocs(getcoefs, t, m) == 0 && allocs(setcoefs!, t, m) == 0
    # Invalid indices
    for f in (t->t[1:3], t->t[2,0,1], t->t[2,0], t->t[[1=>2]], t->t[(1=>2,)], t->t[1=>2, 3], t->t["a"], t->t[1.0], 
              t->par(t, 1:3), t->deriv(t, 1:2), t->mono(d, 1:3), t->(t[1:3] = 1; 1), t->(t[2,0] = 1; 1), t->(t[] = 1; 1))
      @test_throws "Invalid index of a TPS" f(t)
    end
    for f in (t->t[1=>1, 1=>2], t->t[(1,0,0,1), prms=1=>1], t->t[1=>1, 1=>2, :], t->t[0=>1], t->t[prms=0=>1], t->t[6=>1], 
              t->t[prms=3=>1], t->t[1=>-1], t->t[(0,0,0,0,0,0)], t->t[(0,0,0,0,0,:,:)], t->t[-1=>1, :], t->t[(5,)], t->t[[5]],
              t->(t[1=>2, :] = 1), t->(t[(2,:)] = 1), t->deriv(t, 1=>:), t->t[(-1,)], t->t[(300,)], t->t[prms=1])
      @test_throws Union{ErrorException,GTPSA.GTPSAError} f(t)
    end
  end
end

@testset "Dynamic: Monomial indices with many variables" begin
  d = Descriptor(40, 2; np=2)
  t = TPS64(d)
  for i in 0:numcoefs(t)-1
    t[i] = i
  end
  o = zeros(Int, 42); o[3] = 1; o[40] = 1
  # more pairs than are sorted as tuples, and long tuples
  ps = Tuple(j=>o[j] for j in 42:-1:1)
  @test t[o] == t[Tuple(o)] == t[ps...] == t[ps[3:end]...] == t[40=>1, 3=>1] == 
        t[ps[3:end]..., prms=(1=>0, 2=>0)] > 0
  x = vars(d); k = prms(d)
  @test t[ps[3:end]..., prms=:] == t[3=>1, 40=>1, prms=:] ==
        (t[40=>1, 3=>1] + sum(t[40=>1, 3=>1, prms=i=>1]*k[i] for i in 1:2))*x[3]*x[40]
  @test t[3=>1, prms=:] == (t[3=>1] + sum(t[3=>1, prms=i=>1]*k[i] for i in 1:2))*x[3]
  t[ps...] = -1
  @test t[40=>1, 3=>1] == -1
end

@testset "Dynamic: gradient, jacobian, hessian" begin
  ds = (Descriptor(6, 2), Descriptor(3, 1), Descriptor(4, 3; np=2), Descriptor(4, 3; np=3, po=2),
        Descriptor(4, 3; np=3, po=2, ko=2), Descriptor(4, 3; np=3, po=2, ko=2, no=[1,3,2,3,2,1,2]))
  for d in ds, T in (TPS64, ComplexTPS64), include_prms in (true, false)
    N = GTPSA.numtype(T)
    m = [T(d) for i in 1:3]
    for t in m, i in 0:numcoefs(t)-1
      t[i] = randn(N)
    end
    n = Int(include_prms ? GTPSA.numnn(d) : GTPSA.numvars(d))
    J = [scalar(deriv(t, i)) for t in m, i in 1:n]
    @test GTPSA.gradient(m[1]; include_prms) == J[1,:]
    @test GTPSA.jacobian(m; include_prms) == J
    @test GTPSA.jacobiant(m; include_prms) == transpose(J)
    g = zeros(N, 2n); GTPSA.gradient!(view(g, 1:2:2n), m[1]; include_prms)
    @test g[1:2:2n] == J[1,:] && all(==(0), g[2:2:2n])
    A = zeros(N, 3, n); GTPSA.jacobiant!(transpose(A), m; include_prms); @test A == J
    A = zeros(N, 3, n); GTPSA.jacobian!(A, m; include_prms); @test A == J
    if iseven(n) # (any array: DifferentiationInterface passes one like the input)
      G = zeros(N, 2, n÷2); GTPSA.gradient!(G, m[1]; include_prms)
      @test vec(G) == J[1,:]
      G32 = zeros(Complex{Float32}, n÷2, 2); GTPSA.gradient!(transpose(G32), m[1]; include_prms)
      @test vec(transpose(G32)) == Complex{Float32}.(J[1,:])
    end
    g32 = zeros(Complex{Float32}, n); GTPSA.gradient!(g32, m[1]; include_prms)
    @test g32 == Complex{Float32}.(J[1,:])
    t = m[1]
    H = zeros(N, n, n)
    for i in 1:n, j in 1:n
      o = zeros(UInt8, GTPSA.numnn(d)); o[i] += 1; o[j] += 1
      GTPSA.mad_desc_isvalidm(d.desc, Cint(length(o)), o) && (H[i,j] = (i == j ? 2 : 1)*t[o])
    end
    @test GTPSA.hessian(t; include_prms) == H
    H2 = ones(N, n, n)
    @test GTPSA.hessian!(H2, t; include_prms) === H2 && H2 == H
    @test_throws ErrorException GTPSA.hessian!(zeros(N, n+1, n+1), t; include_prms)
    @test_throws ErrorException GTPSA.jacobiant!(zeros(N, 3, n+1), m; include_prms)
  end
end

@testset "Dynamic: Aliasing of outputs and inputs" begin
  co(t::TPS) = [t[i] for i in 0:numcoefs(t)-1]
  co(x) = map(co, x)
  function rnd(T, d, s)
    t = T(d)
    for i in 1:numcoefs(t)-1
      t[i] = GTPSA.numtype(T) == Float64 ? 0.3*(rand()-0.5) : 0.3*(rand()-0.5 + im*(rand()-0.5))
    end
    t[0] = s
    return t
  end
  # f!(out..., in...): the same with out[i] === in[j] for all i, j in pairs (separate copies of in)
  function check(f!, outs, ins, ps=[(i,j) for i in eachindex(outs) for j in eachindex(ins)])
    ref = map(zero, outs)
    f!(ref..., ins...)
    for (i, j) in ps
      (ins[j] isa TPS && typeof(ins[j]) == typeof(outs[i])) || continue
      in2 = map(t->t isa TPS ? copy(t) : t, ins)
      out2 = ntuple(k->k == i ? in2[j] : zero(outs[k]), length(outs))
      f!(out2..., in2...)
      isequal(co(out2), co(ref)) || return false
    end
    return true
  end
  for d in (Descriptor(3, 4), Descriptor(2, 1), Descriptor(2, 3; np=2, po=2)), T in (TPS64, ComplexTPS64)
    N = GTPSA.numtype(T)
    z = T(d)
    for f in (:unit, :sqrt, :exp, :log, :sin, :cos, :tan, :cot, :sinh, :cosh, :tanh, :coth, :asin, 
              :acos, :atan, :acot, :asinh, :acosh, :atanh, :acoth, :erf, :erfc, :erfcx, :erfi, :wf,
              :sinc, :sincu, :sinhc, :sinhcu, :asinc, :asincu, :asinhc, :asinhcu, :csc, :csch, :acsc,
              :acsch, :sec, :sech, :asec, :asech, :inv, :conj, :rect, :log10, :copy)
      f! = getfield(GTPSA, Symbol(f, :!))
      for s in (0.4, 0.0, 1.7, -0.7)  # (the functions differ in their domain and branches)
        a = rnd(T, d, s)
        try f!(zero(a), a) catch e; e isa GTPSA.GTPSAError ? continue : rethrow() end
        @test check(f!, (z,), (a,))
      end
    end
    a, b = rnd(T, d, 1.3), rnd(T, d, 0.8)
    other = T == TPS64 ? b : rnd(TPS64, d, 0.8)
    for (n, f!) in ((:add, GTPSA.add!), (:sub, GTPSA.sub!), (:mul, GTPSA.mul!), (:div, GTPSA.div!), (:pow, GTPSA.pow!))
      for args in ((a, b), (a, a), (a, 2.5), (2.5, a), (a, 3), (a, -2), (a, 7), (a, other), (other, a), (a, rnd(T, d, 1.0)))
        @test check(f!, (z,), args)
      end
      c = copy(a); f!(c, c, c); r = zero(a); f!(r, a, a)   # c === a === b
      @test isequal(co(c), co(r))
    end
    for v in 1:2
      @test check((t, x)->GTPSA.integ!(t, x, v), (z,), (a,))
      @test check((t, x)->GTPSA.deriv!(t, x, v), (z,), (a,))
    end
    d == Descriptor(2, 1) || @test check((t, x)->GTPSA.deriv!(t, x, (1, 1)), (z,), (a,))
    for o in -2:3
      @test check((t, x)->GTPSA.cutord!(t, x, o), (z,), (a,))
      o >= 0 && @test check((t, x)->GTPSA.getord!(t, x, o), (z,), (a,))
    end
    for s in (0.5, 0.0, -0.5), f in (:sincos, :sinhcosh, :sincosq, :sinhcoshq, :sincosmq, :sinhcoshmq)
      @test check(getfield(GTPSA, Symbol(f, :!)), (z, z), (rnd(T, d, s),))
    end
    @test check(GTPSA.divc!, (z,), (a, b))
    @test check((t, x, y)->GTPSA.poisbra!(x, y, t, 2), (z,), (a, b))
    if T == TPS64
      @test check(GTPSA.hypot!, (z,), (a, b)) && check(GTPSA.hypot!, (z,), (a, b, rnd(T, d, 0.3)))
      for (s1, s2) in ((1.3, 0.8), (0.1, -1.3), (1.2, 0.01), (-1.2, 0.01))
        @test check(GTPSA.atan!, (z,), (rnd(T, d, s1), rnd(T, d, s2)))
      end
      @test check(GTPSA.abs!, (z,), (-a,)) && check(GTPSA.angle!, (z,), (-a,))
      @test check(GTPSA.real!, (z,), (a,)) && check(GTPSA.imag!, (z,), (a,))
    else
      @test check(GTPSA.polar!, (z,), (a,))
    end
  end
  # Maps, with the result being an argument or sharing its TPSs. inv with parameters
  for d in (Descriptor(2, 4), Descriptor(2, 4; np=1, po=2, ko=2)), T in (TPS64, ComplexTPS64)
    nn = Int(GTPSA.numnn(d))
    x = T.(vars(d)); k = T.(prms(d))
    m1 = [x[1] + 0.3x[2] + sum(k; init=zero(x[1]))*x[1]^2 + x[2]^3, x[2] - 0.2x[1] + sum(k; init=zero(x[1]))*x[1] + x[1]^2, k...]
    m2 = [x[1] - x[2]^2, x[2] + x[1]*x[2] + 0.1x[1], k...]
    cps(m) = copy.(m)
    ref = compose(m2, m1)
    c = cps(m1); @test co(compose!(c, m2, c)) == co(ref)
    c = cps(m2); @test co(compose!(c, c, m1)) == co(ref)
    c = cps(m1); @test co(compose!(c, c, c)) == co(compose(m1, m1))
    xs = GTPSA.numtype(T)[0.1, 0.2]
    ref = translate!(zero(m1[1:2]), m1[1:2], xs)
    c = cps(m1[1:2]); @test co(translate!(c, c, xs)) == co(ref)
    r = compose(m1[1:2], [x[1] + 0.1, x[2] + 0.2, k...])
    @test all(normTPS(ref[i] - r[i]) < 1e-12 for i in 1:2)
    if nn == 2
      y = copy(xs); @test evaluate!(y, m1, y) == evaluate!(zero(xs), m1, xs)
    end
    h = x[1]^2*x[2] + x[2]
    ref = fgrad!(zero(h), m1[1:2], h)
    c = copy(h); @test co(fgrad!(c, m1[1:2], c)) == co(ref)
    F = cps(m1[1:2]); @test co(fgrad!(F[1], F, h)) == co(ref)
    ref = zero(m1[1:2]); GTPSA.liebra!(2, m1[1:2], m2[1:2], ref)
    for (i, a) in enumerate((m1, m2))
      c = cps(a[1:2]); GTPSA.liebra!(2, i == 1 ? c : m1[1:2], i == 2 ? c : m2[1:2], c)
      @test co(c) == co(ref)
    end
    # inverse: also with fewer rows than variables + parameters
    mi = inv(m1)
    for r in (compose(m1, mi), compose(mi, m1))
      @test all(normTPS(r[i] - mono(d, i)) < 1e-12 for i in 1:nn)
    end
    c = cps(m1); @test co(inv!(c, c)) == co(mi)
    c = [T(7, d) for i in 1:2]; @test co(inv!(c, m1)) == co(mi[1:2])
    c = [T(7, d) for i in 1:nn]; @test co(inv!(c, m1)) == co(mi)
  end
end

@testset "Dynamic: Comparisons as ForwardDiff" begin
  Dual = ForwardDiff.Dual
  d = Descriptor(2, 1)
  mk(v, p1, p2) = (t = TPS64(v, d); t[1] = p1; t[2] = p2; t)
  # (a TPS cannot be set to -0.0: 0*t[i] + (-0.0) is +0.0)
  cases = [(v, p1, p2) for v in (0.0, 1.0, 2.0, NaN) for p1 in (0.0, 1.0, NaN)
                       for p2 in (0.0, 1.0)]
  nums = Any[0.0, -0.0, 1, 2.0, NaN, pi, 1//2, 1.0+0im, 1.0+1im]
  ops = (==, isequal, <, <=, isless, ≈)
  @test all(op(mk(a...), mk(b...)) == op(Dual(a...), Dual(b...)) for a in cases, b in cases, op in ops)
  @test all((b isa Complex && op in (<, <=, isless, ≈)) || 
            (op(mk(a...), b) == op(Dual(a...), b) && op(b, mk(a...)) == op(b, Dual(a...))) 
            for a in cases, b in nums, op in ops)
  t = mk(1.0, 2.0, 0.0)
  @test hash(t) == hash(copy(t)) == hash(1.0) && length(Dict(t => 1, copy(t) => 2)) == 1
  # (TPSs of different Descriptors are not equal, ordering them is an error)
  @test mk(1.0, 0.0, 0.0) != TPS64(1.0, Descriptor(2, 2))
  @test_throws ErrorException mk(1.0, 0.0, 0.0) < TPS64(1.0, Descriptor(2, 2))
  # No method ambiguities with Base
  isbase(m) = m.module == Core || startswith(string(m.module), "Base")
  @test isempty(filter(m -> isbase(m[1]) || isbase(m[2]), Test.detect_ambiguities(GTPSA)))
end


@testset "Dynamic: Arrays of TPS" begin
  d = Descriptor(2, 2)
  x = vars(d)
  # No defaulting of the abstract TPS64 to TPS64{GTPSA.Dynamic} in Array constructors, but in zeros
  @test typeof(Array{TPS64}(undef, 2)) == Vector{TPS64}
  @test typeof(zeros(TPS64, 2)) == Vector{TPS64{GTPSA.Dynamic}}
  @test typeof(ones(ComplexTPS64, 2, 2)) == Matrix{ComplexTPS64{GTPSA.Dynamic}}
  z = zeros(TPS64, 2)
  @test z[1] !== z[2]
  # one and inv of a matrix are the identity matrix and the matrix inverse (inv of a vector is
  # the map inverse)
  M = [2+x[1] 1+0*x[1]; 0.5+0*x[1] 3+x[2]]
  @test one(M) == [1 0; 0 1]
  Mi = inv(view(M, :, :))
  @test [scalar(p) for p in M*Mi] ≈ [1 0; 0 1]
  @test one(x) == [1, 1]
  m = x + [x[2]^2, x[1]^2]
  @test all(normTPS.(compose(inv(m), m) - x) .< 1e-14)
end

@testset "Dynamic: ForwardDiff and ReverseDiff" begin
  # A TPS64 with a Dual or a TrackedReal is a Dual or a TrackedReal of TPS64s
  ingtpsa(m) = m.module == GTPSA || parentmodule(m.module) == GTPSA
  for P in (ForwardDiff, ReverseDiff)
    amb = filter(m -> ingtpsa(m[1]) != ingtpsa(m[2]) && P in (m[1].module, m[2].module),
                 Test.detect_ambiguities(GTPSA, P))
    @test isempty(amb)
  end
  d = Descriptor(2, 4)
  x = vars(d)
  f(k) = sin(k*x[1]) + k^2*x[2] + hypot(x[1] + 2, k) + atan(k, 1 + x[2])
  g = x[1]*cos(x[1]) + 2*x[2] + 1/hypot(x[1] + 2, 1.0) + (1 + x[2])/((1 + x[2])^2 + 1)
  @test normTPS(ForwardDiff.derivative(f, 1.0) - g) < 1e-14
  T = ForwardDiff.Dual{Nothing,Float64,1}
  @test promote_type(TPS64{GTPSA.Dynamic}, T) == ForwardDiff.Dual{Nothing,TPS64{GTPSA.Dynamic},1}
  t = ReverseDiff.track(1.5)*x[1] + 2
  @test t isa ReverseDiff.TrackedReal && ReverseDiff.value(t) == 1.5*x[1] + 2
end

@testset "Dynamic: Functions with different truncation orders" begin
  # The coefficients must be those of a Descriptor with higher orders (all monomials up to order 7)
  d2 = Descriptor(4, 7)
  coefs(t, d) = [t[m] for m in Iterators.product(0:4, 0:4, 0:4, 0:4) if sum(m) <= 7 && GTPSA.mad_desc_isvalidm(d.desc, Cint(4), UInt8[m...])]
  for d in (Descriptor(2, 2; np=2, po=2, ko=2, to=4), Descriptor(2, 4; np=2, po=1, ko=1, to=5), 
            Descriptor(2, 3; np=2, po=3, ko=2, to=4), Descriptor(2, 3; np=2, po=2, no=[3,1,2,1], to=5)), T in (TPS64, ComplexTPS64)
    function rnd(s)
      t = T(s, d)
      for i in 1:GTPSA.numcoefs(t)-1
        t[i] = T == TPS64 ? 0.3*cos(3i + s) : 0.3*cis(3i + s)
      end
      return t
    end
    up(t) = (t2 = T(d2); foreach(m->(t2[m] = t[m]), (m for m in Iterators.product(0:4, 0:4, 0:4, 0:4) if sum(m) <= 7 && GTPSA.mad_desc_isvalidm(d.desc, Cint(4), UInt8[m...]))); t2)
    same(t, t2) = isapprox(coefs(t, d), coefs(t2, d), rtol=1e-11)
    a, b = rnd(0.4), rnd(0.7)
    for f in (exp, log, sqrt, inv, sin, cos, tan, sinh, cosh, tanh, asin, acos, atan, asinh, atanh, GTPSA.sincu, 
              GTPSA.sinhcu, GTPSA.asincu, GTPSA.asinhcu, x->x^3, x->x^2.5, x->1/x)
      @test same(f(a), f(up(a)))
    end
    for f in (+, -, *, /, (x,y)->x*y + exp(x*y)/(1 + y), (x,y)->GTPSA.deriv(x, 1), (x,y)->GTPSA.deriv(x, 3), 
              (x,y)->(t = zero(x); GTPSA.poisbra!(x, y, t, 2); t))
      @test same(f(a, b), f(up(a), up(b)))
    end
    z = T == TPS64 ? [vars(d); prms(d)] : complex.([vars(d); prms(d)])
    m = [1.1*z[1] + 0.2*z[2] + 0.1*z[3] + a*z[1], 0.9*z[2] - 0.3*z[1] + b*z[2], z[3], z[4]]
    foreach(t->(t[0] = 0), m)
    @test all(same.(compose(m, m), compose(up.(m), up.(m)))) && same(compose(a, m), compose(up(a), up.(m)))
    @test all(same.(inv(m), inv(up.(m))))
  end
end

@testset "Dynamic: cutord at positive, zero and negative orders" begin
  z = vars(Descriptor(2, 3))
  for c in (1.0, 1.0 + 0.5im)
    t = c*(1 + z[1] + z[2])^3
    for ord in -4:4
      r = GTPSA.cutord(t, ord)
      # 0 is as the negative orders: only the scalar part is removed
      @test all(o -> GTPSA.getord(r, o) == ((ord > 0 ? o < ord : o > -ord) ? GTPSA.getord(t, o) : zero(t)), 0:3)
    end
  end
end

@testset "Dynamic: Inverse of maps and division by cancellation (LAPACK)" begin
  d = Descriptor(4, 4)
  z = vars(d)
  maxabs(t) = maximum(i->abs(t[i]), 0:GTPSA.numcoefs(t)-1)
  for c in (1.0, 1.0 + 0.5im)
    m = [sum(c*((i == j) + 0.2*sin(i*j))*z[j] for j in 1:4) + 0.1*z[i]*z[mod1(i+1, 4)] for i in 1:4]
    mi = inv(m)
    @test maximum(maxabs, compose(m, mi) .- z) < 1e-12
    @test maximum(maxabs, compose(mi, m) .- z) < 1e-12
    # Divisor without scalar part. The result is known to one order less than the Descriptor
    q = 1 + c*z[1] + 2*z[2]*z[3] - z[4]^2
    b = c*z[1] + 0.5*z[2] - z[3]^2
    @test maxabs(GTPSA.cutord(GTPSA.divc(q*b, b, tol=1e-12) - q, 4)) < 1e-12
  end
end

@testset "Dynamic: Errors of the C library" begin
  # Errors of the C library throw a GTPSA.GTPSAError (the C library used to exit)
  d = Descriptor(3, 4)
  x = vars(d)
  f = sin(x[1])*exp(x[2]) + x[3]^2
  @test_throws GTPSA.GTPSAError inv(x[1])
  @test_throws GTPSA.GTPSAError log(-1 + x[2])
  @test_throws GTPSA.GTPSAError x[1]^-0.5
  @test sin(x[1])*exp(x[2]) + x[3]^2 == f
  @test occursin("invalid domain inv", sprint(showerror, try; inv(x[1]); catch e; e; end))
end

@testset "Dynamic: Evaluation and translation: views, maps longer than nv, arrays of TPSs" begin
  co(t) = [t[i] for i in 0:GTPSA.numcoefs(t)-1]
  for c in (1.0, 1.0 + 0.5im)
    d = Descriptor(2, 3; np=1)
    x1, x2, k = vars(d)..., prms(d)[1]
    f = c*(x1 + 10x2 + 100k + x1*x2*k + x2^3)
    m = [f, sin(x1) + c*x2*k, c*k + x1^2] # (nn components, more than nv)
    xs = [1.0, 99.0, 0.5, 99.0, 0.25, 99.0]
    xv = collect(view(xs, 1:2:5))
    # Views with a stride or a negative step, inputs and outputs
    for v in (view(xs, 1:2:5), view(xs, 5:-2:1))
      @test evaluate(f, v) == evaluate(f, collect(v))
      @test evaluate(m, v) == evaluate(m, collect(v))
    end
    y = zeros(eltype(evaluate(m, xv)), 6)
    evaluate!(view(y, 1:2:5), m, eltype(y).(xv))
    @test y[1:2:5] == evaluate(m, xv) && all(iszero, y[2:2:6])
    a = view(typeof(c).([0.1, 99.0, 0.2]), 1:2:3)
    out = zero.(m)
    @test all(co.(translate!(out, m, a)) .== co.(translate(m, collect(a))))
    # Maps longer than nv: as each component, and as the composition with the translated 
    # variables (parameters not translated)
    @test evaluate(m, xv) == [evaluate(t, xv) for t in m]
    @test all(co.(translate(m, collect(a))) .== [co(translate(t, collect(a))) for t in m])
    tm = compose(m, [x1 + a[1], x2 + a[2], k])
    @test maximum(maximum.(abs, co.(translate(m, collect(a))) .- co.(tm))) < 1e-14
    mi = inv([x1 + 0.1x2^2 + 0.3k, x2 + c*x1*x2, k]) # (nn components)
    @test length(mi) == 3 && all(co.(translate(mi, [0.1, 0.2])) .== [co(translate(t, [0.1, 0.2])) for t in mi])
    # Arrays whose elements are computed on access are not passed to the C library
    z = complex.([vars(d); prms(d)])
    mz = [z[1] + z[2]^2, z[2]]
    @test_throws ErrorException compose!(adjoint(zero.(mz)), mz, z)
    @test_throws ErrorException compose(adjoint(mz), z)
    @test compose(mz, z) == mz && compose!(zero.(mz), mz, z) == mz
  end
end

@testset "Dynamic: Promotion with every number type of Base" begin
  D = GTPSA.Dynamic
  # (the concrete subtypes of Real in Base, and some complex ones)
  Ts = (Bool, Int8, Int16, Int32, Int64, Int128, UInt8, UInt16, UInt32, UInt64, UInt128, BigInt,
        Float16, Float32, Float64, BigFloat, Rational{Int}, Irrational{:π}, Complex{BigFloat},
        Complex{Float32}, Complex{Int})
  for T in Ts, P in (TPS64{D}, ComplexTPS64{D})
    R = T <: Real && P <: TPS64 ? TPS64{D} : ComplexTPS64{D}
    @test promote_type(P, T) == R && promote_type(T, P) == R
  end
  x = vars(Descriptor(2, 2))
  @test big(2.0)*x[1] == 2*x[1] && x[1] + big(1)/3 == x[1] + 1/3
end

@testset "Dynamic: Functions of Real numbers of Base with another current Descriptor" begin
  # Base's methods for Real numbers promote a number by its type, with GTPSA.desc_current: the
  # number must take the Descriptor of the TPS
  co(t) = t isa Tuple ? map(co, t) : t isa GTPSA.TPS ? (GTPSA.getdesc(t), [t[i] for i in 0:GTPSA.numcoefs(t)-1]) : t
  d1 = Descriptor(2, 2)
  x = vars(d1)
  fs = (t -> max(t, 0.0), t -> max(0.0, t), t -> min(t, 2), t -> minmax(t, 0.0), t -> max(t, t, 0.6),
        t -> t ≈ 0.5, t -> 0.5 ≈ t, t -> isapprox(t, 0.6, atol=0.2), t -> isapprox(0.5, t, rtol=0.1),
        t -> sign(t), t -> sign(-t), t -> clamp(t, 0, 0.1), t -> clamp(0.2, t, 2), t -> clamp(t, 0.6, t),
        t -> muladd(t, 2.0, 1), t -> muladd(2, 3, t), t -> evalpoly(t, (1, 2, 3)))
  for t in (0.5 + x[1], 0.5 - x[2], 0*x[1])
    GTPSA.desc_current = d1
    ref = [co(f(t)) for f in fs]
    Descriptor(3, 2) # (the current Descriptor)
    @test [co(f(t)) for f in fs] == ref
  end
  # (deg2rad and rad2deg of a Real recursed forever)
  @test deg2rad(x[1] + 30) ≈ x[1]*(pi/180) + pi/6 && rad2deg(complex(x[1])) == x[1]*(180/pi)
end

@testset "Dynamic: Arrays with the abstract element type TPS64" begin
  # (TPS64[...] and Array{TPS64}(undef, n) have the abstract eltype since GTPSA 2)
  d = Descriptor(2, 2)
  x = vars(d)
  a, b = TPS64[x[1], x[2]], [x[1]^2 + x[2], x[2]]
  @test promote_type(TPS64, TPS64{GTPSA.Dynamic}) == TPS64{GTPSA.Dynamic}
  @test promote_type(ComplexTPS64, TPS64{GTPSA.Dynamic}) == ComplexTPS64{GTPSA.Dynamic}
  @test eltype(vcat(a, b)) == TPS64{GTPSA.Dynamic} && vcat(a, b) == [x; b]
  @test compose(b, a) == b && compose(a, b) == b && compose(a, a) == x && (b ∘ a) == b
  @test compose(TPS64[b...], a) == b
end

@testset "Dynamic: Pairs: numbering of variables and parameters, one given twice" begin
  d = Descriptor(2, 3; np=1, po=2)
  x, k = vars(d), prms(d)
  t = 1 + 2x[1] + 3x[1]^2 + 5k[1] + 7k[1]^2 + 11x[1]*k[1]
  # (a number above nv is a parameter)
  @test t[3=>1] == t[prms=1=>1] == t[(0,0,1)] == 5 && t[1=>1, 3=>1] == 11 && t[3=>2] == 7
  @test_throws GTPSA.GTPSAError t[4=>1]
  for idx in ((1=>1, 1=>1), (1=>1, 2=>0, 1=>1), Tuple(i == 3 ? (1=>1) : (2=>0) for i in 1:9))
    @test_throws "specified more than once" t[idx...]
  end
  @test_throws "specified more than once" t[3=>1, prms=1=>1]
end

@testset "Dynamic: Descriptor: orders out of range are errors" begin
  # (the C library would change them silently)
  for (args, kw) in (((0, 2), (;)), ((2, 0), (;)), ((2, 2), (np=-1,)), ((2, 2), (np=2, po=0)),
                     ((2, 2), (np=2, po=1, ko=3)), ((2, 2), (np=2, po=2, ko=0)), 
                     ((2, 2), (np=1, po=2, to=10)), ((2, 2), (np=1, po=2, to=1)), ((2, 2), (to=5,)),
                     ((2, 1), (np=1, no=[3, 1, 1], to=2)), ((2, 2), (np=1, no=[3, 1, 2], ko=3)))
    @test_throws ErrorException Descriptor(args...; kw...)
  end
  # The edges are valid
  for (args, kw) in (((1, 1), (;)), ((2, 2), (to=2,)), ((2, 2), (np=2, po=2, ko=2, to=2)), 
                     ((2, 2), (np=2, po=2, ko=1, to=4)), ((2, 1), (np=1, no=[3, 1, 2], to=5)),
                     ((2, 1), (np=2, no=[1, 1, 2, 1], ko=2)))
    d = Descriptor(args...; kw...)
    @test eval(Meta.parse(sprint(show, d))) == d
  end
end

@testset "Dynamic: TPSs of different Descriptors are not equal" begin
  d1, d2 = Descriptor(2, 2), Descriptor(3, 2)
  t1, t2 = TPS64(1.0, d1), TPS64(1.0, d2)
  @test t1 != t2 && !isequal(t1, t2) && hash(t1) == hash(t2)
  # (a number is equal to both: as for Duals, a number compares as a TPS with only a scalar part)
  @test length(Set([t1, t2])) == 2 && length(unique([t1, t2, TPS64(1.0, d1)])) == 2
  @test_throws "different Descriptors" t1 < t2
  @test_throws "different Descriptors" isless(t1, t2)
  @test t1 == TPS64(1.0, d1) == 1.0 && isequal(t2, 1.0)
end

@testset "Dynamic: Inverse and partial inverse of singular maps" begin
  # (the C library returned a least-squares solution with only a warning)
  d = Descriptor(3, 3; np=1)
  x, k = vars(d), prms(d)[1]
  sing = [x[1] + x[2] + x[3]^2, 2x[1] + 2x[2], x[3] + k*x[1], k] # x1, x2 only as x1 + x2
  @test_throws "singular" inv(sing)
  @test_throws "singular" inv(complex.(sing))
  # Partial inverse: the block of the variables solved for decides
  m = zero.(sing)
  @test_throws "singular" GTPSA.pminv!(4, sing, 3, m, [1, 1, 0, 0])
  GTPSA.pminv!(4, sing, 3, m, [1, 0, 1, 0]) # (block of x1, x3: invertible)
  # m gives x1, y2, x3 from y1, x2, y3: back through sing
  y = [m[1], x[2], m[3], k]
  @test maximum(i -> GTPSA.normTPS(compose(sing[i], y) - x[i]), (1, 3)) < 1e-13
  # Nearly singular maps are inverted
  near = [x[1] + x[2], (1 + 1e-6)*x[1] + x[2], x[3], k]
  @test maximum(GTPSA.normTPS.(compose(near, inv(near))[1:3] .- x)) < 1e-6
end
