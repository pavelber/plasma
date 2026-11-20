
c --- normal distribution ---
      REAL*8 FUNCTION RANDNR(A)
      
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI
      COMMON /Z/ COKRA,RY,PI,EI,ZI
      REAL*8 R(5,5),A,R1,R2,S,z0,make_random
      EXTERNAL make_random
      
      SQLN2  = 0.832554611D0
      do while (.true.)
      
        CALL RANDOM_NUMBER(R)
        
        r1 = 2.d0*make_random(r(1,1))-1.d0
        CALL RANDOM_NUMBER(R)
        r2 = 2.d0*make_random(r(1,1))-1.d0
        s = r1**2 + r2**2
      
        if (s.eq.0.d0.or.s.gt.1.d0) cycle
        
        ! DW is the HWHM width divided by SQLN2

c        DW = 0.361573873D0      ! factor of 2
        DW = 1.201122409D0      ! factor of 10
        z0 = r1*DW*dsqrt(-dlog(s)/s)
        
        RANDNR = 10.D0**z0
        exit
        
      ENDDO

      RETURN
      END
