
*******************************************************
*** ratio POP(nl)/POP(n) for high-n states
*** fit from simulation with Ne = 1.D0
*
* this is used to simulated l-distribution within a specific n
* which is more coronal rather than statistical
*
*******************************************************
      REAL*8 FUNCTION PNLPN(N,L)
      IMPLICIT REAL*8(A-H,O-Z)

*** real from integer
      AN = N
      AL = L
      AL2 = AL*AL

*** old stuff is commented
c      A = 0.03646D0/(0.624D0-1.D0/AN**0.705D0)
c      C = 14.12D0/(DSQRT(AN) - 1.54D0)
c      D = 0.041415*AN**0.5712D0

c      B = DLOG(A/0.202)+0.025*AN*AN
c      B = B/(AN-1.D0)**C
      
c      PNLPN = A * DEXP(-B*AL**C) * (AL + 0.5D0)/(AL + D)

      A = 0.06444D0 + 0.3238D0/AN**1.1895D0
      C = 3.006D0 + 333.8D0/AN**1.7313D0
      D = 0.1478D0*AN**0.5012D0 - 0.1514D0
      
      B = (0.036889D0*AN**1.88268D0 - DLOG(0.299673/A))
     *     / (AN - 1.D0)**C
      
      PNLPN = A * DEXP(-B*AL**C) * (AL2 + 1.D0)/(AL2 + D)

      RETURN
      END
