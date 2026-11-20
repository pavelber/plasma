      real*8 function AdaptiveSimpson ( a, b, funct, relerr)
      real*8 a, b, funct , relerr
      real*8 RecursiveSimpson
      integer levmax, level
      external funct, RecursiveSimpson		

      levmax = 1
      level = 1
      AdaptiveSimpson = RecursiveSimpson(a,b-a,funct(a),
     >	                funct(0.5*(a + b)) * 4,funct(b), 
     >	  1.d0, 1.d0, dabs(relerr), funct, level, levmax,
     >	  RecursiveSimpson)
      return
      end
			    

C     Adapted by Marchuk from the C version of the MATPACK...       
C     dumfun to allow recursion !!!
      real*8 function RecursiveSimpson (a, da, 
     >	       fa, fm, fb, area, est, relerr,
     >	       funct, level, levmax, dumfun)
      real*8 a,da,fa,fm,fb,area,est,relerr
      real*8 funct , dumfun
      external funct, dumfun
      integer level, levmax
ccccc      constants 
      real*8  NORM , ONE_THIRD  , ONE_18TH
      PARAMETER (NORM = 0.588D0 ) !// heuristic constant = 1/sqrt(3)
      PARAMETER (ONE_THIRD = 0.3333333333D0 )
      PARAMETER (ONE_18TH  = 0.5555555556D-1 )
      PARAMETER (MAXLEV    = 20 ) 
ccccccccccccccccccccccc
      real*8 dx,ddx,x1,x2,f1,f2,f3,f4,est1,est2,est3,absarea,sum
      real*8 relerrs

      dx  = ONE_THIRD * da
      ddx = ONE_18TH *  da
      relerrs = relerr * NORM
      x1 = a + dx
      x2 = x1 + dx
      f1 = 4.D0 * funct(a + 0.5D0 * dx)
      f2 = funct(x1)
      f3 = funct(x2)
      f4 = 4.D0 * funct(a + 2.5D0 * dx)
      est1 = (fa + f1 + f2) * ddx
      est2 = (f2 + fm + f3) * ddx
      est3 = (f3 + f4 + fb) * ddx
      absarea = area - dabs(est) + dabs(est1) + dabs(est2) + dabs(est3)
      sum = est1 + est2 + est3

      level= level + 1
C     Find Max
      if (level .GT. levmax) levmax=level

      if (((dabs(est-sum) .GT. relerr*absarea) .OR. (est .EQ. 1.D0)) 
     >                               .AND. (level .LT. maxlev) ) then
     
          sum = dumfun( a,dx,fa,f1,f2,absarea,est1,relerrs,funct,
     >	                               level,levmax,dumfun)
     >   + dumfun(x1,dx,f2,fm,f3,absarea,est2,relerrs,funct,
     >                                  level,levmax,dumfun)
     >   + dumfun(x2,dx,f3,f4,fb,absarea,est3,relerrs,funct,
     >                                  level,levmax,dumfun)
      end if
      level = level - 1
      RecursiveSimpson = sum 
       
      return
      end
