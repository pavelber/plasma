C Ion-Ion Collisions
C Based on Sampson J Phys.B 4, 1977, 749
C and Seaton Proc. Phys Soc. 1962, 79, 1105 
C Input
C i1, i2 - index of the configuration transition from i1 - > i2 
C mp, mt  - mass of the projectile and the target in a.u.
C Zp, Zt is the charge of the projectile and the target
C Tp, Tt is the temeprature of the projectile and the target, eV
C dE, is the transition Energy in eV,
C fij is the oscillator strength of this transition
C Cross is the cross section, cm^2
c      Program Ioncoll
c      Real*8 mp, mt, Tp, Tt, Zp, Zt
c      Real*8 fij, dE, Cross
c      INTEGER i1, i2
c      
c      mp = 1.d0/2000
c      mt = 22
c      Tp = 11.0
c      Tt = 1.0
c      Zp = 1
c      Zt = 11
c      fij = 1.00d0
c      dE = 2.103D0
c      i1 = 5
c      i2 = 4

c      do i = 1, 100
c        Tp = Tp * 1.5
c        call IonIon (Cross, i1, i2, mp, mt,Tp,Tt,Zp,Zt,fij,dE)
c      end do
c      
c      stop
c      END

c --------------------------------------------------------------

       REAL*8 FUNCTION HEXCS(nu,lu,nl,ll,M,W,Zp,Zt,fij,dE)
       EXTERNAL ZETA,FI
       REAL*8 EPS0
       INTEGER MAXN, Zp, Zt
       PARAMETER (MAXN   = 20 )
       PARAMETER (EPS0   = 1.0D-6 ) ! rel precision in R1 
       
!!!!!!!!!!!!!!!!!!!!!!!!      Absolute Constants , Do not change !!!      
       REAL*8 ME, EVTOJ, AMU, HOVERTWOPI, A0, RY, PI, SLIGHT, AMUEV
       PARAMETER (ME     = 9.10938215D-31) ! mass of an electron in kg
       PARAMETER (EVTOJ  = 1.602e-19) ! ev to J
       PARAMETER (AMU    = 1.660538782D-27) ! in kg
       PARAMETER (AMUEV  = 938.3D6) ! in eV
       PARAMETER (HOVERTWOPI = 6.58211899D-16 ) ! Plankconstant in eV*s
       PARAMETER (A0      = 0.52917720859D-8 ) ! Bohr radius in cm  
       PARAMETER (RY      = 13.6057D0 ) !Rydberg in eV
       PARAMETER (PI      = 3.1415926535897932D0 ) !pi
       PARAMETER (SLIGHT  = 2.99792458D10 ) !speed of light
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       Real*8 mp, mt, Tp, Tt
       Real*8 fij, dE
       Real*8 m,W ! mass and kinetic energy of the C.M.
       Real*8 R0, R1, Ri, Rf
       Real*8 beta0, beta1, betai, betaf
       Real*8 z2f, C , Zeta,Fi,  t, f, factor, eps 
       Real*8 Pweak, Pstrong
       integer nu,lu,nl,ll

       INTEGER ZI,IL,IU
       REAL*8 COKRA,RYB,PIB,EI,DELE,CIC
       COMMON /Z/COKRA,RYB,PIB,EI,ZI
       COMMON /CI/DELE,CIC,IL,IU

!      no i-i if no e-i
       if ( fij .EQ. 0.0D0 ) then
         HEXCS = 0.d0
         return
       end if       

!      Center of Mass       
c       m = mp*mt/( mp + mt ) ! mass
c       v = dabs( sqrt(2*Tt/mt) - sqrt(2*Tp/mp ))

c       W = m*v*v/2 ! kinetic energy, in eV
c       v = v*100*sqrt(EVTOJ/AMU) ! in cm/s

       v = DSQRT(2.D0*W/M/AMUEV)*SLIGHT ! in cm/s

c        print*,'W=',W,'v=',v


!      Determine min R0/a0 between the two configuration
       R0 = (3.D0*nu*nu-lu*(lu+1.d0) )/2.D0/Zt
       R1 = (3.D0*nl*nl-ll*(ll+1.d0) )/2.D0/Zt
       if (R1 .LT. R0 )  R0 = R1

c       print *, R0, R1, n1, l1, n2, l2
       
!      Determine beta0
       beta0 = R0*A0*dE/HOVERTWOPI/v
c       if (zi.eq.16.and.il.eq.1.and.iu.eq.15) 
c     * print*,' beta0 0: ',beta0,R0,nu,lu
       beta0 = beta0/(1.D0-dE/2/W)
       
c       if (zi.eq.16.and.il.eq.1.and.iu.eq.15) print*,' beta0: ',beta0

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!       
!!!!!!!!!!!!!!!!  Start     beta1 and R1     !!!!!!!!!!!!!!!!!!!!!!!!!!!
       z2f = Zt*Zt*RY/dE*fij
       
       C   = 8.d0*(m*AMU/ME)*(RY/W)*Zp/Zt*Zp/Zt*z2f  ! all the constants outside.
!      Determine the initial beta1 = beta0, R1 = R0
       betaf = beta0
       Rf    =  R0
       f = C/Rf/Rf*Zeta(betaf)-1.D0

       if ( f .GT. 0.D0 ) then 
         factor = 2.0d0
         i = 1
       else 
         factor = 0.5d0
         i = -1
       end if

!      Determine the final beta
       ii = i
       do while (i*ii .GT. 0 )
          betai = betaf
          Ri    = Rf
          betaf = betai*factor
          Rf    = Ri*factor
          f     = C/Rf/Rf*Zeta(betaf)-1.D0
          if (f. GT. 0 ) then
            ii =  1
          else
            ii = -1
          end if  
       end do       
!      The solution is between Ri .. and ... Rf 
!      Assume Rf always > Ri 
       if (Rf .LT. Ri ) then
         call swap(Rf, Ri) 
       end if
!      Find the solution  with EPS0          
       eps = EPS0
       do while (eps .GE. EPS0 )
          R1    =  0.5D0*(Ri + Rf)
          beta1 =  R1/R0*beta0 ! is simpler as to calculate all the time....
          f = C/R1/R1*Zeta(beta1)-1.D0
          if ( f .GT. 0 ) then
            Ri = R1
          else
            Rf = R1
          end if
          eps = Rf/Ri - 1.d0
       end do      

c       if (zi.eq.16.and.il.eq.1.and.iu.eq.15) print*,' beta1: ',beta1
                        
!       open (20,file = "testzeta")
!       do i = 1, 4000
!          t = i*1.d0/1000
!         Temp =  Fi(t) 
!          write(20,100) t, Zeta(t), Fi(t) 
!       end do
!       close (20)
!  100  FORMAT ( 3(1X,E14.6) )  
!!!!!!!!!!!!!!!!!!!!!!!!     Finish beta1, R1  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!        HEXCS = 8*PI*A0*A0*(m*AMU/ME)*(RY/W)*(Zp/Zt)**2*z2f 
       HEXCS = 8.d0*PI*A0*A0*(m*AMU/ME)*(RY/W)*Zp*Zp/Zt/Zt*z2f

       Pweak = Fi(beta0)
       Pstrong = 0.5D0*Zeta(beta1) + Fi(beta1)

c       if (zi.eq.16.and.il.eq.1.and.iu.eq.15) print*,beta0,beta1

       if ( Pweak .GT. Pstrong  ) then ! weak case and strong case
         HEXCS = HEXCS * Pstrong
       else 
         HEXCS = HEXCS * Pweak
       end if    

c       if (zi.eq.16.and.il.eq.1.and.iu.eq.15) print*,' -- ',HEXCS
      
       return

       end
       
c --------------------------------------------------------------

       
!      Function Zeta(x) = x*x*(K0(x)**2+K1(x)**2) from    
!      Seaton Proc. Phys Soc. 1962, 79, 1105    
!      Abramov, Stegun, p. 378, Polynomial Approx....

       Real*8 Function Zeta( x )
       Real*8 x, K0, K1, I0, I1, t, xx, dlxx,dsexpx
       Real*8 xx2,xx3,xx4,xx6,xx8,xx10,xx12,t2,t4,t6,t8,t10,t12

       if (x .LT. 1.D-100 ) then
          Zeta = 1.d0
          return
       end if
       if ( x .LT. 2.D0) then
         t = x/3.75D0
         t2 = t*t
         t4 = t2*t2
         t6 = t4*t2
         t8 = t6*t2
         t10 = t8*t2
         t12 = t10*t2

         xx = 0.5D0*x
         xx2 = xx*xx
         xx4 = xx2*xx2
         xx6 = xx4*xx2
         xx8 = xx6*xx2
         xx10 = xx8*xx2
         xx12 = xx10*xx2
         
         dlxx = dlog(xx)
         I0 = 1 + 3.5156229*t2 + 3.0899424*t4+ 1.2067492*t6 +
     >        0.2659732*t8 + 0.0360768*t10 + 0.0045813*t12 
         I1 = 0.5D0+0.87890594*t2+0.51498869*t4+0.15084934*t6+
     >        0.02658733*t8+0.00301532*t10+0.0032411*t12
         I1 = I1*x 
         K0 = -dlxx*I0 - 0.57721566 + 0.42278420*xx2+
     >        0.23069756*xx4+0.03488590*xx6+0.00262698*xx8+               
     >        0.0010750*xx10 + 0.00000740*xx12     
         K1 = x*dlxx*I1+1.D0+0.15443144*xx2 -
     >        0.67278579*xx4 -0.18156897*xx6 - 0.01919402*xx8-            
     >        0.00110404*xx10-0.00004686*xx12     
         K1 = K1/x  
       else
         xx =2.D0/x
         xx2 = xx*xx
         xx3 = xx2*xx
         xx4 = xx2*xx2
         xx5 = xx4*xx
         xx6 = xx4*xx2
         
         dsexpx = dexp(-x)/dsqrt(x)

         K0 = 1.25331414 - 0.07832358*xx +0.02189568*xx2-
     >        0.01062446*xx3+0.0587872*xx4 - 0.00251540*xx5+
     >       0.00053208*xx6 
         K0 = K0*dsexpx
         K1 = 1.25331414 + 0.23498619*xx-0.03655620*xx2+
     *         0.01504268*xx3
     >        -0.00780353*xx4 + 0.00325614*xx5- 0.00068245*xx6 
         K1 = K1*dsexpx
       end if

       Zeta = x*x *( K0*K0 + K1*K1 )
       
       return
       end 
       
c --------------------------------------------------------------

       Real*8 Function Fi(x)
       Real*8 x,xc, xi, simp,AdaptiveSimpson
       Real*8 PI, XMAX, XMIN , EPS, ABSERR,TOLII,YUW
       INTEGER NDIF,NDIF4,NWORK1,NDIM4,IFAIL,NPTS,IYUW
       
c       Real*8 fun
       external fun,AdaptiveSimpson

       PARAMETER (PI      = 3.1415926535897932D0 ) !pi  
       PARAMETER (XMAX   = 2.0D0 )  ! xmin  
       PARAMETER (XMIN   = 0.4D0 ) ! xmax
       PARAMETER (EPS    = 1.D-6 ) ! xmax
       PARAMETER (NDIF=1200,NDIF4=NDIF*4)
       DIMENSION YUW(NDIF4),IYUW(NDIF)

!      Three Zones
!  x < xmin assymt...
!  x > xmax assymp
!     xmin<x<xmax  numerical integration

       FI = 0.D0
       simp = 0.d0
       
       if (x .LT. XMIN ) then
         xc  = dlog(1.1229D0/x)
         Fi = xc + 0.25D0*x*x*(1.D0 -2*xc*xc)
       else
         if (x .GT. XMAX ) then
           xi = x
         else
c           simp = AdaptiveSimpson ( x, XMAX, fun, EPS )

          ifail = 1
	  CALL DQAG(fun,x,xmax,eps,1d-4,5,simp,ABSERR,NPTS,
     *  IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)

           Fi = Fi + simp
           xi = XMAX
         end if     
!         assymtp in any case
         Fi=Fi+0.5D0*PI*dexp(-2.D0*xi)*
     >                      (1.D0+0.25D0/xi-3.D0/32D0/xi/xi) 
       end if
       
       return
       end          
       
c --------------------------------------------------------------
       
       real * 8 Function fun (x)
       real * 8 x, Zeta
       external Zeta

       fun = Zeta(x)/x
       
       return
       end 

c --------------------------------------------------------------
       
       Subroutine swap(a,b)
       real*8 a,b,temp
       
       temp = a
       a = b
       b = a
       
       return
       end 
