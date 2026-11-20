
************************************************************************

      REAL*8 FUNCTION VOIGT(X,Y)

**********************************************************
* the subroutine calculating the Voigt profile was       *
* taken from S.R.Drayson, JQSRT, v.16, pp.611-614, 1976  *
* ATTENTION: this function is normalized to the          *
* square root of PI!!!
**********************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      REAL B(22),RI(15),XN(15),YN(15),D0(25),D1(25),D2(25),D3(25),
     *  D4(25),HN(25),XX(3),HH(3),NBY2(19),C(21)
      DATA B/0.,.7093602E-7,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,
     *.0,.0,.0,.0,.0,.0/
     1,XN/10.,9.,2*8.,7.,6.,5.,4.,7
     1*3./,YN/3*.6,.5,2*.4,4*.3,1.,.9,.8,2*.7/,
     2H/.201/,XX/.5246476,1.65068,.7071068/,HH
     3/.2562121,.2588268E-1,.2820948/,NBY2/9.5,9.,8.5,8.,7.5,7.,6.5
     4,6.,5.5,5.,4.5,4.,3.5,3.,2.5,2.,1.5,1.,.5/,    C/.7093602E-7,-.251
     58434E-6,.8566874E-6,-.2787638E-5,.866074E-5,-.2565551E-4,.7228775E
     6-4,-.1933631E-3,.4899520E-3,-.1173267E-2,.2648762E-2,-.5623190E-2,
     7.1119601E-1,-.2084976E-1,.3621573E-1,-.5851412E-1,.8770816E-1,-.12
     81664,.15584,-.184,.2/

      DO I=1,15
        RI(I)=-I/2.
      ENDDO

      DO I=1,25
        HN(I)=H*(I-.5)
        CO=4.*HN(I)*HN(I)/25.-2.
        DO J=2,21
          B(J+1)=CO*B(J)-B(J-1)+C(J)
        ENDDO
        D0(I)=HN(I)*(B(22)-B(21))/5.
        D1(I)=1.-2.*HN(I)*D0(I)
        D2(I)=(HN(I)*D1(I)+D0(I))/RI(2)
        D3(I)=(HN(I)*D2(I)+D1(I))/RI(3)
        D4(I)=(HN(I)*D3(I)+D2(I))/RI(4)
      ENDDO
104   IF (X-5.) 105,112,112
105   IF (Y-1.) 110,110,106
106   IF (X.GT.1.85*(3.6-Y)) GO TO 112

      IF (Y.LT.1.45) GO TO 107
      I=Y+Y
      GO TO 108
107   I=11.*Y
108   J=X+X+1.85
      MAX=XN(J)*YN(I)+.46
      MIN=MIN0(16,21-2*MAX)
      
      UU=Y
      VV=X
      DO J=MIN,19
        U=NBY2(J)/(UU*UU+VV*VV)
        UU=Y+U*UU
        VV=X-U*VV
      ENDDO
      VOIGT=UU/(UU*UU+VV*VV)/1.772454
      RETURN
110   Y2=Y*Y
      IF (X+Y.GE.5.) GO TO 113
      
      N=X/H
      DX=X-HN(N+1)
      U=(((D4(N+1)*DX+D3(N+1))*DX+D2(N+1))*DX+D1(N+1))*DX+D0(N+1)
      V=1.-2.*X*U
      
      VV=DEXP(Y2-X*X)*DCOS(2.*X*Y)/1.128379-Y*V
      UU=-Y
      MAX=5.+(12.5-X)*.8*Y
      DO I=2,MAX,2
        U=(X*V+U)/RI(I)
        V=(X*U+V)/RI(I+1)
        UU=-UU*Y2
        VV=VV+V*UU
      ENDDO
      VOIGT=1.128379*VV
      RETURN
112   Y2=Y*Y
      IF (Y.LT.11.-.6875*X) GO TO 113
      
      U=X-XX(3)
      V=X+XX(3)
      VOIGT=Y*(HH(3)/(Y2+U*U)+HH(3)/(Y2+V*V))
      RETURN
      
113   U=X-XX(1)
      V=X+XX(1)
      UU=X-XX(2)
      VV=X+XX(2)
      VOIGT=Y*(HH(1)/(Y2+U*U)+HH(1)/(Y2+V*V)+HH(2)/(Y2+UU*UU)+HH(2)/(Y2+
     1VV*VV))
      RETURN
      END
