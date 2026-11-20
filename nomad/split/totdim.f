
***************************************************************

      SUBROUTINE TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,
     *                   NDIM1,NM1,NM2,NMT)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here biection is set between two arrays: 
****    (Spectr.symb., Level Number) <---> (Number in total list of levels)
**** output parameters: NDIM1,NM1,NM2,NMT
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      INCLUDE 'param.inc'

      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)
     
****  ndim1  is the total number of states ****
****  including aggregate states           ****
      NTOTRM = NTRM + NATRM 
      NDIM1 = 0

c      DO I = NSPMIN,NSPMAX
c        NDIM1 = NDIM1 + NTOTRM(I)
c      ENDDO

**** setting biection between states of total list ****
**** and states for corresponding ion              ****
      NMT=0
      NM1=0
      NM2=0

      DO I1 = NSPMIN,NSPMAX
        DO I2 = 1,NTOTRM(I1)
         NDIM1 = NDIM1+1
         NM1(NDIM1) = I1
         NM2(NDIM1) = I2
         NMT(I1,I2) = NDIM1
        ENDDO
      ENDDO

c      DO I=1,NDIM1
c        J=0
c        J=NSPMIN-1
c        NTR=0
c30      J=J+1
c        NTR=NTR+NTOTRM(J)
c        IF(I.GT.NTR) GOTO 30
c        NM2(I)=I-NTR+NTOTRM(J)
c        NM1(I)=J
c        NMT(NM1(I),NM2(I))=I
c      ENDDO

      RETURN
      END
