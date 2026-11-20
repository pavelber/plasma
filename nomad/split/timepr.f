
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

*** Output for a given time      

      SUBROUTINE TIMEPR(TEND,NDIM1,POP,POPST,POPLTE,POPCE)
      
      IMPLICIT REAL*8 (A-H,O-Z)
      CHARACTER FNAME*18

      INCLUDE 'param.inc'

      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     *  POPST(NDIM),POP(NDIM),POPLTE(NIMIN:NIMAX,NTRMS),
     *  POPCE(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      
        WRITE (FNAME,'(1PE14.8,".dat")') TEND
        OPEN  (27,FILE=FNAME)
        WRITE (27,'("# No.",2X,"Z/No   ",5X,"Pop",9X,"LTE",7X,"Pop/LTE",
     *    6X,"Corona",5X," CRE  ")')
        DO KIT=1,NDIM1
          WRITE(27,'(I4,2X,I2,"/",I4.4,8(1X,1PE11.3E3))')
     *     KIT,NM1(KIT),NM2(KIT),POP(KIT),POPLTE(NM1(KIT),NM2(KIT)),
     *     POP(KIT)/POPLTE(NM1(KIT),NM2(KIT)),POPCE(NM1(KIT),NM2(KIT)),
     *     POPST(KIT)
        ENDDO
        CLOSE (27)

      RETURN
      END SUBROUTINE TIMEPR

*******************************************************
****************   COMMENTS      **********************

*  the variable names ending with 0 denote the original values,
*  and the same names without 0 denote new dynamic values



*   ADEN: ion density
*  AMASS: atomic mass of the element
*   AMAT: rate matrix
*     BC: beam center
*    BFW: beam FWHM
*   BLOW: lower edge of a beam
*     BP: beam part
*   BUPP: upper edge of a beam
*     CI: oscillator strengths
*  CI3BI: constant for ionization calculations
*  CI3BR: constant for ionization calculations
*    CIC: current oscillator strength
* COLEAV: collisional depopulation rate
* COMCOE: constant for excitation calculations
*COMCOG1: constant for gaussian beam (norm.const)
*COMCOG2: constant for gaussian beam (exp. const)
*CONSTMI: constant for multiple ionization calculations
*   DEGN: statistical weights
*   DEIT: ionization potential lowering
*   DELE: current energy difference between two states
*   EDCN: external electron density
*   EDEN: total electron density
* EFFRAD: ratio plasma_length_in_direction_of_view/smallest_radius
* EFFTMP: ratio Ti/Te (in escape & line profile)
*    EI1: current ionization potential (AGGR)
*   ENRG: energies from the ground state
*  ENRG1: energies from the current ionization potential
* FDEVSS: number of spectrum points
*  FNAME: file name(s)
*  GAMMA: Doppler width
* GAMMAN: natural width
* GAMINS: instrumental width
*  HMASS: reduced mass for heavy-particle excitation
* ISPCTR: number of spectrum points
*    KSI: number of equivalent electrons
*   KSIN: number of equivalent electrons in the sub-outer shell
* LOGTDP: true if a problem is time-dependent
*   LOPT: value of l for optical electron; only used for proton collisions
*  NATRM: number of autoionizating states within an ion
* NATRMS: maximal allowed number of autoionizating states within an ion
* NELMAX: spectroscopic charge of the maximal ion having electrons
* NEXTIN: maximal number of CX transitions
* NEXTRN: actual number of CX transitions
*  NDDEP: time-dependence of parameters
*   NDIM: maximal number of states
*  NDIM1: current total number of states
* NFILEV: number of the output unit for a particular state
* NHIGHN: number of H-like high-n levels
* NLASTR: actual number of laser transitions
*    NM1: returns ion charge for a state from the total list 
*    NM2: returns ion state number for a state from the total list
*    NMT: returns state number in total list from ion charge and ion state number
* NOSPCT: no spectrum files if negative
*  NNION: number of state in its ion which is the ionization limit for an 
*         autoionizing state
* NNTRMS: number of non-autoionizating states (below first ioniz.pot.) within 
*         an ion
*    NPI: maximal number of steps in PARAM.INP
*NPOINTS: ISPCTR
* NSPMIN: minimal spectroscopic charge
* NSPMAX: maximal spectroscopic charge
* NTOTRM: number of all states within an ion
*   NTRM: number of non-autoionizing states within an ion
*  NUCCH: nuclear charge
* PLANCK: grey body coefficient (radiance/Planck)
*    POP: state populations
*   PRAD: radiative probabilities
* PROBEX: electron impact excitation probabilities
* PROBDX: electron impact de-excitation probabilities ----------- not anymore
*  PROBI: ionization probabilities
* PROBRR: radiative recombination probabilities
*    PT2: fraction of second Maxwellian
*   QNMB: quantum numbers (string)
*   SPIZ: photoionization cross section
*   SMGR: recombination cross section
*   TAU0: optical depth at the line center
* TEMPLN: Planck temperature
*   TEND: end time of a time step
*    TEV: electron temperature of the bulk plasma
*  TEV32: TEV**1.5
*     TC: current temperature (either bulk or 2nd)
*   TC32: TC**1.5
*   TINI: start time
* TIMEND: final time of a run
*    VEL: electron velocity
*    UIL: energy difference (for ioniz/recomb)
* UPPLIM: upper limit of finite integral in rate calculations
*     WL: transition wavelength
*  ZMEAN: mean charge
* Z2MEAN: mean charge squared
*  Z2ION: sum(Z^2*ionpop)
*  ZPROJ: projectile charge for heavy-particle excitation
