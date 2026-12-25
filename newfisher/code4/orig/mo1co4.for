      module mo1co4 
      implicit none
      integer, public, parameter :: 
     +     nXE= 4              ! number of chemical elements (XE) in present simulation: 
c                                nX= 1,2,3,4 is Fe,Cr,Ni,Mn 
      integer, public :: 
     +     FSS(nXE), HSS(nXE), ! First & H-like Spectroscopic Symbol (SpS) in database (DaBa); FSS can be any, but it must have > 1 energy levels (ELs)
     +     Nnu(nXE),           ! nuclei order # in databases = the number of "non-AI" Energy Levels (ELs) 
     +     NST(nXE)            ! number of ELs in each of 4 DaBa [non-AI and AI] : .

      integer, public, parameter :: 
     +     nQSm = 500,         ! max over elements number of ELs. Integer "nQSm" must be <= 2300  
     +     HSSm = 36,                   ! max SpS of H-like ion in DaBa;
     +    Nwork = 50+ 12*nQSm+ nQSm**2  ! For NAG d02eaf work Area 'WEAF'	
      integer, public, parameter :: 
     +   nvL = 20000, ! Reserved number of hv-grid points. True number of v-points "nvM" <= "nvL" in defined in "vGrid" subr"
     +   MNL = 12000, ! Reserved number of spectral lines of all elements (sum), see file "LineList.dat"
     +   LaMx = 2,    ! Number of zones
     +   mSpe = 8,    ! Max Number of frames (spectrograms) or t-points for side-on images.
     +   ntp= mSpe+2, ! Number of t-points in Scenario 
     +   mDet = 9,    ! Number of diagnostics (4 spectrometers + 2 imaging cameras + 3 power detectors)
     + mxPoRes= 1000, ! Reserved max number of hv points in input files of spectral response of each detector 
     + LOSnMx = 200,  ! Reserved max number of LoSs must be >= Nh and Nr, see Params. r that is the number of coaxial tubes (Nr=Nr1+Nr2).
     + diLOSn = 3,    ! Number of "diagnostic" LOSs    
     +   imgs = 2,    ! Number of imaging cameras    
     +    nPD = 3,    ! number of Power Detectors
     +   nHDpo=35,    ! For Cylindrical K13: number (35) of H/D lines    in file "K13cyPap.inp" 
     +  nTARpo=40     ! For Cylindrical K13: number (40) of tauR columns in file "K13cyPap.inp"
       
      real(8), public, parameter ::    
     +   c    = 2.99792458d10,  ! cm/s  ADT  
     +   elma = 9.1093897d-28,  ! g; electron mass
     +   Uam  = 1.6605402d-24,  ! g; atomic mass unit
     +   e2   = 23.07077d-20,   ! CGS; note e2 = har[eV] * a0[cm] *BolEr
     +   a0   = 0.52917725d-8,  ! cm, Bohr radius 
     +   BolJ = 1.6021773d-19,  ! J/eV  Boltzmann
     +   BolEr= 1.6021773d-12,  ! Erg/eV  Boltzmann
     +   RyeV = 13.605698,      ! eV, Rydberg E, Martin-Wiese, Atomic Spectroscopy (3) 
     +   har  = 2.d0*RyeV,      ! eV; hartree, AU unit of energy
     +   hPL  = 4.1356692d-15,  ! eV*s;  Planck
     +   pin  = 3.14159265d0,
     +   ToPi = 2.d0*pin, 
     +   FoPi = 4.d0*pin, 
     +   hBar = hPL/ToPi,       ! eV*s;  Planck bar        
     +   eVA  = 12398.424d0,    ! A*eV;  hv(eV)*Lambd(A)
     +   Ampli= 2.362d-13,      ! 8*pi/sqrt(3) * pi*ao^2 * Ry^2  for VR       
     +   zero = 0.d0,
     +   one  = 1.d0,
     +   two  = 2.d0,			                          
     +  third = one/3.d0,
     +   sqpi = 1.77245385d0,  ! sqrt(pin)
     +   CoSp = 3.d0/FoPi,     ! for volume of sphere
     +   tol  = 1.d-3,     ! tolerance in NAG d01;  must be <= 10^-7. Checked by using equal GT for cells #1 & #3 in z1518 with RF=0
     +  tolD02= 1.d-7,     ! tolerance in NAG d02;  NOTE: at some t-step it gave "SumPOP-1 > d-8", thus I allowed "SumPOP-1" up to d-7, see "My STOP after d02"  
     +   MuAU = Uam/elma   ! proton mass in e-mass units, i.e. in AU        

      character*24, public :: QSname(nQSm,nXE)     ! name of EL according to 'QSs.....inp'
      character*9,  public :: title, empty, comme  ! in reading input files

      integer, public :: 
     +  nuAS(HSSm,nXE),   ! Number of AutoIonizing (AI) ELs in each SpS
     +  nuQS(HSSm,nXE),   ! Number of non-AI ELs in each SpS via "QSs.inp"
     +  nuGS(HSSm+1,nXE),                ! EL# of ground state ("GrSt")'s of each SpS, including nucl.
     +  kAI1(HSSm,nXE), kAI2(HSSm,nXE),  ! for AI ELs of each SpS, their first & last # in total list of ELs
     +  kiSS(nQSm,nXE),  pqn(nQSm,nXE),  ! SpS of each EL & XE;  For each EL: principal quantum number of outer shell
     +   nu1(nQSm,nXE),  nu2(nQSm,nXE),  ! Level order # in Z-stage, Level order ## in total list
     +  eqEL(nQSm,nXE),  orb(nQSm,nXE),  ! number of equivalent electrons in nl-subshell; orbital q.n.
     +  MthdEX(nQSm,nQSm,nXE),           ! formula # for fitting e-impact excitation cross-section of high-Z dopant 
     +  nX3(MNL), nUp(MNL), nLo(MNL), ! XE and EL serial numbers of Upper & Lower levels of spectral line after ordering the lines over hv
     +  nUph(MNL,nXE), nLoh(MNL,nXE), ! same prior to the ordering
     +  LastAI(nXE),                     ! EL-List number of the last AI EL;  calculated in "Intro"
     +  linM(nXE),      ! number of spectral lines in [hvmin, hvmax] domain
     +  AskInf(100),    ! number of Kr energy levels to be given PM-info in file (49                  
     +  npInpRes(mDet), ! number of hv points in input file of Spectral Response of each detector, see DATA  
     +  nXinf,          ! element # for which you want info regarding contacts of ELs
     +  nqInf, ! For how many ELs (<101) of this element?
     +  LaInf, ! For what zone# ?
     +  Nh,    ! number of plane layers _|_ z-axis
     +  Nr1,   ! number of coaxial tubes within Core (La=1)
     +  Nr2,   ! number of coaxial tubes within Halo (La=2)
     +  Nr,    ! number of coaxial tubes || z-axis, Nr = Nr1+Nr2
     +  linM4, ! number of spectral lines in [hvmin, hvmax] domain (sum over XE) 
     +  La,    ! serial # of plasma layer under study (w-layer)
     +  nX,  ! variable (current) number of Chemical Element (XE)
     +  aPIR,        ! number of element for which PIR/PI shown in files "PIR...dat", (540+La  
     +  nvM, LastFr,             ! number of hv-points in full interval, see subr "hvPoints"   
     +  k, kf, j, i, iX, iv, iw, ! variable integers
     +  itR, iHD, iL,            ! for K13
     +  kw, k7, k1, k2, kU, kL,  
     +  iSS, jSS, kQS, kS, nw,   ! variable integers
     +  lin, nLam, n7, lw, nt,   ! variable integers
     +  npts, Nlim, Ifail,       ! integers in D01ahf and d02
     +  Count, StrExc(nXE),  
     +  StrInz(nXE), CountInz, CountExc,  
     +  StrAIw(nXE), CountAIw, CoFr,
     +  nGaLor   ! number of frame to be convolved with Gaussian and Lorentzian instrumental functions.

      real(8), public :: 
     +  diSpIn(nvL, diLOSn), ! Spectral Intensity on exit of "diLOSn" diagnostic LOSs from plasma at ti=tiInf
     +    SpIn(nvL, LOSnMx), ! [W/eV/sr/cm2] Spectral intensity of radiation on exit from plasma
c                            along Nr1+Nr2 same-height parallel side-on LOSs  Nr1+Nr2 must be < LOSnMx 
     +   FrYie(nvL, mSpe),   ! array of 8 frames [J/eV/sr] 
     +    Resp(nvL, mDet),  ! on hv array of the code ("hvV") Spectral Response of each of "mDet" detectors .
     +    SpeY(nvL),        ! t-depe spectral yield [J/eV/sr] gathered since t0 till "StopTime" 
     +     hvV(nvL),        ! [eV] array of hv points
     +   SpPow(nvL),        ! [W/eV/sr] Spectral power radiated by entire plasma towards side-on detector 
     +   SpInEf(LaMx,nvL),  ! [W/eV/sr/cm2] OMEGA-mean, volume-mean intensity of radiation in 2 zones 
     +  SpInDir(6,200,200), ! [W/eV/sr/cm2] SpIn from 6 directions in computation of "SpInEf(iv,Halo)" 
     +  OmegaSum(200,200),  ! "200,200" are reserved numbers of tubes & layers; == reserved number of LoSs "LOSnMx"    

     +  absoFF(nvL), emisFF(nvL),  
     +  absoBF(nvL), emisFB(nvL),  
     +  absoBB(nvL), emisBB(nvL),  
     +  EmTot(LaMx, nvL),         ! plasma emissivity [W/cc/sr/eV] in LaMx shells 
     +  AbTot(LaMx, nvL),         ! plasma absorption coefficient corrected for stimulated emission [1/cm] in the same shells
     +  emisFBx(nvL,nXE),         ! in EmiAbso subr
     +  absoBFx(nvL,nXE),  

     +  Image(imgs, LOSnMx), 

     + hvRes(mxPoRes,mDet),    ! hv array of input file "InpResp1.inp"   
     + InRes(mxPoRes,mDet),    ! on this "input" hv array, spectral response of "mDet" detectors
     +     LvJW(LaMx, nXE, nQSm),  ! LEVEL Stark width [eV], J-formulary 
     +   LvLorW(LaMx, nXE, nQSm),  ! same corrected for uncertainty principle
     +    PI(HSSm,nXE),            ! Ionization Potential of each GS, table value
     +   PIR(HSSm,nXE,LaMx),  ! Ionization Potential of each GS, reduced by continuum lowering
     +   DPI(HSSm,nXE,LaMx),  ! Continuum lowering

     +     E(nQSm,nXE),       ! EL Energy relative to THIS-SS ground state
     +    g0(nQSm,nXE),       ! EL degeneracy: table value
     +    BE(nQSm,nXE,LaMx),  ! Binding Energy of each EL 'ti'-corrected in 'AtKins' after continuum lowering
     +   BEp(nQSm,nXE,LaMx),  ! after 'call AtKins', 'tf'-Binding Energy of w-layer is saved until next visit to this 'La'; then previous-t BE may be needed for restart of dead EL.
     +   bra(nQSm,nQSm,nXE),  ! with FAC bases, we assign bra= 1/0 based on yes/no single-e ioniz cross-Sec for this i/f couple in "InzXE....inp" file.  
     +     A(nQSm,nQSm,nXE),  ! Einstein A coef [1/s]
     +  WAiz(nQSm,nQSm,nXE),  ! AutoIoniz Probability [1/s]
     +   flu(nQSm,nQSm,nXE),  ! Correct-sign (>0) Absorption Oscillator Strength
     +    Ax(nQSm,nQSm,nXE),  ! Ax-Fx are 6 coefs used in fitting formulae for 
     +    Bx(nQSm,nQSm,nXE),  ! e-impact excitation cross-sections 
     +    Cx(nQSm,nQSm,nXE),   
     +    Dx(nQSm,nQSm,nXE),
     +    Ex(nQSm,nQSm,nXE), 
     +   Aix(nQSm,nQSm,nXE),  ! Aix-Dix are 4 coefs of e-impact ioniz cross-section of high-Z dopant, see "Inz.inp"
     +   Bix(nQSm,nQSm,nXE),  
     +   Cix(nQSm,nQSm,nXE), 
     +   Dix(nQSm,nQSm,nXE),
     +   Eix(nQSm,nQSm,nXE),  ! Eix-Hix are 4 coefs of photo-ioniz cross-section of high-Z dopant, see "Inz.inp"
     +   Fix(nQSm,nQSm,nXE), 
     +   Gix(nQSm,nQSm,nXE), 
     +   Hix(nQSm,nQSm,nXE), 
     +   Eth(nQSm,nQSm,nXE),  ! State-to-state Ionization Threshold (for ioniz cross-secs) 
     +    WI(nQSm,nQSm),                   ! single ionization probability (1/s), removal of one electron per e-impact
     +   WEX(nQSm,nQSm),  WDX(nQSm,nQSm),  ! e-impact excitation & deexcitation probabilities (1/s)
     +   WRR(nQSm,nQSm),  WTB(nQSm,nQSm),  ! radiative & 3-body recombination probabilities (1/s)
     +  WInd(nQSm,nQSm),  Wab(nQSm,nQSm),  ! induced emission & Photo(BB)absorption probabs (1/s)
     +  WPhI(nQSm,nQSm), WiRR(nQSm,nQSm),  ! photoIonization & induced RR probabs, 1/s
     +   WDC(nQSm,nQSm),                   ! probability of Dielectronic Capture into AI EL of He-like & Li-like ions
     +   EAI(nQSm,nQSm,nXE),  ! FACn energy of AI transition (column "DE[eV]" in "AIw.inp)"    
     +    PM(nQSm,nQSm),      ! Probability Mtrx [1/s], t-Scale=10^40 for d02
     +  Wout(nQSm),             ! EL depletion rate, PM(k,k)= -Wout(k)  
     +  WoutXE(nQSm,nXE,LaMx),  ! "Wout" remembered for each XE for Stark
     +  POP(nQSm),              ! relative abundance of ELs
     +  POPi(nQSm, nXE, LaMx),  ! ti-values of EL POP saved La,nX-dependent 
     +  POPf(nQSm, nXE, LaMx),  ! save as 'tf" value for loading in POPs in Scenario for next ti
     +  POPZ(HSSm+1,nXE,LaMx),  ! relative abundance of ionization stages, including nucl, which has SS= HSS+1 
     +  HoF(nXE+1),             ! Holtzmark Fo-field [a.u.] due to i of one XE or electrons, J (3.49) 
     +  niFra(nXE,LaMx),        ! fraction of XE in total ion number density DenI(La) [i/cc]
     +  WEAF(Nwork),      ! NAG params and WorkArea 
     +    FrP(mSpe), ! time [s] of centers of "mSpe" frames  
     +  diFrP(mSpe), ! time [s] of "mSpe" frames from "diagnostic" LOSs  
     +   tPo(ntp),  ! t-points including t=0 and 1 point after last spectra printout
     +   HHt(ntp),  ! height [cm] of plasma cylinder in prescribed t-points
     +   R1t(ntp),  ! radius [cm] of Core in prescribed t-points
     +   R2t(ntp),  ! radius [cm] of Halo in prescribed t-points
     +   W1D(ntp),       ! w-array for reading strings of Params2.inp
     +  ni1t(ntp, LaMx),      ! t-points of ion number density of XE=1 [i/cc] in La
     +  to1t(ntp, LaMx, nXE), ! ni(nX)/ni(1) at t(i) in La
     +   Tet(ntp, LaMx),      ! t-points of Te [eV] in La
     +   TDt(ntp, LaMx), ! t-points of Doppler temperature [eV] in La
     +   bpt(ntp, LaMx), ! t-points of e-beam part of EED in La
     +   bct(ntp, LaMx), ! t-points of e-beam center [eV] in e-beam part of EED in La
     +   bwt(ntp, LaMx), ! t-points of e-beam width  [eV] in e-beam part of EED in La
     +   ceR(LaMx),      ! [cm] outer radius of spherical zone            
     +   Te(LaMx),    ! electron  temperature in La-layer [eV], prescribed in Scenario
     +   TD(LaMx),    ! Doppler temperature in La-layer [eV], prescribed in Scenario
     +   Tion(LaMx),  ! ion temperature (is used only for Stark width) 
     +   Den(nXE,LaMx), ! ion number density [i/cc] of all XE in each "La"   
     +   DenI(LaMx),    ! total (all-XE) ion density, i/cc  
     +   Dene(LaMx),    ! electron density, e/cc
     +   ZC(nXE,LaMx),            ! each-XE mean ion charge  
     +   ZC1(LaMx), ZC1pr(LaMx),  ! mean (all-XE, all-SS, inclu atoms) ion charge 
c    +   kRp(k13po), Ksp(k13po),  ! 119-point fit to spherical K13 function Ks(kR) 
     +   WSr(nXE+1),              ! Wigner-Seitz radius for ions of same XE or electrons
     +   Deb(nXE+1), ! Debye radius via ions of one XE or electrons
     +   DeF(nXE+1), ! "Full" Debye radius of XE [(3.5) via all spacies lighter than XE or equal to XE]
     +   ipp(nXE+1),     ! JS-factor ita/pp (3.51a)   
     +   irp(nXE+1,nXE), ! JS-factor ita/rp (3.51b) depends on both: emitter & perturber   
     +   fre(nXE+1,nXE), ! microfield frequency due to perturbers of one type JS (3.50), depends on both: emitter & perturber 
     +   Wqs(nXE+1),     ! Level quasistatic Stark width due to perturbers of one type (ions of each XE & electrons); JS (3.51) 
     +   vel(nXE+1),  ! A.U., thermal velo of perturbing ions or electrons as defined by JS (3.11)
     +   R352(nXE+1), ! ratio JS (3.52)
     +   f353(nXE+1), ! ratio JS (3.53)
     +   Sta(nXE+1),  ! A.U., LEVEL Stark width due to perturbers of one type JS (3.54)
     +   Sah(LaMx),   ! Sah = Dene(La)*(one-bp(La))/(6.03717d21*Te(La)**1.5d0)
     +   SigMax(LaMx), ! Geom upper limit required in ionization because of assumed scaling over X=E/BEk in FACn Sig(X) while BEk can drop low at high density  
     +   DiAU(nXE),    ! ion density in "ions per a0^3", i.e. ni [i/cc] * 1.48185e-25 cc 
     +   AtMass(nXE),     ! ion mass in [a.u.] & [g].   Amass= AtMass*1.66054d-24 

     +   fK13(nHDpo, nTARpo),  
     +   HtoD(nHDpo), tauR(nTARpo), 

     +   ExInzE, ExInzR,  ! Ioniz+Excit part of Internal E [eV/HP] & it's Growth rate [eV/s/HP]
     +   Norm(MNL,LaMx),          ! integral of the line shape: it becomes < 1 after hard wings cut & must be used for re-norm of the shapes to 1 
     +   hvCh(MNL,nXE), hvC(MNL), ! Spectral line Centers before & after hv-regulation
     +   QMlimit(MNL,LaMX,nXE),      ! Lower limit for LEVEL width from uncertainty principle   
     +   LineLorFWmin(MNL,LaMx,nXE), ! Lower limit for LINE width 
c     +   fwTiKvC(LaMx,nXE), 
c     +   fwTUKvC(LaMx,nXE),     ! for-broadening info
     +   FWkVcGAU(LaMx,nXE),     ! FWHMgau/hvC via TD, same for all lines of XE. 
     +   FWevLor(MNL,LaMx,nXE),  ! Lorentzian (Stark) part of FWHM [eV]  
     +   Xc(LaMx), uC(LaMx),     ! X-coord of the La-center & plasma flow velocity re-calculated to the cell center 
     +   dis(mSpe),          ! distance to periph LOS in TREX scans
     +   DiZ2(LaMx),                             ! XE-sum of Den*Z^2 for FF emission
     +   Zdot(LaMx), ZdotPr(LaMx), ZdotN(LaMx),  ! XE-mean dZ/dt; revious
     +   dZpdt(nXE),                             ! XE-resolved dZ/dt
     +   bp(LaMx), bc(LaMx), bw(LaMx),  ! params of e-beam for non=Maxw EED (given by "bp > 0."), see EED function 
     +   hehv(30), dvKv(30),            ! hard edge of domain in hvV(iv) array, between-points interval (dv/v) in each domain 
     +   rdi(diLOSn),        ! distanse between r=0 and "diagnostic" LOS  
     +   hvPrint1, hvPrint2, ! [eV] spectral edges of Print-Out interval of "Frames.dat"  
     +   hvPrint3(diLOSn),   ! [eV] soft edges of hv-intervals resolved by spectrometers 2,3,4 (here "diLOSn"=3 "diagnostic" LoSs)
     +   hvPrint4(diLOSn),   ! [eV] hard edges of 
     +   PDsign(nPD),    
     +   PowDet, HH,   ! HH is heigt of cylinder    
     +   hveV, LambA,  
     +   tiInf,        ! time to display "...LineInfo.dat", "...EmiAbso.dat", "EffSpIns.dat", "AlongCeLOS.dat"  
     +   domNu,        ! number of domains in array of photon energy points, hvV(iv) 
     +   hvMin, hvMax, ! edges of the v-grid [eV] from FLAG
     +   totSt,        ! A.U., LEVEL Stark width due to all e,i 
     +   wwr, tiS, tfS, ! work ratio
     +   TeAU, TiAU,    ! Te, Ti in A.U. = hartree = 2*Ry = 27.211396 eV
     +   DeAU,       ! electron density in "e per a0^3", i.e. ne [e/cc] * 1.48185e-25 cc 
     +   Amass,      ! ion mass [g],   Amass= AtMass(nX)*1.66054d-24 
     +   AulMin,     ! Min allowed value of Einst A() coef. If A() < AulMin, we replace it by A() =0 in "Intro" 
     +   fluMin,     ! Min allowed value of Abso OscStrenght. If f() < fluMin, we replace A bt 0 in "Intro" 
     +   DE, BEk,    ! E betw two levels under consideration, E required for any 'k'-->'kf' transition, init energy of free el in fb trans. 
     +   stopTime,     ! time to stop the run [s].  Instant chosen for CRE calculations, both from FLAG 
     +   SumP, Scale,  ! sum POP 
     +   tstep, ti, tf,   ! time-step [s]. Initial & final instants of present time-step: tf= ti+ tstep; tm=(ti+tf)/2. Start-value of "ti".
     +   strt, tm, rer,   ! used in D01ahf(...)
     +   TeDotFrE, to1w,  ! part of 'dTe/dt', namely, what is due to thermalization of fresh electrons to 'Te'
     +   Zw, wtot, wtot1, ! w-var for Zbar and CPpCm in 'AtKins' 
     +   POPk, POPkr,     ! used for PhI with  
     +   rPSI, distII,    ! used in functions SigExc, SigInz, SigPhi for avoiding too large values via FAC fit errors.  No corre in REVERSE processes as (1) they are expre via direct & (2) must provide equilibration.             
     +   upTB, Incr, frac,  
     +   ReduReso, ReReiv,    
     +   R1, R2, R3,      ! [cm] more practical than "CeR(La)"; t-dependent  
     +   L1, L2, L3, 
     +   So1, So2,  
     +   dh, dr1, dr2, ab1, ab2,  pa1, pa2, pa3, Vco, Vha,
     +   ta1, ta2, ta3,
     +   uTi, nDE,       ! [cm/s] mean thermal velo of ion
     +   FrL,            ! duration of x-ray frame;   
     +   hvKey, WingCut, ! restricts hv-length of line wing via Wing = hvC(line)*WingCut      
     +   Wing, dhv, ww,  
     +   MaxExch, POPexch, 
     +   AsumU, AsumL, Asum,
     +   minGaLor, maxGaLor, ! Edges of instr-conv interval [eV]    
     +   Ains, Bins, Cins    ! constants of quadratic fit to FWHM/hv of instrumental Gaussian (or Lorentzian),

      DATA npInpRes /9, 9, 9, 9, 9, 9, 9, 9, 9  /  ! "number of hv points in input file of 
c                                                     Spectral Response of each of "mDet" detectors  
      end module	  

