!============================================!
!   Compute crown ratios and crown changes   !
!============================================!
! SN $Id$
! SN implementation of CROWN, CRCONS (MOD12 + SP10), renamed CROWN_SN,
! CRCONS_SN. The SN BINDIMPL routine binds them to the dispatcher in
! dispatch/crown_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CROWN_SN_MOD
  implicit none
  private
  public :: CROWN_SN, CRCONS_SN

contains

  subroutine CROWN_SN
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTP1, CFG_MAXTRE
    use RANN_MOD, only: RANN
    use DUBSCR_MOD, only: DUBSCR
    use DBCHK_MOD, only: DBCHK
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use ARRAYS_MOD, only: DBH, HT, HTG, ICR, IND, IND1, ISP, ITRUNC, NORMHT
    use PLOT_MOD, only: FINT, ORMSQD, RELDEN, SDIAC, TPROB, SDIDEF
    use CONTRL_MOD, only: LSTART, ICYC, IREC2, ITRN, JOSTND, ISCT, ISPGRP
    implicit none

    !  THIS SUBROUTINE IS USED TO DUB MISSING CROWN RATIOS AND
    !  COMPUTE CROWN RATIO CHANGES FOR TREES THAT ARE GREATER THAN
    !  3 INCHES DBH.  THE EQUATION USED PREDICTS CROWN RATIO FROM
    !  HABITAT TYPE, BASAL AREA, CROWN COMPETITION FACTOR, DBH, TREE
    !  HEIGHT, AND PERCENTILE IN THE BASAL AREA DISTRIBUTION.  WHEN
    !  THE EQUATION IS USED TO PREDICT CROWN RATIO CHANGE, VALUES
    !  OF THE PREDICTOR VARIABLES FROM THE START OF THE CYCLE ARE USED
    !  TO PREDICT OLD CROWN RATIO, VALUES FROM THE END OF THE CYCLE
    !  ARE USED TO PREDICT NEW CROWN RATIO, AND THE CHANGE IS
    !  COMPUTED BY SUBTRACTION.  THE CHANGE IS APPLIED TO ACTUAL
    !  CROWN RATIO.  THIS ROUTINE IS CALLED FROM **CRATET** TO DUB
    !  MISSING VALUES, AND BY **TREGRO** TO COMPUTE CHANGE DURING
    !  REGULAR CYCLING.  ENTRY **CRCONS** IS CALLED BY **RCON** TO
    !  LOAD MODEL CONSTANTS THAT ARE SITE DEPENDENT AND NEED ONLY
    !  BE RESOLVED ONCE.  A CALL TO **DUBSCR** IS ISSUED TO DUB
    !  CROWN RATIO WHEN DBH IS LESS THAN 3 INCHES.  PROCESSING OF
    !  CROWN CHANGE FOR SMALL TREES IS CONTROLLED BY **REGENT**.

    !  MEAN CROWN RATIO MODEL FUNCTIONS ARE SPECIES DEPENDENT

    !     MCREQN  -- PARAMETERS USED TO CALCULATE MEAN CROWN RATIO (MCR)
    !                MCREQN(6,MAXSP)
    !                MCREQN(1,MAXSP) = 1.0  HRCL HOERL'S EQUATION
    !                MCREQN(1,MAXSP) = 2.0  PWR POWER EQUATION
    !                MCREQN(1,MAXSP) = 3.0  LIN LINEAR EQUATION
    !                MCREQN(1,MAXSP) = 4.0  LOG LOGARITHMIC EQUATION
    !                MCREQN(1,MAXSP) = 5.0  INVERSE OR HYPERBOLIC EQUATION

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    real    :: CRNEW(MAXTRE),WEIBUL(5,MAXSP)
    integer :: ISORT(MAXTRE)
    real    :: CRNMLT(MAXSP),DLOW(MAXSP),DHI(MAXSP)
    integer :: MYACTS(1)
    real    :: PRM(5)
    integer :: ICFLG(MAXSP)
    real    :: MCREQN(6,MAXSP)
    integer :: JJ,NTODO,I,NP,IACTK,IDATE,IDT,ISPCC,IGRP,IULIM,IG,IGSP
    integer :: ISPC,I1,I2,I3,ICRI,J,IMCREQ,J1
    real    :: RELSDI,AMCR,BMCR,CMCR,ACRNEW,A,B,C,SCALE,X,RNUMB
    real    :: CR,CL,HD,HN,CRMAX,CRLN,PDIFPY,CHG,D
    data MYACTS/81/

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'CROWN',5,ICYC)

    if (DEBUG) write(JOSTND,3)ICYC
    3 format(' ENTERING SUBROUTINE CROWN  CYCLE =',I5)

    ! INITIALIZE CROWN VARIABLES TO BEGINNING OF CYCLE VALUES.

    if (LSTART) then
       do JJ = 1,CFG_MAXTRE
          CRNEW(JJ) = 0.0
          ISORT(JJ) = 0
          10 continue
       end do
    end if

    !  DUB CROWNS ON DEAD TREES IF NO LIVE TREES IN INVENTORY

    if ((ITRN.le.0).and.(IREC2.lt.CFG_MAXTP1))go to 74

    ! IF THERE ARE NO TREE RECORDS, THEN RETURN

    if (ITRN.eq.0) then
       return
    else if (TPROB.le.0.0) then
       do I = 1,ITRN
          ICR(I) = ABS(ICR(I))
       end do
       return
    end if

    !  PROCESS CRNMULT KEYWORD.

    call OPFIND(1,MYACTS,NTODO)
    if (NTODO .eq.0)go to 25
    do I = 1,NTODO
       call OPGET(I,5,IDATE,IACTK,NP,PRM)
       IDT = IDATE
       call OPDONE(I,IDT)
       ISPCC = INT(PRM(1))

       !  ISPCC<0 CHANGE FOR ALL SPECIES IN THE SPECIES GROUP
       !  ISPCC=0 CHANGE FOR ALL SPEICES
       !  ISPCC>0 CHANGE THE INDICATED SPECIES

       if (ISPCC .lt.0) then
          IGRP = -ISPCC
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             if (PRM(2) .ge.0.0)CRNMLT(IGSP) = PRM(2)
             if (PRM(3) .gt.0.0)DLOW(IGSP) = PRM(3)
             if (PRM(4) .gt.0.0)DHI(IGSP) = PRM(4)
             if (PRM(5) .gt.0.0)ICFLG(IGSP) = 1
             21 continue
          end do
       else if (ISPCC .eq.0) then
          do ISPCC = 1,CFG_MAXSP
             if (PRM(2) .ge.0.0)CRNMLT(ISPCC) = PRM(2)
             if (PRM(3) .gt.0.0)DLOW(ISPCC) = PRM(3)
             if (PRM(4) .gt.0.0)DHI(ISPCC) = PRM(4)
             if (PRM(5) .gt.0.0)ICFLG(ISPCC) = 1
             22 continue
          end do
       else
          if (PRM(2) .ge.0.0)CRNMLT(ISPCC) = PRM(2)
          if (PRM(3) .gt.0.0)DLOW(ISPCC) = PRM(3)
          if (PRM(4) .gt.0.0)DHI(ISPCC) = PRM(4)
          if (PRM(5) .gt.0.0)ICFLG(ISPCC) = 1
       end if
       24 continue
    end do
    25 continue
    if (DEBUG)write(JOSTND,9024)ICYC,CRNMLT(1:CFG_MAXSP)
    9024 format(/' IN CROWN 9024 ICYC,CRNMLT= ',&
         &I5/((1X,11F6.2)/))

    ! LOAD ISORT ARRAY WITH DIAMETER DISTRIBUTION RANKS.  IF
    ! ISORT(K) = 10 THEN TREE NUMBER K IS THE 10TH TREE FROM
    ! THE BOTTOM IN THE DIAMETER RANKING  (1=SMALL, ITRN=LARGE)

    do JJ = 1,ITRN
       J1 = ITRN - JJ + 1
       ISORT(IND(JJ)) = J1
       11 continue
    end do
    if (DEBUG) then
       write(JOSTND,7900)ITRN,(IND(JJ),JJ = 1,ITRN)
       7900 format(' IN CROWN 7900 ITRN,IND =',I6,/,86(1H ,32I4,/))
       write(JOSTND,7901)ITRN,(ISORT(JJ),JJ = 1,ITRN)
       7901 format(' IN CROWN 7900 ITRN,ISORT =',I6,/,86(1H ,32I4,/))
    end if

    !  ENTER THE LOOP FOR SPECIES DEPENDENT VARIABLES

    do ISPC = 1,CFG_MAXSP
       I1 = ISCT(ISPC,1)
       if (I1.eq.0) go to 70
       I2 = ISCT(ISPC,2)

       ! ESTIMATE MEAN CROWN RATIO FROM SDI, AND ESTIMATE WEIBULL PARAMETERS

       if (SDIDEF(ISPC) .gt.0.) then
          RELSDI = SDIAC / SDIDEF(ISPC)*10.0
       else
          RELSDI = 6.0
       end if
       if (RELSDI .gt.12.0)RELSDI = 12.0
       if (RELSDI .lt.1.0)RELSDI = 1.0

       !  SELECT THE APPROPRIATE FUNCTION BY SPECIES TO CALCULATE THE
       !  MEAN CROWM RATIO (ACRNEW) FROM RSDI

       IMCREQ = INT(MCREQN(1,ISPC))
       go to (100, 200, 300, 400, 500) IMCREQ

       100 continue

       !  HOERL'S EQUATION

       AMCR = MCREQN(2,ISPC)
       BMCR = MCREQN(4,ISPC)
       CMCR = MCREQN(3,ISPC)

       ACRNEW = EXP(AMCR+BMCR*ALOG(RELSDI)+CMCR*RELSDI)

       go to 900

       200 continue

       !  POWER EQUATION

       AMCR = MCREQN(2,ISPC)
       BMCR = MCREQN(4,ISPC)

       ACRNEW = EXP(AMCR+BMCR*ALOG(RELSDI))

       go to 900

       300 continue

       !  LINEAR EQUATION

       AMCR = MCREQN(2,ISPC)
       CMCR = MCREQN(3,ISPC)

       ACRNEW = AMCR + CMCR*RELSDI

       go to 900

       400 continue

       !  LOGARITHMIC EQUATION

       AMCR = MCREQN(2,ISPC)
       BMCR = MCREQN(5,ISPC)

       ACRNEW = AMCR + BMCR*LOG10(RELSDI)

       go to 900

       500 continue

       !  INVERSE OR HYPERBOLIC EQUATION

       AMCR = MCREQN(2,ISPC)
       BMCR = MCREQN(6,ISPC)

       ACRNEW = RELSDI/(AMCR*RELSDI + BMCR)

       900 continue

       !  EVALUATE WEIBULL COEFFICIENTS

       A = WEIBUL(1,ISPC)
       B = WEIBUL(2,ISPC) + WEIBUL(3,ISPC)*ACRNEW
       C = WEIBUL(4,ISPC)
       if (B .lt.3.0) B = 3.0
       if (C .lt.2.0) C = 2.0
       if (DEBUG) write(JOSTND,9001) ISPC,SDIAC,ORMSQD,RELSDI,&
            &ACRNEW,A,B,C,SDIDEF(ISPC),IMCREQ
       9001 format(' IN CROWN 9001 ISPC,SDIAC,ORMSQD,RELSDI,ACRNEW,A,B,',&
            &'C,SDIDEF,IMCREQ = '/1X,I5,F8.2,F8.4,F8.2,F8.2,4F10.4,I10)
       do I3 = I1,I2
          I = IND1(I3)

          !  IF THIS IS THE INITIAL ENTRY TO 'CROWN' AND THE TREE IN QUESTION
          !  HAS A CROWN RATIO ASCRIBED TO IT, THE WHOLE PROCESS IS BYPASSED.

          if (LSTART .and. ICR(I).gt.0)goto 60

          !  IF ICR(I) IS NEGATIVE, CROWN RATIO CHANGE WAS COMPUTED IN A
          !  PEST DYNAMICS EXTENSION.  SWITCH THE SIGN ON ICR(I) AND BYPASS
          !  CHANGE CALCULATIONS.

          if (LSTART) go to 40
          if (ICR(I).ge.0) go to 40
          ICR(I) = -ICR(I)
          if (DEBUG) write (JOSTND,35) I,ICR(I)
          35 format (' ICR(',I4,') WAS CALCULATED ELSEWHERE AND IS ',I4)
          goto 60
          40 continue
          D = DBH(I)

          !  BRANCH TO STATEMENT 58 TO HANDLE TREES WITH DBH LESS THAN 1 IN.
          !  THIS WAS TAKEN OUT FOR THE SN VARIANT

          !      IF(D.LT.1.0 .AND. LSTART) GO TO 58

          !  CALCULATE THE PREDICTED CURRENT CROWN RATIO

          SCALE = (1.0 - .00167 * (RELDEN-100.0))
          if (SCALE .gt.1.0) SCALE = 1.0
          if (SCALE .lt.0.30) SCALE = 0.30
          if (DBH(I) .gt.0.0) then
             X = (real(ISORT(I)) / real(ITRN)) * SCALE
          else
             call RANN(RNUMB)
             X = RNUMB * SCALE
          end if

          if (DEBUG) write(JOSTND,*)' IN CROWN ACRNEW, A,B,C', ACRNEW, A,B,C

          if (X .lt..05) X = .05
          if (X .gt..95) X = .95
          CRNEW(I) = A + B*((-1.0*ALOG(1-X))**(1.0/C))

          !  WRITE DEBUG INFO IF DESIRED

          if (DEBUG)write(JOSTND,9002) I,X,CRNEW(I),ICR(I)
          9002 format(' IN CROWN 9002 WRITE I,X,CRNEW,ICR = ',I5,2F10.5,I5)

          !  COMPUTE THE CHANGE IN CROWN RATIO
          !  CALC THE DIFFERENCE BETWEEN THE MODEL AND THE OLD(OBS)
          !  LIMIT CHANGE TO 1% PER YEAR

          if (LSTART .or. ICR(I).eq.0) go to 9052
          CHG = CRNEW(I) - real(ICR(I))
          PDIFPY = CHG/real(ICR(I))/FINT
          if (PDIFPY.gt.0.01)CHG = real(ICR(I))*(0.01)*FINT
          if (PDIFPY.lt.-0.01)CHG = real(ICR(I))*(-0.01)*FINT
          if (DEBUG)write(JOSTND,9020)I,CRNEW(I),ICR(I),PDIFPY,CHG
          9020 format(/'  IN CROWN 9020 I,CRNEW,ICR,PDIFPY,CHG =',&
               &I5,F10.3,I5,3F10.3)
          if (DBH(I).ge.DLOW(ISPC) .and. DBH(I).le.DHI(ISPC)) then
             CRNEW(I) = real(ICR(I)) + CHG * CRNMLT(ISPC)
          else
             CRNEW(I) = real(ICR(I)) + CHG
          end if
          9052 ICRI = INT(CRNEW(I)+0.5)
          if (LSTART .or. ICR(I).eq.0) then
             if (DBH(I).ge.DLOW(ISPC) .and. DBH(I).le.DHI(ISPC)) then
                ICRI = INT(real(ICRI) * CRNMLT(ISPC))
             end if
          end if

          ! CALC CROWN LENGTH NOW

          if (LSTART .or. ICR(I).eq.0)go to 55
          CRLN = HT(I)*real(ICR(I))/100.

          ! CALC CROWN LENGTH MAX POSSIBLE IF ALL HTG GOES TO NEW CROWN

          CRMAX = (CRLN+HTG(I))/(HT(I)+HTG(I))*100.0
          if (DEBUG)write(JOSTND,9004)CRMAX,CRLN,ICRI,I,CRNEW(I),&
               &CHG
          9004 format(' CRMAX=',F10.2,' CRLN=',F10.2,&
               &' ICRI=',I10,' I=',I5,' CRNEW=',F10.2,' CHG=',F10.3)

          ! IF NEW CROWN EXCEEDS MAX POSSIBLE LIMIT IT TO MAX POSSIBLE

          if (real(ICRI).gt.CRMAX) ICRI = INT(CRMAX+0.5)
          if (ICRI.lt.10.and. CRNMLT(ISPC).eq.1.0)ICRI = INT(CRMAX+0.5)

          !  REDUCE CROWNS OF TREES  FLAGGED AS TOP-KILLED ON INVENTORY

          55 if (.not.LSTART .or. ITRUNC(I).eq.0) go to 59
          HN = real(NORMHT(I))/100.0
          HD = HN-real(ITRUNC(I))/100.0
          CL = (real(ICRI)/100.)*HN-HD
          ICRI = INT((CL*100./HN)+.5)
          if (DEBUG)write(JOSTND,9030)I,ITRUNC(I),NORMHT(I),HN,HD,&
               &ICRI,CL
          9030 format(' IN CROWN 9030 I,ITRUNC,NORMHT,HN,HD,ICRI,CL = ',&
               &3I5,2F10.3,I5,F10.3)

          !  CROWNS FOR TREES WITH DBH LT 3.0 IN ARE DUBBED HERE.  NO CHANGE
          !  IS CALCULATED UNTIL THE TREE ATTAINS A DBH OF 3 INCHES.

          !  THIS WAS TAKEN OUT FOR THE SN VARIANT

          59 continue
          if (ICRI.gt.95) ICRI = 95
          if (ICRI .lt.10.and. CRNMLT(ISPC).eq.1) ICRI = 10
          if (ICRI.lt.1)ICRI = 1
          ICR(I) = ICRI
          60 continue
       end do
       if (LSTART .and. ICFLG(ISPC).eq.1) then
          CRNMLT(ISPC) = 1.0
          ICFLG(ISPC) = 0
       end if
       70 continue
    end do
    74 continue

    !  DUB MISSING CROWNS ON CYCLE0.00DEAD TREES.

    if (IREC2.gt. CFG_MAXTRE) go to 80
    do I = IREC2,CFG_MAXTRE
       if (ICR(I) .gt.0) go to 79
       ISPC = ISP(I)
       D = DBH(I)
       call DUBSCR (D,CR)
       ICRI = INT(CR*100.0 + 0.5)
       if (ITRUNC(I).eq.0) go to 78
       HN = real(NORMHT(I))/100.0
       HD = HN-real(ITRUNC(I))/100.0
       CL = (real(ICRI)/100.)*HN-HD
       ICRI = INT((CL*100./HN)+.5)
       78 continue
       if (ICRI.gt.95) ICRI = 95
       if (ICRI .lt.10) ICRI = 10
       ICR(I) = ICRI
       79 continue
    end do

    80 continue
    if (DEBUG)write(JOSTND,9010)ITRN,(ICR(JJ),JJ = 1,ITRN)
    9010 format(' LEAVING CROWN 9010 FORMAT ITRN,ICR= ',I10,/,&
         &43(1H ,32I4,/))
    if (DEBUG)write(JOSTND,90)ICYC
    90 format(' LEAVING SUBROUTINE CROWN  CYCLE =',I5)
    return
    entry CRCONS_SN

    !  ENTRY POINT FOR LOADING CROWN RATIO MODEL COEFFICIENTS

    !     MCREQN  -- PARAMETERS USED TO CALCULATE MEAN CROWN RATIO (MCR)
    !                MCREQN(MAXSP,1) = 1.0  HRCL HOERL'S EQUATION
    !                MCREQN(MAXSP,1) = 2.0  PWR POWER EQUATION
    !                MCREQN(MAXSP,1) = 3.0  LIN LINEAR EQUATION
    !                MCREQN(MAXSP,1) = 4.0  LOG LOGARITHMIC EQUATION
    !                MCREQN(MAXSP,1) = 5.0  INVERSE OR HYPERBOLIC EQUATION
    !                MCREQN(MAXSP,2) = a COEFFICIENT
    !                MCREQN(MAXSP,3) = c COEFFICIENT
    !                MCREQN(MAXSP,4) = b COEFFICIENT
    !                MCREQN(MAXSP,5) = b COEFFICIENT IN LOG FUNCTION
    !                MCREQN(MAXSP,6) = b COEFICIENT IN INVERSE FUNCTION

    data ((MCREQN(I,J), I = 1,6),J = 1,15) /&
         &3.0,   63.51    , -0.09    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   67.64    , -2.25    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   63.51    , -0.09    ,  0.00    ,    0.00     ,   0.00,&
         &4.0,   54.0462  ,  0.00    ,  0.00    ,  -18.2118   ,   0.00,&
         &4.0,   47.7297  ,  0.00    ,  0.00    ,  -16.352    ,   0.00,&
         &4.0,   42.8255  ,  0.00    ,  0.00    ,  -15.0135   ,   0.00,&
         &2.0,   4.17     ,  0.00    , -0.23    ,    0.00     ,   0.00,&
         &4.0,   42.84    ,  0.00    ,  0.00    ,   -5.62     ,   0.00,&
         &4.0,   45.8231  ,  0.00    ,  0.00    ,  -13.8999   ,   0.00,&
         &1.0,   4.3546   ,  0.0163  , -0.5034  ,    0.00     ,   0.00,&
         &1.0,   3.8904   ,  0.0478  , -0.3565  ,    0.00     ,   0.00,&
         &3.0,   51.8     , -0.8     ,  0.00    ,    0.00     ,   0.00,&
         &1.0,   3.8284   ,  0.0172  , -0.2234  ,    0.00     ,   0.00,&
         &1.0,   4.1136   ,  0.007   , -0.331   ,    0.00     ,   0.00,&
         &4.0,   48.2413  ,  0.00    ,  0.00    ,  -10.1014   ,   0.00/
    data ((MCREQN(I,J), I = 1,6),J = 16,30) /&
         &4.0,   36.0855  ,  0.00    ,  0.00    ,   -5.4737   ,   0.00,&
         &3.0,   63.51    , -0.09    ,  0.00    ,    0.00     ,   0.00,&
         &4.0,   53.1867  ,  0.00    ,  0.00    ,   -9.4122   ,   0.00,&
         &4.0,   61.9643  ,  0.00    ,  0.00    ,   -22.3363  ,   0.00,&
         &4.0,   46.1653  ,  0.00    ,  0.00    ,   -6.088    ,   0.00,&
         &3.0,   42.98    ,  0.55    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   48.2     , -0.01    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   42.13    , -0.1     ,  0.00    ,    0.00     ,   0.00,&
         &1.0,   3.7275   ,  0.0282  , -0.1124  ,    0.00     ,   0.00,&
         &1.0,   3.8785   ,  0.0171  , -0.1749  ,    0.00     ,   0.00,&
         &1.0,   3.9904   ,  0.0171  , -0.1496  ,    0.00     ,   0.00,&
         &1.0,   3.9939   ,  0.0238  , -0.2117  ,    0.00     ,   0.00,&
         &4.0,   48.03    ,  0.00    ,  0.00    ,  -13.21     ,   0.00,&
         &4.0,   50.8266  ,  0.00    ,  0.00    ,  -14.5261   ,   0.00,&
         &4.0,   44.5839  ,  0.00    ,  0.00    ,  -14.0874   ,   0.00/
    data ((MCREQN(I,J), I = 1,6),J = 31,45) /&
         &4.0,   51.8467  ,  0.00    ,  0.00    ,  -14.1876   ,   0.00,&
         &1.0,   3.8415   ,  0.0297  , -0.2879  ,    0.00     ,   0.00,&
         &4.0,   59.09    ,  0.00    ,  0.00    ,  -4.99      ,   0.00,&
         &3.0,   38.26    , -0.77    ,  0.00    ,    0.00     ,   0.00,&
         &1.0,   3.7881   , -0.0055  , -0.0634  ,    0.00     ,   0.00,&
         &3.0,   35.49    ,  0.00    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   35.49    ,  0.00    ,  0.00    ,    0.00     ,   0.00,&
         &2.0,   3.82     ,  0.00    , -0.1     ,    0.00     ,   0.00,&
         &3.0,   37.83    , -0.15    ,  0.00    ,    0.00     ,   0.00,&
         &1.0,   4.4653   ,  0.107   , -0.834   ,    0.00     ,   0.00,&
         &3.0,   52.05    , -0.11    ,  0.00    ,    0.00     ,   0.00,&
         &2.0,   3.91     ,  0.00    , -0.12    ,    0.00     ,   0.00,&
         &2.0,   3.91     ,  0.00    , -0.12    ,    0.00     ,   0.00,&
         &1.0,   3.8153   ,  0.0055  , -0.0964  ,    0.00     ,   0.00,&
         &2.0,   3.87     ,  0.00    , -0.07    ,    0.00     ,   0.00/
    data ((MCREQN(I,J), I = 1,6),J = 46,60) /&
         &3.0,   44.71    ,  0.4     ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   42.15    , -0.11    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   44.71    ,  0.4     ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   36.5     , -0.23    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   44.71    ,  0.4     ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   55.48    , -2.38    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   42.32    , -1.08    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   36.02    , -0.3     ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   41.01    , -0.21    ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   41.379   , -0.8012  ,  0.00    ,    0.00     ,   0.00,&
         &4.0,   52.7207  ,  0.00    ,  0.00    ,  -11.484    ,   0.00,&
         &3.0,   38.71    , -0.1     ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   38.03    , -0.09    ,  0.00    ,    0.00     ,   0.00,&
         &1.0,   3.9839   , -0.0248  , -0.0462  ,    0.00     ,   0.00,&
         &4.0,   48.03    ,  0.00    ,  0.00    ,  -13.21     ,   0.00/
    data ((MCREQN(I,J), I = 1,6),J = 61,75) /&
         &4.0,   48.03    ,  0.00    ,  0.00    ,  -13.21     ,   0.00,&
         &3.0,   45.06    , -0.96    ,  0.00    ,    0.00     ,   0.00,&
         &2.0,   4.05     ,  0.00    , -0.12    ,    0.00     ,   0.00,&
         &4.0,   51.7     ,  0.00    ,  0.00    ,   -9.65     ,   0.00,&
         &2.0,   3.92     ,  0.00    , -0.09    ,    0.00     ,   0.00,&
         &1.0,   3.9112   ,  0.0147  , -0.1697  ,    0.00     ,   0.00,&
         &2.0,   3.95     ,  0.00    , -0.02    ,    0.00     ,   0.00,&
         &4.0,   54.36    ,  0.00    ,  0.00    ,  -11.3181   ,   0.00,&
         &4.0,   57.82    ,  0.00    ,  0.00    ,  -18.45     ,   0.00,&
         &4.0,   56.42    ,  0.00    ,  0.00    ,  -14.13     ,   0.00,&
         &1.0,   3.9344   ,  0.0043  , -0.0845  ,    0.00     ,   0.00,&
         &1.0,   4.1233   , -0.0142  , -0.1279  ,    0.00     ,   0.00,&
         &1.0,   3.9116   ,  0.0509  , -0.2657  ,    0.00     ,   0.00,&
         &4.0,   54.53    ,  0.00    ,  0.00    ,  -14.7      ,   0.00,&
         &2.0,   3.9      ,  0.00    , -0.07    ,    0.00     ,   0.00/
    data ((MCREQN(I,J), I = 1,6),J = 76,90) /&
         &3.0,   46.72    , -0.85    ,  0.00    ,    0.00     ,   0.00,&
         &4.0,   44.34    ,  0.00    ,  0.00    ,   -5.23     ,   0.00,&
         &2.0,   4.17     ,  0.00    , -0.18    ,    0.00     ,   0.00,&
         &3.0,   49.27    , -0.72    ,  0.00    ,    0.00     ,   0.00,&
         &4.0,   49.022   ,  0.00    ,  0.00    ,  -22.5732   ,   0.00,&
         &3.0,   44.5295  , -1.0053  ,  0.00    ,    0.00     ,   0.00,&
         &3.0,   38.85    , -0.99    ,  0.00    ,    0.00     ,   0.00,&
         &5.0,   0.0283   ,  0.00    ,  0.00    ,    0.00     , -0.012,&
         &2.0,   3.68     ,  0.00    , -0.02    ,    0.00     ,   0.00,&
         &4.0,   43.64    ,  0.00    ,  0.00    ,  -10.03     ,   0.00,&
         &1.0,   3.7366   ,  0.0151  , -0.0896  ,    0.00     ,   0.00,&
         &1.0,   3.8487   ,  0.0276  , -0.2005  ,    0.00     ,   0.00,&
         &3.0,   67.64    , -2.25    ,  0.00    ,    0.00     ,   0.00,&
         &1.0,   3.78     , -0.02    , -0.02    ,    0.00     ,   0.00,&
         &2.0,   3.93     ,  0.00    , -0.15    ,    0.00     ,   0.00/

    !  WIEBULL FUNCTION COEFFICIENTS
    !  WEIBUL  -  ARRAY CONTAINING COEFFIECIENTS
    !  WEIBUL(1,J) -- WEIBULL A COEFFICIENT
    !  WEIBUL(2,J) -- B0 IN REGRESSION FOR WEIBUL B COEFF. B= B0+B1*MCR
    !  WEIBUL(3,J) -- B1 IN REGRESSION FOR WEIBUL B COEFF. B= B0+B1*MCR
    !  WEIBUL(4,J) -- WEIBULL C COEFFICIENT

    data ((WEIBUL(I,J),I = 1,4),J = 1,15)/&
         &4.0659, -6.8708    ,   1.0510, 4.1741,&
         &2.4435, -32.4837   ,   1.6503, 2.6518,&
         &4.0659, -6.8708    ,   1.0510, 4.1741,&
         &4.3780, -5.0254    ,   0.9620, 2.4758,&
         &4.6721, -3.9456    ,   1.0509, 3.0228,&
         &3.8940, -4.7342    ,   0.9786, 2.9082,&
         &5.0000, -10.1125   ,   1.0734, 3.3218,&
         &3.9771, 14.3941    ,   0.5189, 3.7531,&
         &3.9190, 1.2933     ,   0.7986, 2.9202,&
         &3.9190, 1.2933     ,   0.7986, 2.9202,&
         &4.3300, -34.2606   ,   1.7823, 3.0554,&
         &4.6496, -11.4277   ,   1.1343, 2.9405,&
         &4.9701, -14.6680   ,   1.3196, 2.8517,&
         &5.0000, -10.2832   ,   1.1019, 2.4693,&
         &5.0000, -9.8322    ,   1.1062, 2.8512/
    data ((WEIBUL(I,J),I = 1,4),J = 16,30)/&
         &4.9986, -9.6939    ,   1.0740, 2.3667,&
         &4.0659, -6.8708    ,   1.0510, 4.1741,&
         &5.0000, -18.6340   ,   1.2622, 3.6407,&
         &5.0000, -18.6340   ,   1.2622, 3.6407,&
         &4.7322, -24.2740   ,   1.4587, 2.9951,&
         &5.0000, -18.6340   ,   1.2622, 3.6407,&
         &4.6903, -19.5613   ,   1.2928, 3.3715,&
         &5.0000, -18.6340   ,   1.2622, 3.6407,&
         &4.1939, 1.2500     ,   0.8795, 3.1500,&
         &4.1939, 1.2500     ,   0.8795, 3.1500,&
         &4.5640, 0.9693     ,   0.9093, 3.0540,&
         &5.0000, -29.1096   ,   1.5626, 3.5310,&
         &4.8371, -14.3180   ,   1.2060, 3.7345,&
         &4.5671, -49.1736   ,   2.1311, 2.9883,&
         &5.0000, 15.0407    ,   0.6546, 3.0344/
    data ((WEIBUL(I,J),I = 1,4),J = 31,45)/&
         &4.7093, -9.6999    ,   1.1020, 2.7391,&
         &4.7093, -9.6999    ,   1.1020, 2.7391,&
         &4.6965, -14.3809   ,   1.2016, 3.5571,&
         &4.0098, -12.7054   ,   1.2224, 2.7400,&
         &4.8776, -11.6617   ,   1.1668, 3.8475,&
         &4.0098, -12.7054   ,   1.2224, 2.7400,&
         &4.5987, -16.9647   ,   1.3925, 3.3601,&
         &4.9245, -13.3135   ,   1.2765, 2.8455,&
         &4.1992, -16.8789   ,   1.2949, 2.7697,&
         &4.7093, -9.6999    ,   1.1020, 2.7391,&
         &4.6965, -14.3809   ,   1.2016, 3.5571,&
         &4.2967, -17.7977   ,   1.3186, 3.0386,&
         &4.2967, -17.7977   ,   1.3186, 3.0386,&
         &4.6350, -39.7348   ,   1.9132, 3.0574,&
         &4.9948, -11.1090   ,   1.1089, 3.8822/
    data ((WEIBUL(I,J),I = 1,4),J = 46,60)/&
         &5.0000, 9.2520     ,   0.7899, 3.2166,&
         &4.9829, -5.2479    ,   0.9552, 3.8219,&
         &5.0000, 9.2520     ,   0.7899, 3.2166,&
         &4.2299, -32.4970   ,   1.7316, 2.7902,&
         &5.0000, 9.2520     ,   0.7899, 3.2166,&
         &4.2932, -7.1512    ,   1.0504, 2.7738,&
         &4.8677, -22.5591   ,   1.4240, 2.8686,&
         &5.0000, -15.1643   ,   1.2524, 3.1645,&
         &4.6134, -42.6970   ,   1.9983, 3.0081,&
         &4.8257, -7.1092    ,   1.0128, 2.7232,&
         &5.0000, 15.0407    ,   0.6546, 3.0344,&
         &4.8677, -22.5591   ,   1.4240, 2.8686,&
         &3.5122, 22.2798    ,   0.3081, 2.7868,&
         &4.5640, -30.7592   ,   1.6192, 3.2836,&
         &4.8371, -14.3180   ,   1.2060, 3.7345/
    data ((WEIBUL(I,J),I = 1,4),J = 61,75)/&
         &4.8371, -14.3180   ,   1.2060, 3.7345,&
         &4.2932, -7.1512    ,   1.0504, 2.7738,&
         &5.0000, -16.0927   ,   1.2319, 3.5016,&
         &5.0000, -4.6551    ,   0.9593, 3.8340,&
         &5.0000, -26.7842   ,   1.6030, 3.5160,&
         &5.0000, -4.2993    ,   1.0761, 3.5922,&
         &4.1406, 13.6950    ,   0.6895, 3.0427,&
         &4.6329, -1.2977    ,   0.9438, 3.2263,&
         &5.0000, 11.2401    ,   0.7081, 3.5258,&
         &4.1406, 13.6950    ,   0.6895, 3.0427,&
         &4.4764, -18.7445   ,   1.3539, 3.8384,&
         &5.0000, -7.5332    ,   1.0257, 3.1662,&
         &5.0000, -50.1177   ,   2.1127, 3.5148,&
         &5.0000, -9.7922    ,   1.0728, 3.6340,&
         &5.0000, -12.4107   ,   1.1363, 3.6430/
    data ((WEIBUL(I,J),I = 1,4),J = 76,90)/&
         &5.0000, 5.0414     ,   0.8032, 3.6764,&
         &4.7585, -83.4596   ,   3.0817, 3.4788,&
         &5.0000, -6.5883    ,   1.0266, 3.5587,&
         &5.0000, 11.2401    ,   0.7081, 3.5258,&
         &3.5643, -10.5101   ,   1.2176, 2.2033,&
         &4.8547, -17.1135   ,   1.3108, 3.2431,&
         &4.9082, -11.2413   ,   1.1519, 2.4971,&
         &4.2656, -26.6773   ,   1.5580, 4.4024,&
         &5.0000, 1.1421     ,   0.9141, 3.0621,&
         &4.9367, 7.6678     ,   0.9105, 3.0303,&
         &5.0000, 1.1421     ,   0.9141, 3.0621,&
         &4.7375, -21.8810   ,   1.5340, 3.3558,&
         &2.4435, -32.4837   ,   1.6503, 2.6518,&
         &4.1374, 17.2956    ,   0.4987, 2.2670,&
         &4.9041, -2.5097    ,   0.9225, 2.7628/

    data CRNMLT/MAXSP*1.0/
    data ICFLG/MAXSP*0/
    data DLOW/MAXSP*0.0/
    data DHI/MAXSP*99.0/
    return
  end subroutine CROWN_SN

end module CROWN_SN_MOD
