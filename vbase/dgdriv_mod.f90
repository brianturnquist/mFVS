!===========================================!
!   Compute and calibrate diameter growth   !
!===========================================!
! VBASE $Id$
! Checked home of DGDRIV (MOD13f). Internal callers import it from this module,
! so the compiler checks its arguments; vbase/dgdriv.f90 keeps the legacy
! external procedure.
module DGDRIV_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD
  implicit none
  private
  public :: DGDRIV

contains

  subroutine DGDRIV
    use BECSET_MOD, only: SEIMORT
    use DBSCALIB_MOD, only: DBSCALIB
    use GRDTIM_MOD, only: GRDTIM
    use REVISE_MOD, only: REVISE
    use VARCFG_MOD, only: CFG_MAXSP
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use BRATIO_MOD, only: BRATIO
    use DGBND_MOD, only: DGBND
    use EXCLIM_MOD, only: CLGMULT
    use EXMIST_MOD, only: MISDGF
    use DBCHK_MOD, only: DBCHK
    use AUTCOR_MOD, only: AUTCOR
    use ERRGRO_MOD, only: ERRGRO
    use MULTS_MOD, only: MULTS
    use DGSCOR_MOD, only: DGSCOR
    use DGF_MOD, only: DGF
    use ESTCOR_MOD, only: HCOR
    use CALCOM_MOD, only: FNMIN
    use COEFFS_MOD, only: ATTEN, BKRAT, COR, DIFH, FL, FM, FU, SIGMA, SIGMAR, VARDG, WCI
    use MULTCM_MOD, only: XDMULT
    use GGCOM_MOD, only: BREAK
    use BCPLOT_MOD, only: LV2ATV
    use ORGANON_MOD, only: LORGANON, BHAGE, CYCLG, IERROR, NPTS, NTREES1, NTREES2, STAGE, &
         &VERSION, BRCNT, BRDIA, BRHT, INDS, IORG, JCORE, NPR, PRAGE, PTNO, SERROR, SPECIES, &
         &SWARNING, TERROR, TREENO, TWARNING, USER, BABT, OAHT, OCC, ACALIB, BART, CR1, CR2, &
         &CRCHNG, DBH1, DBH2, DGRO, EXPAN1, EXPAN2, HGRO, HT1OR, HT2OR, MGEXP, MORTEXP, PN, &
         &PRCR, PRDBH, PREXP, PRHT, PRLH, RVARS, SCR1B, SCR2B, SCRCHNG, STOR, YSF, YST
    use WORKCM_MOD, only: WORK1, WORK2
    use ARRAYS_MOD, only: DBH, DG, HT, ICR, IND1, ISP, ISPECL, ITRE, OLDRN, PROB, WK1, WK2, WK3, &
         &WK4
    use PLOT_MOD, only: MGMID, NPLT, JSP, NSP, IAGE, IFINT, IFOR, ISISP, KODTYP, MANAGD, ATBA, &
         &BA, COVMLT, COVYR, FINT, OLDBA, VMLT, VMLTYR, SITEAR
    use CONTRL_MOD, only: VARACD, LSTART, LTRIP, LDGCAL, ICL6, ICYC, IDG, ITRN, JOCALB, JOSTND, &
         &NUMSP, IREF, ISCT, IY, DGSD, YR
    implicit none

    !  THIS SUBROUTINE SERVES TWO PURPOSES:

    !    1)  IT IS CALLED PRIOR TO PROJECTION IN ORDER TO CALIBRATE
    !        THE IMBEDDED GROWTH EQUATIONS SO THAT THEY MORE NEARLY
    !        MATCH PAST GROWTH RATES MEASURED IN THE STAND.  THE
    !        CALIBRATION SEGMENT BEGINS AT STATEMENT 100, AND IS
    !        ACCESSED ONLY WHEN THE VALUE OF LSTART IS TRUE.

    !    2)  SUBSEQUENTLY, IT IS CALLED EACH CYCLE TO CALCULATE
    !        DIAMETER INCREMENT FOR THE NEXT PERIOD.

    !  **DGF** IS ACCESSED TO LOAD LN(DDS) INTO THE ARRAY WK3.  DDS
    !  REPRESENTS CHANGE IN SQUARED DIAMETER.

    !  SHARED BY ALL 24 BUILT VARIANTS; ACD IS NOT PART OF THIS FAMILY.
    !  VARACD SELECTS THE ORIGINAL TABLES, SPECIES RULES AND OUTPUT.
    !  CFG_VARIANTCD GUARDS CALLS USED ONLY BY ORGANON OR BC.
    !  SFINTBC RETAINS BC'S INTEGER ARITHMETIC; SFINT REMAINS REAL ELSEWHERE.

    ! Common blocks
    include 'PRGPRM.f90'

    !  DIMENSIONS AND DATA STATEMENTS FOR INTERNAL VARIABLES.

    !    BKRAT2 -- MULTIPLIER WHICH COMPENSATES FOR BARK GROWTH WHEN
    !              DIAMETER GROWTH IS MEASURED INSIDE BARK.
    !    CORTEM -- ARRAY USED TO TEMPORARILY STORE CALCULATED CORRECTION
    !              TERMS IN THE ORDER THAT SPECIES WERE ENCOUNTERED IN
    !              THE INPUT TREE LIST.  THIS ARRAY IS PRINTED TO DISPLAY
    !              CORRECTION TERMS BEING USED FOR A STAND.
    !        FU -- ARRAYS WHICH ARE DIMENSIONED BY SPECIES AND CARRY
    !        FM    RECORD TRIPLING GROWTH MULTIPLIERS.  WE ASSUME THAT
    !        FL    LN(DDS) IS NORMALLY DISTRIBUTED.  THEN, EACH RECORD
    !              IS PARTITIONED INTO TRIPLES.  THE FIRST TRIPLE
    !              REPRESENTS 60% OF THE ORIGINAL RECORD, AND RECEIVES
    !              A GROWTH RATE BASED ON A VALUE OF LN(DDS) WHICH HAS
    !              BEEN DEFLATED BY 0.14228 STANDARD DEVIATIONS.  THE
    !              SECOND TRIPLE REPRESENTS 25% OF THE ORIGINAL RECORD,
    !              AND RECEIVES A GROWTH RATE BASED ON A VALUE OF
    !              LN(DDS) WHICH HAS BEEN INFLATED BY 1.271 STANDARD
    !              DEVIATIONS.  THE FINAL TRIPLE REPRESENTS 15% OF THE
    !              ORIGINAL RECORD, AND RECEIVES A GROWTH RATE WHICH IS
    !              BASED ON A VALUE OF LN(DDS) THAT HAS BEEN DEFLATED BY
    !              1.549 STANDARD DEVIATIONS.
    !     SIGMA -- ARRAY, DIMENSIONED BY SPECIES, THAT CONTAINS THE
    !              POOLED STANDARD ERRORS ABOUT PREDICTED DIAMETER
    !              GROWTH.  THESE STANDARD ERRORS ARE WEIGHTED AVERAGES
    !              OF THE REGRESSION ESTIMATES FOR THE IMBEDDED MODELS
    !              AND THE ESTIMATES FOR THE INPUT GROWTH SAMPLE TREES.

    ! Variables
    logical :: DEBUG,LLIMIT,LORGSP,STATUS,LTEM(MAXSP)
    character(len=1) :: CTEM(MAXSP)
    character(len=10) :: DAT
    character(len=8) :: TIM
    character(len=2) :: SPEC
    character(len=10) :: REV
    integer :: NUMCAL(MAXSP)
    integer :: ISI,IREFI,N
    integer :: I,ISPC,I1,I2,I3,ITRIPU,ITRIPL,KOUT,K,ISPEC,KK
    real    :: STDRAT(MAXSP),CORTEM(MAXSP)
    real    :: SCALE,CORNEW,DEV,DEVSQ,XNOB,FN,SPOPN,SPOPX,SNP,SNX,SNXY
    real    :: SNYY,DN,DX,RPN,PX,P,BARK,EDDS,TERM,RESLOG,WC,BPOPX,BNX,BNY
    real    :: CSNXY,CSNXX,SLOP,RATIO,VTEMP,Z,TEMP,PVAR,CORI,SVAR,SIGMR1
    real    :: RN,RX,REGCOR,DIST,SDPRED,SNXX,SNY,FRMT,DSQ,DDS,D,WKI,CORMLT
    real    :: FRM,FRU,PVMLT,CORR,SFINT,VARYP1,EVARP1,SIG1,VARYP2,EVARP2
    real    :: SSIGMA,RHO,RHOCP,XDGROW,FRL
    real    :: RNPAR,GDIF,GLIM,BKPT,BRATIO1,DIAGR
    integer :: J,JJ,NBIG6,ORGFIA,SFINTBC
    real    :: X0

    !  KEEP THE ORIGINAL SINGLE-PRECISION PRIORS IN SPECIES ORDER.
    !  FIXED TABLE LENGTHS LET EACH VARIANT COMPILE THE SAME SOURCE.

    real    :: PSIGSQBC(15),PSIGSQON(72)
    real    :: PSIGSQORG(50)
    real    :: PSIGSQAK(23)
    real    :: PSIGSQEC(32)
    real    :: PSIGSQKT(11)
    real    :: PSIGSQNC(12)
    real    :: PSIGSQWS(43)

    data PSIGSQBC/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,&
         &0.1433,  0.0636,  0.0970,  0.0970,  0.0636,&
         &0.0898,  0.0898,  0.0898,  0.1556,  0.0898 /

    data PSIGSQON / 72*0.0898 /

    data PSIGSQORG / 50*0.0898 /

    data PSIGSQAK / 23*0.089827273 /

    data PSIGSQEC/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,&
         &0.1433,  0.0636,  0.0970,  0.0970,  0.0636,&
         &0.0898,  0.0858,  0.0898,  0.0898,  0.0898,&
         &0.1433,  0.0898,  0.0898,  0.0898,  0.0898,&
         &0.0898,  0.0898,  0.0898,  0.0898,  0.0898,&
         &0.0898,  0.0898,  0.0898,  0.0898,  0.0898,&
         &0.0858,  0.0898/
    data PSIGSQKT/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,  0.1433,&
         &0.0636,  0.0970,  0.0970,  0.0636,  0.0858/
    data PSIGSQNC/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,  0.1433,&
         &0.0636,  0.0970,  0.0970,  0.0636,  0.0858,  0.0898/
    data PSIGSQWS/&
         &0.0586,  0.1556,  0.0970,  0.0858,  0.1433,&
         &0.0970,  0.0970,  0.0636,  0.0898,  0.0898,&
         &0.0586,  0.0898,  0.0970,  0.0898,  0.0898,&
         &0.0898,  0.0898,  0.0636,  0.0898,  0.0898,&
         &0.07,  0.1556,  0.0858,  0.0586,  0.0898,&
         &0.0898,  0.0898,  0.0636,  0.0636,  0.0636,&
         &0.0636,  0.0636,  0.0636,  0.0858,  0.0858,&
         &0.0858,  0.0858,  0.0858,  0.0858,  0.0636,&
         &0.0898,  0.0408,  0.0636/

    real    :: PSIGSQBM(18)
    real    :: PSIGSQTT(18)
    real    :: PSIGSQCA(50)
    real    :: PSIGSQCI(19)
    real    :: PSIGSQCR(38)
    real    :: PSIGSQCS(96)
    real    :: PSIGSQEM(19)
    real    :: PSIGSQIE(23)
    real    :: PSIGSQLS(68)
    real    :: PSIGSQNE(108)
    real    :: PSIGSQSN(90)
    real    :: PSIGSQSO(33)
    real    :: PSIGSQUT(24)
    real    :: PSIGSQWC(39)

    data PSIGSQBM/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,  0.0858,&
         &0.0636,  0.0970,  0.0970,  0.0636,  0.0408,  0.0408,&
         &0.0898,  0.0898,  0.1433,  0.0898,  0.0636,  0.0898/
    data PSIGSQTT/&
         &0.0408,  0.0586,  0.1556,    0.07,  0.0970,&
         &0.1433,  0.0636,  0.0970,  0.0970,  0.0636,&
         &0.07,    0.07,  0.0898,  0.1433,    0.07,&
         &0.0898,  0.0858,    0.07/
    data PSIGSQCA/ 50*0.0898 /
    data PSIGSQCI/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,&
         &0.1433,  0.0636,  0.0970,  0.0970,  0.0636,&
         &0.0586,  0.0586,  0.1433,    0.07,  0.0898,&
         &0.0586,    0.07,  0.0858,    0.07/
    data PSIGSQCR/ 38*0.07/
    data PSIGSQCS/ 96*0.0898 /
    data PSIGSQEM/&
         &0.0408,  0.0586,  0.1556,  0.0586,  0.0970,    0.07,&
         &0.0636,  0.0970,  0.0970,  0.0636,    0.07,  0.1433,&
         &0.07,    0.07,    0.07,    0.07,  0.1433,  0.0858,&
         &0.07/
    data PSIGSQIE/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,  0.1433,&
         &0.0636,  0.0970,  0.0970,  0.0636,  0.0858,&
         &0.0586,  0.0586,  0.0970,  0.07,    0.07,    0.0586,&
         &0.1433,  0.07,    0.1433,  0.1433,  0.07,    0.0858/
    data PSIGSQLS/ 68*0.0898 /
    data PSIGSQNE/ 108*0.0898 /
    data PSIGSQSN/ 90*0.089827273 /
    data PSIGSQSO/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0858,&
         &0.1433,  0.0636,  0.0970,  0.0898,  0.0636,&
         &0.0858,  0.0970,  0.0970,  0.0970,  0.0898,&
         &0.0408,  0.0586,  0.0858,  0.0898,  0.0898,&
         &0.0898,  0.0898,  0.0898,  0.1433,  0.0898,&
         &0.0898,  0.0898,  0.0898,  0.0898,  0.0898,&
         &0.0898,  0.1556,  0.0898/
    data PSIGSQUT/&
         &0.0408,  0.0586,  0.1556,  0.0970,  0.0970,&
         &0.1433,  0.0636,  0.0970,  0.0970,  0.0636,&
         &0.07,    0.07,    0.07,    0.07,    0.07,&
         &0.07,    0.07,    0.07,    0.07,  0.0898,&
         &0.0898,    0.07,  0.0858,    0.07/
    data PSIGSQWC/ 39 * 0.0898 /

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'DGDRIV',6,ICYC)
    if (VARACD.eq.'CS') then
       if (DEBUG) write(JOSTND,*)'ENTERING DGDRIV ICYC= ',ICYC
    end if

    !  BEGIN GROWTH CALCULATION SEGMENT.  BRANCH TO STATEMENT 100
    !  FOR CALIBRATION.

    if (LSTART) go to 100

    !  CALL MULTS TO PROCESS THE MANAGED KEYWORD.

    if (VARACD.eq.'EC'.or.VARACD.eq.'CA'.or.VARACD.eq.'CI'.or.&
        &VARACD.eq.'CR'.or.VARACD.eq.'CS'.or.VARACD.eq.'EM'.or.&
        &VARACD.eq.'LS'.or.VARACD.eq.'ON') then
       WORK2(1) = FLOAT(MANAGD)
    else
       WORK2(1) = real(MANAGD)
    end if
    call MULTS (7,IY(ICYC),WORK2)
    if (VARACD.eq.'EC'.or.VARACD.eq.'CA'.or.VARACD.eq.'CI'.or.&
        &VARACD.eq.'CR'.or.VARACD.eq.'CS'.or.VARACD.eq.'EM'.or.&
        &VARACD.eq.'LS'.or.VARACD.eq.'ON') then
       MANAGD = IFIX(WORK2(1))
    else
       MANAGD = INT(WORK2(1))
    end if

    !  RECALL THE VARIANCE MULTIPLIER FROM THE PRECEDING CYCLE (PVMLT).

    if (CFG_VARIANTCD.eq.'OC'.or.CFG_VARIANTCD.eq.'OP') then
       if (ITRN.eq.0) then
          INDS(4) = 1
          INDS(11) = 1
       end if
    end if

    PVMLT = VMLT

    !  CALCULATE THE VARIANCE AND COVARIANCE MULTIPLIERS FOR THE CURRENT
    !  CYCLE.  COVARIANCE IS ZERO IN THE FIRST CYCLE.

    call AUTCOR(COVMLT,VMLT)

    !  COMPUTE SERIAL CORRELATION FOR PREDICTION ERRORS.

    CORR = COVMLT/SQRT(VMLT*PVMLT)

    !  LOAD WK1 WITH DBH INCREMENT FROM PREVIOUS CYCLE FOR USE IN
    !  MORTS.

    do I = 1,ITRN
       WK1(I) = DG(I)
       5 continue
    end do

    !  CALL **DGF** TO LOAD WK2 WITH EXPECTED VALUES OF LN(DDS).

    call DGF(DBH)

    !  OC/OP KEEP THE ORIGINAL ORGANON PREPARATION, EXECUTE CALL,
    !  MORTALITY ARRAYS AND LN(DDS) CONVERSION IN THEIR ORIGINAL ORDER.

    if (CFG_VARIANTCD.eq.'OC'.or.CFG_VARIANTCD.eq.'OP') then
       if (DEBUG) then
          do I = 1,ITRN
             write(JOSTND,*)' AFTER DGF, I,ISPC,DBH,HT,LN(DDS)= ',&
                  &I,ISP(I),DBH(I),HT(I),WK2(I)
             25 continue
          end do
       end if

       !  START OF ORGANON SEQUENCE:

       if (.not. LORGANON) go to 262
       if (DEBUG) write(JOSTND,121) ICYC
       121 format(' STARTING ORGANON SEQUENCE, CYCLE=',I2 )

       !  LOAD FVS STAND LEVEL DATA INTO THE APPROPRIATE ORGANON VARIABLE

       !     THE NUMBER OF CYCLES GROWN IN ORGANON = FVS CYCLES - 1

       CYCLG = ICYC - 1

       !     SET THE NUMBER OF SAMPLE POINTS FOR ORGANON TO 1 SINCE FVS HAS
       !     ALREADY PROCESSED THE TREE INPUT DATA AND EXPANDED THE DATA TO
       !     AN ACRE BASIS.

       NPTS = 1

       !     SET THE NUMBER OF TREE RECORDS

       NTREES1 = ITRN

       !     SET TOTAL STAND AGE AND BREAST-HEIGHT STAND AGE (ONLY APPLICABLE
       !     FOR EVEN-AGED STANDS)

       if (INDS(4) .eq.1 ) then ! even-aged
          STAGE = IAGE+IY(ICYC)-IY(1)
          BHAGE = STAGE - 5 ! breast height age
       else
          STAGE = 0
          BHAGE = 0 ! breast height age
       end if

       !  SET ORGANON TREE INDICATOR (0 = NO, 1 = YES).
       !  VALID TREE (OC SPECIES BELOW; OP USES ITS OWN CASE LIST):
       !    SPECIES 2=IC,  3=RC,  4=GF/WF, 7=DF,  8=WH, 16=SP, 18=PP, 24=PY,
       !           27=CY, 30=WO, 31=BO,   34=BM, 36=RA, 37=MA, 38=GC, 39=DG,
       !           42=TO, 46=WI
       !    HEIGHT HT > 4.5 FEET
       !    DBH    DBH >= 0.1 INCH
       ! IF NOT A VALID ORGANON TREE, SET SURROGATE SPECIES FROM SUBROUTINE
       ! **ORGSPC** SO ORGANON GETS STAND DENSITIES CORRECT, BUT USE FVS
       ! GROWTH ESTIMATES FOR THESE TREES.

       ! ALSO CHECK FOR MAJOR TREE SPECIES; IF NONE, SKIP CALL TO EXECUTE AND
       ! USE FVS GROWTH ESTIMATES.

       NBIG6 = 0
       do I = 1,ITRN

          ! CHECK TO SEE IF TREE MEETS HEIGHT AND DIAMETER LOWER LIMITS

          if (HT(I) .gt.4.5.and. DBH(I).ge.0.1) then

             ! CHECK TO SEE IF THIS IS A BIG6 SPECIES

             if (VARACD.eq.'OC') then
                select case (ISP(I))
                case(2,4,7,16,18)
                   NBIG6 = NBIG6 + 1
                end select

                ! SET VALID SPECIES FLAG, IORG(I).

                select case (ISP(I))
                case(2,3,4,7,8,16,18,24,27,30,31,34,36,37,38,39,42,46)
                   IORG(I) = 1
                case default
                   IORG(I) = 0
                end select
             else
                select case (ISP(I))
                case(3,16)
                   NBIG6 = NBIG6 + 1
                end select

                ! SET VALID SPECIES FLAG, IORG(I).

                select case (ISP(I))
                case(3,16,18,19,21,22,23,28,33,34,37)
                   IORG(I) = 1
                case default
                   IORG(I) = 0
                end select
             end if
          else
             IORG(I) = 0
          end if

          ! SET FIA SPECIES CODE (ACTUAL FOR VALID ORGANON SPECIES, SURROGATE
          ! FOR NON-VALID SPECIES.

          call ORGSPC(ISP(I),ORGFIA)
          SPECIES(I) = ORGFIA
       end do

       ! IF THERE ARE NO "BIG 6" TREES ORGANON WON'T RUN. FLAG ALL TREES AS
       ! NON-VALID ORGANON TREES AND SKIP CALL TO EXECUTE.
       ! ALL TREES WILL GET FVS GROWTH AND MORTALITY ESTIMATES

       if (NBIG6.eq.0) then
          do I = 1,ITRN
             IORG(I) = 0
             MORTEXP(I) = 0.
          end do
          go to 261
       end if

       !  MOVE THE DATA FROM THE EXISTING FVS TREE ARRAYS INTO THE APPROPRIATE
       !  ORGANON ARRAY AND CONVERT FORMAT IF NECESSARY

       !  ASSIGN MINIMUM HEIGHT AND DIAMETER FOR SMALL TREES (MARKED AS NON-VALID
       !  ABOVE BUT NEEDED FOR DENSITY MEASURES IN ORGANON

       do I = 1, ITRN
          TREENO(I) = I ! TREE NUMBER (ON PLOT?)
          PTNO(I) = ITRE(I) ! POINT NUMBER OF THE TREE RECORD
          DBH1(I) = DBH(I) ! DBH
          if (DBH1(I) .lt.0.1) DBH1(I) = 0.1
          HT1OR(I) = HT(I) ! TOTAL HEIGHT AT BEGINNING OF PERIOD
          if (HT1OR(I) .lt.4.6) HT1OR(I) = 4.6
          CR1(I) = real(ICR(I)) / 100.0 ! MEASURED/PREDICTED CROWN RATIO
          SCR1B(I) = 0.0 ! SHADOW CROWN RATIO
          EXPAN1(I) = PROB(I) ! EXPANSION FACTOR
          MGEXP(I) = 0.0 ! MANAGEMENT EXPANSION FACTOR - REMOVED.
          USER(I) = ISPECL(I) ! USER CODE AT BEGINNING OF PERIOD
          !         WK2(I) = 0.0   ! CLEAR OUT THE WK2 ARRAY FOR THIS CYCLE
          !                         ! IT WILL BE ASSIGNED THE MORTALITY
          if (DEBUG) write(JOSTND,*)' FOR EXECUTE I,TREENO,PTNO,DBH1,HT1OR,&
               &   CR1,SCR1B,EXPAN1,MGEXP,USER= ',I,TREENO(I),PTNO(I),DBH1(I),&
               &HT1OR(I),CR1(I),SCR1B(I),EXPAN1(I),MGEXP(I),USER(I)
       end do

       !     INITIALIZE THE WARNING AND ERROR VARIABLES

       IERROR = 0
       do I = 1, 35
          SERROR(I) = 0
       end do
       do I = 1, 9
          SWARNING(I) = 0
       end do
       do I = 1, 2000
          TWARNING(I) = 0
          do J = 1, 6
             TERROR(I,J) = 0
          end do
       end do

       !  MANAGE THE THINNING VARIABLES
       !  MOVE THE VARIABLES FROM THE PREVIOUS THINNINGS, IF THERE ARE ANY

       if ( OLDBA .gt. BA ) then
          do I = 5,2,-1
             YST(I) = YST(I-1)
             BART(I) = BART(I-1)
          end do

          !     THE YST VECTOR CONTAINS AN ARRAY OF LENGTH FIVE
          !     FOR THE NUMBER OF YEARS THAT HAVE PASSED SINCE
          !     THE LAST THINNING. SINCE THIS HAPPENS BEFORE THE
          !     CURRENT GROWTH CYCLE, THE OLDBA IS THE BASAL AREA
          !     BEFORE THINNING.

          if (VARACD.eq.'OC') then
             YST(1) = real( ( CYCLG - 1 ) * 5. )
          else
             YST(1) = real( ( CYCLG - 1. ) * 5. )
          end if
          BART(1) = OLDBA - ATBA
          BABT = OLDBA

          !     SET THE "STAND HAS BEEN THINNED" VARIABLE TO TRUE.

          INDS(7) = 1 ! stand has been thinned
       end if

       if (INDS(7) .eq.1.and. DEBUG) then
          write(JOSTND,123) ICYC, BABT
          123 format(' STAND HAS BEEN THINNED BEFORE CALLING ',&
               &' EXECUTE, CYCLE=',I2, ' BABT= ', F9.3 )

          !       WRITE OUT THE YEARS SINCE THINNING

          write(JOSTND,1240) ICYC,(YST(JJ),JJ = 1,5)
          1240 format(&
               &' YRS SINCE THIN, CYCLE= ',I2,', YST(1)= ',F6.2,', YST(2)= ',&
               &F6.2,', YST(3)= ',F6.2,', YST(4)= ',F6.2,', YST(5)= ',F6.2)

          !       WRITE OUT THE THINNING BASAL AREA REMOVED

          write(JOSTND,1250) ICYC,(BART(JJ),JJ = 1,5)
          1250 format(&
               &' BA REMOVED, CYCLE= ',I2,', BART(1)= ',F6.2,', BART(2)= ',&
               &F6.2,', BART(3)= ',F6.2,', BART(4)= ',F6.2,', BART(5)= ',F6.2)
       end if

       if (DEBUG) write(JOSTND,124) ICYC,VERSION
       124 format(' IN DGDRIV CALLING EXECUTE, CYCLE= ',I2,' VERSION= ',I2)
       if (DEBUG) then
          write(JOSTND,*)' NPTS,NTREES1,STAGE,BHAGE= ',&
               &NPTS,NTREES1,STAGE,BHAGE
          write(JOSTND,*)' RVARS(1-30)= ',RVARS
          write(JOSTND,*)' ACALIB(1,1-18)= ',(ACALIB(1,I),I = 1,18)
          write(JOSTND,*)' ACALIB(2,1-18)= ',(ACALIB(2,I),I = 1,18)
          write(JOSTND,*)' ACALIB(3,1-18)= ',(ACALIB(3,I),I = 1,18)
          write(JOSTND,*)' INDS(1-30)= ',INDS
       end if

       !  RUN ORGANON TO GET GROWTH AND MORTALITY ESTIMATES WHICH WILL BE USED
       !  FOR VALID ORGANON TREES

       ! INCLUDING THESE TWO GETS A BARE GROUND RUN TO EXECUTE, BUT NO GROWTH FROM
       ! ORGANON ROUTINES. GET ERROR THAT BA BEFORE THINNING IS 0
       ! IF OMIT THINNING FLAG 7, THEN ORGANON ROUTINES WON'T EVEN RUN
       ! IF OMIT BOTH FLAGS THEN GET NO GROWTH (SAME AS INCLUDING BOTH)

       call EXECUTE( CYCLG,VERSION,NPTS,NTREES1,STAGE,BHAGE,TREENO,&
            &PTNO,SPECIES,USER,INDS,DBH1,HT1OR,CR1,SCR1B,&
            &EXPAN1,MGEXP,RVARS,ACALIB,PN,YSF,BABT,BART,YST,&
            &NPR,PRAGE,PRLH,PRDBH,PRHT,PRCR,PREXP,BRCNT,&
            &BRHT,BRDIA,JCORE,SERROR,TERROR,SWARNING,&
            &TWARNING,IERROR,DGRO,HGRO,CRCHNG,SCRCHNG,&
            &MORTEXP,NTREES2,DBH2,HT2OR,CR2,SCR2B,EXPAN2,&
            &STOR,OCC,OAHT)

       !  PROCESS THE ORGANON ERROR CODES

       if (IERROR.eq.1.and. DEBUG) then
          write(JOSTND,125) ICYC,STATUS,IERROR
          125 format(' ORGANON ERROR CODE, CYCLE=',I2,' STATUS=',L10,&
               &' IERROR=',I2 )
          do I = 1,9
             if (SWARNING(I) .eq.1) then
                write(JOSTND,127) ICYC,I,SWARNING(I)
                127 format(' ORGANON ERROR CODE, CYCLE=',I2,&
                     &' IDX=',I2, ' SWARNING=',I2 )
             end if
          end do

          do I = 1,35
             if ( SERROR(I) .eq.1 ) then

                !     IGNORE THE FOLLOWING ERRORS:
                !     6 -- BHAGE has been set to 0 for an uneven-aged stand
                !     7 -- BHAGE > 0 for an uneven-aged stand
                !     8 -- STAGE is too small for the BHAGE

                if ((I.eq.6) .or. (I.eq.7) .or. (I.eq.8) .or.&
                     &(I.eq.9) .or. (I.eq.11) ) then
                   write(JOSTND,136) ICYC, I, SERROR(I)
                   136 format(' ORGANON ERROR CODE, CYCLE=',I2,&
                        &' IDX=',I2, ' SERROR=',I2, ' ERROR IGNORED.')
                else
                   write(JOSTND,126) ICYC, I, SERROR(I)
                   126 format(' ORGANON ERROR CODE, CYCLE=',I2,&
                        &' IDX=',I2, ' SERROR=',I2 )
                end if
             end if
          end do

          do I = 1,2000
             if (TWARNING(I) .eq.1) then
                write(JOSTND,128) ICYC, I, TWARNING(I)
                128 format(' ORGANON ERROR CODE, CYCLE=',I2,' IDX=',I2,&
                     &' TWARNING=',I2 )
             end if
             do J = 1,6
                if ( TERROR(I,J) .eq.1 ) then
                   write(JOSTND,129) ICYC, TERROR(I,J), I, J
                   129 format(' ORGANON ERROR CODE, CYCLE= ',I2,&
                        &', TERROR(I,J)= ',I2,', TREE NUMBER= ',I4,&
                        &', ERROR NUMBER= ', I4 )
                end if
             end do
          end do
       end if

       !  END OF THE ERROR CHECK FOR THE GROWTH CYCLE

       if (DEBUG) then
          do J = 1,30
             write(JOSTND,135) ICYC, J, STOR(J)
             135 format(' ORGANON STOR ARRAY, CYCLE=',I2,', J=',I2,&
                  &', STOR(J)=',F10.4 )
          end do
       end if

       !  LOAD WK2 WITH EXPECTED VALUES OF LN(DDS) FOR
       !  VALID ORGANON TREES.

       do I = 1, ITRN
          if (IORG(I) .eq.0)cycle
          BARK = BRATIO(ISP(I),DBH(I),HT(I))
          DIAGR = DGRO(I) * BARK
          ! ORGANON can predict no growth, which has no logarithm.
          DDS = DIAGR * (2.0 * DBH(I) * BARK + DIAGR)
          if (DDS .gt. 0.0) then
             DDS = ALOG(DDS)
          else
             DDS = -9.21
          end if
          if (DEBUG)write(JOSTND,*)' I,ISPC,DBH,DGRO,BARK,DIAGR,DDS= ',&
               &I,ISP(I),DBH(I),DGRO(I),BARK,DIAGR,DDS
          if (DDS .lt. -9.21) DDS = -9.21
          WK2(I) = DDS
       end do
       261 continue
       if (DEBUG) then
          write(JOSTND,*)' NBIG6= ',NBIG6
          do I = 1,ITRN
             write(JOSTND,*)' DGDRIV EXECUTE, I,ISPC,DBH,HT,LN(DDS),IORG= ',&
                  &I,ISP(I),DBH(I),HT(I),WK2(I),IORG(I)
             write(JOSTND,*)' DGDRIV EXECUTE, I,HGRO,CR2,MORTEXP,PROB= ',&
                  &I,HGRO(I),CR2(I),MORTEXP(I),PROB(I)
             26 continue
          end do
       end if

       !  END OF ORGANON SEQUENCE:

       262 continue
    end if

    !  LOOP THROUGH TREE LIST IN SPECIES ORDER TO COMPUTE DIAMETER
    !  GROWTH FROM DDS.  ASSIGN SPECIES DEPENDENT VARIABLES.

    call MULTS (1,IY(ICYC),XDMULT)
    if (VARACD.eq.'AK'.or.VARACD.eq.'CS'.or.VARACD.eq.'LS'.or.&
        &VARACD.eq.'NE'.or.VARACD.eq.'SN'.or.VARACD.eq.'ON') then
       !  THESE VARIANTS KEEP DDS WITHOUT A CLIMATE MULTIPLIER.
    else
       call CLGMULT(WK4)
    end if

    !  OUTPUT MODEL COEFFICIENTS FOR DEBUG

    if (VARACD.eq.'AK') then
       if (DEBUG) then
          write(JOSTND,9022)'SIGMA',SIGMA(1:CFG_MAXSP)
          write(JOSTND,9022)'XDMULT',XDMULT(1:CFG_MAXSP)
          write(JOSTND,9022)'BKRAT',BKRAT(1:CFG_MAXSP)
          write(JOSTND,9022)'COR',COR(1:CFG_MAXSP)
       end if
       9022 format('IN DGDRIV - ',A6,/23(F11.5))
    else if (VARACD.eq.'CI'.or.VARACD.eq.'EM'.or.VARACD.eq.'IE'.or.&
        &VARACD.eq.'BC') then
       if (DEBUG) write(JOSTND,9002) SIGMA(1:CFG_MAXSP),XDMULT(1:CFG_MAXSP),COR(1:CFG_MAXSP)
    else
       if (DEBUG) write(JOSTND,9002) SIGMA(1:CFG_MAXSP),XDMULT(1:CFG_MAXSP),BKRAT(1:CFG_MAXSP),COR(1:CFG_MAXSP)
    end if
    9002 format(/11(F11.5))
    if (CFG_VARIANTCD.eq.'BC') then
       SFINTBC = IY(ICYC+1)-IY(1)
    else
       SFINT = IY(ICYC+1)-IY(1)
    end if
    if (VARACD.eq.'AK') then
       if (DEBUG) write(JOSTND,*)'IN DGDRIV - SFINT= ',SFINT
    end if
    if (VARACD.eq.'LS') then
       if (DEBUG) write(JOSTND,*)'IN DGDRIVE ISPC LOOP MAXSP=',CFG_MAXSP
    end if
    do ISPC = 1,CFG_MAXSP

       !  ONLY THESE SPECIES APPLY THE ORIGINAL ONE-THIRD GROWTH LIMIT.
       !  THE LIMIT ITSELF IS SHARED; THE TRIPLE INDICES BELOW ARE NOT.

       select case (VARACD)
       case ('CI')
          LLIMIT = ISPC.eq.17.or.ISPC.eq.19
       case ('CR')
          LLIMIT = .true.
       case ('EM')
          LLIMIT = ISPC.eq.11.or.(ISPC.ge.13.and.ISPC.le.16).or.ISPC.eq.19
       case ('IE')
          LLIMIT = ISPC.eq.19.or.ISPC.eq.22
       case ('UT')
          LLIMIT = (ISPC.ge.17.and.ISPC.le.19).or.ISPC.eq.22
       case default
          LLIMIT = .false.
       end select

       LORGSP = .false.
       select case (VARACD)
       case ('OC')
          select case (ISPC)
          case(2,3,4,7,8,16,18,24,27,30,31,34,36,37,38,39,42,46)
             LORGSP = .true.
          end select
       case ('OP')
          select case (ISPC)
          case(3,16,18,19,21:23,28,33,34,37)
             LORGSP = .true.
          end select
       end select

       !  COMPUTE SERIAL CORRELATION ADJUSTED FPR PERIOD LENGTH.

       VARYP1 = VARDG(ISPC)*PVMLT
       EVARP1 = (SQRT(1.0+4.0*VARYP1)+1.0)/2.0
       SIG1 = SQRT(ALOG(EVARP1))
       VARYP2 = VARDG(ISPC)*VMLT
       EVARP2 = (SQRT(1.0+4.0*VARYP2)+1.0)/2.0
       SSIGMA = SQRT(ALOG(EVARP2))
       RHO = ALOG(1.0+CORR*SQRT((EVARP1-1.0)*(EVARP2-1.0)))/&
            &(SIG1*SSIGMA)
       RHOCP = SQRT(1.0-RHO*RHO)
       XDGROW = ALOG(XDMULT(ISPC))
       if (VARACD.eq.'AK') then
          if (DEBUG) write(JOSTND,*)'IN DGDRIV - ISPC =',ISPC,' ',&
               &'VARYP1, EVARP1, SIG1, VARYP2, EVARP2 =',&
               &VARYP1,EVARP1,SIG1,VARYP2,EVARP2
          if (DEBUG) write(JOSTND,*)'IN DGDRIV - ',&
               &'SSIGMA, RHO, RHOCP, XDGROW =',SSIGMA,RHO,RHOCP,XDGROW
       end if

       !  IN THE FIRST CYCLE DEFINE THE GOAL FOR ATTENUATING CORRECTION
       !  TERMS FOR THE SMALL TREE HEIGHT INCREMENT MODEL AND THE LARGE
       !  TREE DBH INCREMENT MODEL.  CORRECTION TERMS FOR BOTH MODELS
       !  WILL ATTENUATE TO 1/2 THE INITIAL VALUE OF THE CORRECTION TERM
       !  FOR THE DBH INCREMENT MODEL, AND 1/2 OF THE ATTENUATION WILL
       !  TAKE PLACE IN THE FIRST 25 YEARS.

       if (ICYC.ne.1) go to 6
       WCI(ISPC) = 0.5*COR(ISPC)
       DIFH(ISPC) = HCOR(ISPC)-WCI(ISPC)
       6 continue
       I1 = ISCT(ISPC,1)
       if (I1.eq.0) go to 50
       I2 = ISCT(ISPC,2)
       XDGROW = ALOG(XDMULT(ISPC))

       !  IF TRIPLING, ASSIGN ERROR TO TRIPLES; ADJUST FOR SERIAL
       !  CORRELATION.

       if (.not.LTRIP) go to 10
       FRL = FL(ISPC)*SSIGMA*RHOCP
       FRM = FM(ISPC)*SSIGMA*RHOCP
       FRU = FU(ISPC)*SSIGMA*RHOCP
       10 continue

       !  ATTENUATE THE CORRECTION TERM FOR THE NEXT CYCLE.

       if (.not.LDGCAL(ISPC)) go to 15
       if (CFG_VARIANTCD.eq.'BC') then
          CORMLT = EXP(-0.02773*SFINTBC)
       else
          CORMLT = EXP(-0.02773*SFINT)
       end if
       COR(ISPC) = WCI(ISPC)+CORMLT*WCI(ISPC)
       HCOR(ISPC) = WCI(ISPC)+CORMLT*DIFH(ISPC)
       if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
          if (DEBUG) write(JOSTND,19011) ISPC,COR(ISPC),HCOR(ISPC),WCI(ISPC)
       else
          if (DEBUG) write(JOSTND,9011) ISPC,COR(ISPC),HCOR(ISPC),WCI(ISPC)
       end if
       9011 format('FOR SPECIES ',I2,' NEW DGCOR = ',F7.4,' NEW HTCOR = '&
            &,F7.4,' ATTENUATION GOAL = ',F7.4)
       15 continue

       !  BEGIN TREE LOOP WITHIN SPECIES.

       do I3 = I1,I2
          if (VARACD.eq.'LS') then
             if (DEBUG) write(JOSTND,*)'IN DGDRIVE SPECIES LOOP FOR ISPC=',ISPC
          end if
          I = IND1(I3)
          WKI = 0.0
          D = DBH(I)*BRATIO(ISPC,DBH(I),HT(I))
          if (VARACD.eq.'AK'.or.VARACD.eq.'CS'.or.VARACD.eq.'LS'.or.&
              &VARACD.eq.'NE'.or.VARACD.eq.'SN'.or.VARACD.eq.'ON') then
             DDS = EXP(WK2(I)+XDGROW)
          else
             DDS = EXP(WK2(I) + XDGROW) * WK4(I)
          end if
          DSQ = D*D
          WKI = (SQRT(DSQ+DDS)-D)
          if (LTRIP) go to 30

          !  CALL DGSCOR TO ASSIGN ERROR TO DIAMETER GROWTH PREDICTION.

          if (VARACD.eq.'LS') then
             if (DEBUG) write(JOSTND,*)'IN DGDRIVE CALL DGSCOR'
          end if
          if (CFG_VARIANTCD.eq.'OC'.or.CFG_VARIANTCD.eq.'OP') then
             if (LORGANON.and.LORGSP) then
                OLDRN(I) = 0.
                FRM = 1.
             else
                call DGSCOR (SSIGMA,FRM,RHO,RHOCP,I)
             end if
          else
             call DGSCOR (SSIGMA,FRM,RHO,RHOCP,I)
          end if
          if (VARACD.eq.'SO') then
             if (DEBUG) write(JOSTND,*)'I,SSIGMA,FRM,RHO,RHOCP,DSQ,DDS= '
             if (DEBUG) write(JOSTND,*)I,SSIGMA,FRM,RHO,RHOCP,DSQ,DDS
          end if
          DG(I) = (SQRT(DSQ+DDS*FRM)-D)
          if (VARACD.eq.'SO') then
             BRATIO1 = BRATIO(ISPC,DBH(I),HT(I))
             if (DEBUG) write(JOSTND,*)'DBH(I),D,DDS,DSQ,WK2(I),DG(I),BRATIO1'
             if (DEBUG) write(JOSTND,*)DBH(I),D,DDS,DSQ,WK2(I),DG(I),BRATIO1
          end if

          if (LLIMIT) then
             GDIF = DG(I)-WKI
             GLIM = WKI*0.33
             if (GDIF.gt.GLIM) DG(I) = WKI+GLIM
          end if

          !  ACCOUNT FOR THE NEGATIVE EFFECTS OF DWARF MISTLETOE ON DIAMETER
          !  GROWTH, IF ANY.

          DG(I) = DG(I) * MISDGF(I,ISPC)
          if (CFG_VARIANTCD.eq.'BC') then
             if (LV2ATV) then
                call SEIMORT(ISPC,DBH(I),X0)
                DG(I) = DG(I)*X0
             end if
          end if

          !   CALL DGBND TO INSURE THAT DG DOES NOT EXCEED A MAXIMUM DG VALUE.

          if (VARACD.eq.'LS') then
             if (DEBUG) write(JOSTND,*)'IN DGDRIVE CALL DGBND'
          end if
          call DGBND(ISPC,DBH(I),DG(I))

          !  PRINT DEBUG INFO IF DESIRED THEN BRANCH TO END OF TREE LOOP.

          if (.not.DEBUG) go to 40
          if (VARACD.eq.'SN') then
             write(JOSTND,9020) I,ISPC,D,HT(I),WKI,DG(I),FRM,MISDGF(I,ISPC)
             9020 format('IN DGDRIV, I=',I4,', ISPC=',I3,', DBH=',F7.2,&
                  &', HT=',F7.2,', EXP.GR.=',F7.4,', PRED.GR.=',F7.4,&
                  &', FRM=',F7.4,' MISDGF= ',F7.4)
          else
             if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
                write(JOSTND,19000) I,ISPC,D,HT(I),WKI,DG(I),FRM
             else
                write(JOSTND,9000) I,ISPC,D,HT(I),WKI,DG(I),FRM
             end if
          end if
          9000 format('IN DGDRIV, I=',I4,', ISPC=',I3,', DBH=',F7.2,&
               &', HT=',F7.2,', EXP.GR.=',F7.4,', PRED.GR.=',F7.4,&
               &', FRM=',F7.4)
          if (VARACD.eq.'LS') then
             if (DEBUG) write(JOSTND,*)'IN DGDRIVE GO TO 40 I,I1,I2,I3=',I,I1,I2,I3
          end if
          go to 40

          !  IF TRIPLING RECORDS, ASSIGN DIAMETER GROWTH TO ORIGINAL RECORD
          !  AND TRIPLES.  DBH IS ALSO TRIPLED HERE.

          30 ITRIPU = ITRN+2*I-1
          ITRIPL = ITRIPU+1
          !  ON USES THE UPDATED PARENT ERROR FOR BOTH TRIPLES.
          !  ALL OTHER VARIANTS SAVE THE PRE-UPDATE ERROR IN RNPAR.

          if (VARACD.ne.'ON') then
             RNPAR = OLDRN(I)
          end if
          FRMT = FRM+CORR*OLDRN(I)
          DG(I) = SQRT(DSQ+DDS*EXP(FRMT))-D

          if (LLIMIT) then
             GDIF = DG(I)-WKI
             GLIM = WKI*0.33
             if (GDIF.gt.GLIM) DG(I) = WKI+GLIM
          end if

          !  ACCOUNT FOR THE NEGATIVE EFFECTS OF DWARF MISTLETOE ON DIAMETER
          !  GROWTH, IF ANY.

          DG(I) = DG(I) * MISDGF(I,ISPC)
          OLDRN(I) = FRMT
          if (VARACD.eq.'ON') then
             FRMT = FRU+CORR*OLDRN(I)
          else
             FRMT = FRU+CORR*RNPAR
          end if
          DG(ITRIPU) = (SQRT(DSQ+DDS*EXP(FRMT))-D)

          if (LLIMIT) then
             !  CR TESTS EACH TRIPLE; EM/IE TEST THE PARENT'S GROWTH.
             !  CI/UT ALSO WRITE THE PARENT, AS IN THE ORIGINAL ROUTINES.

             if (VARACD.eq.'CR') then
                GDIF = DG(ITRIPU)-WKI
             else
                GDIF = DG(I)-WKI
             end if
             GLIM = WKI*0.33
             if (VARACD.eq.'CI'.or.VARACD.eq.'UT') then
                if (GDIF.gt.GLIM) DG(I) = WKI+GLIM
             else
                if (GDIF.gt.GLIM) DG(ITRIPU) = WKI+GLIM
             end if
          end if

          !  DWARF MISTLETOE EFFECTS.

          DG(ITRIPU) = DG(ITRIPU) * MISDGF(I,ISPC)
          DBH(ITRIPU) = DBH(I)
          OLDRN(ITRIPU) = FRMT
          if (VARACD.eq.'ON') then
             FRMT = FRL+CORR*OLDRN(I)
          else
             FRMT = FRL+CORR*RNPAR
          end if
          DG(ITRIPL) = (SQRT(DSQ+DDS*EXP(FRMT))-D)

          if (LLIMIT) then
             !  CR TESTS EACH TRIPLE; EM/IE TEST THE PARENT'S GROWTH.
             !  CI/UT ALSO WRITE THE PARENT, AS IN THE ORIGINAL ROUTINES.

             if (VARACD.eq.'CR') then
                GDIF = DG(ITRIPL)-WKI
             else
                GDIF = DG(I)-WKI
             end if
             GLIM = WKI*0.33
             if (VARACD.eq.'CI'.or.VARACD.eq.'UT') then
                if (GDIF.gt.GLIM) DG(I) = WKI+GLIM
             else
                if (GDIF.gt.GLIM) DG(ITRIPL) = WKI+GLIM
             end if
          end if

          !  DWARF MISTLETOE EFFECTS.

          DG(ITRIPL) = DG(ITRIPL) * MISDGF(I,ISPC)
          DBH(ITRIPL) = DBH(I)
          OLDRN(ITRIPL) = FRMT

          !  CALL DGBND TO INSURE THAT DG DOES NOT EXCEED A MAXIMUM DG VALUE.

          call DGBND(ISPC,DBH(I),DG(I))
          call DGBND(ISPC,DBH(I),DG(ITRIPU))
          call DGBND(ISPC,DBH(I),DG(ITRIPL))

          !  PRINT DEBUG INFO IF DESIRED.

          if (.not.DEBUG) go to 40
          if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
             write(JOSTND,19001) ISPC,D,HT(I),WKI,I,DG(I),FRM,&
                  &ITRIPU,DG(ITRIPU),FRU,ITRIPL,DG(ITRIPL),FRL
          else
             write(JOSTND,9001) ISPC,D,HT(I),WKI,I,DG(I),FRM,&
                  &ITRIPU,DG(ITRIPU),FRU,ITRIPL,DG(ITRIPL),FRL
          end if
          9001 format('IN DGDRIV, ISPC=',I3,', DBH=',F7.2,&
               &', HT=',F7.2,', EXP.GR.=',F7.4,', DG(',I4,')=',F7.4,&
               &', FRM=',F7.4/T13,'DG(',I4,')U=',F7.4,', FRU=',&
               &F7.4,', DG(',I4,')L=',F7.4,', FRL=',F7.4)

          !  END OF TREE LOOP.

          40 continue
       end do

       !  END OF SPECIES LOOP.

       if (VARACD.eq.'LS') then
          if (DEBUG) write(JOSTND,*)'IN DGDRIVE AFTER 40'
          if (DEBUG) write(JOSTND,*)'IN DGDRIVE BEFORE 50'
       end if
       50 continue
    end do
    if (VARACD.eq.'LS') then
       if (DEBUG) write(JOSTND,*)'IN DGDRIVE I, ISPC=',I,ISPC
       if (DEBUG) write(JOSTND,*)'EXIT DGDRIVE AFTER 50'
       go to 221
    end if
    return

    !  THIS PROGRAM SEGMENT IS FOR CALIBRATION.  IT IS EXECUTED ONLY
    !  WHEN LSTART IS TRUE.

    100 continue

    !  IF CALBSTAT KEYWORD WAS PRESENT, WRITE HEADER RECORD.

    if (JOCALB .gt.0) then
       call REVISE (VARACD,REV)
       call GRDTIM(DAT,TIM)
       select case (VARACD)
       case ('BC')
          if (ISISP.le.0) then
             ISI = 0
          else
             ISI = INT(SITEAR(ISISP))
          end if
       case ('ON')
          ISI = INT(SITEAR(ISISP))
       case ('BM','TT','CI','EC','EM','IE','KT','NC','SO','WS')
          if (ISISP .le.0) then
             ISI = 0
          else
             ISI = NINT(SITEAR(ISISP))
          end if
       case default
          ISI = NINT(SITEAR(ISISP))
       end select
       write(JOCALB,1000)VARACD,DAT,TIM,NPLT,MGMID,KODTYP,&
            &ISISP,ISI,IAGE,REV
       1000 format(' CALBSTAT ',A2,6X,A10,1X,A8,1X,A26,1X,A4,&
            &1X,I3,1X,I2,1X,I3,1X,I3,1X,A)
    end if

    !  COMPUTE VARIANCE MULTIPLIER FOR YR PERIOD AND INITIALIZE VMLT.

    call AUTCOR(COVYR,VMLTYR)
    VMLT = VMLTYR

    !  INITIALIZE SFINT TO RESTART ATTENUATION FOR THE NEXT PROJECTION.

    if (CFG_VARIANTCD.eq.'BC') then
       SFINTBC = 0.0
    else
       SFINT = 0.0
    end if
    if (ITRN.le.0) goto 115

    !     *******   CALIBRATION SECTION   *******

    !  DEFINE SCALING FACTOR WHICH CONVERTS TERM TO A FINT-YEAR
    !  PERIOD BASIS.

    SCALE = YR/FINT

    !  IF INCREMENT IS INPUT AS DIFFERENCE BETWEEN TWO DBH MEASUREMENTS
    !  (IDG=1 OR 3), CONVERT TO INSIDE BARK ESTIMATE.

    if (IDG.eq.0.or.IDG.eq.2) go to 110
    do I = 1,ITRN
       ISPC = ISP(I)
       DG(I) = DG(I)*BRATIO(ISPC,DBH(I),HT(I))
       105 continue
    end do
    110 continue

    !  WK3 WAS LOADED IN **DENSE** WITH DBH AS OF THE START OF THE
    !  CALIBRATION PERIOD.  **DGF** IS CALLED TO LOAD WK2 WITH PREDICTED
    !  LN(DDS).

    if (VARACD.eq.'LS') then
       if (DEBUG) write(JOSTND,*)'IN DGDRIV CALL DGF(WK3)'
    end if
    call DGF(WK3)

    !  BEGIN PROCESSING TREE LIST IN SPECIES ORDER.

    115 continue
    do I = 1,CFG_MAXSP
       STDRAT(I) = 1.0
       CORTEM(I) = 1.0
       WCI(I) = 0.0
       NUMCAL(I) = 0
       150 continue
    end do
    do ISPC = 1,CFG_MAXSP
       CORNEW = 1.0
       SIGMA(ISPC) = SIGMAR(ISPC)
       I1 = ISCT(ISPC,1)

       !  DO NOT CALCULATE CORRECTION TERMS NOR CALIBRATE BAI MODEL
       !  VARIANCE IF IFINT=0 OR THERE ARE NO TREES FOR THIS SPECIES.

       if (I1.eq.0.or.IFINT.eq.0) go to 195
       I2 = ISCT(ISPC,2)
       IREFI = IREF(ISPC)
       DEV = 0.0
       DEVSQ = 0.0
       N = 0
       XNOB = ATTEN(ISPC)
       FN = 0.0
       SPOPN = 0.0
       SPOPX = 0.0
       SNP = 0.0
       SNX = 0.0
       SNY = 0.0
       SNXY = 0.0
       SNXX = 0.0
       SNYY = 0.0

       !  FIRST LOOP TO FIND MINIMUM AND MAXIMUM DBH FOR GSTS OF THIS SPECIES
       !  AND ASSOCIATED PREDICTED DDS.

       DN = 999.0
       DX = 0.0
       select case (VARACD)
       case ('CI')
          !  17=CW AND 19=OH USE BREAKPOINT DIAMETER OF 1.0

          select case (ISPC)
          case(17,19)
             BKPT = 1.0
          case default
             BKPT = 3.0
          end select
       case ('CR')
          BKPT = BREAK(ISPC)
       case ('CS')
          BKPT = 5.0
       case ('EM')
          !  FOR GA, CW, BA, PW, NC, AND OH BREAKPOINT DIAMETER IS 1.0
          !  OTHERWISE IT IS 3.0

          BKPT = 3.0
          if (ISPC.eq.11.or. (ISPC.ge.13.and. ISPC.le.16) .or.&
               &ISPC.eq.19)BKPT = 1.0
       case ('IE')
          !  SPECIES EXPANSION - BREAKPOINT DIAMETER IS 1.0 IF CO OR OH
          !  CHANGED 3.0 TO BKPT AS WELL

          BKPT = 3.0
          if (ISPC.eq.19.or.ISPC.eq.22)BKPT = 1.0
       case ('LS')
          BKPT = 5.0
       case ('UT')
          BKPT = BREAK(ISPC)
       case default
          BKPT = 3.0
       end select
       do I3 = I1,I2
          I = IND1(I3)
          if (WK3(I).lt.BKPT.or.DG(I).le.0.0) go to 155
          if (WK3(I).lt.DN) then
             DN = WK3(I)
             RPN = EXP(WK2(I))
          end if
          if (WK3(I).gt.DX) then
             DX = WK3(I)
             PX = EXP(WK2(I))
          end if
          155 continue
       end do

       !  BEGIN TREE LOOP WITHIN SPECIES.  IF MEASURED DIAMETER GROWTH
       !  IS LESS THAN ZERO, OR DBH IS LESS THAN 3.0 INCHES, THE RECORD
       !  WILL NOT BE INCLUDED IN THE CALIBRATION.

       do I3 = I1,I2
          I = IND1(I3)

          !  INITIALIZE OLDRN.

          OLDRN(I) = 0.0
          P = PROB(I)
          BARK = BRATIO(ISPC,DBH(I),HT(I))

          !  EXCLUDE TREES THAT ARE OUTSIDE OF THE GST DBH RANGE FROM THE
          !  POPULATION TOTALS.

          if (WK3(I).lt.DN .or. WK3(I).gt.DX) go to 160
          EDDS = EXP(WK2(I))
          SPOPN = SPOPN+P
          SPOPX = SPOPX+EDDS*P
          if (DG(I).le.0.0) go to 160
          if (VARACD.eq.'SN') then
             if (DEBUG) write(JOSTND,157) I,DG(I),BARK,WK3(I),WK2(I),SCALE
             157 format('IN DGDRIV 157, I ,DG(I), BARK, WK3(I), WK2(I), SCALE=',/I5,7F10.3)
          end if
          TERM = DG(I)*(2.0*BARK*WK3(I)+DG(I))*SCALE

          !  SKIP CALCULATION OF STANDARD DEVIATION IF TERM=0.0

          if (TERM.eq.0.0) go to 159
          FN = FN+1.0
          RESLOG = ALOG(TERM)-WK2(I)

          !  INITIALIZE OLDRN WITH LN-SCALE RESIDUAL DDS.

          if (DGSD.ge.1.0) OLDRN(I) = RESLOG
          DEV = DEV+RESLOG
          DEVSQ = DEVSQ+RESLOG*RESLOG
          159 continue
          if (.not.LDGCAL(ISPC)) go to 160

          !  COLLECT SUMS TO REGRESS LN(RESIDUAL) ON PREDICTED DDS; WEIGHT
          !  OBSERVATIONS BY PROB.

          SNP = SNP+P
          SNX = SNX+P*EDDS
          SNY = SNY+P*RESLOG
          SNXX = SNXX+P*EDDS*EDDS
          SNXY = SNXY+P*RESLOG*EDDS
          SNYY = SNYY+P*RESLOG*RESLOG
          N = N+1

          !  PRINT DEBUG INFO IF DESIRED.

          if (.not.DEBUG) go to 160
          if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
             write(JOSTND,19003) I,ISPC,DG(I),TERM,DEV,DEVSQ,RESLOG
          else
             write(JOSTND,9003) I,ISPC,DG(I),TERM,DEV,DEVSQ,RESLOG
          end if
          9003 format('IN DGDRIV,  I=',I4,',  ISPC=',I3,',  OBS. DG=',&
               &F7.4,',  TERM=',F10.4,',  CUM. DEV.=',E15.6/&
               &11X,'CUM. DEV. SQ=',E15.6,',  DEV=',E15.6)

          !  END OF TREE WITHIN SPECIES LOOP.

          160 continue
       end do
       if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
          if (DEBUG) write(JOSTND,19010) ISPC,SPOPN,SPOPX,FN,SNP,&
               &SNX,SNY,SNXX,SNXY,SNYY
       else
          if (DEBUG) write(JOSTND,9010) ISPC,SPOPN,SPOPX,FN,SNP,&
               &SNX,SNY,SNXX,SNXY,SNYY
       end if
       9010 format(/'SUMS FOR SPECIES ',I2,':  SPOPN=',F10.2,';  SPOPX=',&
            &F10.2,';  FN=',F6.1,';  SNP=',F10.2,';  SNX=',F10.2,';'/22X,&
            &'SNY=',F10.2,';  SNXX=',F10.2,';  SNXY=',F10.2,';  SNYY=',&
            &F10.2)

       !  COMPUTE CALIBRATION TERMS.

       WC = 0.0

       !  DO NOT CALCULATE CORRECTION TERMS NOR CALIBRATE BAI MODEL
       !  VARIANCE IF THERE ARE FEWER THAN FNMIN (DEFAULT=5.)
       !  OBSERVATIONS FOR A SPECIES.

       !  ADDED 'OR' CONDITION SO THAT NO CALIBRATION SPECIFIED IS THE
       !  SAME AS HAVING TOO FEW GROWTH MEASUREMENTS FOR CALIBRATION.
       !  8/17/2021 -LRD

       !  NC/BC/ON RETAIN VARIANCE ESTIMATION WHEN NOCALIB IS REQUESTED.
       !  ALL OTHER VARIANTS TREAT NOCALIB LIKE AN INSUFFICIENT GROWTH SAMPLE.

       if (VARACD.eq.'NC'.or.VARACD.eq.'BC'.or.VARACD.eq.'ON') then
          if (FN.lt.FNMIN) go to 190
          if (.not.LDGCAL(ISPC)) go to 180
       else
          if (FN.lt.FNMIN .or..not.LDGCAL(ISPC)) go to 190
       end if

       !  CALCULATE MEAN RESIDUAL FOR GROWTH SAMPLE AND MEAN PREDICTED DDS
       !  FOR THE POPULATION AND SAMPLE.

       BPOPX = SPOPX/SPOPN
       BNX = SNX/SNP
       BNY = SNY/SNP

       !  CALCULATE CORRECTED SUMS OF SQUARES FOR RESIDUAL REGRESSION.

       CSNXY = SNXY-BNX*BNY*SNP
       CSNXX = SNXX-BNX*BNX*SNP
       !  SO DOES NOT HAVE THE NEGATIVE-CSNXX CALIBRATION GUARD.

       if (VARACD.ne.'SO') then
          if (CSNXX .lt.0.) then
             if (VARACD.eq.'BC') then
                write(JOSTND,10161)JSP(ISPC)
             else if (VARACD.eq.'ON') then
                write(JOSTND,20161)JSP(ISPC)
             else
                write(JOSTND,161)JSP(ISPC)
             end if
             161 format(//'POOR SELECTION OF GROWTH SAMPLE TREES DETECTED ',&
                  &'FOR SPECIES ',A3,'. LARGE TREE DG CALIBRATION ABORTED FOR ',&
                  &'THIS SPECIES.')
             go to 190
          end if
       end if

       !  CALCULATE RATIO AND REGRESSION ESTIMATORS.

       SLOP = CSNXY/CSNXX
       RATIO = BNY

       !  CALCULATE DISTANCE BETWEEN MEAN PREDICTED VALUES FOR POPULATION AND
       !  GROWTH SAMPLE WEIGHTED BY THE STANDARD DEVIATION OF THE GROWTH SAMPLE
       !  PREDICTIONS (ADJUSTED SO THAT SUM OF PROB IS EQUAL TO NUMBER OF
       !  GROWTH SAMPLE TREES).

       SDPRED = SQRT(CSNXX/(SNP*(1.0-1.0/FN)))
       DIST = ABS(BPOPX-BNX)/SDPRED
       if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
          if (DEBUG) write(JOSTND,10876) SLOP,RATIO,DIST
       else
          if (DEBUG) write(JOSTND,876) SLOP,RATIO,DIST
       end if
       876 format('SLOP RATIO DIST=',3(2X,F10.2))

       !  REGRESSION ESTIMATE OF CORRECTION FACTOR IS OBTAINED BY SOLVING
       !  THE RESIDUAL REGRESSION AT THE MEAN PREDICTED DDS FOR THE POPULATION.

       REGCOR = BNY+(BPOPX-BNX)*SLOP

       !  ACTUAL CORRECTION FACTOR IS A WEIGHTED AVERAGE OF THE REGRESSION AND
       !  RATIO ESTIMATORS WHERE THE WEIGHT IS DEPENDENT ON DIST.  FOR DIST
       !  LESS THAN OR EQUAL TO 1, USE THE REGRESSION ESTIMATOR; FOR DIST
       !  GREATER THAN 3, USE THE RATIO ESTIMATOR; FOR 1 < DIST < 3, USE
       !  DIST/2*(RATIO ESTIMATE) +(1-DIST/2)*(REGRESSION ESTIMATE).

       if (DIST.gt.3.0) CORNEW = RATIO
       if (DIST.le.1.0) CORNEW = REGCOR
       if (DIST.gt.1.0.and. DIST.le.3.0)&
            &CORNEW = RATIO*(DIST/2.0)+REGCOR*(1.0-DIST/2.0)
       COR(ISPC) = CORNEW

       !  LOAD INITIAL ERRORS FOR THE SERIAL CORRELATION CORRECTION (OLDRN)
       !  FOR NON-GSTS FROM THE PREDICTED LN(DDS) VALUES OBTAINED BY SOLVING
       !  THE CALIBRATION REGRESSION FOR THE PREDICTED DDS VALUE. TREES THAT
       !  HAVE GREATER DBH THAN THE LARGEST TREE IN THE GROWTH SAMPLE ARE
       !  ASSIGNED THE PREDICTED RESIDUAL FOR THE LARGEST TREE IN THE GROWTH
       !  SAMPLE;  TREES WITH DBH LESS THAN THE SMALLEST TREE IN THE GROWTH
       !  SAMPLE ARE ASSIGNED THE PREDICTED RESIDUAL FOR THE SMALLEST TREE IN
       !  THE GROWTH SAMPLE. ASSIGNMENT IS BYPASSED IF RANDOM EFFECTS ARE
       !  SUPPRESSED (DGSD < 1)

       if (DGSD.ge.1.0) then
          RX = BNY+(PX-BNX)*SLOP
          RN = BNY+(RPN-BNX)*SLOP
          do I3 = I1,I2
             I = IND1(I3)
             if (OLDRN(I).ne.0.0) go to 170
             EDDS = EXP(WK2(I))
             OLDRN(I) = BNY+(EDDS-BNX)*SLOP
             if (WK3(I).lt.DN) OLDRN(I) = RN
             if (WK3(I).gt.DX) OLDRN(I) = RX
             170 continue
          end do
       end if

       !  CALIBRATE THE BAI MODEL VARIANCE.
       !  USE A POOLED ESTIMATE OF THE VARIANCE CALCULATED FROM THE SAMPLE
       !  AND FROM THE BASE MODELS.

       180 SIGMR1 = SIGMAR(ISPC)**2
       SVAR = DEVSQ-(DEV*DEV)/FN
       SIGMA(ISPC) = SQRT((SVAR+XNOB*SIGMR1)/(FN+XNOB))
       SVAR = SVAR/(FN-1.0)
       STDRAT(IREFI) = SQRT(SVAR/SIGMR1)

       !  IF NOCALIB WAS SPECIFIED DO NOT SCALE THE CORRECTION TERMS.

       if (.not.LDGCAL(ISPC)) go to 194
       CORI = COR(ISPC)

       !  USE THE BASE MODEL VARIANCE AND ASSOCIATED DEGREES OF FREEDOM
       !  TO DISCRIBE THE PRIOR DISTRIBUTION OF BASAL AREA INCREMENTS.

       !  USE THIS PRIOR DISTRIBUTION WITH AN EMPIRICAL BAYES ESTIMATION TO
       !  ADJUST THE CORRECTION TERMS.  THIS IS DONE FOR EACH SPECIES.

       SVAR = SVAR/FN
       select case (VARACD)
       case ('BC')
          PVAR = PSIGSQBC(ISPC)
       case ('ON')
          PVAR = PSIGSQON(ISPC)
       case ('OC','OP')
          PVAR = PSIGSQORG(ISPC)
       case ('AK')
          PVAR = PSIGSQAK(ISPC)
       case ('EC')
          PVAR = PSIGSQEC(ISPC)
       case ('KT')
          PVAR = PSIGSQKT(ISPC)
       case ('NC')
          PVAR = PSIGSQNC(ISPC)
       case ('WS')
          PVAR = PSIGSQWS(ISPC)
       case ('BM')
          PVAR = PSIGSQBM(ISPC)
       case ('TT')
          PVAR = PSIGSQTT(ISPC)
       case ('CA')
          PVAR = PSIGSQCA(ISPC)
       case ('CI')
          PVAR = PSIGSQCI(ISPC)
       case ('CR')
          PVAR = PSIGSQCR(ISPC)
       case ('CS')
          PVAR = PSIGSQCS(ISPC)
       case ('EM')
          PVAR = PSIGSQEM(ISPC)
       case ('IE')
          PVAR = PSIGSQIE(ISPC)
       case ('LS')
          PVAR = PSIGSQLS(ISPC)
       case ('NE')
          PVAR = PSIGSQNE(ISPC)
       case ('SN')
          PVAR = PSIGSQSN(ISPC)
       case ('SO')
          PVAR = PSIGSQSO(ISPC)
       case ('UT')
          PVAR = PSIGSQUT(ISPC)
       case ('WC','PN')
          PVAR = PSIGSQWC(ISPC)
       end select
       if (VARACD.eq.'SO') then
          if (IFOR.eq.10) then
             select case (ISPC)
             case(7)
                PVAR = 0.0636
             case(1,2,6,18,32)
                PVAR = 0.0898
             end select
          end if
       end if
       TEMP = CORI*CORI/PVAR

       ! THE CONSTRAINT HERE WAS 176.0 FROM THE ORIGINAL NI CODE. THIS CAUSES
       ! AN UNDERFLOW ERROR IF IMPOSED. CHANGED TO 72.0 8/31/04 BY GARY DIXON.
       ! THE VALUE OF E(-36) IS 2.3(-16) WHICH IS AROUND THE LIMIT THAT A
       ! NUMBER CAN BE DISTINGUISHED FROM 0.0 IN SINGLE PRECISION.

       if (VARACD.eq.'SO') then
          if (TEMP.gt.176.0) TEMP = 176.0
       else
          if (TEMP.gt.72.0) TEMP = 72.0
       end if
       WC = 1.0/(1.0+EXP(-0.5*TEMP)*SQRT(SVAR/PVAR))
       COR(ISPC) = WC * CORI
       if (VARACD.eq.'BC') then
          LTEM(ISPC) = .false.
          if (COR(ISPC).gt.1.38629) then
             COR(ISPC) = 1.38629
             LTEM(ISPC) = .true.
          end if
       end if
       if (VARACD.eq.'SN') then
          if (DEBUG) write(JOSTND,9029) ISPC,COR(ISPC),SVAR,PVAR,TEMP,WC,CORI
          9029 format('IN DGDRIV 9009,ISPC,COR(ISPC),SVAR,PVAR,TEMP,WC,CORI=',/I5,7F10.3)
       else
          if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
             if (DEBUG) write (JOSTND,19009) ISPC,COR(ISPC)
          else
             if (DEBUG) write (JOSTND,9009) ISPC,COR(ISPC)
          end if
       end if
       9009 format ('IN DGDRIV, ISPC=',I3,' COR=',E15.7)
       go to 193
       190 continue

       !  FEWER THAN 5 GSTS; ASSIGN OLDRN WITH RANDOM NUMBER GENERATOR.
       !  BYPASS ASSIGNMENT IF DGSD < 1.

       if (DGSD.lt.1) go to 193
       do I3 = I1,I2
          I = IND1(I3)
          191 continue
          Z = BACHLO(0.0,SIGMA(ISPC),RANN)
          if (Z.gt.DGSD*SIGMA(ISPC)) go to 191
          OLDRN(I) = Z
          192 continue
       end do
       193 continue

       !  PREPARE AND PRINT THE CALIBRATION OUTPUT.

       WCI(IREFI) = WC
       CORTEM(IREFI) = EXP(COR(ISPC))
       if (VARACD.eq.'BC') then
          CTEM(IREFI) = ' '
          if (LTEM(ISPC)) CTEM(IREFI) = '*'
       end if

       !  TRAP CALIBRATION VALUES OUTSIDE 2.5 STANDARD DEVIATIONS FROM THE
       !  MEAN. IF C IS THE CALIBRATION TERM, WITH A DEFAULT OF 1.0, THEN
       !  LN(C) HAS A MEAN OF 0.  -2.5 < LN(C) < 2.5 IMPLIES
       !  0.0821 < C < 12.1825

       if (CORTEM(IREFI).lt.0.0821.or. CORTEM(IREFI).gt.12.1825) then
          call ERRGRO(.true.,27)
          if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
             write(JOSTND,19194)ISPC,JSP(ISPC),CORTEM(IREFI)
          else
             write(JOSTND,9194)ISPC,JSP(ISPC),CORTEM(IREFI)
          end if
          9194 format(T28,'LARGE TREE DG: SPECIES = ',I2,' (',A3,&
               &') CALCULATED CALIBRATION VALUE = ',F8.2)
          CORTEM(IREFI) = 1.0
          COR(ISPC) = 0.0
       end if
       194 continue
       NUMCAL(IREFI) = N
       195 continue

       !  COMPUTE VARIANCE OF ANNUAL DG AND STORE.

       VTEMP = EXP(SIGMA(ISPC)**2)
       VARDG(ISPC) = (VTEMP-1.0)*VTEMP/VMLT

       !  LOAD RECORD TRIPLING GROWTH MULTIPLIERS.

       FU(ISPC) = 1.271
       FM(ISPC) = -.14228
       FL(ISPC) = -1.549

       !  END OF CALIBRATION LOOP

       200 continue
    end do

    !  LIMIT INITIAL VALUES OF OLDRN() TO + OR - DGSD*SIGMA, TO AVOID
    !  AN INFINITE LOOP IN ** DGSCOR ** .   GED 12/18/96.

    do I = 1,ITRN
       ISPC = ISP(I)
       if (OLDRN(I) .gt.  DGSD*SIGMA(ISPC)) OLDRN(I) = DGSD*SIGMA(ISPC)
       if (OLDRN(I) .lt. -DGSD*SIGMA(ISPC)) OLDRN(I) = -DGSD*SIGMA(ISPC)
       202 continue
    end do
    if (IFINT.eq.0) go to 210
    if (VARACD.eq.'LS') then
       if (ITRN.eq.0) go to 221
    else
       if (ITRN.eq.0) return
    end if

    if (VARACD.eq.'BC') then
       write(JOSTND,19004)(NUMCAL(I),I = 1,NUMSP)
    else if (VARACD.eq.'ON') then
       write(JOSTND,29004)(NUMCAL(I),I = 1,NUMSP)
    else
       write(JOSTND,9004)(NUMCAL(I),I = 1,NUMSP)
    end if
    9004 format (/,'NUMBER OF RECORDS AVAILABLE FOR SCALING'/&
         &'THE DIAMETER INCREMENT MODEL',((T48,11(I5,1X)/)))

    if (VARACD.eq.'BC') then
       write (JOSTND,19008) (STDRAT(I),I = 1,NUMSP)
    else if (VARACD.eq.'ON') then
       write (JOSTND,29008) (STDRAT(I),I = 1,NUMSP)
    else
       write (JOSTND,9008) (STDRAT(I),I = 1,NUMSP)
    end if
    9008 format(/'RATIO OF STANDARD ERRORS'/&
         &'(INPUT DBH GROWTH DATA : MODEL)',((T48,11(F5.2,1X)/)))

    if (VARACD.eq.'BC') then
       write (JOSTND,19005) (WCI(I), I = 1, NUMSP)
    else if (VARACD.eq.'ON') then
       write (JOSTND,29005) (WCI(I), I = 1, NUMSP)
    else
       write (JOSTND,9005) (WCI(I), I = 1, NUMSP)
    end if
    9005 format (/,'WEIGHT GIVEN TO THE INPUT GROWTH DATA WHEN'/&
         &'DBH GROWTH MODEL SCALE FACTORS WERE COMPUTED',&
         &((T48,11(F5.2,1X)/)))

    if (VARACD.eq.'BC') then
       write(JOSTND,19006) (CORTEM(I), I = 1, NUMSP)
    else if (VARACD.eq.'ON') then
       write(JOSTND,29006) (CORTEM(I), I = 1, NUMSP)
    else
       write(JOSTND,9006) (CORTEM(I), I = 1, NUMSP)
    end if
    9006 format (/'INITIAL SCALE FACTORS FOR THE'/&
         &'DBH INCREMENT MODEL',((T48,11(F5.2,1X)/)))

    ! OUTPUT CALIBRATION TO DATABASE.

    if (VARACD.ne.'ON') then
       call DBSCALIB(1,CORTEM,NUMCAL,STDRAT)
    end if

    ! OUTPUT CALIBRATION TERMS IF CALBSTAT KEYWORD WAS PRESENT.

    if (JOCALB .gt.0) then
       KOUT = 0
       do K = 1,CFG_MAXSP
          if (CORTEM(K).ne.1.0.or. NUMCAL(K).ge.FNMIN) then
             SPEC = NSP(CFG_MAXSP,1)(1:2)
             if (VARACD.eq.'CR') then
                ISPEC = 2
             else
                ISPEC = CFG_MAXSP
             end if
             do KK = 1,CFG_MAXSP
                if (K .ne. IREF(KK)) go to 203
                ISPEC = KK
                SPEC = NSP(KK,1)(1:2)
                go to 2031
                203 continue
             end do
             2031 write(JOCALB,204)ISPEC,SPEC,NUMCAL(K),CORTEM(K),STDRAT(K),&
                  &WCI(K)
             204 format(' CAL: LD',1X,I2,1X,A2,1X,I4,3(1X,F6.3))
             KOUT = KOUT+1
          end if
          207 continue
       end do
       if (KOUT .eq.0) write(JOCALB,209)
       209 format(' NO LD VALUES COMPUTED')
    end if
    go to 215
    210 continue
    if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
       write(JOSTND,19007)
    else
       write(JOSTND,9007)
    end if
    9007 format(/,'NO CORRECTION TERMS ARE CALCULATED WHEN GROWTH',&
         &' MEASUREMENT PERIOD IS ZERO.')

    !  DUB IN DBH INCREMENT FOR TREES ON WHICH IT WAS NOT MEASURED.

    215 continue
    call DGF(WK3)

    !     SET ICL6 AND SCALE

    ICL6 = IFINT
    SCALE = 1./SCALE

    !  CHECK FOR A VALID ESTIMATE OF DIAMETER INCREMENT.  COMPUTE A NEW
    !  INCREMENT IF INPUT VALUE IS MISSING; IF INPUT INCREMENT EXCEEDS
    !  CURRENT DIAMETER, REPLACE AND PRINT WARNING MESSAGE.

    do I = 1,ITRN
       ISPC = ISP(I)
       BARK = BRATIO(ISPC,DBH(I),HT(I))
       D = WK3(I)*BARK
       if (DG(I).gt.0.0.and.HT(I).gt.4.5) then
          if (IDG.lt.2.and. DG(I).gt.DBH(I)*BARK) then
             if (VARACD.eq.'BC'.or.VARACD.eq.'ON') then
                write(JOSTND,19012) I,DG(I),DBH(I)*BARK
             else
                write(JOSTND,9012) I,DG(I),DBH(I)*BARK
             end if
             9012 format(/'NOTE: FOR TREE ',I4,' DG (',F5.2,&
                  &') IS GREATER THAN IB DBH (',F5.2,')'/&
                  &'      DG RESET TO INSIDE BARK DBH.')
             DG(I) = DBH(I)*BARK
          end if
          WORK1(I) = DG(I)
       else
          if (HT(I).le.4.5) then
             DG(I) = 0.0
          else
             !  WC/PN APPLY THE UNSCALED BOUNDS FIRST, THEN OVERWRITE DG.
             !  KEEP THAT ORIGINAL ORDER; DO NOT TURN THIS INTO A MODEL FIX.

             if (VARACD.eq.'WC'.or.VARACD.eq.'PN') then
                DG(I) = SQRT(D*D+EXP(WK2(I)+OLDRN(I)))-D
             else
                DG(I) = SQRT(D*D+EXP((WK2(I)+OLDRN(I)))*SCALE)-D
             end if
             if (DG(I) .gt. D) DG(I) = D

             !   CALL DGBND TO SET BOUNDS ON VALUE OF DG.

             call DGBND (ISPC,DBH(I),DG(I))
             if (VARACD.eq.'WC'.or.VARACD.eq.'PN') then
                DG(I) = SQRT(D*D+EXP((WK2(I)+OLDRN(I)))*SCALE)-D
             end if
          end if
          WORK1(I) = 0.
       end if
       220 continue
    end do
    if (VARACD.eq.'LS') then
       if (DEBUG) write(JOSTND,*)'EXIT DGDRIVE AT 220'
    end if
    !  BC/ON RETAIN THEIR LEADING SPACES, ON HOLLERITH AND T49 COLUMNS.

       19011 format(' FOR SPECIES ',I2,' NEW DGCOR = ',F7.4,' NEW HTCOR = '&
            &,F7.4,' ATTENUATION GOAL = ',F7.4)

          19000 format(' IN DGDRIV, I=',I4,', ISPC=',I3,', DBH=',F7.2,&
               &', HT=',F7.2,', EXP.GR.=',F7.4,', PRED.GR.=',F7.4,&
               &', FRM=',F7.4)

          19001 format(' IN DGDRIV, ISPC=',I3,', DBH=',F7.2,&
               &', HT=',F7.2,', EXP.GR.=',F7.4,', DG(',I4,')=',F7.4,&
               &', FRM=',F7.4/T13,'DG(',I4,')U=',F7.4,', FRU=',&
               &F7.4,', DG(',I4,')L=',F7.4,', FRL=',F7.4)

          19003 format(' IN DGDRIV,  I=',I4,',  ISPC=',I3,',  OBS. DG=',&
               &F7.4,',  TERM=',F10.4,',  CUM. DEV.=',E15.6/&
               &11X,'CUM. DEV. SQ=',E15.6,',  DEV=',E15.6)

       19010 format(/' SUMS FOR SPECIES ',I2,':  SPOPN=',F10.2,';  SPOPX=',&
            &F10.2,';  FN=',F6.1,';  SNP=',F10.2,';  SNX=',F10.2,';'/22X,&
            &'SNY=',F10.2,';  SNXX=',F10.2,';  SNXY=',F10.2,';  SNYY=',&
            &F10.2)

          10161 format(//' POOR SELECTION OF GROWTH SAMPLE TREES DETECTED ',&
               &'FOR SPECIES ',A3,'. LARGE TREE DG CALIBRATION ABORTED FOR ',&
               &'THIS SPECIES.')

          20161 format(1H0,' POOR SELECTION OF GROWTH SAMPLE TREES DETECTED ',&
               &'FOR SPECIES ',A3,'. LARGE TREE DG CALIBRATION ABORTED FOR ',&
               &'THIS SPECIES.')

       10876 format(' SLOP RATIO DIST=',3(2X,F10.2))

       19009 format (' IN DGDRIV, ISPC=',I3,' COR=',E15.7)

          19194 format(T28,' LARGE TREE DG: SPECIES = ',I2,' (',A3,&
               &') CALCULATED CALIBRATION VALUE = ',F8.2)

    19004 format (/,' NUMBER OF RECORDS AVAILABLE FOR SCALING'/&
         &' THE DIAMETER INCREMENT MODEL',((T48,11(I5,1X)/)))

    29004 format (/,' NUMBER OF RECORDS AVAILABLE FOR SCALING'/&
         &' THE DIAMETER INCREMENT MODEL',((T49,11(I5,1X)/)))

    19008 format(/' RATIO OF STANDARD ERRORS'/&
         &' (INPUT DBH GROWTH DATA : MODEL)',((T48,11(F5.2,1X)/)))

    29008 format(/' RATIO OF STANDARD ERRORS'/&
         &' (INPUT DBH GROWTH DATA : MODEL)',((T49,11(F5.2,1X)/)))

    19005 format (/,' WEIGHT GIVEN TO THE INPUT GROWTH DATA WHEN'/&
         &' DBH GROWTH MODEL SCALE FACTORS WERE COMPUTED',&
         &((T48,11(F5.2,1X)/)))

    29005 format (/,' WEIGHT GIVEN TO THE INPUT GROWTH DATA WHEN'/&
         &' DBH GROWTH MODEL SCALE FACTORS WERE COMPUTED',&
         &((T49,11(F5.2,1X)/)))

    19006 format (/' INITIAL SCALE FACTORS FOR THE'/&
         &' DBH INCREMENT MODEL',((T48,11(F5.2,1X)/)))

    29006 format (/' INITIAL SCALE FACTORS FOR THE'/&
         &' DBH INCREMENT MODEL',((T49,11(F5.2,1X)/)))

    19007 format(/,' NO CORRECTION TERMS ARE CALCULATED WHEN GROWTH',&
         &' MEASUREMENT PERIOD IS ZERO.')

             19012 format(/' NOTE: FOR TREE ',I4,' DG (',F5.2,&
                  &') IS GREATER THAN IB DBH (',F5.2,')'/&
                  &'       DG RESET TO INSIDE BARK DBH.')

    221 continue
    return
  end subroutine DGDRIV

end module DGDRIV_MOD
