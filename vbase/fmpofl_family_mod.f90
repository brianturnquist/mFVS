!====================================================!
!   Potential fire report and torching probability   !
!====================================================!
! BC and ON report metric units and can use the Canadian crown-fire model
! (CFIM). CS and SN do not model crown fires.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG03u).
!   FMPOFL_METRIC  metric/fire/vbase/fmpofl.f  BC, ON
!   FMPOFL_VBASE  fire/vbase/fmpofl.f  AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS
module FMPOFL_FAMILY_MOD
  implicit none
  private
  public :: FMPOFL_FAMILY, FMPOFL_FMPTRH_FAMILY, FMPOFL_NPROB_FAMILY

contains

  subroutine FMPOFL_FAMILY (IYR, FMD, LNMOUT)
    use CMDLINE_MOD, only: fvsGetRtnCode
    use EVTSTV_MOD, only: EVSET4
    use ALGSLP_MOD, only: ALGSLP
    use FMPOTCOND_MOD, only: FMPOTCOND
    use DBSFMPF_MOD, only: DBSFMPF
    use FMCONS_MOD, only: FMCONS
    use FMCFMD_MOD, only: FMCFMD
    use FMPOFL_MOD, only: FMPOFL_FMPTRH
    use FMMOIS_MOD, only: FMMOIS
    use FMFINT_MOD, only: FMFINT
    use FMCFIR_MOD, only: FMCFIR
    use FMEFF_MOD, only: FMEFF
    use EXCFIM_MOD, only: FMCFIM, FMCANC
    use DBCHK_MOD, only: DBCHK
    use GENRPT_MOD, only: GETLUN
    use METRIC_MOD, only: FTTOM, ACRTOHA, TITOTM, FT3PACRTOM3PHA, MITOKM, FTOC1, FTOC2
    use VARCFG_MOD, only: CFG_LMETRICVAR
    use FMCOM_MOD, only: CRBURN, FMKOD, FMPROB, PERCOV
    use FMFCOM_MOD, only: ACTCBH, BURNSEAS, CANCLS, CORFAC, CBD, FMOD, FWIND, FWT, IFLOGIC, &
         &IDPFLM, IPFPAS, LARGE, SMALL, MOIS, NFMODS, PFLAM, POTSEAS, POTTYP, POTPAB, POTEMP, &
         &POTKIL, POTVOL, POTFSR, POTRINT, PRESVL, PREWND, RFINAL, SCH, SFRATE, SXIR, TCLOAD, &
         &CFIM_ON, CFIM_DC, POTCONS
    use PLOT_MOD, only: MGMID, NPLT
    use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
    implicit none

    !  SINGLE-STAND VERSION
    !  CALLED FROM: FMBURN
    !  CALLS (FM):  FMEFF
    !               FMMOIS
    !               FMFINT
    !               FMCFIR
    !               FMCONS
    !               FMCFMD

    !  PURPOSE:  CALCULATES THE POTENTIAL FLAME LENGTH AND FIRE EFFECTS
    !            FOR TWO SETS OF MOISTURE AND WIND CONDITIONS, AND PRINTS
    !            AN OUTPUT FILE WITH THE RESULTS.

    !  CALL LIST DEFINITIONS:
    !     IYR:  CURRENT YEAR OF SIMULATION
    !     FMD:  FUEL MODEL THAT IS USED IN THE STATIC CASE
    !  LNMOUT:  FLAG TO SUPPRESS ALL OUTPUT REPORTING.

    !  LOCAL VARIABLE DEFINITIONS:
    !     SFMOD:  SEVERE FUEL MODELS USED.  TRACKED BECAUSE IN SN, DIFFERENT
    !             FUEL MODELS MAY BE SELECTED FOR SEVERE AND MODERATE CASES.
    !     SFWT:   SEVERE FUEL MODEL WEIGHT.  USED WITH SFMOD.
    !     SNFMODS:NUMBER OF FUEL MODELS USED IN THE SEVERE CASE.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !  VARIABLE DECLARATIONS.

    ! Variables
    integer :: FMOIS,FMD,IDPM,M
    integer :: SWIND(4),SW,J,IRTNCD
    logical :: DEBUG,LNMOUT
    real    :: CRTCBH,CRRATE,POMORT,HPA
    real    :: FLAME,POKILL(4),POVOLK(2),PSMOKE(2)
    real    :: OINIT1(3),OACT1(3),CRB(4),PTORCH(2)
    character(len=8) :: CFTYPE(3)
    character(len=32) :: SNFMS
    character(len=32) :: SNFMM

    data SWIND /20, 10, 5, 0/

    integer :: IYR,IK,JPOTFL,I,IDPL,DBSKODE,K
    real    :: WMULT,BYRAM,CRTFLM,FINTEN,FLB,FLT
    real    :: SFWT(MXFMOD)
    integer :: SFMOD(MXFMOD),SNFMODS

    !     CANADIAN CROWN-FIRE MODEL

    logical :: USE_CFIM
    integer :: CANBURN,FCLS,PFCLS(3)
    real    :: UWIND,ROS,INTSTY,PBYRAM(3),PROS(3)

    !     UNITS AND LAYOUT OF THE REPORT. BC AND ON ALSO PRINT THREE FIRE WEATHER
    !     INDICES: BUI, DMC AND DC.

    integer :: NINDEX
    real    :: BUI,DMC,FIRE_INDEX(3)
    real    :: HEIGHT_UNIT,SPEED_UNIT,VOLUME_UNIT,SMOKE_UNIT,DEGREE,ZERO_DEGREES   ! 1 and 0 in the U.S.
    character(len=8), parameter :: CONDITION(2) = ['SEVERE  ','MODERATE']
    character(len=*), parameter :: ROW = '(1X,I5,1X,I4,2(1X,F5.1),2(1X,I3),&
         &1X,A1,2X,A1,2(1X,F4.2),2(1X,F6.1),'
    character(len=*), parameter :: US_ROW = ROW//'1X,I3,1X,F6.3,&
         &2(2X,I3),1X,I5,1X,I6,1X,F4.2,1X,F5.2,2X,8(1X,I3))'
    character(len=*), parameter :: METRIC_ROW = ROW//'1X,I4,1X,F5.3,&
         &2(2X,I3),1X,I5,1X,I6,2X,F4.2,1X,F4.2,2X,8(1X,I3))'

    !     ROUTINE BEGINS
    !     CHECK FOR DEBUG

    call DBCHK (DEBUG,'FMPOFL',6,ICYC)
    if (DEBUG) write(JOSTND,1) ICYC,IYR,FMD
    1 format(' ENTERING FMPOFL CYCLE = ',I2,' IYR=',I5,' FMD=',I4)

    USE_CFIM = CFG_LMETRICVAR.and.CFIM_ON

    !     MODIFY WIND SPEED BASED ON CROWN CANOPY CLOSURE (IF CHANGE THIS, ALSO
    !     CHANGE THE CALCULATIONS IN FMBURN):

    WMULT = ALGSLP(PERCOV,CANCLS,CORFAC,4)

    !     CALCULATE THE STAND LOWER CROWN BOTTOM HEIGHT (ACTCBH)
    !     AND THE CROWN BULK DENSITY (CBD) SO THAT WE CAN CALCULATE
    !     THE FLAME CRITIAL FLAME LENGTH AND THE CRITIAL DENSITY LATER

    CRRATE = 0
    CRTCBH = 0

    !     INITIALIZE SOME VARIABLES USED IN SN-FFE TO ZERO

    do K = 1,MXFMOD
       SFMOD(K) = 0
       SFWT(K) = 0
    end do
    SNFMODS = 0

    !     START LOOP OVER FIRE TYPES TO GET THE POTENTIAL FLAME LENGTHS
    !     AND OTHER INFO.
    !     NOTE THAT WE ARE ONLY LOOKING AT TWO TYPES:
    !     1=(WILDFIRE/SEVERE), 3=(PRESCRIBED/MODERATE/2)

    do FMOIS = 1,3,2

       call FMMOIS(FMOIS, MOIS)

       !       CHANGE THE DEFAULT WIND, MOISTURE, TEMPERATURE AND SEASON CONDITIONS,
       !       IF NECESSARY. NOTE THAT FMOIS=3 IS THE SAME AS ARRAY ELEMENT 2
       !       FOR THE WIND AND TEMPERATURE VALUES

       IDPL = 1
       if (FMOIS.eq.3) IDPL = 2
       SWIND(FMOIS) = INT(PREWND(IDPL))

       if (PRESVL(IDPL,1) .eq.1) then
          MOIS(1,1) = PRESVL(IDPL,2)
          MOIS(1,2) = PRESVL(IDPL,3)
          MOIS(1,3) = PRESVL(IDPL,4)
          MOIS(1,4) = PRESVL(IDPL,5)
          MOIS(1,5) = PRESVL(IDPL,6)
          MOIS(2,1) = PRESVL(IDPL,7)
          MOIS(2,2) = PRESVL(IDPL,8)
       end if

       FWIND = SWIND(FMOIS) * WMULT

       BURNSEAS = POTSEAS(IDPL)

       !  CALL FIRE MODEL CALCULATIONS AGAIN FOR UT, CR, LS, CS, SN AND ON VARIANTS
       !  TT ADDED 06/03/10 SINCE THE EXPANDED VERSION NOW MODELS JUNIPER

       if (IFLOGIC .eq.0) then
          select case (VARACD)

          case ('CR','CS','LS','ON','SN','TT','UT')
             call FMCFMD (IYR, FMD)

          case default

          end select
       end if

       if (DEBUG) write(JOSTND,11) FMOIS
       11 format(' IN FMPOFL CALLING FMFINT, FMOIS=',I2)

       !       COMPUTE BYRAM'S FIRELINE INTENSITY, GET THE FLAME LENGTH

       call FMFINT(IYR, BYRAM, FLAME, FMOIS, HPA, 1)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return

       if (USE_CFIM) then
          UWIND = FLOAT(SWIND(FMOIS))
          IK = 1
          CANBURN = 0
          if (FMOIS.eq.3) IK = 2
          call FMCONS(FMOIS,0,0.,IYR,1,PSMOKE(IK),POTPAB(IK))
          call FMCFIM(IYR,FMD,UWIND,BYRAM,FLAME,CANBURN,ROS)
          PROS(FMOIS) = ROS * FTtoM
          PBYRAM(FMOIS) = BYRAM / FTtoM
          POTCONS(FMOIS,1) = POTCONS(2,1)
          POTCONS(FMOIS,2) = POTCONS(2,2)
          POTCONS(FMOIS,3) = POTCONS(2,3)
       end if

       !       SAVE THE FLAME LENGTH...IT IMAY BE MODIFIED BELOW TO ACCOUNT
       !       FOR CROWN FIRE BEHAVIOR.

       PFLAM(FMOIS) = FLAME
       PFLAM(FMOIS+1) = FLAME

       !       CALCULATE SCORCH HEIGHT (IN FEET)
       !       BUT FIRST CONVERT BYRAM TO BTU/FT/SECOND (RATHER THAN MIN)

       BYRAM = BYRAM / 60.0
       SCH = (63.0 / (140.0 - POTEMP(IDPL))) * (BYRAM ** (7.0 / 6.0)&
            &/ (BYRAM + FWIND ** 3.0) ** 0.5)

       !       CALL ROUTINE FOR CALCULATING CROWN FIRE INFORMATION IN WESTERN VARIANTS

       if ((VARACD .eq. 'SN') .or. (VARACD .eq. 'CS')) then
          CRBURN = 0
          CFTYPE(FMOIS) = ' '
          do K = 1,3
             OINIT1(K) = -1
             OACT1(K) = -1
          end do
       else
          SW = SWIND(FMOIS)
          call FMCFIR(IYR,FMOIS,WMULT,SW,CFTYPE(FMOIS),OINIT1,OACT1,HPA)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return

          if (USE_CFIM) then
             call FMCANC(IYR,FMOIS,CFTYPE(FMOIS),CANBURN,ROS,INTSTY,FCLS)
             PFCLS(FMOIS) = FCLS
             OINIT1(FMOIS) = -1
             OACT1(FMOIS) = -1
          end if
          CRB(FMOIS) = CRBURN
       end if

       !       MODIFY FLAME LENGTH AND SCORCH HEIGHT TO ACCOUNT FOR
       !       CROWN FIRE BEHAVIOR.

       if (CRBURN .gt.0.0) then
          FINTEN = (HPA + TCLOAD * 7744.8 * CRBURN) * RFINAL / 60.0
          FLB = 0.45*FINTEN**.46
          FLT = 0.2*FINTEN**.667
          PFLAM(FMOIS) = FLB+CRBURN*(FLT-FLB)
          SCH = (63.0 / (140.0 - POTEMP(IDPL)))&
               &* (FINTEN ** (7.0 / 6.0)&
               &/ (FINTEN + FWIND ** 3.0) ** 0.5)
       end if

       !       CALCULATE THE POTENTIAL MORTALITY
       if (DEBUG) write(JOSTND,*) 'SCH = ', SCH
       IK = 1
       if (FMOIS.eq.3) IK = 2

       call FMEFF(IYR, FMD, PFLAM(FMOIS), 1, POMORT, POVOLK(IK),1,&
            &POTPAB(IK))
       POKILL(FMOIS) = POMORT

       !       SET SOME COMMON VARIABLES THAT ARE NEEDED FOR THE POTFMORT
       !       POTFTYPE, POTSRATE, AND POTREINT EVENT MONITOR FUNCTIONS

       POTKIL(FMOIS) = POKILL(FMOIS)
       POTVOL(IK) = POVOLK(IK)
       if (CFTYPE(FMOIS).eq.'SURFACE') then
          POTTYP(IK) = 1
       else if (CFTYPE(FMOIS).eq.'COND_CRN') then
          POTTYP(IK) = 4
       else if (CFTYPE(FMOIS).eq.'PASSIVE') then
          POTTYP(IK) = 2
       else if (CFTYPE(FMOIS).eq.'ACTIVE') then
          POTTYP(IK) = 3
       else if (CFTYPE(FMOIS).eq.' ') then
          POTTYP(IK) = 0 ! CS and SN do not model crown fires
       end if
       POTFSR(IK) = SFRATE(FMOIS)
       POTFSR(IK+2) = RFINAL
       POTRINT(IK) = SXIR(FMOIS)

       !       STORE THE POTENTIAL SMOKE PRODUCTION (PM 2.5)

       PSMOKE(IK) = 0.
       call FMCONS(FMOIS,0,0.,IYR,1,PSMOKE(IK),POTPAB(IK))

       !       SAVE THE FUEL MODELS USED IN THE SEVERE CASE, SINCE DIFFERENT ONES
       !       MAY BE USED FOR THE MODERATE CASE.  (USED IN SN-FFE ONLY)

       if (FMOIS .eq.1) then
          do K = 1,NFMODS
             SFMOD(K) = FMOD(K)
             SFWT(K) = FWT(K)
          end do
          SNFMODS = NFMODS
       end if
       100 continue
    end do
    call FMPOFL_FMPTRH(IYR,ITRN,FMPROB,PFLAM(2),PFLAM(4),&
         &PTORCH(1),PTORCH(2))

    !     SET EVENT MONITOR VARIABLES (FROM **EVTSTV**)
    !     422 CROWNIDX  CROWNING INDEX FROM POTENTIAL FIRE REPT (FM)
    !     426 CRBASEHT  CROWN BASE HT FROM POTENTIAL FIRE REPT (FM)
    !     427 TORCHIDX  TORCHING INDEX FROM POTENTIAL FIRE REPT (FM)
    !     428 CRBULKDN  CROWN BULK DENSITY FROM POTENTIAL FIRE REPT (FM)

    call EVSET4(22, OACT1(1))
    call EVSET4(26, FLOAT(ACTCBH))
    call EVSET4(27, OINIT1(1))
    call EVSET4(28, CBD)

    !     COMPUTE CRTFLM (A CRITICAL FLAME LENGTH) AND CRTCBH (A
    !     CRITICAL CROWN BASE HEIGHT). THESE VARIABLE ARE NOT CURRENTLY
    !     BEING USED OR OUTPUT.

    CRTFLM = 0.
    CRRATE = 0.
    CRTCBH = 0.
    if (ACTCBH .gt.0) then
       CRTFLM = 0.45 * ((0.0030976 * ACTCBH * 1316.5)**1.5)**0.46
       if (CRTFLM .gt. ACTCBH) CRTFLM = ACTCBH
    end if
    if (CBD .gt.0.0)&
         &CRRATE = 0.61446 / CBD
    if (PFLAM(1) .gt.0)&
         &CRTCBH = (1.0/(0.0030976*1316.5)) *&
         &((((1.0/0.45) * PFLAM(1))**(1.0/0.46))**(1.0/1.5))

    !     RETURN IF ALL OUTPUT IS BEING SUPPRESSED

    if (.not.LNMOUT) return

    HEIGHT_UNIT = 1.0
    SPEED_UNIT = 1.0
    VOLUME_UNIT = 1.0
    SMOKE_UNIT = 1.0
    DEGREE = 1.0
    ZERO_DEGREES = 0.0
    if (CFG_LMETRICVAR) then
       HEIGHT_UNIT = FTtoM
       SPEED_UNIT = MItoKM
       VOLUME_UNIT = FT3pACRtoM3pHA
       SMOKE_UNIT = TItoTM / ACRtoHA
       DEGREE = FtoC1
       ZERO_DEGREES = FtoC2
    end if

    !     DBS CALL FOR DUMPING DATA TO THE DATABASE
    call FMPOTCOND
    DBSKODE = 1
    call DBSFMPF(IYR, NPLT, PFLAM(2)*HEIGHT_UNIT, PFLAM(4)*HEIGHT_UNIT,&
         &PFLAM(1)*HEIGHT_UNIT, PFLAM(3)*HEIGHT_UNIT,&
         &CFTYPE(1), CFTYPE(3), PTORCH(1), PTORCH(2),&
         &OINIT1(1)*SPEED_UNIT, OACT1(1)*SPEED_UNIT,&
         &INT(ACTCBH*HEIGHT_UNIT), CBD,&
         &INT(POKILL(1)*100.), INT(POKILL(3)*100.),&
         &INT(POVOLK(1)*VOLUME_UNIT), INT(POVOLK(2)*VOLUME_UNIT),&
         &PSMOKE(1)*P2T*SMOKE_UNIT, PSMOKE(2)*P2T*SMOKE_UNIT,&
         &SFMOD,SFWT,FMOD,FWT,DBSKODE)
    if (DBSKODE.eq.0 .or. IDPFLM.eq.0) return

    !     PRINT THE OUTPUT FILE.  NOTE THAT PFLAM IS IN FEET and CBD IS IN KG/M3

    call GETLUN (JPOTFL)

    if (IPFPAS .eq.0) then
       write (JPOTFL,130) IDPFLM, IDPFLM
       write (JPOTFL,143) IDPFLM
       write (JPOTFL,131) IDPFLM
       write (JPOTFL,132) IDPFLM
       write (JPOTFL,44) IDPFLM,NPLT,MGMID
       write (JPOTFL,143) IDPFLM

       !       WRITE NEW HEADER INFORMATION GIVING THE SEVERE AND MODERATE CONDITIONS

       if (CFG_LMETRICVAR) then
          write (JPOTFL,1144) IDPFLM
          write (JPOTFL,1145) IDPFLM
       else
          write (JPOTFL,144) IDPFLM
          write (JPOTFL,145) IDPFLM
       end if
       do IDPL = 1,2
          J = IDPL
          if (IDPL .eq.2) J = 3
          call FMMOIS(J, MOIS)
          if (PRESVL(IDPL,1) .eq.1) then
             MOIS(1,1) = PRESVL(IDPL,2)
             MOIS(1,2) = PRESVL(IDPL,3)
             MOIS(1,3) = PRESVL(IDPL,4)
             MOIS(1,4) = PRESVL(IDPL,5)
             MOIS(1,5) = PRESVL(IDPL,6)
             MOIS(2,1) = PRESVL(IDPL,7)
             MOIS(2,2) = PRESVL(IDPL,8)
          end if

          !         THESE ARE THE CFIM CALCULATIONS FROM FMCONS.
          !         THEY ARE REPRODUCED HERE FOR PRINTING PURPOSES

          NINDEX = 0
          if (CFG_LMETRICVAR) then
             if (MOIS(1,5) .gt..20) then
                DMC = 244.7 - 43.4*LOG(100*MOIS(1,5)-20)
             else
                DMC = 244.7 - 43.4*LOG(.5)
             end if
             if (DMC .le.0) DMC = 0

             if (DMC .le.0.4*CFIM_DC) then
                BUI = 0.8*DMC*CFIM_DC / (DMC + 0.4*CFIM_DC)
             else
                BUI = DMC - ((1 - (0.8*CFIM_DC) / (DMC + 0.4*CFIM_DC)) *&
                     &(0.92 + (0.0114*DMC)**1.7))
             end if
             NINDEX = 3
             FIRE_INDEX = [BUI, DMC, CFIM_DC]
          end if

          write (JPOTFL,146) IDPFLM,CONDITION(IDPL),PREWND(IDPL)*SPEED_UNIT,&
               &INT(POTEMP(IDPL)*DEGREE+ZERO_DEGREES),&
               &((100.0*MOIS(1,I)),I = 1,5),&
               &(100.0*MOIS(2,1)),(100.0*MOIS(2,2)),(FIRE_INDEX(I),I = 1,NINDEX)
       end do
       write (JPOTFL,143) IDPFLM

       !       FORMAT THE HEADERS SLIGHTLY DIFFERENTLY FOR SN-FFE
       !       AND PRINT SLIGHT DIFFERENT INFORMATION IF USING THE CFIM FIRE MODEL

       if ((VARACD .eq. 'SN') .or. (VARACD .eq. 'CS')) then
          write (JPOTFL,233) IDPFLM
          write (JPOTFL,235) IDPFLM
          write (JPOTFL,237) IDPFLM
          write (JPOTFL,240) IDPFLM
       else if (USE_CFIM) then
          write (JPOTFL,333) IDPFLM
          write (JPOTFL,335) IDPFLM
          write (JPOTFL,337) IDPFLM
          write (JPOTFL,340) IDPFLM
       else if (CFG_LMETRICVAR) then
          write (JPOTFL,1133) IDPFLM
          write (JPOTFL,1135) IDPFLM
          write (JPOTFL,1137) IDPFLM
          write (JPOTFL,1140) IDPFLM
       else
          write (JPOTFL,133) IDPFLM
          write (JPOTFL,135) IDPFLM
          write (JPOTFL,137) IDPFLM
          write (JPOTFL,140) IDPFLM
       end if
       write (JPOTFL,143) IDPFLM
       130 format (2(/1X,I5))
       131 format (1X,I5,1X,32X,'******  FIRE MODEL VERSION 1.0 ******')
       132 format (1X,I5,1X,40X,'POTENTIAL FIRE REPORT ',&
            &'(BASED ON STOCKABLE AREA)')
       44 format (1X,I5,' STAND ID: ',A26,4X,'MGMT ID: ',A4)
       133 format (1X,I5,7X,'FLAME LENGTH (FT)',2X,&
            &'FIRE PROB OF   TORCH  CROWN ',&
            &'CNPY CANPY    POTENTIAL MORTALITY  POTEN. SMOKE')
       135 format (1X,I5,7X,' SURFACE    TOTAL  TYPE TORCHING',&
            &2('  INDEX'),' BASE BULK   ',22('-'),1X,12('-'),&
            &11X,'FUEL MODELS')
       137 format (1X,I5,7X,10('-'),1X,7('-'),1X,4('-'),1X,9('-'),&
            &' SEVERE SEVERE HT  DENSTY ',&
            &'SEV. MOD. SEV.  MOD.   SEV.  MOD.   ',31('-'))
       140 format (1X,I5,1X,'YEAR  SEV   MOD  SEV MOD S  M SEV   MOD',&
            &1X,'MI/HR',2X,'MI/HR  FT  ',&
            &'KG/M3   %BA  %BA (TOT CU VOL)  (T/A <2.5) ',&
            &4(' MOD %WT'))
       1133 format (1X,I5,7X,' FLAME LENGTH  (M)',2X,&
            &'FIRE  PROB OF  TORCH  CROWN ',&
            &'CNPY CANPY    POTENTIAL MORTALITY  POTEN. SMOKE')
       1135 format (1X,I5,7X,' SURFACE     TOTAL  TYPE TORCHING',&
            &2('  INDEX'),' BASE BULK   ',22('-'),1X,12('-'),&
            &11X,'FUEL MODELS')
       1137 format (1X,I5,7X,10('-'),1X,7('-'),1X,4('-'),1X,9('-'),&
            &' SEVERE SEVERE   HT DENSTY ',&
            &'SEV. MOD.  SEV.  MOD.  SEV. MOD.   ',31('-'))
       1140 format (1X,I5,1X,'YEAR   SEV   MOD SEV MOD S  M  SEV  MOD ',&
            &1X,'KM/HR',2X,'KM/HR    M ',&
            &'KG/M3  %BA  %BA (TOT CU VOL) (T/H <2.5)  ',&
            &4(' MOD %WT'))
       143 format (1X,I5,1X,132('-'))
       233 format (1X,I5,7X,'FLAME LENGTH',1X,&
            &'CNPY CANPY    POTENTIAL MORTALITY  POTEN. SMOKE')
       235 format (1X,I5,7X,12('-'),' BASE BULK   ',&
            &1X,35('-'),7X,'FUEL MODELS (SEV.)',17X,&
            &'FUEL MODELS (MOD.)')
       237 format (1X,I5,7X,'SEVERE MODER HT  DENSTY ',2X,&
            &'SEV. MOD. SEV.  ','MOD.   SEV.  MOD.   ',&
            &31('-'),3X,31('-'))
       240 format (1X,I5,1X,'YEAR   FT     FT   FT   KG/M3',&
            &'   %BA  %BA (MER CU VOL)  (T/A <2.5) ',1X,&
            &4(' MOD %WT'),2X,4(' MOD %WT'))

       !       FORMAT STATEMENTS FOR CFIM FIRE MODEL
       333 format (1X,I5,6X,'FL(M)',1X,&
            &'FIRE SURFACE  TOTAL    BYRAM    INTSY ',&
            &'CNPY CNPY  POTENTIAL MORTALITY POTEN. SMOKE',&
            &16X,'%CROWN    POT. CONS (SEV)')
       335 format (1X,I5,6X,'TOTAL TYPE   ROS (M/MIN)    ',&
            &'INTENSTY  CLASS BASE BULK  ',19('-'),1X,12('-'),&
            &3X,'FUEL MODELS',4X,'BURN',6X,'  PROP.')
       337 format (1X,I5,6X,5('-'),1X,4('-'),2(1X,7('-')),&
            &2X,8('-'),2X,5('-'),'  HT DNSTY ',&
            &' SEV  MOD   SEV  MOD   SEV  MOD   ',15('-'),&
            &1X,7('-'),1X,15('-'))
       340 format (1X,I5,1X,'YEAR  S  M S  M  S   M   S   M ',&
            &4X,'S   M   S  M   M  ',&
            &'KG/M3  %BA  %BA  TOT CU VL  (T/H <2.5) ',&
            &2(' MOD %WT'),2X,'S   M   SML  LRG  DUF+LIT')

       !       FORMAT STATEMENTS FOR THE NEW HEADERS:

       144 format (1X,I5,1X,'FIRE        WIND   TEMP ------------- FUEL ',&
            &'MOISTURE CONDITIONS (PERCENT) ---------------')
       145 format (1X,I5,1X,'CONDITION   (MPH)   (F) 0-0.25"  0.25-1"  ',&
            &' 1-3"     3"+   DUFF    LIVE WOODY   LIVE HERB')

       1144 format (1X,I5,1X,'FIRE        WIND  TEMP ----- FUEL MOISTURE',&
            &' CONDITIONS (PERCENT) ------')
       1145 format (1X,I5,1X,'CONDITION (KM/H)   (C)   <0.6    .6-2.5 ',&
            &'2.5-7.6    >7.6    DUFF  LIVE WOODY   LIVE HERB',&
            &'    BUI   DMC    DC')

       146 format(1X,I5,1X,A8,3X,F5.1,3X,I3,2X,F5.0,5X,4(F5.0,3X),&
            &2(4X,F5.0,3X),3(F4.0,2X))

       IPFPAS = IPFPAS + 1

    end if

    !     WRITE OUT DATA TO FILE.  THE SN VARIANT IS PRINTED DIFFERENTLY,
    !     BECAUSE CROWN FIRE IS NOT MODELLED AND DIFFERENT FUEL MODELS CAN BE
    !     CHOSEN FOR THE SEVERE AND MODERATE SCENARIOS

    if ((VARACD .eq. 'SN') .or. (VARACD .eq. 'CS')) then ! write the pot. table differently
       write (SNFMS,'(8I4)')&
            &(SFMOD(I),INT((SFWT(I)*100.)+0.5),I = 1,SNFMODS)
       write (SNFMM,'(8I4)')&
            &(FMOD(I),INT((FWT(I)*100.)+0.5),I = 1,NFMODS)
       write (JPOTFL,51) IDPFLM, IYR, PFLAM(2), PFLAM(4),&
            &ACTCBH, CBD,INT(POKILL(1)*100.),INT(POKILL(3)*100.),&
            &INT(POVOLK(1)),INT(POVOLK(2)),PSMOKE(1)*P2T,PSMOKE(2)*P2T,&
            &SNFMS,TRIM(SNFMM)
       51 format (1X,I5,1X,I4,2(1X,F5.1),2X,I3,1X,F6.3,1X,2(2X,I3),1X,I5,&
            &1X,I6,2X,F4.2,1X,F5.2,2X,A,2X,A)

       !     CFIM FIRE MODEL ALSO WRITTEN DIFFERENTLY
    else if (USE_CFIM) then
       write (JPOTFL,69) IDPFLM, IYR, PFLAM(2)*FTtoM, PFLAM(4)*FTtoM,&
            &INT((PFLAM(1)*FTtoM)+.5), INT((PFLAM(3)*FTtoM)+.5),&
            &CFTYPE(1)(1:1),CFTYPE(3)(1:1),&
            &PROS(1), PROS(3), INT(PBYRAM(1)), INT(PBYRAM(3)),&
            &PFCLS(1), PFCLS(3),&
            &INT(ACTCBH*FTtoM), CBD,&
            &INT(POKILL(1)*100.),INT(POKILL(3)*100.),&
            &INT(POVOLK(1)*FT3pACRtoM3pHA),INT(POVOLK(2)*FT3pACRtoM3pHA),&
            &PSMOKE(1)*P2T*SMOKE_UNIT,PSMOKE(2)*P2T*SMOKE_UNIT,&
            &(FMOD(I),INT((FWT(I)*100.)+0.5),I = 1,NFMODS)
       69 format (1X,I5,1X,I4,2(1X,F5.1),2(1X,I3),&
            &1X,A1,2X,A1,2(1X,F3.1),2(1X,I4),2(1X,I1),1X,I3,2X,F5.3,&
            &2(2X,I3),2X,I4,1X,I4,2X,F4.2,1X,F4.2,2X,8(1X,I3))

    else ! write like usual
       write (JPOTFL,merge(METRIC_ROW,US_ROW,CFG_LMETRICVAR)) IDPFLM, IYR,&
            &PFLAM(2)*HEIGHT_UNIT, PFLAM(4)*HEIGHT_UNIT,&
            &INT((PFLAM(1)*HEIGHT_UNIT)+.5), INT((PFLAM(3)*HEIGHT_UNIT)+.5),&
            &CFTYPE(1)(1:1), CFTYPE(3)(1:1), PTORCH(1), PTORCH(2),&
            &OINIT1(1)*SPEED_UNIT, OACT1(1)*SPEED_UNIT,&
            &INT(ACTCBH*HEIGHT_UNIT), CBD,&
            &INT(POKILL(1)*100.), INT(POKILL(3)*100.),&
            &INT(POVOLK(1)*VOLUME_UNIT), INT(POVOLK(2)*VOLUME_UNIT),&
            &PSMOKE(1)*P2T*SMOKE_UNIT, PSMOKE(2)*P2T*SMOKE_UNIT,&
            &(FMOD(I),INT((FWT(I)*100.)+0.5),I = 1,NFMODS)
    end if

    if (DEBUG) write(JOSTND,50) IYR,FMKOD,LARGE,SMALL,PERCOV,PFLAM(1),&
         &(FMOD(I),INT((FWT(I)*100.)+0.5),&
         &I = 1,NFMODS)
    50 format(' FMPOFL SPEC: ',2I5,2F10.3,F6.1,F5.1,8(1X,I3))

    return
  end subroutine FMPOFL_FAMILY

  subroutine FMPOFL_FMPTRH_FAMILY(IYR,MXI,PRB,FLM1,FLM2,PTR1,PTR2)
    use RDPSRT_MOD, only: RDPSRT
    use RANN_MOD, only: RANN, RANNGET, RANNPUT
    use FMPOFL_MOD, only: FMPOFL_NPROB
    use VARCFG_MOD, only: CFG_LMETRICVAR
    use ARRAYS_MOD, only: HT, ICR
    implicit none

    !  **FMPTRH FIRE-BASE-DATE OF LAST REVISION:  05/18/2004

    !     SERVICE ROUTINE TO FMPOFL TO COMPUTE PTORCH FOR EACH OF TWO
    !     FLAME LENGTHS.  NOT DESIGNED TO BE CALLED FROM OTHER PARTS
    !     OF THE PROGRAM.

    !     NL CROOKSTON -- RMRS MOSCOW -- MAY 2004

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !     SET THE MAXIMUM NUMBER OF REPLICATIONS.

    ! Variables
    integer :: MXREPS
    parameter (MXREPS = 30)

    !     SET THE VERTIAL PLOT SIZE

    real    :: PSIZE
    parameter (PSIZE = .025)

    double precision :: SAVES0
    integer :: MXI,I,IREP,JC,YES(MXI),IYR,NYES,INDX(MAX(MXI,MXREPS)),II

    integer :: ITOP,J,JJ
    real    :: MINCB(MXREPS),MXHT

    real    :: PRB(MXI),CBH(MXI),RAN,MXNT1,MXNT2,FLM1,FLM2,AVHT,SSUM,P,PTR1,PTR2,CRIT,AVCBHT

    double precision :: Z,PT1,PT2,Q,PDF

    logical :: CHKFLG

    !     TOP HEIGHT USES THE FIRST 40 TREES PER ACRE, OR 100 PER HECTARE. BC AND
    !     ON CUT THE LAST RECORD TO REACH TOP_SUM INSTEAD OF TOP_TPA (BUG 147).

    real    :: TOP_TPA,TOP_SUM

    PTR1 = 0.
    PTR2 = 0.
    AVCBHT = -1.
    if (MXI.le.0) return
    if (FLM1.le.0.0.and. FLM2.le.0) return

    CBH = HT(1:MXI)*(1.-(ICR(1:MXI)*.01))
    call RDPSRT(MXI,CBH,INDX,.true.)

    !     SAVE THE RANDOM NUMBER STATUS

    call RANNGET(SAVES0)

    !     DROP SOME RANDOM NUMBERS SO THAT CALLS FROM DIFFERENT YEARS HAVE
    !     DIFFERENT SEQUENCES.

    do I = 1,MOD(IYR,10)
       call RANN(RAN)
    end do

    !     COMPUTE THE TOP HEIGHT OF THE STAND...AND SET THE CRITICAL HEIGHT
    !     THAT THE FLM1S MUST REACH.

    TOP_TPA = 40.0
    TOP_SUM = 40.0
    if (CFG_LMETRICVAR) then
       TOP_TPA = 40.47
       TOP_SUM = 40.57
    end if
    AVHT = 0.
    SSUM = 0.
    do I = 1,MXI
       P = PRB(I)
       if (SSUM+P.gt.TOP_TPA) P = TOP_SUM-SSUM
       SSUM = SSUM+P
       AVHT = AVHT+HT(I)*P
       if (SSUM.ge.TOP_TPA) exit
    end do
    if (SSUM.gt.0.) AVHT = AVHT/SSUM
    CRIT = MAX(5.,MIN(.5*AVHT,50.))

    !     COMPUTE THE PROBABILITY OF TORCHING FOR EACH REP.

    do IREP = 1,MXREPS

       !        FIRST, DECIDE WHICH TREES ARE ON THE VIRTUAL PLOT...

       ITOP = 0
       NYES = 0
       do II = 1,MXI
          I = INDX(II)
          call RANN(RAN)
          CHKFLG = .false.
          if (PRB(I).gt.1000.) then
             CHKFLG = .true.
          else if (RAN .gt. EXP(-PRB(I)*PSIZE)) then
             CHKFLG = .true.
          end if

          if (CHKFLG) then
             NYES = NYES+1
             YES(NYES) = I

             !              SET ITOP TO 1 IF THERE IS LEAST 1 TREE THAT IS
             !              OVER THE CRITICAL HEIGHT.

             if (HT(I).ge.CRIT) ITOP = 1
          end if
       end do

       !        FIND THE LOWEST CROWN THAT MUST BE IGNITED FOR THE PLOT
       !        TO TORCH.

       JC = -1
       MINCB(IREP) = -1.
       MXHT = -1.
       if (ITOP.eq.1) then
          do II = NYES,1,-1
             I = YES(II)
             if (HT(I).ge.CRIT) then ! LADDER REACHED WITH THIS TREE
                MINCB(IREP) = CBH(I)
                MXHT = HT(I)
                exit
             else ! SEE IF TREE J CAN CAUSE LADDER TO BURN TO CRIT
                if (II.gt.1) then
                   JC = I
                   MXHT = HT(JC)
                   do JJ = II-1,1,-1
                      J = YES(JJ)
                      if (MXHT*1.25.gt. CBH(J)) then
                         if (MXHT.lt.HT(J)) MXHT = HT(J)
                         if (MXHT.ge.CRIT) then
                            MINCB(IREP) = CBH(I)
                            exit
                         end if
                      end if
                   end do
                end if
                if (MINCB(IREP).gt.-1.) exit
             end if
          end do
       end if
    end do

    !     FIND THE AVERAGE LOWEST POINT...NOT THAT CURRENTLY WE DON'T
    !     USE IF FOR ANYTHING.

    II = 0
    do I = 1,MXREPS
       if (MINCB(I).ne.-1.) then
          II = II+1
          INDX(II) = I
       end if
    end do
    if (II.eq.1) then
       AVCBHT = MINCB(INDX(1))
       MINCB(INDX(1)) = LOG(MINCB(INDX(1))) ! COMPUTE THE LOG
    else if (II.gt.1) then
       ! (sort or not, as you wish)         CALL RDPSRT(II,MINCB,INDX,.FALSE.)
       AVCBHT = 0.
       do I = 1,II
          AVCBHT = AVCBHT+MINCB(INDX(I))
          MINCB(INDX(I)) = LOG(MINCB(INDX(I))) ! COMPUTE THE LOG
       end do
       AVCBHT = AVCBHT/FLOAT(II)
    end if

    !     FIND THE PROBABILITY OF TORCHING FOR BOTH IGNITION HEIGHTS.

    P = 1./FLOAT(MXREPS)

    PTR1 = 0.
    if (FLM1.gt.0.0001) then
       MXNT1 = LOG(((FLM1/.0775)**1.45)/30.5)
       do I = 1,II
          J = INDX(I)
          Z = (MINCB(J)-MXNT1)/.25 ! STD DEV IS SET TO .25 (LOG SCALE)
          call FMPOFL_NPROB(Z,Q,PT1,PDF)
          if (PT1.lt.1D-7) PT1 = 0D0
          PTR1 = real(PTR1+(PT1*P))
       end do
    end if

    PTR2 = 0.
    if (FLM2.gt.0.0001) then
       MXNT2 = LOG(((FLM2/.0775)**1.45)/30.5)
       do I = 1,II
          J = INDX(I)
          Z = (MINCB(J)-MXNT2)/.25
          call FMPOFL_NPROB(Z,Q,PT2,PDF)
          if (PT2.lt.1D-7) PT2 = 0D0
          PTR2 = real(PTR2+(PT2*P))
       end do
    end if

    !      PRINT *,'IYR=',IYR,' MXREPS=',MXREPS,' II=',II,' FLM=',FLM1,FLM2,
    !     >        ' PTR=',PTR1,PTR2,' AVCBHT=',AVCBHT

    !     RESTORE THE RANDOM NUMBER STATUS

    call RANNPUT(SAVES0)

    return
  end subroutine FMPOFL_FMPTRH_FAMILY

  subroutine FMPOFL_NPROB_FAMILY(Z,P,Q,PDF)
    implicit double precision (A-H,O-Z)

    !       P, Q = PROBABILITIES TO THE LEFT AND RIGHT OF Z
    !       FOR THE STANDARD NORMAL DISTRIBUTION.
    !       PDF  = THE PROBABILITY DENSITY FUNCTION

    !       REFERENCE: ADAMS,A.G. AREAS UNDER THE NORMAL CURVE,
    !       ALGORITHM 39, COMPUTER J., VOL. 12, 197-8, 1969.

    !       LATEST REVISION - 23 JANUARY 1981

    data A0,A1,A2,A3,A4,A5,A6,A7/0.5D0, 0.398942280444D0,&
         &0.399903438504D0, 5.75885480458D0, 29.8213557808D0,&
         &2.62433121679D0, 48.6959930692D0, 5.92885724438D0/,&
         &B0,B1,B2,B3,B4,B5,B6,B7,B8,B9,B10,B11/0.398942280385D0,&
         &3.8052D-8, 1.00000615302D0, 3.98064794D-4, 1.98615381364D0,&
         &0.151679116635D0, 5.29330324926D0, 4.8385912808D0,&
         &15.1508972451D0, 0.742380924027D0, 30.789933034D0,&
         &3.99019417011D0/

    ZABS = ABS(Z)
    if (ZABS.gt.12.7D0) go to 20
    Y = A0*Z*Z
    PDF = EXP(-Y)*B0
    if (ZABS.gt.1.28D0) go to 10

    !       Z BETWEEN -1.28 AND +1.28

    Q = A0-ZABS*(A1-A2*Y/(Y+A3-A4/(Y+A5+A6/(Y+A7))))
    if (Z.lt.0.D0) go to 30
    P = 1.D0-Q
    return

    !       ZABS BETWEEN 1.28 AND 12.7

    10 Q = PDF/(ZABS-B1+B2/(ZABS+B3+B4/(ZABS-B5+B6/(ZABS+B7-B8/&
         &(ZABS+B9+B10/(ZABS+B11))))))
    if (Z.lt.0.D0) go to 30
    P = 1.D0-Q
    return

    !       Z FAR OUT IN TAIL

    20 Q = 0.D0
    PDF = 0.D0
    if (Z.lt.0.D0) go to 30
    P = 1.D0
    return

    !       NEGATIVE Z, INTERCHANGE P AND Q

    30 P = Q
    Q = 1.D0-P
    return
  end subroutine FMPOFL_NPROB_FAMILY

end module FMPOFL_FAMILY_MOD
