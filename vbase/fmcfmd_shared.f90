!======================================!
!   Select CWHR surface fuel models    !
!======================================!
! CA, OC, NC and WS use the same structural stages and dynamic blending.
! The forest-type rows and canopy breakpoints come from the native variants.
! Upstream sources at 5d725206: fire/{ca,nc,ws}/fmcfmd.f.
module FMCFMD_SHARED_MOD
  implicit none
  private
  public :: FMCFMD_SHARED

  integer, parameter :: CA_MODEL = 1, NC_MODEL = 2, WS_MODEL = 3
  integer, parameter :: CWHRC = 18, MAX_FOREST_ROWS = 12, MAX_CLASSES = 15

  ! CA and NC had separate Region 5 and Region 6 tables with identical
  ! entries. NC uses these native rows of the California table.
  integer, parameter :: NC_ROWS(9) = [1,2,3,4,5,7,9,10,11]
  integer, parameter :: CA_FUEL(CWHRC,11) = RESHAPE([&
       &5, 6, 6, 6, 6, 2, 2, 9, 9, 2, 2, 2, 9, 2, 2, 9, 9,10,& ! 1 pine
       &5, 5, 5, 8, 8,11,11, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 2 red fir
       &5, 5, 5, 8, 8,11,11,11, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 3 wh fir E
       &5, 5, 5, 8, 8,11,11, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 4 wh fir W
       &5, 5, 5, 6, 6, 6, 6, 8, 8,11,11, 9, 8,11,11, 9, 8,10,& ! 5 Douglas-fir
       &5, 2, 2, 6, 6, 2, 2, 2, 9, 2, 2, 2, 9, 2, 2, 2, 9,10,& ! 6 Jeffrey pine
       &5, 5, 5, 6, 6,11,11,11, 9, 9, 9, 9, 9, 9, 9, 9, 9,10,& ! 7 hardwoods
       &8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 8 lodgepole pine
       &5, 5, 5, 6, 6, 6, 6, 6, 9, 9, 9, 8, 8, 8, 8, 8, 8,10,& ! 9 mixed pine
       &5, 5, 5, 6, 6, 6, 6, 6, 8, 6, 6, 8, 8, 6, 6, 8, 8,10,& ! 10 mixed conifer
       &5, 5, 5, 6, 6, 6, 6, 6, 8, 6, 6, 8, 8, 6, 6, 8, 8,10 ], [CWHRC,11]) ! 11 other soft

  integer, parameter :: WS_FUEL(CWHRC,12) = RESHAPE([&
       &9, 2, 2, 9, 9, 2, 2, 2, 9, 2, 2, 8, 8, 2, 2, 8, 8,10,& ! 1 pine E
       &9, 5, 5, 9, 9,26,26,25, 9,26,26, 8, 8,26,26, 8, 8,10,& ! 2 pine W
       &8, 8, 8, 8, 8,11,11, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 3 red fir
       &8, 8, 8, 8, 8,11,11,11, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 4 wh fir E
       &8, 5, 5, 8, 8,11,11, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 5 wh fir W
       &8, 5, 5, 8, 8, 5, 5, 8, 8,11,11, 9, 8,11,11, 9, 8,10,& ! 6 Douglas-fir
       &8, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9,10,& ! 7 giant sequoia
       &9, 9, 9, 9, 9, 2, 2, 2, 9, 2, 2, 2, 9, 2, 2, 2, 9,10,& ! 8 Jeffrey pine
       &8, 5, 5, 9, 9,11,11,11, 9, 9, 9, 9, 9, 9, 9, 9, 9,10,& ! 9 hardwoods
       &8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,10,& ! 10 lodgepole pine
       &9, 5, 5, 9, 9,26,26,25, 9,26,26, 8, 8,26,26, 8, 8,10,& ! 11 mixed pine
       &8, 9, 9, 8, 8,26,26,11, 8, 5, 5, 8, 8, 5, 5, 8, 8,10 ], [CWHRC,12]) ! 12 mixed conifer

  ! The labels keep each variant's row numbers in the debug listing.
  character(len=2), parameter :: CA_LABEL(0:11) = &
       &["? ","P ","R ","WE","WW","D ","J ","H ","X ","MP","MC","OS"]
  character(len=2), parameter :: NC_LABEL(0:9) = &
       &["? ","P ","R ","WE","WW","D ","H ","MP","MC","OS"]
  character(len=2), parameter :: WS_LABEL(0:12) = &
       &["? ","E ","P ","R ","W ","F ","D ","G ","J ","H ","X ","MP","MC"]
  character(len=2), parameter :: STAGE_LABEL(0:CWHRC) = &
       &["? ","1 ","2S","2P","2M","2D","3S","3P","3M","3D","4S","4P","4M","4D","5S","5P","5M","5D","6 "]

  ! Canopy-cover and diameter breakpoints for CWHR.
  real, parameter :: CA_CWXPTS(4,2) = RESHAPE([10.3,45.0,88.3,185.0,195.0,225.0,265.0,185.0], [4,2])
  real, parameter :: WS_CWXPTS(4,2) = RESHAPE([26.8,42.2,70.0,180.0,187.5,435.8,350.0,180.0], [4,2])
  real, parameter :: CA_CCBP(3) = [10.0,40.0,70.0], WS_CCBP(3) = [25.0,40.0,60.0]
  real, parameter :: CA_DBHBP(4) = [1.0,5.0,11.0,21.0], WS_DBHBP(4) = [1.0,6.0,11.0,24.0]

  ! Intercepts for the small- and large-fuel axes, indexed by fuel model.
  ! WS can also select models 25 and 26.
  integer, parameter :: IPTR(MAX_CLASSES) = [1,2,3,4,5,6,7,8,9,10,11,12,13,25,26]
  integer, parameter :: ITYP(MAX_CLASSES) = 0
  real, parameter :: XPTS(MAX_CLASSES,2) = RESHAPE([&
       &5.,5.,5.,5.,5.,5.,5.,5.,5.,15.,15.,30.,45.,5.,5.,&
       &15.,15.,15.,15.,15.,15.,15.,15.,15.,30.,30.,60.,100.,15.,15. ], [MAX_CLASSES,2])

contains

  subroutine FMCFMD_SHARED (IYR, FMD)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_VARIANTCD
    use CWHR_MOD, only: CWHR
    use FINDJSS_MOD, only: FINDJSS
    use FINDMOD_MOD, only: FINDMOD
    use FMDYN_MOD, only: FMDYN
    use FMSHRUB_MOD, only: FMSHRUB
    use DBCHK_MOD, only: DBCHK
    use RCDSET_MOD, only: RCDSET
    use FMFCOM_MOD, only: LARGE, SMALL, LUSRFM, LATFUEL, SLCHNG, SLCRIT
    use FMCOM_MOD, only: FMICR, FMKOD, FMPROB, FMTBA, HARVYR, LDYNFM, PERCOV
    use ARRAYS_MOD, only: CRWDTH, DBH, HT, ISP
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND
    implicit none

    include 'PRGPRM.f90'

    character(len=3) :: SZDN,SDTMP
    character(len=2) :: FTLABL(0:MAX_FOREST_ROWS)
    integer :: IYR,FMD,IFT,JSS,I,MODEL,ICLSS,NROWS
    integer :: CWHR_MOD(4),IMD(2),CWHRFMD(CWHRC,MAX_FOREST_ROWS)
    real    :: BAPCT(MAXSP),STNDBA,AFWT,EQWT(MAX_CLASSES),CWHR_WT(4)
    real    :: CWXPTS(4,2),CCBP(3),DBHBP(4)
    logical :: DEBUG

    call DBCHK (DEBUG,'FMCFMD',6,ICYC)

    if (DEBUG) write(JOSTND,1) ICYC,IYR,LUSRFM
    1 format(' FMCFMD CYCLE= ',I2,' IYR=',I5,' LUSRFM=',L5)

    !     IF USER-SPECIFIED FM DEFINITIONS, THEN WE ARE DONE.

    if (LUSRFM) return

    if (DEBUG) write(JOSTND,7) ICYC,IYR,HARVYR,LDYNFM,PERCOV,FMKOD,&
         &SMALL,LARGE
    7 format(' FMCFMD CYCLE= ',I2,' IYR=',I5,' HARVYR=',I5,&
         &' LDYNFM=',L2,' PERCOV=',F7.2,' FMKOD=',I4,&
         &' SMALL=',F7.2,' LARGE=',F7.2)

    ! Select the native canopy and forest table before classifying the stand.
    ! CA and OC use the same table. NC keeps its own row numbering.
    CWXPTS = CA_CWXPTS
    CCBP = CA_CCBP
    DBHBP = CA_DBHBP
    ICLSS = 13
    select case (CFG_VARIANTCD)
    case ('NC')
       MODEL = NC_MODEL
       NROWS = SIZE(NC_ROWS)
       CWHRFMD(:,1:NROWS) = CA_FUEL(:,NC_ROWS)
       FTLABL(0:NROWS) = NC_LABEL
    case ('WS')
       MODEL = WS_MODEL
       NROWS = SIZE(WS_FUEL,2)
       CWHRFMD(:,1:NROWS) = WS_FUEL
       FTLABL(0:NROWS) = WS_LABEL
       CWXPTS = WS_CWXPTS
       CCBP = WS_CCBP
       DBHBP = WS_DBHBP
       ICLSS = MAX_CLASSES
    case default
       MODEL = CA_MODEL
       NROWS = SIZE(CA_FUEL,2)
       CWHRFMD(:,1:NROWS) = CA_FUEL
       FTLABL(0:NROWS) = CA_LABEL
    end select
    EQWT = 0.0

    !     COMPUTE TOTAL STAND BASAL AREA AND PERCENTAGE IN EACH SPECIES

    BAPCT = 0.0
    STNDBA = 0.0
    do I = 1, CFG_MAXSP
       STNDBA = STNDBA + FMTBA(I)
    end do
    if (STNDBA .gt.0.001) then
       do I = 1, CFG_MAXSP
          BAPCT(I) = 100.0 * (FMTBA(I)/STNDBA)
       end do
    end if

    !     CALL CALIFORNIA WILDLIFE HABITAT RATING LOGIC TO CALCULATE
    !     STRUCTURAL STAGE/DENSITY CLASSIFICATION. THE RETURNED STRING
    !     CODES ARE CONVERTED TO GIVE THE COLUMN (JSS) FOR THE MAPPING
    !     TABLE

    call CWHR(ISP,DBH,HT,FMICR,FMPROB,CRWDTH,ITRN,&
         &CWXPTS,CCBP,DBHBP,&
         &SZDN,CWHR_MOD,CWHR_WT)

    JSS = FINDJSS(SZDN)

    IFT = FOREST_TYPE(MODEL,BAPCT)

    if (DEBUG) write(JOSTND,2) ICYC,IYR,&
         &FTLABL(IFT),IFT,STAGE_LABEL(JSS),JSS
    2 format(' FMCFMD CYCLE= ',I2,' IYR=',I4, ' IFT= ',A3,'(',I2,')'&
         &,  ' JSS= ',A3,'(',I2,')')

    !     TAKE FUEL MODEL FROM ROW (IFT) AND COLUMN (JSS) INDEX
    !     WS assigns model 8 a weight when the structural stage is unknown.

    if (IFT .gt.0.and. IFT .le. NROWS .and.&
         &JSS .gt.0.and. JSS .le. CWHRC) then
       EQWT(FINDMOD(CWHRFMD(JSS,IFT),IPTR,ICLSS)) = 1.0
    else
       if (MODEL.eq.WS_MODEL) EQWT(8) = 1.0
       call RCDSET (2,.true.)
    end if

    !     RESOLVE DYNAMIC FMD ASSIGNMENTS FROM MODIFIED CWHR MODEL
    !     CWHR_WT:  WEIGHT OF MODEL TYPE (AT MOST 2 WILL BE RETURNED)
    !     CWHR_MOD: DYNAMIC ASSIGNMENT OF CWHR MODEL TYPE
    !               10=S-TYPE; 20=P-TYPE; 30=M-TYPE; 40=D-TYPE

    if (LDYNFM) then
       select case(SZDN(1:1))
       case ("2","3","4","5") ! BLENDING ONLY OCCURS WITH SS 2-5

          !           FIND CWHR MODEL COLUMNS FOR THE BLENDED MODEL GROUPS

          do I = 1,2
             IMD(I) = 0
             if (CWHR_WT(I) .gt.0.0) then
                SDTMP(1:2) = SZDN(1:2)
                select case(CWHR_MOD(I))
                case(10) ! S MODEL TYPES
                   SDTMP(3:3) = "S"
                case(20) ! P MODEL TYPES
                   SDTMP(3:3) = "P"
                case(30) ! M MODEL TYPE
                   SDTMP(3:3) = "M"
                case(40) ! D MODEL TYPE
                   SDTMP(3:3) = "D"
                end select
                IMD(I) = FINDMOD(CWHRFMD(FINDJSS(SDTMP),IFT),IPTR,ICLSS)
             end if
          end do

          !           SOME EXTRA CARE IS REQUIRED WHEN FMD>13; THESE
          !           DON'T HAVE A DIRECT MAPPING INTO THE ARRAY;
          !           RATHER: 111 -> 14; 25 -> 15; 26 -> 16

          if (IMD(1) .eq.0.and. IMD(2) .eq.0) then
             EQWT(8) = 1.0
             call RCDSET (2,.true.)
          else if (IMD(1) .ne.0.and. IMD(2) .ne.0.and.&
               &(IMD(1) .ne. IMD(2)) ) then
             do I = 1,2
                EQWT(IMD(I)) = CWHR_WT(I)
             end do
          end if
       end select
    end if

    !     END OF DETAILED LOW FUEL MODEL SELECTION

    !     IN CA-VARIANTS (WS,NC,IC) FM11 CAN BE PRESENT WITHOUT ACTIVITIES,
    !     VIA THE CWHR TABLE. WHEN THIS OCCURS, FM10/FM11 SHARING IS BYPASSED.

    if (EQWT(11) .eq.0.0) then

       !     DURING THE 5 YEARS AFTER AN ENTRY, AND ASSUMING THAT SMALL+LARGE
       !     ACTIVIVITY FUELS HAVE JUMPED BY 10%, THEN MODEL 11 IS A
       !     CANDIDATE MODEL, SHARING WITH 10. THE WEIGHT OF THE SHARED
       !     RELATIONSHIP DECLINES FROM PURE 11 INITIALLY, TO PURE 10 AFTER
       !     THE PERIOD EXPIRES.

       AFWT = MAX(0.0, 1.0 - (IYR - HARVYR) / 5.0)
       if (SLCHNG .ge. SLCRIT .or. LATFUEL) then
          LATFUEL = .true.
          EQWT(11) = AFWT
          if (AFWT .le.0.0) LATFUEL = .false.
       end if
       if (.not. LATFUEL) AFWT = 0.0
       EQWT(10) = 1.0 - AFWT
    else
       EQWT(10) = 0.0
    end if

    EQWT(12) = 1.0
    EQWT(13) = 1.0

    !     CALL FMDYN TO RESOLVE WEIGHTS, SORT THE WEIGHTED FUEL MODELS
    !     FROM THE HIGHEST TO LOWEST, SET FMD (USING THE HIGHEST WEIGHT)
    !     XPTS IS A NAMED CONSTANT. CA, NC AND OC PASS ITS FIRST 13 ROWS, A
    !     NONCONTIGUOUS SECTION; FMDYN TAKES IT INTENT(IN), SO THE TEMPORARY
    !     COPY IS NOT WRITTEN BACK (BUG 178).

    call FMDYN(SMALL,LARGE,ITYP,XPTS(1:ICLSS,:),EQWT,IPTR,ICLSS,LDYNFM,FMD)

    !     DELAY SHRUB DELAY IN CALIFORNIA VARIANTS

    call FMSHRUB (IYR,FMD)

    if (DEBUG) write (JOSTND,8) FMD
    8 format (' FMCFMD, FMD=',I4)

    return
  end subroutine FMCFMD_SHARED

  integer function FOREST_TYPE (MODEL,BAPCT) result(IFT)
    use PLOT_MOD, only: ISISP, SITEAR
    implicit none

    integer, intent(in) :: MODEL
    real, intent(in) :: BAPCT(:)
    integer :: CLASS,I
    real    :: PINE,WHITE_FIR,RED_FIR,FIR,DOUGLAS,SEQUOIA,JEFFREY,LODGEPOLE,HARDWOOD,MIXED_CONIFER

    integer, parameter :: PINE_TYPE=1, LOW_PINE_TYPE=2, RED_FIR_TYPE=3, LOW_WHITE_FIR_TYPE=4, WHITE_FIR_TYPE=5
    integer, parameter :: DOUGLAS_TYPE=6, SEQUOIA_TYPE=7, JEFFREY_TYPE=8, HARDWOOD_TYPE=9, LODGEPOLE_TYPE=10
    integer, parameter :: MIXED_PINE_TYPE=11, CONIFER_TYPE=12, OTHER_TYPE=13
    integer, parameter :: TYPE_ROW(13,3) = RESHAPE([&
         &1,1,2,3,4,5,0,6,7,8,9,10,11,& ! CA and OC
         &1,1,2,3,4,5,0,0,6,0,7, 8, 9,& ! NC
         &2,1,3,4,5,6,7,8,9,10,11,12,12 ], [13,3]) ! WS

    ! Native species numbers in the mixed-conifer and hardwood groups.
    ! Add in species order to retain the native rounding at the 80% boundary.
    integer, parameter :: CA_CONIFERS(*) = [1,2,3,8,9,10,11,13,14,16,17,19,20,21,22,23,24,25]
    integer, parameter :: WS_CONIFERS(*) = [1,5,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,42]
    integer, parameter :: CA_HARDWOODS(*) = [(I,I=26,49)]
    integer, parameter :: WS_HARDWOODS(*) = [(I,I=28,41),43]

    SEQUOIA = 0.0
    JEFFREY = 0.0
    LODGEPOLE = 0.0
    select case (MODEL)
    case (CA_MODEL)
       PINE = BAPCT(18)
       WHITE_FIR = BAPCT(4)
       RED_FIR = BAPCT(5)+BAPCT(6)
       FIR = WHITE_FIR+BAPCT(5)+BAPCT(6)
       DOUGLAS = BAPCT(7)
       JEFFREY = BAPCT(15)
       LODGEPOLE = BAPCT(12)
       HARDWOOD = GROUP_PERCENT(BAPCT,CA_HARDWOODS)
       MIXED_CONIFER = GROUP_PERCENT(BAPCT,CA_CONIFERS)
    case (NC_MODEL)
       PINE = BAPCT(10)
       WHITE_FIR = BAPCT(4)
       RED_FIR = BAPCT(9)
       FIR = RED_FIR+WHITE_FIR
       DOUGLAS = BAPCT(1)+BAPCT(3)
       HARDWOOD = BAPCT(5)+BAPCT(7)+BAPCT(8)+BAPCT(11)
       MIXED_CONIFER = BAPCT(2)+BAPCT(6)
    case default ! WS
       PINE = BAPCT(8)
       WHITE_FIR = BAPCT(3)
       RED_FIR = BAPCT(7)
       FIR = RED_FIR+WHITE_FIR
       DOUGLAS = BAPCT(2)
       SEQUOIA = BAPCT(4)
       JEFFREY = BAPCT(6)
       LODGEPOLE = BAPCT(9)
       HARDWOOD = GROUP_PERCENT(BAPCT,WS_HARDWOODS)
       MIXED_CONIFER = GROUP_PERCENT(BAPCT,WS_CONIFERS)
    end select

    if (PINE.ge.80.0) then
       CLASS = PINE_TYPE
       if (MODEL.eq.WS_MODEL) then
          if (SITEAR(ISISP).lt.55.0) CLASS = LOW_PINE_TYPE
       end if
    else if (FIR.ge.80.0) then
       if (RED_FIR.ge.WHITE_FIR) then
          CLASS = RED_FIR_TYPE
       else if (SITEAR(ISISP).lt.55.0) then
          CLASS = LOW_WHITE_FIR_TYPE
       else
          CLASS = WHITE_FIR_TYPE
       end if
    else if (DOUGLAS.ge.80.0) then
       CLASS = DOUGLAS_TYPE
    else if (SEQUOIA.ge.80.0) then
       CLASS = SEQUOIA_TYPE
    else if (JEFFREY.ge.80.0) then
       CLASS = JEFFREY_TYPE
    else if (HARDWOOD.ge.80.0) then
       CLASS = HARDWOOD_TYPE
    else if (LODGEPOLE.ge.80.0) then
       CLASS = LODGEPOLE_TYPE
    else if (MIXED_CONIFER.ge.80.0) then
       CLASS = CONIFER_TYPE
    else if (PINE.gt.WHITE_FIR.or.(MODEL.eq.WS_MODEL.and.PINE.eq.WHITE_FIR)) then
       ! WS includes a tie in its mixed-pine row. CA and NC require more pine.
       CLASS = MIXED_PINE_TYPE
    else
       CLASS = OTHER_TYPE
    end if
    IFT = TYPE_ROW(CLASS,MODEL)
  end function FOREST_TYPE

  real function GROUP_PERCENT (BAPCT,SPECIES) result(PERCENT)
    implicit none

    real, intent(in) :: BAPCT(:)
    integer, intent(in) :: SPECIES(:)
    integer :: I

    PERCENT = 0.0
    do I = 1,SIZE(SPECIES)
       PERCENT = PERCENT + BAPCT(SPECIES(I))
    end do
  end function GROUP_PERCENT

end module FMCFMD_SHARED_MOD
