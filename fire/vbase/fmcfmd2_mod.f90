!==========================!
!   fire/vbase : fmcfmd2   !
!==========================!
! FIRE-VBASE $Id$
! Checked home of FMCFMD2, FMCFMD3 (SP11 + MOD14). Internal callers import them
! from this module, so the compiler checks their arguments;
! fire/vbase/fmcfmd2.f90 keeps the legacy external procedures.
module FMCFMD2_MOD
  private
  public :: FMCFMD2, FMCFMD3

contains

  subroutine FMCFMD2 (IYR, FMD)
    use RDPSRT_MOD, only: RDPSRT
    use DBCHK_MOD, only: DBCHK
    use RCDSET_MOD, only: RCDSET
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use FMFCOM_MOD, only: FMDEP, FMLOAD, FMOD, FWT, IFMSET, IFUELMON, LUSRFM, NFMODS, SURFVL, &
         &USAV, UBD
    use FMCOM_MOD, only: CANMHT, CROWNW, CWD, FLIVE, FMPROB, LDYNFM
    use ARRAYS_MOD, only: HT
    use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
    implicit none

    !     CALLED FROM: FMBURN, FMPOFL
    !     PURPOSE:
    !     THIS SUBROUTINE RETURNS TWO TYPES OF INFORMATION: THE FUEL MODEL
    !     THAT WOULD BE USED IF THE STATIC FUEL MODEL OPTION IS SELECTED
    !     AND THE CLOSEST FUEL MODELS (2) AND THEIR WEIGHTINGS FOR USE BY
    !     THE DYNAMIC FUEL MODEL.

    !     THE LOGIC USED HERE MAY SELECT THE "NEW" SCOTT AND BURGAN FUEL MODELS
    !     AS WELL AS THE ORIGINAL 13 DEPENDING ON THE FUEL MODEL SET SELECTED
    !     BY THE USER WITH THE FIRECALC KEYWORD.  THESE RULES WERE DEVELOPED BY
    !     JOE SCOTT, OCTOBER 2008.

    !     CALL LIST DEFINITIONS:
    !     FMD:     FUEL MODEL NUMBER

    !     LOCAL VARIABLE DEFINITIONS:
    !     LARID:   TRUE IF YOU ARE IN AN ARID VARIANT;
    !              FALSE IF YOU ARE IN A HUMID VARIANT
    !     LFUELMON:  TRUE IF THE FUEL MODEL IS PART OF THE PICK LIST BASED
    !                ON JOE SCOTTS LOGIC AND SELECTED FUEL MODEL SET (WHEREAS
    !                IFUELMON HOLDS INFO ON WHETHER THE USER SET THE FUEL MODEL ON OR OFF)
    !     IFCFT:   FIRE CARRYING FUEL TYPE (1=GR, 2=GS, 3=SH/TU, 4=TL/SB)
    !     LIVEFRAC: RATIO OF LIVE FUEL LOAD TO THE FINE FUEL LOAD
    !     HERBFRAC: RATIO OF HERB LOAD TO THE FINE FUEL LOAD
    !     HERBRAT:  RATIO OF HERB LOAD TO THE LIVE WOODY LOAD
    !     FBSAV - fuelbed SAV (1/ft)
    !     FMSAV - fuelmodel SAV (1/ft)
    !     FBBD - fuelbed bulk density (lbs/ft3)
    !     FMBD - fuelmodel bulk density (lbs/ft3)
    !     FDFL - fine dead fuel load for fuel bed (tons/acre)
    !     FBFFL - fuelbed fine fuel load (tons/acre)
    !     FMFFL - fuel model fine fuel load (tons/acre)
    !     DIndex - departure index
    !     CURRCWD(MXFLCL) - array with current surface fuel info (tons/acre)
    !     WF - weighted factor used in calc of fuel bed bulk density
    !     HERB - herb load (tons/acre)
    !     WOODY - live woody load (tons/acre) - includes shrubs and foliage
    !             and fine branchwood of trees less than CANMHT ft.(6 usually)
    !     SURFAREA, WTFT, WEIGHTLIVE, WEIGHTDEAD, SAVDEAD, SAVLIVE,
    !     SALIVE, SADEAD - all used in weighted SAV calculations

    !.... PARAMETER INCLUDE FILES.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !.... COMMON INCLUDE FILES.


    !     LOCAL VARIABLE DECLARATIONS

    ! Variables
    integer :: IYR,FMD,IFCFT,MYACT(1),NTODO,ITODO,NPRM,IACTK,JYR
    integer :: I,J,K,L,IFM(MXDFMD),LFM(MXDFMD)
    real    :: LIVEFRAC,HERBFRAC,HERBRAT,LOWDI(MXDFMD),BOT,SUMWT
    real    :: CURRCWD(MXFLCL),WF,FDFL,FBFFL,HERB,WOODY
    real    :: FBSAV,FBBD,SURFAREA(5),SADEAD,PRMS(8)
    real    :: FMSAV(MXDFMD),FMBD(MXDFMD),FMFFL(MXDFMD),DIndex(MXDFMD)
    real    :: WTFT(5),WEIGHTLIVE,WEIGHTDEAD,SAVDEAD,SAVLIVE,SALIVE
    logical :: DEBUG,LARID,LFUELMON(MXDFMD)

    !     ADDITIONAL VARIABLES REQUIRED FOR ENTRY FMCFMD3

    !     BEGIN ROUTINE

    call DBCHK (DEBUG,'FMCFMD2',7,ICYC)

    if (DEBUG) write(JOSTND,1) ICYC,IYR,LUSRFM
    1 format(' FMCFMD2 CYCLE= ',I2,' IYR=',I5,' LUSRFM=',L5)

    !     IF USER-SPECIFIED FM DEFINITIONS, THEN WE ARE DONE.

    if (LUSRFM) return

    !     INITIALIZE SOME VARIABLES

    do I = 1,MXFMOD
       FMOD(I) = 0
       FWT(I) = 0.
    end do

    do I = 1,MXDFMD
       LFUELMON(I) = .false.
       FMSAV(I) = 0.
       FMBD(I) = 0.
       FMFFL(I) = 0.
       DIndex(I) = 9999.
       LFM(I) = 0
       IFM(I) = 0
       LOWDI(I) = 0.
    end do

    data MYACT/2550/

    !     CHECK WHETHER THE FMODLIST KEYWORD IS SCHEDULED FOR THIS YEAR

    call OPFIND(1,MYACT(1),NTODO)
    if (NTODO.gt.0) then
       do ITODO = 1,NTODO
          call OPGET(ITODO,2,JYR,IACTK,NPRM,PRMS)
          !          IF (JYR .NE. IYR) GO TO 400
          call OPDONE (ITODO,IYR)
          IFUELMON(INT(PRMS(1))) = INT(PRMS(2))
          400 continue
       end do
    end if

    !     CALCULATE LIVE FRACTION, HERB FRACTION, AND HERB RATIO

    do I = 1, MXFLCL
       CURRCWD(I) = 0.0
    end do

    !     Sum up CWD categories by size class

    do I = 1, 2
       do J = 1, MXFLCL
          do K = 1, 2
             do L = 1, 4
                CURRCWD(J) = CURRCWD(J) + CWD(I,J,K,L)
             end do
          end do
       end do
    end do

    HERB = FLIVE(1)

    !     FOR THE LIVE WOODY ESTIMATE, INCLUDE THE FOLIAGE AND HALF THE 0-.25 INCH
    !     BRANCHWOOD OF ALL LIVE TREES NOT INCLUDED IN THE CANOPY FUELS CALCULATIONS
    !     ALSO INCLUDE THE SHRUBS POOL

    WOODY = 0
    do I = 1,ITRN
       if (HT(I) .le. CANMHT) then
          WOODY = WOODY + (CROWNW(I,0) + 0.5*CROWNW(I,1))*FMPROB(I)*P2T
       end if
    end do
    WOODY = WOODY + FLIVE(2)

    FBFFL = CURRCWD(1) + CURRCWD(10) + HERB + WOODY
    if (FBFFL .le.0) then
       IFCFT = 4
       goto 90
    end if
    LIVEFRAC = (HERB + WOODY) / FBFFL
    HERBFRAC = HERB/FBFFL
    if (WOODY .gt.0) then
       HERBRAT = HERB/WOODY
    else
       HERBRAT = 10
    end if

    !     CALCULATE IFCFT
    !     IFCFT:   FIRE CARRYING FUEL TYPE (1=GR, 2=GS, 3=SH/TU, 4=TL/SB)

    if (LIVEFRAC .le.0.20) then
       IFCFT = 4
    else ! livefrac gt 0.20
       if (HERBFRAC .ge.0.75) then
          IFCFT = 1
       else ! herbfrac lt 0.75
          if (HERBRAT .gt.2.0) then
             IFCFT = 1
          else if (HERBRAT .gt.0.25) then
             IFCFT = 2
          else
             IFCFT = 3
          end if
       end if
    end if

    90 continue
    if (DEBUG) write(JOSTND,2) HERB,WOODY,FBFFL,CURRCWD(2),CURRCWD(3),&
         &IFCFT
    2 format(' FMCFMD2 HERB= ',F7.2,' WOODY=',F7.2,' FBFFL=',F7.2,&
         &' 10hr=',F7.2,' 100hr=',F7.2,' IFCFT=',I3)

    !     CALCULATE WHETHER YOU ARE IN AN ARID OR HUMID VARIANT

    select case (VARACD)

    case ('AK','CS','LS','NE','OP','PN','SN','WC','ON')
       LARID = .false.

    case default
       LARID = .true.

    end select

    !     SET THE FUEL MODEL PICK LIST BASED ON ARID/HUMID AND FIRE CARRYING FUEL TYPE
    !     (GR, GS, SH/TU, OR TL/SB).  MAKE SURE THE RIGHT FUEL MODEL SET (13, 40, OR 53)
    !     IS BEING USED.

    if (LARID) then !arid
       if (IFCFT .eq.1) then !gr
          do I = 1,MXDFMD
             select case (I)
             case (1:3,101,102,104,107)
                LFUELMON(I) = .true.
             end select
          end do
       else if (IFCFT .eq.2) then !gs
          do I = 1,MXDFMD
             select case (I)
             case (1:3,5,102,104,121,122,141,142)
                LFUELMON(I) = .true.
             end select
          end do
       else if (IFCFT .eq.3) then !sh/tu
          do I = 1,MXDFMD
             select case (I)
             case (2,4,5,7,10,141,142,145,147,161,164,165)
                LFUELMON(I) = .true.
             end select
          end do
       else ! tl/sb
          do I = 1,MXDFMD
             select case (I)
             case (8,9,11:13,181:189,201:204)
                LFUELMON(I) = .true.
             end select
          end do
       end if
    else !humid
       if (IFCFT .eq.1) then !gr
          do I = 1,MXDFMD
             select case (I)
             case (1:3,101,103,105,106,108,109)
                LFUELMON(I) = .true.
             end select
          end do
       else if (IFCFT .eq.2) then !gs
          do I = 1,MXDFMD
             select case (I)
             case (1:3,7,103,105,106,123,124,141,143,144)
                LFUELMON(I) = .true.
             end select
          end do
       else if (IFCFT .eq.3) then !sh/tu
          do I = 1,MXDFMD
             select case (I)
             case (2,4,5,7,10,143,144,146,148,149,161:163)
                LFUELMON(I) = .true.
             end select
          end do
       else !tl/sb
          do I = 1,MXDFMD
             select case (I)
             case (8,9,11:13,181:189,201:204)
                LFUELMON(I) = .true.
             end select
          end do
       end if
    end if

    if (IFMSET .eq.0) then ! use only original 13 fuel models
       do I = 101,MXDFMD
          LFUELMON(I) = .false.
       end do
    else if (IFMSET .eq.1) then ! use only 40 new fuel models
       do I = 1,13
          LFUELMON(I) = .false.
       end do
    end if

    !     CALCULATE FUEL BED BULK DENSITY

    FDFL = CURRCWD(1) + CURRCWD(10)
    if (FBFFL .gt.0) then
       WF = FDFL/FBFFL
       FBBD = UBD(1) + (WF*(UBD(2) - UBD(1)))
    else
       FBBD = 0
    end if

    !     CALCULATE SAV FOR THE FUEL BED

    SURFAREA(1) = USAV(1) * FDFL !0-.25 and litter
    SURFAREA(2) = 109 * CURRCWD(2) !.25 - 1
    SURFAREA(3) = 30 * CURRCWD(3) ! 1 - 3
    SURFAREA(4) = USAV(3) * WOODY !woody
    SURFAREA(5) = USAV(2) * HERB !herb
    SADEAD = SURFAREA(1) + SURFAREA(2) + SURFAREA(3)
    SALIVE = MAX(0.0000001,(SURFAREA(4) + SURFAREA(5)))

    do I = 1,3
       if (SADEAD .gt.0) then
          WTFT(I) = SURFAREA(I)/SADEAD
       else
          WTFT(I) = 0
       end if
       if (SALIVE .gt.0) then
          if (I .lt.3) WTFT(I+3) = SURFAREA(I+3)/SALIVE
       else
          if (I .lt.3) WTFT(I+3) = 0
       end if
    end do

    if ((SALIVE .le.0) .and. (SADEAD .le.0)) then
       FBSAV = 0
    else
       WEIGHTDEAD = SADEAD/(SALIVE+SADEAD)
       WEIGHTLIVE = 1 - WEIGHTDEAD
       SAVDEAD = USAV(1)*WTFT(1) + 109*WTFT(2) + 30*WTFT(3)
       SAVLIVE = USAV(3)*WTFT(4) + USAV(2)*WTFT(5)
       FBSAV = SAVLIVE*WEIGHTLIVE + SAVDEAD*WEIGHTDEAD
    end if

    !      IF (DEBUG) WRITE(JOSTND,*) SAVLIVE, WEIGHTLIVE, SAVDEAD,
    !     &           WEIGHTDEAD,USAV(1),USAV(2),USAV(3),
    !     &           WTFT(1),WTFT(2),WTFT(3),WTFT(4),WTFT(5),
    !     &           SALIVE, SADEAD, SURFAREA(1), SURFAREA(2), SURFAREA(3),
    !     &           SURFAREA(4), SURFAREA(5)

    if (DEBUG) write(JOSTND,3) FBSAV,FBBD,FBFFL
    3 format(' FMCFMD2 FBSAV= ',F8.2,' FBBD=',F7.2,' FBFFL=',F7.2)

    !     CALCULATE SAV FOR THE FUEL MODEL

    do J = 1,MXDFMD
       if ((.not. LFUELMON(J)) .and. (IFUELMON(J) .ne.0)) goto 390
       SURFAREA(1) = SURFVL(J,1,1) * FMLOAD(J,1,1)/0.04591
       SURFAREA(2) = SURFVL(J,1,2) * FMLOAD(J,1,2)/0.04591
       SURFAREA(3) = SURFVL(J,1,3) * FMLOAD(J,1,3)/0.04591
       SURFAREA(4) = SURFVL(J,2,1) * FMLOAD(J,2,1)/0.04591
       SURFAREA(5) = SURFVL(J,2,2) * FMLOAD(J,2,2)/0.04591
       SADEAD = SURFAREA(1) + SURFAREA(2) + SURFAREA(3)
       SALIVE = MAX(0.0000001,(SURFAREA(4) + SURFAREA(5)))

       do I = 1,3
          if (SADEAD .gt.0) then
             WTFT(I) = SURFAREA(I)/SADEAD
          else
             WTFT(I) = 0
          end if
          if (SALIVE .gt.0) then
             if (I .lt.3) WTFT(I+3) = SURFAREA(I+3)/SALIVE
          else
             if (I .lt.3) WTFT(I+3) = 0
          end if
       end do

       if ((SALIVE .le.0) .and. (SADEAD .le.0)) then
          FMSAV(J) = 0
       else
          WEIGHTDEAD = SADEAD/(SALIVE+SADEAD)
          WEIGHTLIVE = 1 - WEIGHTDEAD

          SAVDEAD = SURFVL(J,1,1)*WTFT(1) + SURFVL(J,1,2)*WTFT(2) +&
               &SURFVL(J,1,3)*WTFT(3)
          SAVLIVE = SURFVL(J,2,1)*WTFT(4) + SURFVL(J,2,2)*WTFT(5)
          FMSAV(J) = SAVLIVE*WEIGHTLIVE + SAVDEAD*WEIGHTDEAD
       end if
       390 continue
    end do

    !     CALCULATE BULK DENSITY AND FINE FUEL LOAD FOR THE FUEL MODELS
    !     THEN CALCULATE THE DEPARTURE INDEX

    do I = 1,MXDFMD
       if ((.not. LFUELMON(I)) .and. (IFUELMON(I) .ne.0)) goto 490
       FMFFL(I) = (FMLOAD(I,1,1)+FMLOAD(I,2,1)+FMLOAD(I,2,2))/0.04591
       FMBD(I) = (FMLOAD(I,1,1) + FMLOAD(I,1,2) + FMLOAD(I,1,3) +&
            &FMLOAD(I,2,1) + FMLOAD(I,2,2)) / FMDEP(I)

       DIndex(I) = 0.25*((FBSAV - FMSAV(I))/405.2)**2 +&
            &0.25*((FBBD -  FMBD(I))/0.3992)**2 +&
            &0.50*((FBFFL - FMFFL(I))/3.051)**2

       if (DEBUG) write(JOSTND,4) I,FMSAV(I),FMBD(I),FMFFL(I),DINDEX(I)
       4 format(' FMCFMD2 FM= ',I4,' FMSAV= ',F8.2,' FMBD=',F7.2,&
            &' FMFFL=',F7.2,' DINDEX=',F8.2)

       490 continue
    end do

    !     FIGURE OUT WHICH TWO FUEL MODELS HAVE THE LOWEST DEPARTURE INDEX

    do I = 1,MXDFMD
       DINDEX(I) = -1*DINDEX(I) !make them negative so the lowest ones sort out on top
    end do

    call RDPSRT(MXDFMD,DINDEX,IFM,.true.)

    do I = 1,MXDFMD
       DINDEX(I) = -1*DINDEX(I) !switch the values back
    end do

    J = 0
    do I = 1,MXDFMD
       if (LFUELMON(IFM(I)) .or. (IFUELMON(IFM(I)) .eq.0)) then
          if (IFUELMON(IFM(I)) .ne.1) then
             J = J + 1
             LFM(J) = IFM(I)
             LOWDI(J) = DINDEX(IFM(I))
          end if
       end if
    end do

    if (DEBUG) write(JOSTND,5) (LFM(I),I = 1,4), (LOWDI(I),I = 1,4)
    5 format(' FMCFMD2 LFM= ',4(1X,I4),' LOWDI=',4(1X,F8.2))

    !     SET NFMODS, FMOD(I), FWT(I), AND FMD, DEPENDING ON WHETHER
    !     THE STATIC OR DYNAMIC FUEL MODEL OPTION IS TURNED ON

    J = MIN(J,2)

    if (J .eq.0) then ! no model is able to be picked
       FMD = 8
       FMOD(1) = 8
       FWT(1) = 1.
       NFMODS = 1

       WRITE (JOSTND,"(/1X,'*** FFE MODEL WARNING: NO AVAILABLE ',     &
            &  'FUEL MODELS:',                                                 &
            &  /1X,'*** FUEL MODEL SET TO FM 8',/1X)")
       call RCDSET (2,.true.)

    else if ((LOWDI(1) .le.0) .or. (J .eq.1)) then ! only one or this one matches exactly, give it 100% weight
       FMD = LFM(1)
       FMOD(1) = LFM(1)
       FWT(1) = 1.
       NFMODS = 1
    else
       FMD = LFM(1)
       BOT = 0
       SUMWT = 0
       do I = 1,J
          FMOD(I) = LFM(I)
          BOT = BOT + 1/LOWDI(I)
       end do
       do I = 1,J-1
          FWT(I) = (1/LOWDI(I))/BOT
          SUMWT = SUMWT + FWT(I)
       end do
       FWT(J) = 1 - SUMWT
       NFMODS = J
    end if

    if (.not. LDYNFM) then
       FMOD(1) = FMD
       FWT(1) = 1.0
       NFMODS = 1
       do I = 2,MXFMOD
          FMOD(I) = 0
          FWT(I) = 0.0
       end do
    end if

    if (DEBUG) write(JOSTND,6) FMD,NFMODS,FMOD(1),FWT(1),&
         &FMOD(2),FWT(2),FMOD(3),FWT(3),&
         &FMOD(4),FWT(4)
    6 format(' FMCFMD2 FMD= ',I4,' NFMODS= ',I3,' FMOD1=',I4,&
         &' FWT1=',F7.2,' FMOD2=',I4,' FWT2=',F7.2,&
         &' FMOD3=',I4,' FWT3=',F7.2,' FMOD4=',I4,' FWT4=',F7.2)

    return
  end subroutine FMCFMD2

  subroutine FMCFMD3 (IYR, FMD)
    use FMCFMD_MOD, only: FMCFMD
    use FMPOCR_MOD, only: FMPOCR
    use DBCHK_MOD, only: DBCHK

    !     CALLED FROM: FMBURN
    !     CALLS    FMPOCR
    !              FMCFMD2

    !     NOTE: If desired, this could be made into a seperate file/routine.
    !     Comments below will help in that process.

    !  PURPOSE:
    !     THIS SUBROUTINE DETERMINES THE VARIABLES NEEDED FOR DETERMINING THE
    !     FUEL MODEL.
    !     ALL CODE IS EXTRACTED FROM THE EARLIER FMBURN ROUTINE.

    !  CALL LIST DEFINITIONS:
    !     IYR:  CURRENT YEAR
    !     FMD:  FUEL MODEL THAT IS USED IN THE STATIC CASE

    !  LOCAL VARIABLE DEFINITIONS:
    !     FMOIS:  FUEL MOISTURE CODES
    !     SCH:     SCORCH HEIGHT (IN FEET)
    !     STLAST: LAST STAND THAT COULD BE CALLED
    !     HPA:    HEAT PER UNIT AREA
    !     IFTYPE = 1 IF USER USED FLAMEADJ KEYWORD
    !     USRFL = TRUE IS USER ENTERED FLAME LENGTH ON FLAMEADJ KEYWORD
    !     MKODE = MORTALITY CODE (0=TURN OFF FFE MORTALITY, 1=FFE ESTIMATES MORTALITY)
    !     PSBURN = PERCENTAGE OF THE STAND THAT IS BURNED

    !OMMONS: For use if turned into its own file.
    ! Common blocks
    use FMCOM_MOD, only: BURNYR, CANMHT, CROWNW, CWD, FLIVE, FMPROB
    use FMFCOM_MOD, only: FMDEP, FMLOAD, IFLOGIC, MOISEX, SURFVL, USAV, UBD
    use ARRAYS_MOD, only: HT
    use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !     VARIABLE DECLARATIONS: for use if turned into its own file

    ! Variables
    integer :: IFMD,FMD,I,J,K,L,INL,INDD
    real    :: XSUR(2,3),XFML(2,3),XDEP,XEXT
    logical :: DEBUG,LOK
    integer :: IYR
    real    :: CURRCWD(MXFLCL),BDavg,WF,FDFL,FFL,HERB,WOODY

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'FMCFMD3',6,ICYC)
    if (DEBUG) write(JOSTND,107) ICYC, IYR, IFLOGIC
    107 format(' FMCFMD3 CYCLE=',I2,' IYR=',I5,' IFLOGIC=',I2)

    !  IF USING MODELLED FUEL LOADS TO PREDICT FIRE BEHAVIOR, LOAD CUSTOM
    !  FUEL MODEL 89 WITH THE RIGHT PARAMETERS.

    if (IFLOGIC .eq.2) then
       LOK = .true.
       INL = 0
       INDD = 0
       do I = 1, 2 ! ZERO TEMP COPIES
          do J = 1, 3
             XSUR(I,J) = 0.0
             XFML(I,J) = 0.0
          end do
       end do

       IFMD = 89
       XSUR(1,1) = USAV(1)
       XSUR(1,2) = 109
       XSUR(1,3) = 30
       XSUR(2,1) = USAV(3)
       XSUR(2,2) = USAV(2)

       do I = 1, MXFLCL
          CURRCWD(I) = 0.0
       end do

       !       Sum up CWD categories by size class and convert from tons/acre to lbs/ft2

       do I = 1, 2
          do J = 1, MXFLCL
             do K = 1, 2
                do L = 1, 4
                   CURRCWD(J) = CURRCWD(J) + CWD(I,J,K,L) * 0.04591
                end do
             end do
          end do
       end do

       HERB = FLIVE(1)* 0.04591

       WOODY = 0
       do I = 1,ITRN
          if (HT(I) .le. CANMHT) then
             WOODY = WOODY + (CROWNW(I,0)+0.5*CROWNW(I,1))*FMPROB(I)*P2T
          end if
       end do
       WOODY = WOODY + FLIVE(2)
       WOODY = WOODY* 0.04591

       XFML(1,1) = MAX(0.0,(CURRCWD(1)+CURRCWD(10))) ! includes litter and 0-.25"
       XFML(1,2) = MAX(0.0,CURRCWD(2))
       XFML(1,3) = MAX(0.0,CURRCWD(3))
       XFML(2,1) = MAX(0.0,WOODY)
       XFML(2,2) = MAX(0.0,HERB)

       !       calculate fuel bed depth and moisture of extinction.
       !       but first need to calculate fuelbed bulk density.

       FDFL = CURRCWD(1) + CURRCWD(10)
       FFL = CURRCWD(1) + CURRCWD(10) + HERB + WOODY
       WF = FDFL/FFL
       BDavg = UBD(1) + (WF*(UBD(2) - UBD(1)))
       XDEP = (FFL + CURRCWD(2) + CURRCWD(3))/BDavg
       XEXT = (12 + 480*BDavg/32)/100

       if (XDEP .lt.0.0) LOK = .false.
       if (XEXT .lt.0.0.or. XEXT .gt.1.0) LOK = .false.
       do I = 1,3
          if (XFML(1,I) .gt.0.0) INDD = INDD + 1
          if (XFML(2,I) .gt.0.0) INL = INL + 1
       end do
       if (INDD .le.0.and. INL .le.0) LOK = .false.

       !  ALL PARAMETERS ARE OK - ASSIGN

       if (LOK) then
          do I = 1,2
             do J = 1,3
                SURFVL(IFMD,I,J) = INT(XSUR(I,J))
                FMLOAD(IFMD,I,J) = XFML(I,J)
             end do
          end do
          FMDEP(IFMD) = XDEP
          MOISEX(IFMD) = XEXT
       end if

       if (DEBUG) write (JOSTND,50) XDEP,XEXT,INDD,INL
       50 format (' FMCFMD3, XDEP=',F7.3,' XEXT=',F7.3,' INDD=',I2,&
            &' INL=',I2)

    end if

    if (DEBUG) then
       do I = 1,2
          do J = 1,3
             write (JOSTND,51) I,J,SURFVL(89,I,J),FMLOAD(89,I,J)
             51 format(' FMCFMD3: I J =',2I3,' SURFVL=',I7,&
                  &' FMLOAD=',F12.4)
          end do
       end do
    end if

    !  COMPUTE CANOPY BASE HEIGHT, CROWN BULK DENSITY AND TOTAL
    !  CANOPY LOAD; RESULTS IN **FMFCOM** ACTCBH,CBD,TCLOAD
    !  (IF BURNYR EQ IYR, THIS WILL HAPPEN IN FMMAIN.)

    if (BURNYR .ne. IYR) call FMPOCR(IYR,1)

    !  WE WANT TO KNOW THE FUEL MODEL THIS STAND WOULD BE, EVEN IF THERE
    !  IS NO FIRE SCHEDULED FOR THIS YEAR (SO CAN PRINT TO AN OUTPUT FILE)

    !  SELECT APPROPRIATE FUEL MODEL OR MODELS AND CORRESPONDING WEIGHTS
    !  BASED ON VARIANT-SPECIFIC RULES. THE UT AND CR VARIANT LOGIC
    !  EMPLOY WIND SPEED; THE SN/CS VARIANT LOGIC EMPLOYS MOISTURE LEVELS.
    !  THE LS VARIANT LOGIC USES MOISTURE AND WIND SPEED.  AS A RESULT, IF
    !  YOU ARE USING THESE VARIANTS, YOU NEED TO DETERMINE THE FUEL MODEL
    !  MULTIPLE TIMES DURING A YEAR BECAUSE THE WEATHER CONDITIONS (AND
    !  ASSOCIATED FUEL MODEL) MAY CHANGE.  IF YOU ARE NOT USING THESE VARIANTS,
    !  YOU CAN CALL FMCMFD ONCE HERE AND BE DONE WITH IT.

    !  IF YOU ARE USING THE NEW FUEL MODEL LOGIC (IFLOGIC = 1), CALL
    !  FMCFMD2 INSTEAD, REGARDLESS OF THE VARIANT.

    !  ALSO, IF YOU ARE USING MODELLED LOADS TO PREDICT FIRE BEHAVIOR
    !  (IFLOGIC = 2), YOU CAN BYPASS THIS.

    !  TT VARIANT ADDED TO THIS CR/UT LOGIC SINCE THE EXPANDED VARIANT MODELS
    !  TWO SPECIES OF JUNIPER. 06/03/10.

    if (IFLOGIC .eq.0) then
       if (.not.(&
            &VARACD .eq. 'UT' .or.&
            &VARACD .eq. 'TT' .or.&
            &VARACD .eq. 'CR' .or.&
            &VARACD .eq. 'LS' .or.&
            &VARACD .eq. 'CS' .or.&
            &VARACD .eq. 'SN' .or.&
            &VARACD .eq. 'ON')) call FMCFMD (IYR, FMD)
    else if (IFLOGIC .eq.1) then
       call FMCFMD2 (IYR, FMD)
    end if

    return

  end subroutine FMCFMD3

end module FMCFMD2_MOD
