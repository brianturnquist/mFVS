!=======================!
!   fire/tt : fmvinit   !
!=======================!
! FIRE-TT $Id$
! TT implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_TT. The TT
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged except
! that SP23 moved the species loop into FMVINIT_TT_SPECIES.
module FMVINIT_TT_MOD
  implicit none
  private
  public :: FMVINIT_TT, FMVINIT_TT_SPECIES

contains

  subroutine FMVINIT_TT
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW, LOAD_FIRE_SPECIES_ROW, STORE_FIRE_SPECIES_ROW
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: DKR, HTR1, HTR2, HTXSFT, LIMBRK, LVWEST, OLDICT, NZERO, PBSCOR, &
         &PBSOFT, PBSIZE, PBSMAL, PBTIME, PRDUFF, SNPRCL, TODUFF
    use FMFCOM_MOD, only: CANCLS, CORFAC, IDRYB, IDRYE, LOWDBH, POTEMP, PREWND, SLCRIT
    implicit none

    !  Purpose:
    !      Initialize variant-specific variables for the Fire Model
    !      Draws heavily from FFE-UT

    !  Called from: INITRE

    !  Call list definitions:

    !  Local variable definitions:

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    ! Variables
    integer :: I,J
    type(FIRE_SPECIES_ROW) :: ROW

    LVWEST = .true. ! WESTERN VARIANT

    CANCLS(1) = 5.0
    CANCLS(2) = 17.5
    CANCLS(3) = 37.5
    CANCLS(4) = 75.0

    CORFAC(1) = 0.5
    CORFAC(2) = 0.3
    CORFAC(3) = 0.2
    CORFAC(4) = 0.1

    SNPRCL(1) = 0
    SNPRCL(2) = 12
    SNPRCL(3) = 18
    SNPRCL(4) = 24
    SNPRCL(5) = 30
    SNPRCL(6) = 36

    LOWDBH(1) = 0.0
    LOWDBH(2) = 5.0
    LOWDBH(3) = 10.0
    LOWDBH(4) = 20.0
    LOWDBH(5) = 30.0
    LOWDBH(6) = 40.0
    LOWDBH(7) = 50.0

    !  SET POTENTIAL FIRE TEMPERATURES AND WINDSPEEDS

    PREWND(1) = 20.
    PREWND(2) = 6.
    POTEMP(1) = 70.
    POTEMP(2) = 70.

    DKR(1,1) = 0.12
    DKR(2,1) = 0.12
    DKR(3,1) = 0.09
    DKR(4,1) = 0.015
    DKR(5,1) = 0.015
    DKR(6,1) = 0.015
    DKR(7,1) = 0.015
    DKR(8,1) = 0.015
    DKR(9,1) = 0.015

    do I = 1,9
       do J = 2,4
          DKR(I,J) = DKR(I,1) * 0.45 ! same as UT
       end do
    end do

    !     LITTER LOSS/YR (10) AND DUFF LOSS/YR (11)

    do J = 1,4
       DKR(10,J) = 0.5
       DKR(11,J) = 0.002
    end do

    !     DUFF PRODUCTION RATES 'PRDUFF' ARE A PROPORTION OF THE OVERALL
    !     DECAY RATE: 'DKR'.

    do I = 1,MXFLCL
       do J = 1,4
          PRDUFF(I,J) = 0.02
          TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
       end do
    end do

    !     SET ALL THE SNAG PARAMETERS HERE (THOSE WHICH ARE UNDER USER CONTROL).
    !     ALSO SET LIMBRK.  NZERO COULD BE UNDER USER-CONTROL ONE DAY.

    !     VALUE OF HTXSFT BASED ON CONVERTING PL HEIGHT-LOSS RATE TO DF (19.5)
    !     AND PP RATE TO ~DF/SPRUCE (10.2, 2.1); USE 10.0

    NZERO = 0.01
    LIMBRK = 0.01
    HTXSFT = 2.0
    HTR1 = 0.0228
    HTR2 = 0.01
    do I = 1,CFG_MAXSP
       ROW = LOAD_FIRE_SPECIES_ROW(I)
       call FMVINIT_TT_SPECIES(I,ROW)
       call STORE_FIRE_SPECIES_ROW(I,ROW)
    end do

    !     ** SPECIES-LEVEL VARIABLE ASSIGNMENT **

    !     V2T() - UNITS ARE LB/CUFT BY SPECIES FROM NI/SO VARIANTS,
    !     AND 'WOOD HANDBOOK' USDA FOREST PRODUCTS AG. HANDBOOK 72.
    !     1974.

    !     [TO CONVERT G/CM**3 TO LB/FT**3, MULTIPLY 'X' G/CM**3 * 62.372]

    !     LEAFLF() - LIFETIME (YRS) OF LEAVES/NEEDLES

    !     TFALL() - TIME TO FALL FOR DEAD CROWN COMPONENTS. THIS VARIABLE
    !     IS NOT UNDER USER-CONTROL BUT MIGHT BE SOMEDAY.
    !     [LITTERFALL AND SMALL TWIG FALL VALUES CHANGED 2/97. SB&ER]
    !     TFALL INDEXING USES CROWNW() DIMENSIONS, I.E.

    !     0 :  FOLIAGE
    !     1 : <0.25"
    !     2 :  0.25" -   1"
    !     3 :  1"    -   3"
    !     4 :  3"    -   6"
    !     5 :  6"    -  12"

    !     IF THE VALUE OF TFALL(I,-) IS LARGER THAN 20, PARAMETER TFMAX IN
    !     **FMPARM.F77** MUST BE ADJUSTED TO EQUAL THE NEW VALUE, AND LOOPS
    !     INVOLVING THE VALUE (SEE FMSCRO) MUST BE RE-EXAMINED TO INSURE
    !     THAT THEY BEHAVE PROPERLY.

    !     ALLDWN() - YEARS DEAD AT WHICH ALL SNAGS WILL BE FALLEN
    !     DECAYX() - DECAY RATE MULTIPLIER       (PP = 1.0 in NI var)
    !     FALLX()  - FALL RATE MULTIPLIER        (PP = 1.0 in NI var)
    !     HTX()    - HEIGHT-LOSS RATE MULTIPLIER (PP = 1.0 in NI var)

    !     ** NOTE THAT SNAG RATE PARAMETERS ARE ALL RELATIVE TO PP **

    !     DKRCLS() - DECAY RATE CLASS 1 (V.SLOW) TO 4 (FAST). MODEL USERS
    !     CAN USE THE FUELDCAY KEYWORD TO REASSIGN RATES WITHIN THE 4
    !     CLASSES, AND THE FUELPOOL KEYWORD TO REASSIGN CLASS

    ! SPECIES ORDER FOR TETONS VARIANT:

    !  1=WB,  2=LM,  3=DF,  4=PM,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
    ! 11=UJ, 12=RM, 13=BI, 14=MM, 15=NC, 16=MC, 17=OS, 18=OH

    ! VARIANT EXPANSION:
    ! BS USES ES EQUATIONS FROM TT
    ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
    ! PP USES PP EQUATIONS FROM CI
    ! UJ AND RM USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
    ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
    ! MM USES MM EQUATIONS FROM IE
    ! NC AND OH USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
    ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
    ! OS USES OT (OTHER SP.) EQUATIONS FROM TT


    !     PARAMETERS FOR POST-BURN SNAG FALL RATES:

    PBSCOR = 0.0
    PBSOFT = 1.0
    PBSMAL = 0.9
    PBSIZE = 12.0
    PBTIME = 7.0

    !     THE LODGEPOLE PINE COVER TYPE METAGROUP **FMCFMD**

    OLDICT = 6

    !     DROUGHT START AND END YEARS

    IDRYB = 0
    IDRYE = 0

    !     CRITICAL % CHANGE REQUIRED TO TRIGGER ACTIVITY FUELS

    SLCRIT = 10.0

    return
  end subroutine FMVINIT_TT

  ! The species rows of FMVINIT_TT, unchanged. FMVINIT_TT stores them
  ! for its own run. SP23 fire and snag donors read them for mapped species.
  subroutine FMVINIT_TT_SPECIES(I,ROW)
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
    implicit none
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    integer :: J

    ROW%PSOFT = 0.0

    select case (I)

       !         whitebark pine, limber pine, other softwoods

    case (1,2,17)
       ROW%V2T = 22.5 ! from white pine
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.41
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         Douglas-fir (NI)

    case (3)
       ROW%V2T = 28.1 ! north DF in Wood Handbook
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.81 ! 95% of 15" down in 30 yr
       ROW%HTX(1) = 1.01 ! hard, first 50%
       ROW%HTX(2) = 4.61 ! hard, second 50%
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !         ponderosa pine

    case (10)
       ROW%V2T = 23.7
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0 ! NI default
       do J = 1,2
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         singleleaf pinyon

    case (4)
       ROW%V2T = 31.8
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,2
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         quaking aspen
       !         special rules following burn **FMSNAG**

    case (6)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 15.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 2.4
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !         lodgepole pine

    case (7)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.60 ! 95% of 15" down in 15 yr
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         Engelmann spruce, Blue spruce
       !         special handling of FALLX(8) in **FMSNAG**

    case (5,8)
       ROW%V2T = 20.6
       ROW%LEAFLF = 6.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.61 !! 95% of 15" down in 40 yr
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         subalpine fir

    case (9)
       ROW%V2T = 19.3
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 40.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.81 !! 95% of 15" down in 30 yr
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         Utah juniper

    case (11)
       ROW%V2T = 34.9
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,2
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !         Rocky Mtn juniper

    case (12)
       ROW%V2T = 34.9
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,2
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !         bigtooth maple

    case (13)
       ROW%V2T = 27.4
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,2
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !         Rocky Mtn maple

    case (14)
       ROW%V2T = 30.6 ! red maple
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,2
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !         narrowleaf cottonwood

    case (15)
       ROW%V2T = 19.3
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 5.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 4.0
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !         curlleaf mountain-mahogany

    case (16)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,2
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !         other hardwoods

    case (18)
       ROW%V2T = 19.3
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 5.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 4.0
       do J = 1,2
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

    end select

    !       HEIGHT LOSS RATE FOR SOFT SNAGS IS THE SAME AS HARD SNAGS
    !       IN BOTH THE FIRST 50% OF HT LOSS AND THE 50-95% OF HT LOSS

    ROW%HTX(3) = ROW%HTX(1)
    ROW%HTX(4) = ROW%HTX(2)

    !       TIME-TO-FALL FOR OTHER CROWN CATEGORIES

    select case (I)

    case (13,16)
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(4) = ROW%TFALL(3)
       ROW%TFALL(5) = ROW%TFALL(3)

       !       DEAD LEAF FALL CANNOT BE > LIVE

       ROW%TFALL(0) = MIN(ROW%TFALL(0), ROW%LEAFLF)

    case (4,11,12,15,18)
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(4) = ROW%TFALL(3)
       ROW%TFALL(5) = ROW%TFALL(3)

       !       DEAD LEAF FALL CANNOT BE > LIVE

       ROW%TFALL(0) = MIN(2.0, ROW%LEAFLF)

    case default
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = ROW%TFALL(1)
       ROW%TFALL(4) = ROW%TFALL(3)
       ROW%TFALL(5) = ROW%TFALL(3)

       !       DEAD LEAF FALL CANNOT BE > LIVE

       ROW%TFALL(0) = MIN(2.0, ROW%LEAFLF)

    end select

    !       TFALL(I,3) CANNOT BE < TFALL(I,2)

    if (ROW%TFALL(2) .gt. ROW%TFALL(3)) then
       ROW%TFALL(2) = ROW%TFALL(3)
    end if

    !       CONVERT LB/FT**3 TO TONS/FT**3

    ROW%V2T = ROW%V2T / 2000.0

  end subroutine FMVINIT_TT_SPECIES

end module FMVINIT_TT_MOD
