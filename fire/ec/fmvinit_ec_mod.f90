!=======================!
!   fire/ec : fmvinit   !
!=======================!
! FIRE-EC $Id$
! EC implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_EC. The EC
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged except
! that SP23 moved the species loop into FMVINIT_EC_SPECIES.
module FMVINIT_EC_MOD
  implicit none
  private
  public :: FMVINIT_EC, FMVINIT_EC_SPECIES

contains

  subroutine FMVINIT_EC
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW, LOAD_FIRE_SPECIES_ROW, STORE_FIRE_SPECIES_ROW
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: DKR, HTR1, HTR2, HTXSFT, LIMBRK, LVWEST, OLDICT, NZERO, PBSCOR, &
         &PBSOFT, PBSIZE, PBSMAL, PBTIME, PRDUFF, SNPRCL, TODUFF
    use FMFCOM_MOD, only: CANCLS, CORFAC, IDRYB, IDRYE, LOWDBH, POTEMP, PREWND, SLCRIT
    implicit none

    !  Purpose:
    !      Initialize variant-specific variables for the Fire Model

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

    !     DECAY RATES BASED ON WORKSHOP RESULTS FOR KIM MELLEN-MCLEAN'S CWD MODEL
    !     FIRST BASE RATES ARE SET (BY DECAY RATE CLASS) AND THEN THEY ARE ADJUSTED
    !     BASED ON HABITAT TYPE (TEMPERATURE AND MOISTURE CATEGORY)

    DKR(1,1) = 0.076 ! < 0.25"
    DKR(2,1) = 0.076 ! 0.25 - 1"
    DKR(3,1) = 0.076 ! 1 - 3"
    DKR(4,1) = 0.019 ! 3 - 6"
    DKR(5,1) = 0.019 ! 6 - 12"
    DKR(6,1) = 0.019 ! 12 - 20"
    DKR(7,1) = 0.019 ! 20 - 35"
    DKR(8,1) = 0.019 ! 35 - 50"
    DKR(9,1) = 0.019 !  > 50"

    DKR(1,2) = 0.081 ! < 0.25"
    DKR(2,2) = 0.081 ! 0.25 - 1"
    DKR(3,2) = 0.081 ! 1 - 3"
    DKR(4,2) = 0.025 ! 3 - 6"
    DKR(5,2) = 0.025 ! 6 - 12"
    DKR(6,2) = 0.025 ! 12 - 20"
    DKR(7,2) = 0.025 ! 20 - 35"
    DKR(8,2) = 0.025 ! 35 - 50"
    DKR(9,2) = 0.025 !  > 50"

    DKR(1,3) = 0.090 ! < 0.25"
    DKR(2,3) = 0.090 ! 0.25 - 1"
    DKR(3,3) = 0.090 ! 1 - 3"
    DKR(4,3) = 0.033 ! 3 - 6"
    DKR(5,3) = 0.033 ! 6 - 12"
    DKR(6,3) = 0.033 ! 12 - 20"
    DKR(7,3) = 0.033 ! 20 - 35"
    DKR(8,3) = 0.033 ! 35 - 50"
    DKR(9,3) = 0.033 !  > 50"

    DKR(1,4) = 0.113 ! < 0.25"
    DKR(2,4) = 0.113 ! 0.25 - 1"
    DKR(3,4) = 0.113 ! 1 - 3"
    DKR(4,4) = 0.058 ! 3 - 6"
    DKR(5,4) = 0.058 ! 6 - 12"
    DKR(6,4) = 0.058 ! 12 - 20"
    DKR(7,4) = 0.058 ! 20 - 35"
    DKR(8,4) = 0.058 ! 35 - 50"
    DKR(9,4) = 0.058 !  > 50"

    !  LITTER LOSS/YR (10) AND DUFF LOSS/YR (11)

    do J = 1,4
       DKR(10,J) = 0.50
       DKR(11,J) = 0.002
    end do

    !  DUFF PRODUCTION RATES 'PRDUFF' ARE A PROPORTION OF THE OVERALL
    !  DECAY RATE: 'DKR'.

    do I = 1,MXFLCL
       do J = 1,4
          PRDUFF(I,J) = 0.02
          TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
       end do
    end do

    !  SET ALL THE SNAG PARAMETERS HERE (THOSE WHICH ARE UNDER USER CONTROL).
    !  ALSO SET LIMBRK.  NZERO COULD BE UNDER USER-CONTROL ONE DAY.

    !  HTR1 and HTR2 are set below, but are not currently used in this variant,
    !  unless a user modifies the snag height loss rates thru the SNAGBRK keyword.
    !  See fmsnag for details.

    NZERO = 0.01
    LIMBRK = 0.01
    HTXSFT = 1.0
    HTR1 = 0.0228
    HTR2 = 0.01
    do I = 1,CFG_MAXSP
       ROW = LOAD_FIRE_SPECIES_ROW(I)
       call FMVINIT_EC_SPECIES(I,ROW)
       call STORE_FIRE_SPECIES_ROW(I,ROW)
    end do

    !  ** SPECIES-LEVEL VARIABLE ASSIGNMENT **

    !  V2T() - UNITS ARE LB/CUFT BY SPECIES FROM NI/SO VARIANTS,
    !  AND 'WOOD HANDBOOK' USDA FOREST PRODUCTS AG. HANDBOOK 72.
    !  1974. DENSITY OF PINYON, JUNIPER, GAMBEL FROM CHOJNACKY 1992.

    !  [TO CONVERT G/CM**3 TO LB/FT**3, MULTIPLY 'X' G/CM**3 * 62.372]

    !  LEAFLF() - LIFETIME (YRS) OF LEAVES/NEEDLES

    !  TFALL() - TIME TO FALL FOR DEAD CROWN COMPONENTS. THIS VARIABLE
    !  IS NOT UNDER USER-CONTROL BUT MIGHT BE SOMEDAY.
    !  [LITTERFALL AND SMALL TWIG FALL VALUES CHANGED 2/97. SB&ER]
    !  TFALL INDEXING USES CROWNW() DIMENSIONS, I.E.

    !     0 :  FOLIAGE
    !     1 : <0.25"
    !     2 :  0.25" -   1"
    !     3 :  1"    -   3"
    !     4 :  3"    -   6"
    !     5 :  6"    -  12"

    !  IF THE VALUE OF TFALL(I,-) IS LARGER THAN 20, PARAMETER TFMAX IN
    !  **FMPARM.F77** MUST BE ADJUSTED TO EQUAL THE NEW VALUE, AND LOOPS
    !  INVOLVING THE VALUE (SEE FMSCRO) MUST BE RE-EXAMINED TO INSURE
    !  THAT THEY BEHAVE PROPERLY.

    !  ALLDWN() - YEARS DEAD AT WHICH ALL SNAGS WILL BE FALLEN
    !  DECAYX() - DECAY RATE MULTIPLIER       (PP = 1.0 in NI var)
    !  FALLX()  - FALL RATE MULTIPLIER        (PP = 1.0 in NI var)
    !  HTX()    - HEIGHT-LOSS RATE MULTIPLIER (PP = 1.0 in NI var)

    !  ** NOTE THAT SNAG RATE PARAMETERS ARE ALL RELATIVE TO PP **

    !  DKRCLS() - DECAY RATE CLASS 1 (V.SLOW) TO 4 (FAST). MODEL USERS
    !  CAN USE THE FUELDCAY KEYWORD TO REASSIGN RATES WITHIN THE 4
    !  CLASSES, AND THE FUELPOOL KEYWORD TO REASSIGN CLASS


    !  parameters for post-burn snag fall rates:

    PBSCOR = 0.0
    PBSOFT = 0.0
    PBSMAL = 0.0
    PBSIZE = 12.0
    PBTIME = 7.0

    !  PARAMETERS FOR FUEL MODEL SELECTION

    !  THE DOUGLAS-FIR COVER TYPE METAGROUP **FMCFMD**

    OLDICT = 1

    !  DROUGHT START AND END YEARS

    IDRYB = 0
    IDRYE = 0

    !  CRITICAL % CHANGE REQUIRED TO TRIGGER ACTIVITY FUELS

    SLCRIT = 10.0

    return
  end subroutine FMVINIT_EC

  ! The species rows of FMVINIT_EC, unchanged. FMVINIT_EC stores them
  ! for its own run. SP23 fire and snag donors read them for mapped species.
  subroutine FMVINIT_EC_SPECIES(I,ROW)
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
    implicit none
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    integer :: J

    ROW%PSOFT = 0.0

    select case (I)

       !  white pine (NI)

    case (1)
       ROW%V2T = 22.5
       ROW%LEAFLF = 4.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  western larch (NI)

    case (2)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  Douglas-fir (NI)

    case (3)
       ROW%V2T = 28.7 ! west DF in Wood Handbook
       ROW%LEAFLF = 5.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 75.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  Pacific silver fir (based in part on GF-NI)

    case (4)
       ROW%V2T = 24.9
       ROW%LEAFLF = 7.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 30.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  western redcedar (NI)

    case (5)
       ROW%V2T = 19.3
       ROW%LEAFLF = 5.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 300.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  grand fir (NI)

    case (6)
       ROW%V2T = 21.8
       ROW%LEAFLF = 7.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  lodgepole pine (NI)

    case (7)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 35.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  Engelmann spruce (NI)

    case (8)
       ROW%V2T = 20.6
       ROW%LEAFLF = 6.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  subalpine fir (NI)

    case (9)
       ROW%V2T = 19.3
       ROW%LEAFLF = 7.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 40.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  ponderosa pine (NI)

    case (10)
       ROW%V2T = 23.7
       ROW%LEAFLF = 4.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  western hemlock; from WC

    case (11)
       ROW%V2T = 26.2
       ROW%LEAFLF = 5.0
       ROW%TFALL(0) = 3.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  mountain hemlock; from SO via WC

    case (12)
       ROW%V2T = 26.2
       ROW%LEAFLF = 4.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 30.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  Pacific yew; from CA via WC

    case (13)
       ROW%V2T = 26.2 ! baldcypress
       ROW%LEAFLF = 7.0
       ROW%TFALL(0) = 3.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  whitebark pine; from CA via WC

    case (14)
       ROW%V2T = 22.5 ! white pine
       ROW%LEAFLF = 3.0
       ROW%TFALL(0) = 3.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  noble fir; DF from SO, via WC

    case (15)
       ROW%V2T = 23.1
       ROW%LEAFLF = 7.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  white fir; use WC grand fir

    case (16)
       ROW%V2T = 21.8
       ROW%LEAFLF = 7.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  subalpine larch; WL from EC, via WC

    case (17)
       ROW%V2T = 29.9 ! western larch
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  Alaska cedar; RC from EC, via WC

    case (18)
       ROW%V2T = 26.2
       ROW%LEAFLF = 5.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 300.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  western juniper; from SO via WC

    case (19)
       ROW%V2T = 34.9
       ROW%LEAFLF = 4.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  bigleaf maple; from CA via WC

    case (20)
       ROW%V2T = 27.4
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  vine maple; use bigleaf maple

    case (21)
       ROW%V2T = 27.4
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  red alder; from CA via WC

    case (22)
       ROW%V2T = 23.1
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  paper birch; from WC

    case (23)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  golden chinkapin; from CA via WC

    case (24)
       ROW%V2T = 36.2
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  Pacific dogwood; from CA via WC

    case (25)
       ROW%V2T = 27.4 ! bigleaf maple
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  quaking aspen; from CA via WC

    case (26)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  black cottonwood; from CA via WC

    case (27)
       ROW%V2T = 19.3
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  Oregon white oak; from CA via WC

    case (28)
       ROW%V2T = 37.4 ! Or white oak
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  cherry and plum species; BC from WC

    case (29)
       ROW%V2T = 29.3 ! black cherry
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  willow species; from CA via WC

    case (30)
       ROW%V2T = 22.5
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

       !  other softwoods (HM - based in part on PP-NI)

    case (31)
       ROW%V2T = 26.2
       ROW%LEAFLF = 4.0
       ROW%TFALL(0) = 2.0
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = 5.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 30.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .true.

       !  other hardwoods; use aspen

    case (32)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 50.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%LSW = .false.

    end select

    !  TIME-TO-FALL FOR OTHER CROWN CATEGORIES (NI)

    ROW%TFALL(4) = ROW%TFALL(3)
    ROW%TFALL(5) = ROW%TFALL(3)

    !  DEAD LEAF FALL CANNOT BE > LIVE

    ROW%TFALL(0) = MIN(ROW%TFALL(0), ROW%LEAFLF)

    !  TFALL(I,3) CANNOT BE < TFALL(I,2)

    if (ROW%TFALL(2) .gt. ROW%TFALL(3)) then
       ROW%TFALL(2) = ROW%TFALL(3)
    end if

    !  CONVERT LB/FT**3 TO TONS/FT**3

    ROW%V2T = ROW%V2T / 2000.0

    !       SET THE DECAY RATE CLASS (DKRCLS)

    select case (I)

       !         some pines, doug-fir, cedars
    case (1:3,5,13,14,17:19)
       ROW%DKRCLS = 1

       !         lodgepole, spruce, hemlock
    case (7,8,11,12,31)
       ROW%DKRCLS = 2

       !         firs, some pines, oak
    case (4,6,9,10,15,16,24,28)
       ROW%DKRCLS = 3

       !         aspen, cottonwood, other hardwoods
    case (20:23,25:27,29,30,32)
       ROW%DKRCLS = 4

    end select

  end subroutine FMVINIT_EC_SPECIES

end module FMVINIT_EC_MOD
