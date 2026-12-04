!=======================!
!   fire/base : fmvinit !
!=======================!
! FIRE-BASE $Id$
! OP, PN, WC implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_BASE.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/fmvinit_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FMVINIT_BASE_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD
  implicit none
  private
  public :: FMVINIT_BASE

contains

  subroutine FMVINIT_BASE
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: ALLDWN, DECAYX, DKR, DKRCLS, FALLX, HTR1, HTR2, HTX, HTXSFT, LEAFLF, &
         &LIMBRK, LVWEST, OLDICT, OLDICT2, OLDICTWT, NZERO, PBSCOR, PBSOFT, PBSIZE, PBSMAL, &
         &PBTIME, PRDUFF, PSOFT, SNPRCL, TFALL, TODUFF, V2T
    use FMFCOM_MOD, only: CANCLS, CORFAC, CCCRIT, IDRYB, IDRYE, LSW, LOWDBH, POTEMP, PREWND, &
         &SLCRIT
    implicit none

    !  Purpose:
    !      Initialize variant-specific variables for the Fire Model

    !  Called from: INITRE

    !  Call list definitions:

    !  Local variable definitions:

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'
    include 'CONTRL.f90'
    include 'PLOT.f90'

    ! Variables
    integer :: I,J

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

    PREWND(1) = 20.0
    PREWND(2) = 6.0
    POTEMP(1) = 70.0
    POTEMP(2) = 70.0

    !     DECAY RATES BASED ON WORKSHOP RESULTS FOR KIM MELLEN-MCLEAN'S CWD MODEL
    !     FIRST BASE RATES ARE SET (BY DECAY RATE CLASS) AND THEN THEY ARE ADJUSTED
    !     BASED ON HABITAT TYPE (TEMPERATURE AND MOISTURE CATEGORY)

    DKR(1,1) = 0.069 ! < 0.25"
    DKR(2,1) = 0.069 ! 0.25 - 1"
    DKR(3,1) = 0.069 ! 1 - 3"
    DKR(4,1) = 0.012 ! 3 - 6"
    DKR(5,1) = 0.012 ! 6 - 12"
    DKR(6,1) = 0.012 ! 12 - 20"
    DKR(7,1) = 0.012 ! 20 - 35"
    DKR(8,1) = 0.012 ! 35 - 50"
    DKR(9,1) = 0.012 !  > 50"

    DKR(1,2) = 0.081 ! < 0.25"
    DKR(2,2) = 0.081 ! 0.25 - 1"
    DKR(3,2) = 0.081 ! 1 - 3"
    DKR(4,2) = 0.025 ! 3 - 6"
    DKR(5,2) = 0.025 ! 6 - 12"
    DKR(6,2) = 0.025 ! 12 - 20"
    DKR(7,2) = 0.025 ! 20 - 35"
    DKR(8,2) = 0.025 ! 35 - 50"
    DKR(9,2) = 0.025 !  > 50"

    DKR(1,3) = 0.097 ! < 0.25"
    DKR(2,3) = 0.097 ! 0.25 - 1"
    DKR(3,3) = 0.097 ! 1 - 3"
    DKR(4,3) = 0.041 ! 3 - 6"
    DKR(5,3) = 0.041 ! 6 - 12"
    DKR(6,3) = 0.041 ! 12 - 20"
    DKR(7,3) = 0.041 ! 20 - 35"
    DKR(8,3) = 0.041 ! 35 - 50"
    DKR(9,3) = 0.041 !  > 50"

    DKR(1,4) = 0.131 ! < 0.25"
    DKR(2,4) = 0.131 ! 0.25 - 1"
    DKR(3,4) = 0.131 ! 1 - 3"
    DKR(4,4) = 0.077 ! 3 - 6"
    DKR(5,4) = 0.077 ! 6 - 12"
    DKR(6,4) = 0.077 ! 12 - 20"
    DKR(7,4) = 0.077 ! 20 - 35"
    DKR(8,4) = 0.077 ! 35 - 50"
    DKR(9,4) = 0.077 !  > 50"

    !  LITTER LOSS/YR (10) AND DUFF LOSS/YR (11)

    do J = 1,4
       DKR(10,J) = 0.5
       DKR(11,J) = 0.002
    end do

    !     Duff production rates 'PRDUFF' are a proportion of the overall
    !     decay rate: 'DKR'.

    do I = 1,MXFLCL
       do J = 1,4
          PRDUFF(I,J) = 0.02
          TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
       end do
    end do

    !     SET ALL THE SNAG PARAMETERS HERE (THOSE WHICH ARE UNDER USER CONTROL).
    !     ALSO SET LIMBRK.  NZERO COULD BE UNDER USER-CONTROL ONE DAY.

    NZERO = 0.01
    LIMBRK = 0.01
    HTXSFT = 1.0
    do I = 1,CFG_MAXSP
       PSOFT(I) = 0.0
    end do

    !     HTR1 and HTR2 are set below, but are not currently used in this variant,
    !     unless a user modifies the snag height loss rates thru the SNAGBRK keyword.
    !     See fmsnag for details.

    HTR1 = 0.03406
    HTR2 = 0.01

    !     ** SPECIES-LEVEL VARIABLE ASSIGNMENT **

    !     V2T() - UNITS ARE LB/CUFT BY SPECIES FROM NI/SO VARIANTS,
    !     AND 'WOOD HANDBOOK' USDA FOREST PRODUCTS AG. HANDBOOK 72.
    !     1974. DENSITY OF PINYON, JUNIPER, GAMBEL FROM CHOJNACKY 1992.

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
    !     HTX()    - HEIGHT-LOSS RATE MULTIPLIER (always set to 1.0,
    !                                     but users can change thru keyword)

    !     ** NOTE THAT SNAG RATE PARAMETERS ARE ALL RELATIVE TO PP **

    !     DKRCLS() - DECAY RATE CLASS 1 (V.SLOW) TO 4 (FAST). MODEL USERS
    !     CAN USE THE FUELDCAY KEYWORD TO REASSIGN RATES WITHIN THE 4
    !     CLASSES, AND THE FUELPOOL KEYWORD TO REASSIGN CLASS

    !     DECAYX() MULTIPLIER = 999.0; INITIALLY HARD SNAGS NEVER BECOME SOFT

    !  OP SPECIES 24 USES THE SPECIES-25 DEFAULTS AND DECAY CLASS.
    !  MAP ONLY THE SELECTION; STORE RESULTS AT EACH NATIVE SPECIES INDEX.

    do I = 1,CFG_MAXSP

       select case (FMVSPECIES(I))

          !         Pacific silver fir - EC
       case (1)
          V2T(I) = 24.9
          LEAFLF(I) = 7.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 30.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         white fir - SO
       case (2)
          V2T(I) = 23.1
          LEAFLF(I) = 7.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         grand fir - SO
       case (3)
          V2T(I) = 21.8
          LEAFLF(I) = 7.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         subalpine fir - SO
       case (4)
          V2T(I) = 19.3
          LEAFLF(I) = 7.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         California red fir/Shasta red fir - SO
       case (5)
          V2T(I) = 22.5
          LEAFLF(I) = 7.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         PN: SITKA SPRUCE. WC USED THE DOUGLAS-FIR GROUP FOR
          !         INDEX 6. ITS OTHER DEFAULTS MATCH; KEEP V2T DISTINCT.
       case (6)
          if (CFG_VARIANTCD.eq.'WC') then
             V2T(I) = 28.1
          else
             V2T(I) = 20.6
          end if
          LEAFLF(I) = 5.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 110.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         noble fir - DF, SO
       case (7)
          V2T(I) = 23.1
          LEAFLF(I) = 7.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         Alaska cedar/western larch - EC,RC
       case (8)
          V2T(I) = 26.2
          LEAFLF(I) = 5.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 300.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         incense cedar - SO
       case (9)
          V2T(I) = 21.8
          LEAFLF(I) = 5.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         Engelmann spruce - SO
       case (10)
          V2T(I) = 20.6
          LEAFLF(I) = 6.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 10.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         lodgepole pine - SO
       case (11)
          V2T(I) = 23.7
          LEAFLF(I) = 3.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         Jeffrey pine - CA
       case (12)
          V2T(I) = 21.2
          LEAFLF(I) = 3.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 3.0
          TFALL(I,2) = 10.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         sugar pine - SO
       case (13)
          V2T(I) = 21.2
          LEAFLF(I) = 3.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 110.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         western white pine - SO
       case (14)
          V2T(I) = 22.5
          LEAFLF(I) = 4.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 110.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         ponderosa pine - SO
       case (15)
          V2T(I) = 23.7
          LEAFLF(I) = 4.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         Douglas-fir, "not used"
       case (16,38)
          V2T(I) = 28.1 ! coast
          LEAFLF(I) = 5.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 110.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         coast redwood - EC, sequoia
       case (17)
          V2T(I) = 21.2
          LEAFLF(I) = 5.0
          TFALL(I,0) = 3.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 150.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         western redcedar - EC
       case (18)
          V2T(I) = 19.3
          LEAFLF(I) = 5.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 300.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         western hemlock
       case (19)
          V2T(I) = 26.2
          LEAFLF(I) = 5.0
          TFALL(I,0) = 3.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         mountain hemlock - SO
       case (20)
          V2T(I) = 26.2
          LEAFLF(I) = 4.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 90.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         bigleaf maple - CA
       case (21)
          V2T(I) = 27.4
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         red alder - CA
       case (22)
          V2T(I) = 23.1
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         white alder/pacific madrone - CA
       case (23)
          V2T(I) = 36.2 ! tanoak
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         paper birch
       case (24,39)
          V2T(I) = 29.9
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         giant chinkapin/tanoak - CA
       case (25)
          V2T(I) = 36.2
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         quaking aspen - CA
       case (26)
          V2T(I) = 21.8
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         black cottonwood - CA
       case (27)
          V2T(I) = 19.3
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         Oregon white oak/California black oak - CA
       case (28)
          V2T(I) = 37.4 ! Or white oak
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         juniper - SO
       case (29)
          V2T(I) = 34.9
          LEAFLF(I) = 4.0
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         subalpine larch -  EC, western larch
       case (30)
          V2T(I) = 29.9 ! western larch
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 150.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         whitebark pine - CA
       case (31)
          V2T(I) = 22.5 ! white pine
          LEAFLF(I) = 3.0
          TFALL(I,0) = 3.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         knobcone pine - CA
       case (32)
          V2T(I) = 23.7 ! lodgepole pine
          LEAFLF(I) = 4.0
          TFALL(I,0) = 3.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         Pacific yew - CA
       case (33)
          V2T(I) = 26.2 ! baldcypress
          LEAFLF(I) = 7.0
          TFALL(I,0) = 3.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 100.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .true.

          !         Pacific dogwood - CA
       case (34)
          V2T(I) = 27.4 ! bigleaf maple
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         hawthorn (r4 definition)
       case (35)
          V2T(I) = 27.4 ! bigleaf maple
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         bitter cherry
       case (36)
          V2T(I) = 29.3 ! black cherry
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

          !         willow - CA
       case (37)
          V2T(I) = 22.5
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 50.0
          DECAYX(I) = 1.0
          FALLX(I) = 1.0
          do J = 1,4
             HTX(I,J) = 1.0
          end do
          LSW(I) = .false.

       end select

       !       TIME-TO-FALL FOR OTHER CROWN CATEGORIES

       TFALL(I,4) = TFALL(I,3)
       TFALL(I,5) = TFALL(I,3)

       !       DEAD LEAF FALL CANNOT BE > LIVE

       TFALL(I,0) = MIN(TFALL(I,0), LEAFLF(I))

       !       TFALL(I,3) CANNOT BE < TFALL(I,2)

       if (TFALL(I,2) .gt. TFALL(I,3)) then
          TFALL(I,2) = TFALL(I,3)
       end if

       !       CONVERT LB/FT**3 TO TONS/FT**3

       V2T(I) = V2T(I) / 2000.0

       !       SET THE DECAY RATE CLASS (DKRCLS)

       select case (FMVSPECIES(I))

          !         some pines, doug-fir, cedars
       case (8,9,13,14,16:18,29:31,33)
          DKRCLS(I) = 1

          !         lodgepole, spruce, hemlock
       case (6,10,11,19,20,32)
          DKRCLS(I) = 2

          !         firs, some pines, oak
       case (1:5,7,12,15,25,28)
          DKRCLS(I) = 3

          !         aspen, cottonwood, other hardwoods
       case (21:24,26,27,34:39)
          DKRCLS(I) = 4

       end select

    end do

    !     parameters for post-burn snag fall rates:

    PBSCOR = 0.0
    PBSOFT = 0.0
    PBSMAL = 0.0
    PBSIZE = 12.0
    PBTIME = 7.0

    !     PARAMETERS FOR FUEL MODEL SELECTION

    !     THE DOUGLAS-FIR DEFAULT COVER GROUP **FMCFMD**
    OLDICT = 2
    OLDICT2 = 0
    OLDICTWT(1) = 1.0
    OLDICTWT(2) = 0.0

    !     DROUGHT START AND END YEARS
    IDRYB = 0
    IDRYE = 0

    !     CRITICAL % CHANGE REQUIRED TO TRIGGER ACTIVITY FUELS
    SLCRIT = 10.0

    !     CRITICAL % CHANGE IN %CC REQUIRED TO TRIGGER SHRUB MODEL DELAY
    CCCRIT = 10.0

    return

  contains

    pure integer function FMVSPECIES(ISPC)
      implicit none
      integer, intent(in) :: ISPC

      FMVSPECIES = ISPC
      if (CFG_VARIANTCD.eq.'OP'.and.ISPC.eq.24) FMVSPECIES = 25
    end function FMVSPECIES
  end subroutine FMVINIT_BASE

end module FMVINIT_BASE_MOD
