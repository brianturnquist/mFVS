!=======================!
!   fire/nc : fmvinit   !
!=======================!
! FIRE-NC $Id$
! NC implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_NC. The NC
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FMVINIT_NC_MOD
  implicit none
  private
  public :: FMVINIT_NC

contains

  subroutine FMVINIT_NC
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: ALLDWN, DECAYX, DKR, DKRCLS, FALLX, HTR1, HTR2, HTX, HTXSFT, LEAFLF, &
         &LIMBRK, LVWEST, OLDICT, NZERO, PBSCOR, PBSOFT, PBSIZE, PBSMAL, PBTIME, PRDUFF, PSOFT, &
         &SNPRCL, TFALL, TODUFF, V2T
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

    PREWND(1) = 20.
    PREWND(2) = 6.
    POTEMP(1) = 70.
    POTEMP(2) = 70.

    !     NC DECAY RATES BASED ON NC DESIGN WORKSHOP (NOTES FROM
    !     STEPHANIE REBAIN, 2003) EACH VARIANT MAY USE DIFFERENT
    !     RATES AND CITE DIFFERENT DATA SOURCES

    !     DECAY RATES IN THE NC ARE SUBSEQUENTLY MODIFIED BY A
    !     MULTIPLIER BASED ON DUNNING-CODE (SEE NC **FMCBA**)

    DKR(1,1) = 0.025 ! < 0.25"
    DKR(2,1) = 0.025 ! 0.25 - 1"
    DKR(3,1) = 0.025 ! 1 - 3"
    DKR(4,1) = 0.0125 ! 3 - 6"
    DKR(5,1) = 0.0125 ! 6 - 12"
    DKR(6,1) = 0.0125 ! 12 - 20"
    DKR(7,1) = 0.0125 ! 20 - 35"
    DKR(8,1) = 0.0125 ! 35 - 50"
    DKR(9,1) = 0.0125 !  > 50"

    do I = 1,9
       do J = 2,4
          DKR(I,J) = DKR(I,1)
       end do
    end do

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

    !     VALUE OF HTXSFT BASED ON CONVERTING PL HEIGHT-LOSS RATE TO DF (19.5)
    !     AND PP RATE TO ~DF/SPRUCE (10.2, 2.1); USE 10.0

    NZERO = 0.01
    LIMBRK = 0.01
    HTXSFT = 10.0
    do I = 1,CFG_MAXSP
       PSOFT(I) = 0.0
    end do

    !     VALUE OF HTR1 BASED ON 50% HEIGHT LOSS IN 20 YEARS; ALL SPECIES
    !     VALUE OF HTR2 BASED ON HEIGHT LOSS CEASING AFTER 50% LOSS
    !        NOTE: HTR2 CAN NO LONGER BE 0 (FEB 2002) SO WAS RESET TO DEFAULT 0.01
    !              THE CEASING OF HEIGHT-LOSS AFTER 50% IS NOW GIVEN BY HTX (BELOW)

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
    !     HTX()    - HEIGHT-LOSS RATE MULTIPLIER (PP = 1.0 in NI var)

    !     ** NOTE THAT SNAG RATE PARAMETERS ARE ALL RELATIVE TO PP **

    !     DKRCLS() - DECAY RATE CLASS 1 (V.SLOW) TO 4 (FAST). MODEL USERS
    !     CAN USE THE FUELDCAY KEYWORD TO REASSIGN RATES WITHIN THE 4
    !     CLASSES, AND THE FUELPOOL KEYWORD TO REASSIGN CLASS

    !     DECAYX() MULTIPLIER = 999.0; INITIALLY HARD SNAGS NEVER BECOME SOFT

    do I = 1,CFG_MAXSP

       select case (I)

          !         sugar pine
       case (2)
          V2T(I) = 21.2
          LEAFLF(I) = 3.0
          TFALL(I,0) = 3.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          FALLX(I) = 1.235
          DKRCLS(I) = 4
          LSW(I) = .true.

          !         Douglas-fir, other conifers
       case (3,1)
          V2T(I) = 28.7 ! interior west DF in Wood Handbook
          LEAFLF(I) = 5.0
          TFALL(I,0) = 3.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          FALLX(I) = 0.882
          DKRCLS(I) = 3
          LSW(I) = .true.

          !         white fir & red fir
       case (4,9)
          select case (I)
          case (4)
             V2T(I) = 23.1
          case (9)
             V2T(I) = 22.5
          end select
          LEAFLF(I) = 7.0
          TFALL(I,0) = 3.0
          TFALL(I,3) = 15.0
          ALLDWN(I) = 100.0
          FALLX(I) = 0.882
          DKRCLS(I) = 4
          LSW(I) = .true.

          !         madrone
       case (5)
          V2T(I) = 36.2 ! use tanoak
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,3) = 15.0 ! like tanoak and black oak
          ALLDWN(I) = 50.0
          FALLX(I) = 1.545 ! like tanoak and black oak
          DKRCLS(I) = 3
          LSW(I) = .false.

          !         incense cedar
       case (6)
          V2T(I) = 21.8
          LEAFLF(I) = 5.0
          TFALL(I,0) = 1.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 100.0
          FALLX(I) = 0.687
          DKRCLS(I) = 2
          LSW(I) = .true.

          !         California black oak
       case (7)
          V2T(I) = 34.9
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,3) = 15.0 ! wild guess
          ALLDWN(I) = 50.0
          FALLX(I) = 1.545
          DKRCLS(I) = 2
          LSW(I) = .false.

          !         tanoak & other hardwoods
       case (8,11)
          V2T(I) = 36.2
          LEAFLF(I) = 1.0
          TFALL(I,0) = 1.0
          TFALL(I,3) = 15.0 ! wild guess
          ALLDWN(I) = 50.0
          FALLX(I) = 1.545
          DKRCLS(I) = 4
          LSW(I) = .false.

          !         ponderosa pine
       case (10)
          V2T(I) = 23.7
          LEAFLF(I) = 3.0
          TFALL(I,0) = 3.0
          TFALL(I,3) = 10.0
          ALLDWN(I) = 100.0
          FALLX(I) = 1.235
          DKRCLS(I) = 4
          LSW(I) = .true.

          !         coast redwood
       case (12)
          V2T(I) = 21.2
          LEAFLF(I) = 5.0
          TFALL(I,0) = 3.0
          TFALL(I,3) = 20.0
          ALLDWN(I) = 150.0
          FALLX(I) = 0.687
          DKRCLS(I) = 1
          LSW(I) = .true.

       end select

       !       HARD SNAGS NEVER BECOME SOFT
       !       HEIGHT LOSS IS THE SAME FOR ALL SPP; SEE 'HTR1' (ABOVE)
       !       HEIGHT LOSS CEASES FOR THE LAST 50% (USED TO BE SET BY HTR2, CHANGED FEB 2002)

       DECAYX(I) = 999.0
       HTX(I,1) = 1.0
       HTX(I,3) = 1.0
       HTX(I,2) = 0.0
       HTX(I,4) = 0.0

       !       TIME-TO-FALL FOR OTHER CROWN CATEGORIES

       TFALL(I,1) = 10.0
       TFALL(I,2) = 15.0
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

    end do

    !     parameters for post-burn snag fall rates:

    PBSCOR = 0.0
    PBSOFT = 1.0
    PBSMAL = 0.9
    PBSIZE = 12.0
    PBTIME = 7.0

    !     PARAMETERS FOR FUEL MODEL SELECTION

    !     THE LODGEPOLE PINE COVER TYPE METAGROUP **FMCFMD**
    OLDICT = 0

    !     DROUGHT START AND END YEARS
    IDRYB = 0
    IDRYE = 0

    !     CRITICAL % CHANGE REQUIRED TO TRIGGER ACTIVITY FUELS
    SLCRIT = 10.0

    !     CRITICAL % CHANGE IN %CC REQUIRED TO TRIGGER SHRUB MODEL DELAY
    CCCRIT = 10.0

    return
  end subroutine FMVINIT_NC

end module FMVINIT_NC_MOD
