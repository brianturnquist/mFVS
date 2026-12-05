!=======================!
!   fire/cr : fmvinit   !
!=======================!
! FIRE-CR $Id$
! CR implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_CR. The CR
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged except
! that SP23 moved the species loop into FMVINIT_CR_SPECIES.
module FMVINIT_CR_MOD
  implicit none
  private
  public :: FMVINIT_CR, FMVINIT_CR_SPECIES

contains

  subroutine FMVINIT_CR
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

    !     LOG MINERALIZATION RATES, BASED ON HARMON ET AL. (DATE?)
    !     ADV. ECOL. RES. 15. THERE ARE FOUR DEFAULT RATES, AND EACH OF
    !     THOSE SPECIES TAKES ONE OF THE FOUR RATES. THE ABSOLUTE RATES
    !     ARE ALSO MAPPED DIRECTLY ONTO EACH OF THE 1-6 SIZE CATEGORIES.
    !     THIS IS MORE COMPLICATED THAN NECESSARY, BUT ALLOWS SIZE-DEPENDENT
    !     RATES TO BE ADDED EASILY.

    !SB      DKRDEF(1)=.007
    !SB      DKRDEF(2)=.010
    !SB      DKRDEF(3)=.011
    !SB      DKRDEF(4)=.012

    !      NEW DECAY RATES (ADDED 2/97) BASED ON VALUES FROM ABBOTT AND
    !      CROSSLEY, ECOLOGY 1982. THESE ARE SIZE CLASS DEPENDENT, BUT
    !      DO NOT HAVE DIFFERENT DECAY RATES FOR DIFFERENT SPECIES.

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
          DKR(I,J) = DKR(I,1)
       end do
    end do

    !  LITTER LOSS/YR (10) AND DUFF LOSS/YR (11)

    do J = 1,4
       DKR(10,J) = 0.5
       DKR(11,J) = 0.002
    end do

    !     MODIFER FOR CR/UT - NO SPECIES MODIFIER
    !     THIS AGREES WITH PUBLISHED VALUES FOR LARGE CWD
    !     LP LOGS AT 100 YR: 0.0067/YR
    !     SOURCE: BROWN ET AL. 1998. CJFR 28:932-936

    do I = 1,MXFLCL
       do J = 2,4
          DKR(I,J) = DKR(I,J) * 0.45
       end do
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
    HTXSFT = 10.0
    HTR1 = 0.0228
    HTR2 = 0.01
    do I = 1,CFG_MAXSP
       ROW = LOAD_FIRE_SPECIES_ROW(I)
       call FMVINIT_CR_SPECIES(I,ROW)
       call STORE_FIRE_SPECIES_ROW(I,ROW)
    end do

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
  end subroutine FMVINIT_CR

  ! The species rows of FMVINIT_CR, unchanged. FMVINIT_CR stores them
  ! for its own run. SP23 fire and snag donors read them for mapped species.
  subroutine FMVINIT_CR_SPECIES(I,ROW)
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
    implicit none
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    integer :: J

    ROW%PSOFT = 0.0

    select case (I)

       !         subalpine fir & corkbark fir
    case (1,2)
       ROW%V2T = 19.3
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 40.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 2.5
       do J = 1,4
          ROW%HTX(J) = 1.494
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         Douglas-fir
    case (3)
       ROW%V2T = 26.8 ! DF-south in Wood Handbook
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !         grand fir, white fir
    case (4,5)
       select case (I)
       case (4)
          ROW%V2T = 21.8
       case (5)
          ROW%V2T = 23.1
       end select
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 40.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 2.5
       do J = 1,4
          ROW%HTX(J) = 1.494
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         mountain hemlock
    case (6)
       ROW%V2T = 26.2
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         western redcedar (from NI, which uses DF for some RC attributes)
    case (7)
       ROW%V2T = 19.3
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !         western larch (from NI, which uses similarity to PP for some WL attributes)
    case (8)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !         bristlecone pine (based on LP)
    case (9)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 999.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.001
       do J = 1,4
          ROW%HTX(J) = 0.0462
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         whitebark & limber pine
    case (10,14)
       ROW%V2T = 22.5 ! use white pine
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         lodgepole pine & 'other' softwoods
    case (11,37)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0462
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         pinyon pine, singleleaf pinyon, border pinyon, Arizona pinyon
    case (12,33:35)
       ROW%V2T = 31.8
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         ponderosa pine, chihuahua pine
    case (13,36)
       ROW%V2T = 23.7
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         southwestern white pine
    case (15)
       ROW%V2T = 22.5
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         Utah juniper, alligator juniper, Rocky Mtn juniper, oneseed juniper
       !         Eastern redcedar
    case (16,29:32)
       ROW%V2T = 34.9
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0978
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !         Blue, Engelmann & white spruce
    case (17:19)
       select case (I)
       case (19)
          ROW%V2T = 23.1
       case (17,18)
          ROW%V2T = 20.6
       end select
       ROW%LEAFLF = 6.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 0.0462
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !         quaking aspen, paper birch
       !         narrowleaf cottonwood, plains cottonwood
       !         other hardwoods
    case (20:22,28,38)
       select case (I)
       case (20,28,38)
          ROW%V2T = 21.8
       case (21,22)
          ROW%V2T = 19.3
       end select
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 5.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 4.0
       do J = 1,4
          ROW%HTX(J) = 0.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !         Gambel oak, Arizona white oak, emory oak, bur oak, silverleaf oak
    case (23:27)
       ROW%V2T = 39.6
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 40.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 2.5
       do J = 1,4
          ROW%HTX(J) = 1.494
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .false.

    end select

    !       TIME-TO-FALL FOR OTHER CROWN CATEGORIES

    ROW%TFALL(1) = 10.0
    ROW%TFALL(2) = 15.0
    ROW%TFALL(4) = ROW%TFALL(3)
    ROW%TFALL(5) = ROW%TFALL(3)

    !       DEAD LEAF FALL CANNOT BE > LIVE

    ROW%TFALL(0) = MIN(2.0, ROW%LEAFLF)

    !       TFALL(I,3) CANNOT BE < TFALL(I,2)

    if (ROW%TFALL(2) .gt. ROW%TFALL(3)) then
       ROW%TFALL(2) = ROW%TFALL(3)
    end if

    !       CONVERT LB/FT**3 TO TONS/FT**3

    ROW%V2T = ROW%V2T / 2000.0

  end subroutine FMVINIT_CR_SPECIES

end module FMVINIT_CR_MOD
