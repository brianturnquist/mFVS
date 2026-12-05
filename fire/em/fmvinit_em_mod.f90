!=======================!
!   fire/em : fmvinit   !
!=======================!
! FIRE-EM $Id$
! EM implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged except
! that SP23 moved the species loop into FMVINIT_EM_SPECIES.
module FMVINIT_EM_MOD
  implicit none
  private
  public :: FMVINIT_EM, FMVINIT_EM_SPECIES

contains

  subroutine FMVINIT_EM
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW, LOAD_FIRE_SPECIES_ROW, STORE_FIRE_SPECIES_ROW
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: DKR, HTR1, HTR2, HTXSFT, LIMBRK, LVWEST, OLDICT, NZERO, PBSCOR, &
         &PBSOFT, PBSIZE, PBSMAL, PBTIME, PRDUFF, SNPRCL, TODUFF
    use FMFCOM_MOD, only: CANCLS, CORFAC, IDRYB, IDRYE, LOWDBH, POTEMP, PREWND, SLCRIT
    implicit none

    !  Purpose:
    !  Initialize variant-specific variables for the Fire Model
    !  Called from: FMINIT

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !  VARIABLE DECLARATIONS

    ! Variables
    integer :: I,J
    type(FIRE_SPECIES_ROW) :: ROW

    !  SPECIES ORDER:
    !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
    !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
    !  17=PB, 18=OS, 19=OH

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

    !     NEW DECAY RATES (ADDED 2/97) BASED ON VALUES FROM ABBOTT AND
    !     CROSSLEY, ECOLOGY 1982. THESE ARE SIZE CLASS DEPENDENT, BUT
    !     DO NOT HAVE DIFFERENT DECAY RATES FOR DIFFERENT SPECIES.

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
       DKR(10,J) = .5
       DKR(11,J) = .002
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

    NZERO = 0.01
    LIMBRK = 0.01
    HTXSFT = 2.0
    HTR1 = 0.0228
    HTR2 = 0.01
    do I = 1,CFG_MAXSP
       ROW = LOAD_FIRE_SPECIES_ROW(I)
       call FMVINIT_EM_SPECIES(I,ROW)
       call STORE_FIRE_SPECIES_ROW(I,ROW)
    end do

    !  ** SPECIES-LEVEL VARIABLE ASSIGNMENT **

    !  V2T() - UNITS ARE LB/CUFT BY SPECIES FROM 'WOOD HANDBOOK' USDA
    !  FOREST PRODUCTS AG. HANDBOOK 72.  1974. DENSITY OF PINYON, JUNIPER,
    !  GAMBEL FROM CHOJNACKY 1992.

    !  FOR THE ORIGINAL 8 SPECIES 1-3, 7-10, AND 18, DATA IS
    !  FROM JIM BROWN. 1977. HANDBOOK FOR PREDICTING SLASH WEIGHTS OF
    !  WESTERN CONIFERS.

    !  [TO CONVERT G/CM**3 TO LB/FT**3, MULTIPLY 'X' G/CM**3 * 62.372]

    !  LEAFLF() - LIFETIME (YRS) OF LEAVES/NEEDLES

    !  TFALL() - TIME TO FALL FOR DEAD CROWN COMPONENTS. THIS VARIABLE
    !  IS NOT UNDER USER-CONTROL BUT MIGHT BE SOMEDAY.
    !  TFALL INDEXING USES CROWNW() DIMENSIONS, I.E.

    !  0 :  FOLIAGE
    !  1 : <0.25"
    !  2 :  0.25" -   1"
    !  3 :  1"    -   3"
    !  4 :  3"    -   6"
    !  5 :  6"    -  12"

    !  NOTE: IF ANY TFALL VALUE IS GT 25, YOU SHOULD RE-DIM TFMAX IN FMPARM.

    !  ALLDWN() - YEARS DEAD AT WHICH ALL SNAGS WILL BE FALLEN
    !  DECAYX() - DECAY RATE MULTIPLIER       (PP = 1.0)
    !  FALLX()  - FALL RATE MULTIPLIER        (PP = 1.0)
    !  HTX()    - HEIGHT-LOSS RATE MULTIPLIER (PP = 1.0)

    !  ** NOTE THAT SNAG RATE PARAMETERS ARE ALL RELATIVE TO PP **
    !     DEFAULT SNAG RATE PARAMETERS ARE SET RELATIVE TO THE VALUES FOR
    !     PP (SPECIES 10), WHICH WAS ORIGINALLY IN THE 'MEDIUM' SPECIES
    !     GROUP. ALLDWN & DECAYX VALUES:
    !     OTHER SOFTWOODS = PP
    !     WHITE BARK PINE, WESTERN LARCH, DOUGLAS-FIR = 1.1 * PP
    !     LODGEPOLE PINE, ENGELMANN SPRUCE, SUBALPINE FIR = 0.9 * PP

    !  DKRCLS() - DECAY RATE CLASS 1 (V.SLOW) TO 4 (FAST). MODEL USERS
    !  CAN USE THE FUELDCAY KEYWORD TO REASSIGN RATES WITHIN THE 4
    !  CLASSES, AND THE FUELPOOL KEYWORD TO REASSIGN CLASS

    !  LOG MINERALIZATION RATES, BASED ON HARMON ET AL. (DATE?)
    !  ADV. ECOL. RES. 15. THERE ARE FOUR DEFAULT RATES, AND EACH OF
    !  THOSE SPECIES TAKES ONE OF THE FOUR RATES. THE ABSOLUTE RATES
    !  ARE ALSO MAPPED DIRECTLY ONTO EACH OF THE 1-6 SIZE CATEGORIES.
    !  THIS IS MORE COMPLICATED THAN NECESSARY, BUT ALLOWS SIZE-DEPENDENT
    !  RATES TO BE ADDED EASILY.


    !     PARAMETERS FOR POST-BURN SNAG FALL RATES:

    PBSCOR = 0.0
    PBSOFT = 1.0
    PBSMAL = 0.9
    PBSIZE = 10.0
    PBTIME = 7.0

    !     THE LODGEPOLE PINE COVER TYPE METAGROUP (NOT USED IN EM-FFE)

    OLDICT = 0

    !     DROUGHT START AND END YEARS

    IDRYB = 0
    IDRYE = 0

    !     CRITICAL % CHANGE REQUIRED TO TRIGGER ACTIVITY FUELS

    SLCRIT = 10.0

    return
  end subroutine FMVINIT_EM

  ! The species rows of FMVINIT_EM, unchanged. FMVINIT_EM stores them
  ! for its own run. SP23 fire and snag donors read them for mapped species.
  subroutine FMVINIT_EM_SPECIES(I,ROW)
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
    implicit none
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    integer :: J

    ROW%PSOFT = 0.0

    select case (I)

       !  WHITEBARK PINE

    case (1)
       ROW%V2T = 22.5 ! uses IE white pine
       ROW%LEAFLF = 7.0 ! uses EM subalpine fir
       ROW%TFALL(3) = 15.0 ! uses IE white pine
       ROW%ALLDWN = 110.0 ! uses IE white pine
       ROW%DECAYX = 1.1 ! uses IE white pine
       ROW%FALLX = 0.9 ! uses IE white pine
       do J = 1,4
          ROW%HTX(J) = 0.9 ! uses IE white pine
       end do
       ROW%DKRCLS = 4 ! uses IE white pine
       ROW%LSW = .true. ! uses IE white pine

       !  WESTERN LARCH (USES SIMILARITY TO PP FOR SOME WL ATTRIBUTES)

    case (2)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  DOUGLAS-FIR

    case (3)
       ROW%V2T = 28.1 ! use DF north; Wood Handbook
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  LIMBER PINE -- USE IE LIMBER PINE

    case (4)
       ROW%V2T = 22.5 !w. white pine
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  SUBALPINE LARCH -- USE IE SUBALPINE LARCH

    case (5)
       ROW%V2T = 19.3 !subalpine fir
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  ROCKY MOUNTAIN JUNIPER -- USE IE ROCKY MTN JUNIPER

    case (6)
       ROW%V2T = 34.9
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !  LODGEPOLE PINE

    case (7)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  ENGELMANN SPRUCE

    case (8)
       ROW%V2T = 20.6
       ROW%LEAFLF = 6.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  SUBALPINE FIR

    case (9)
       ROW%V2T = 19.3
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  PONDEROSA PINE

    case (10)
       ROW%V2T = 23.7
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  GREEN ASH -- USE IE COTTONWOOD

    case (11)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  QUAKING ASPEN -- USE IE QUAKING ASPEN

    case (12)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  BLACK COTTONWOOD -- USE IE COTTONWOOD

    case (13)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  BALSAM POPLAR -- USE IE COTTONWOOD

    case (14)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  PLAINS COTTONWOOD -- USE IE COTTONWOOD

    case (15)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  NARROWLEAF COTTONWOOD -- USE IE COTTONWOOD

    case (16)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  PAPER BIRCH -- USE IE PAPER BIRCH

    case (17)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  OTHER SOFTWOODS

    case (18)
       ROW%V2T = 34.9
       ROW%LEAFLF = 4.0 ! other softwoods (juniper)
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !  OTHER HARDWOODS -- USE IE COTTONWOOD

    case (19)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

    end select

    ROW%TFALL(1) = 5.0
    ROW%TFALL(2) = ROW%TFALL(1)
    ROW%TFALL(4) = ROW%TFALL(3)
    ROW%TFALL(5) = ROW%TFALL(3)

    !  DEAD LEAF FALL CANNOT BE > LIVE

    ROW%TFALL(0) = MIN(2.0, ROW%LEAFLF)

    !  TFALL(I,3) CANNOT BE < TFALL(I,2)

    if (ROW%TFALL(2) .gt. ROW%TFALL(3)) then
       ROW%TFALL(2) = ROW%TFALL(3)
    end if

    !  CONVERT LB/FT**3 TO TONS/FT**3

    ROW%V2T = ROW%V2T / 2000.0

  end subroutine FMVINIT_EM_SPECIES

end module FMVINIT_EM_MOD
