!=======================!
!   fire/ci : fmvinit   !
!=======================!
! FIRE-CI $Id$
! CI implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_CI. The CI
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged except
! that SP23 moved the species loop into FMVINIT_CI_SPECIES.
module FMVINIT_CI_MOD
  implicit none
  private
  public :: FMVINIT_CI, FMVINIT_CI_SPECIES

contains

  subroutine FMVINIT_CI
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

    !     SPECIES LIST FOR CENTRAL IDAHO VARIANT.

    !     1 = WESTERN WHITE PINE (WP)          PINUS MONTICOLA
    !     2 = WESTERN LARCH (WL)               LARIX OCCIDENTALIS
    !     3 = DOUGLAS-FIR (DF)                 PSEUDOTSUGA MENZIESII
    !     4 = GRAND FIR (GF)                   ABIES GRANDIS
    !     5 = WESTERN HEMLOCK (WH)             TSUGA HETEROPHYLLA
    !     6 = WESTERN REDCEDAR (RC)            THUJA PLICATA
    !     7 = LODGEPOLE PINE (LP)              PINUS CONTORTA
    !     8 = ENGLEMANN SPRUCE (ES)            PICEA ENGELMANNII
    !     9 = SUBALPINE FIR (AF)               ABIES LASIOCARPA
    !    10 = PONDEROSA PINE (PP)              PINUS PONDEROSA
    !    11 = WHITEBARK PINE (WB)              PINUS ALBICAULIS
    !    12 = PACIFIC YEW (PY)                 TAXUS BREVIFOLIA
    !    13 = QUAKING ASPEN (AS)               POPULUS TREMULOIDES
    !    14 = WESTERN JUNIPER (WJ)             JUNIPERUS OCCIDENTALIS
    !    15 = CURLLEAF MOUNTAIN-MAHOGANY (MC)  CERCOCARPUS LEDIFOLIUS
    !    16 = LIMBER PINE (LM)                 PINUS FLEXILIS
    !    17 = BLACK COTTONWOOD (CW)            POPULUS BALSAMIFERA VAR. TRICHOCARPA
    !    18 = OTHER SOFTWOODS (OS)
    !    19 = OTHER HARDWOODS (OH)

    !  SURROGATE EQUATION ASSIGNMENT:

    !  FROM THE IE VARIANT:
    !      USE 17(PY) FOR 12(PY)             (IE17 IS REALLY TT2=LM)
    !      USE 18(AS) FOR 13(AS)             (IE18 IS REALLY UT6=AS)
    !      USE 13(LM) FOR 11(WB) AND 16(LM)  (IE13 IS REALLY TT2=LM)
    !      USE 19(CO) FOR 17(CW) AND 19(OH)  (IE19 IS REALLY CR38=OH)

    !  FROM THE UT VARIANT:
    !      USE 12(WJ) FOR 14(WJ)
    !      USE 20(MC) FOR 15(MC)             (UT20 = SO30=MC, WHICH IS
    !                                                  REALLY WC39=OT)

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
          DKR(I,J) = DKR(I,1)
       end do
    end do

    !  LITTER LOSS/YR (10) AND DUFF LOSS/YR (11)

    do J = 1,4
       DKR(10,J) = 0.5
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
       call FMVINIT_CI_SPECIES(I,ROW)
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


    !  PARAMETERS FOR POST-BURN SNAG FALL RATES:

    PBSCOR = 0.0
    PBSOFT = 1.0
    PBSMAL = 0.9
    PBSIZE = 12.0
    PBTIME = 7.0

    !  THE LODGEPOLE PINE COVER TYPE METAGROUP **FMCFMD**

    OLDICT = 0

    !  DROUGHT START AND END YEARS

    IDRYB = 0
    IDRYE = 0

    !  CRITICAL % CHANGE REQUIRED TO TRIGGER ACTIVITY FUELS

    SLCRIT = 10.0

    return
  end subroutine FMVINIT_CI

  ! The species rows of FMVINIT_CI, unchanged. FMVINIT_CI stores them
  ! for its own run. SP23 fire and snag donors read them for mapped species.
  subroutine FMVINIT_CI_SPECIES(I,ROW)
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
    implicit none
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    integer :: J

    ROW%PSOFT = 0.0

    select case (I)

       !  1=WP, western white pine (NI uses PP for most WP attributes)

    case (1)
       ROW%V2T = 22.5
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9 ! NI default
       do J = 1,4
          ROW%HTX(J) = 0.4 ! 25% loss 30 yr -> 0.42
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  2=WL, western larch (NI)

    case (2)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 1.0 ! 95% down 15"/25yr -> 1.0
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  3=DF, Douglas-fir (NI)

    case (3)
       ROW%V2T = 28.1 ! north DF in Wood Handbook
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 75.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9 ! 95% down 18"/30yr -> 0.9
       do J = 1,4
          ROW%HTX(J) = 1.0 ! 50% loss 30 yr -> 1.0
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  4=GF, grand fir

    case (4)
       ROW%V2T = 21.8
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.5 ! 50% loss 20 yr -> 1.52
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  5=WH, western hemlock

    case (5)
       ROW%V2T = 26.2
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 150.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.9 ! 95% down 18"/28 yr -> 0.87
       do J = 1,4
          ROW%HTX(J) = 0.9 ! 50% loss 35 yr -> 0.87
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  6=RC, western redcedar

    case (6)
       ROW%V2T = 19.3
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 300.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.3 ! 95% down 18"/100yr -> 0.27
       do J = 1,4
          ROW%HTX(J) = 0.3 ! 25% loss 50 yr -> 0.25
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !  7=LP, lodgepole pine

    case (7)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 35.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.6 ! 95% down 15"/15yr -> 1.6
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  8=ES, Engelmann spruce
       !  special handling of FALLX(8) in **FMSNAG**

    case (8)
       ROW%V2T = 20.6
       ROW%LEAFLF = 6.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.2 ! 95% 15"/20yr -> 1.2; 24"/95yr -> 0.4
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  9=AF, subalpine fir

    case (9)
       ROW%V2T = 19.3
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 40.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.8 ! 95% 15"/30yr -> 0.8
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  10=PP, ponderosa pine (NI)

    case (10)
       ROW%V2T = 23.7
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0 ! NI default
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       ! 11=WB, whitebark pine
       ! 16=LM, limber pine

    case (11,16)
       ROW%V2T = 22.5 !w. white pine
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.41
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       ! 12=PY, Pacific yew

    case (12)
       ROW%V2T = 26.2 ! bald cypress
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 1
       ROW%LSW = .true.

       ! 13=AS, quaking aspen

    case (13)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 5.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 4.0
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       ! 14=WJ, western juniper

    case (14)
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

       ! 15=MC, curlleaf mtn-mahogany

    case (15)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(0) = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       ! 17=CW, black cottonwood
       ! 19=OH, other hardwoods

    case (17,19)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 5.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 4.0
       do J = 1,4
          ROW%HTX(J) = 0.001 ! no height loss
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       ! 18=OS, other softwoods (mountain hemlock (snag params from EC-PSF))

    case (18)
       ROW%V2T = 26.2
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 30.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 0.9 ! 95% 18"/25yr -> 0.9
       do J = 1,4
          ROW%HTX(J) = 1.5 ! 50% 20 yr -> 1.52
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

    end select

    select case (I)
       ! 14=WJ
    case (14)
       ROW%TFALL(1) = 10.0
       ROW%TFALL(2) = 15.0
       ROW%TFALL(4) = ROW%TFALL(3)
       ROW%TFALL(5) = ROW%TFALL(3)

    case default
       ROW%TFALL(1) = 5.0
       ROW%TFALL(2) = ROW%TFALL(1)
       ROW%TFALL(4) = ROW%TFALL(3)
       ROW%TFALL(5) = ROW%TFALL(3)
    end select

    !  DEAD LEAF FALL CANNOT BE > LIVE

    ROW%TFALL(0) = MIN(2.0, ROW%LEAFLF)

    !  TFALL(I,3) CANNOT BE < TFALL(I,2)

    if (ROW%TFALL(2) .gt. ROW%TFALL(3)) then
       ROW%TFALL(2) = ROW%TFALL(3)
    end if

    !  CONVERT LB/FT**3 TO TONS/FT**3

    ROW%V2T = ROW%V2T / 2000.0

  end subroutine FMVINIT_CI_SPECIES

end module FMVINIT_CI_MOD
