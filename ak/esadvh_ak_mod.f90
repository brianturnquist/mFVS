!==========================================!
!   Compute advance regeneration heights   !
!==========================================!
! AK $Id$
! AK implementation of ESADVH (SP09 + MOD14), renamed ESADVH_AK. The AK
! BINDIMPL routine binds it to the dispatcher in dispatch/esadvh_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESADVH_AK_MOD
  implicit none
  private
  public :: ESADVH_AK

contains

  subroutine ESADVH_AK (I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
    use HTCALC_MOD, only: HTCALC
    implicit none

    !     CALCULATES HEIGHTS OF ADVANCE TREES CREATED BY THE
    !     ESTABLISHMENT MODEL.
    !     ALL SPECIES EXCEPT OTHER SOFTWOODS AND OTHER HARDWOODS USE
    !     ORIGINAL EQUATION TO ESTIMATE HEIGHT BASED ON TIME AND A
    !     RANDOM NUMBER.
    !     OTHER SOFTWOODS AND OTHER HARDWOODS SET TO MINIMUM HEIGHT.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ESCOM2.f90'
    include 'ESCOMN.f90'
    include 'ESHAP.f90'

    !  VARIABLE DEFINITIONS:

    ! SPECIES LIST FOR ALASKA VARIANT.

    ! Number Code  Common Name         FIA  PLANTS Scientific Name
    !   1     SF   Pacific silver fir  011  ABAM   Abies amabilis
    !   2     AF   subalpine fir       019  ABLA   Abies lasiocarpa
    !   3     YC   Alaska cedar        042  CANO9  Callitropsis nootkatensis
    !   4     TA   tamarack            071  LALA   Larix laricina
    !   5     WS   white spruce        094  PIGL   Picea glauca
    !   6     LS   Lutz�s spruce            PILU   Picea lutzii
    !   7     BE   black spruce        095  PIMA   Picea mariana
    !   8     SS   Sitka spruce        098  PISI   Picea sitchensis
    !   9     LP   lodgepole pine      108  PICO   Pinus contorta
    !  10     RC   western redcedar    242  THPL   Thuja plicata
    !  11     WH   western hemlock     263  TSHE   Tsuga heterophylla
    !  12     MH   mountain hemlock    264  TSME   Tsuga mertensiana
    !  13     OS   other softwoods     298  2TN
    !  14     AD   alder species       350  ALNUS  Alnus species
    !  15     RA   red alder           351  ALRU2  Alnus rubra
    !  16     PB   paper birch         375  BEPA   Betula papyrifera
    !  17     AB   Alaska birch        376  BENE4  Betula neoalaskana
    !  18     BA   balsam poplar       741  POBA2  Populus balsamifera
    !  19     AS   quaking aspen       746  POTR5  Populus tremuloides
    !  20     CW   black cottonwood    747  POBAT  Populus trichocarpa
    !  21     WI   willow species      920  SALIX  Salix species
    !  22     SU   Scouler�s willow    928  SASC   Salix scouleriana
    !  23     OH   other hardwoods     998  2TB

    !  AGE      -- AGE OF BEST TREE
    !    I      -- SPECIES NUMBER
    !   BB      -- INTERMEDIATE VARIABLE
    !    X      -- RANDOM NUMBER DRAW
    !  HHT      -- HEIGHT OF BEST TREE

    ! Variables
    logical :: DEBUG

    integer :: I,N,JOSTND,MODE1

    real    :: AGE,DELAY,GENTIM,HHT,TRAGE
    real    :: H,HTGR,HTMAX

    N = INT(DELAY+0.5)
    if (N.gt.2) N = 1
    DELAY = real(N)
    TRAGE = 3.0-DELAY
    AGE = 3.0-DELAY-GENTIM
    if (AGE.lt.1.0) AGE = 1.0

    !  INITALIZE VARIABLES NEEDED FOR HTCALC
    MODE1 = 1
    HTGR = 0.0
    H = 0.0
    HTMAX = 0.0

    !  CALL HTCALC TO RETRIEVE A HEIGHT BASED ON INPUT AGE AND SITE INDEX
    !  SITE INDEX IS EXTRACTED WITHIN HTCALC
    call HTCALC(MODE1,I,AGE,H,HTMAX,HTGR,JOSTND,DEBUG)
    HHT = H

    if (DEBUG)write(JOSTND,*)' IN ESADVH',' DELAY=',DELAY,' N=',N, &
         & ' TRAGE=',TRAGE,' GENTIM=',GENTIM,' AGE=',AGE,' TIME=',TIME, &
         & ' HHT=',HHT

    !  HEIGHTS TO TALL, TEMPORARY FIX 12-21-20 MC.
    !  SET HTT TO VALUE IN XMIN

    if (HHT.lt.XMIN(I))HHT = XMIN(I)
    return
  end subroutine ESADVH_AK

end module ESADVH_AK_MOD
