!======================!
!   base : workcm_mod
!======================!
! Scratch arrays shared by calibration, mortality, and stand visualization.
module WORKCM_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: IWORK1, WORK1, WORK2, WORK3
  public :: WORK1_INT

  !     THIS MODULE CONTAINS WORK ARRAYS WHICH WILL BE
  !     AVAILABLE FOR USE IN VARIOUS PARTS OF THE MODEL.
  !     THEIR USE SHOULD BE CLEARLY DOCUMENTED IN THE
  !     COMMENTS (VARIABLE DEFINITIONS SECTION).

  ! Variables
  integer :: IWORK1(MAXTRE)

  real    :: WORK1(MAXTRE),WORK2(MAXSP),WORK3(MAXTRE)

  !  VARIABLE DEFINITIONS:

  !    IWORK1 -- USED LOCALLY IN **MORTS** TO CARRY SORTED DIAMETER
  !              INDICIES FOR USE IN PROCESSING FIXMORT OPTIONS.
  !              BORROWED BY **MAIN** AND **INITRE** TO PROCESS THE
  !              CYCLEAT KEYWORD.

  !     WORK1 -- USED IN **DGDRIV**, **PRTRLS**, AND **FVSSTD** IN
  !              CALIBRATION (CYCLE 0) TO CARRY THE INPUT DIAMETER
  !              GROWTHS FOR TREES WITH MEASURED DG, AND "0" FOR
  !              TREES WITH NOMEASURED DG FOR PRINTING ON CYCLE 0
  !              TREELIST. USED IN **EVLDX** TO PROCESS THE SPMCDBH
  !              FUNCTION WHEN COVER IS BEING COMPUTED. USED IN
  !              **SVCMP1,2,3**, **SVCUTS**, AND **SVMORT** TO STORE
  !              INFORMATION ABOUT DELETED TREE RECORDS AND HOW MANY
  !              OBJECTS RELATED TO EACH TREE HAVE BEEN CUT OR KILLED.
  !              THESE ROUTINES ARE CALLED FROM **TREDEL** (**CUTS**),
  !              **MORTS**, AND **COMPRS**

  !     WORK2 -- USED IN **DGDRIV** TO PROCESS THE "MANAGED" KEYWORD

  !     WORK3 -- USED LOCALLY IN **MORTS** TO CARRY THE END OF CYCLE
  !              DIAMETERS FOR USE IN PROCESSING FIXMORT OPTIONS.

  ! SVS compression and deletion use WORK1 for integer tree indices.
  integer :: WORK1_INT(MAXTRE)
  equivalence (WORK1,WORK1_INT)
end module WORKCM_MOD
