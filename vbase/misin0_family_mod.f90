!=====================================!
!   Initialize mistletoe parameters   !
!=====================================!
! BC also initializes its spatial spread model and biological control agents.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG04c).
!   MISIN0_BC  canada/newmist/misin0.f  BC
!   MISIN0_MISTOE  mistoe/misin0.f  AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
module MISIN0_FAMILY_MOD
  implicit none
  private
  public :: MISIN0_FAMILY

contains

  subroutine MISIN0_FAMILY

    !  Purpose:
    !     Mistletoe parameter initialization routine. This routine is
    !  variant independent and sets the variant independent variables for
    !  other mistletoe routines.

    !  Call list definitions:

    !  Local variable definitions:
    !     DEBUG:  Logical flag to turn debug on and off.

    !  Common block variables and parameters:
    !     DMMMLT: From MISCOM; DM mortality multiplier.
    !     DMMTPA: From MISCOM; array containing TPA mortality from DM.
    !     FSTMIS: From MISCOM; log. for printing DM summary output tables.
    !     FSTTBL: From MISCOM; log. for printing DM detail output tables.
    !     ICYC:   From CONTRL; cycle index number.
    !     IMIST:  From MISCOM; array containing current tree DMR.
    !     JOSTND: From CONTRL; logical unit number for stand output.
    !     JRAN:   From MISCOM; seed for DM random number generator.
    !     MAXCYC: From PRGPRM; maximum # cycles.
    !     MAXSP:  From PRGPRM; maximum # species.
    !     MAXTRE: From PRGPRM; maximum # tree records.
    !     MISCYC: From MISCOM; logical array used in MISDGF and MISHGF.
    !     MISFLG: From MISCOM; logical flag for turning mistletoe on/off.
    !     PRFMST: From MISCOM; species removal preference due to DM array.
    !     PRTMIS: From MISCOM; log. flag for turning DM printing on/off.
    !     USEMRT: From MISCOM; true if using this model's mortality calcs.
    !     YNGMLT: From MISCOM; DM spread probability(-) multplier.
    !     YPLMLT: From MISCOM; DM spread probability(+) multplier.

    !  Revision History :
    !     03/01/95 - Lance R. David (MAG)
    !                Initialization of real variable array DMGMLT (size
    !                MAXSP) to 1.0 removed due to change MISTGMOD keyword.
    !                DMGMLT: From MISCOM; DM diameter growth multiplier.
    !     12/05/01 - Lance R. David (FHTET)
    !                Initialization of DMRMIN that use to be in MISINTxx.f
    !     01/07/04 - Lance R. David (FHTET)
    !                Initialization of IDMSOUT and set default printing of
    !                Dwarf Mistletoe summaries 1 and 2.
    !     03/14/05 - Lance R. David (FHTET)
    !                Removed calls to GETID for assignment of report ID Number.
    !                Assignment now made at time of header writing in MISPRT.
    !     04/21/09 - Lance R. David (FMSC)
    !                Added initialization of varibles IMOUT_. (thanks to
    !                Don Robinson)
    !     04/01/11 - Lance R. David (FMSC)
    !                Added dimension of MISCYC array.

    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTRE, CFG_VARIANTCD
    use DMINITBC_MOD, only: DMINIT
    use DMCOM_MOD, only: ACTIVE, MAXBC, BC
    use MISCOM_MOD, only: FSTMIS, FSTTBL, MISFLG, PRTMIS, USEMRT, MISCYC, IMOUT1, IMOUT2, &
         &IMOUT3, IMOUT4, JRAN, IDMSOUT, IMIST, DMRMIN, DMMMLT, DMMTPA, PRFMST, YNGMLT, YPLMLT
    implicit none

    !.... Parameter statements.

    !.... Parameter include files.

    ! Common blocks
    include 'PRGPRM.f90'

    !.... Common include files.


    !.... Variable declarations.

    ! Variables
    integer :: I,J

    !.... No check for debug.
    !.... This routine is called before any keywords are processed.
    !.... So, no call to DBCHK would work.

    !.... Mistletoe model initializations.

    ! Reset the report threshold in inches before reading this stand's keywords.
    DMRMIN = 1.0
    PRTMIS = .false.
    FSTMIS = .true.
    FSTTBL = .true.
    MISFLG = .true.
    USEMRT = .true.
    JRAN = 123231

    do 20, I = 1,MAXCYC
    MISCYC(1,I) = .false.
    MISCYC(2,I) = .false.
    20 continue

    do 30, I = 1,CFG_MAXSP
    do 25, J = 1,6
    PRFMST(I,J) = 0.0
    25 continue
    YNGMLT(I) = 1.0
    YPLMLT(I) = 1.0
    DMMMLT(I) = 1.0
    30 continue

    do I = 1,CFG_MAXTRE
       IMIST(I) = 0
       DMMTPA(I) = 0.0
       50 continue
    end do

    do I = 1,4
       IDMSOUT(I) = 0
    end do

    IMOUT1 = 0
    IMOUT2 = 0
    IMOUT3 = 0
    IMOUT4 = 0

    if (CFG_VARIANTCD.eq.'BC') then

       !.... Initialize the biological control agents.

       do I = 1,MAXBC
          BC(I)%Spp = 0
          do J = 1,ACTIVE
             BC(I)%Mort(J) = 0.0
             BC(I)%Suprs(J) = 0.0
             BC(I)%Yr(J) = 0.0
             BC(I)%HfLf(J) = 0.0
          end do
       end do

       !.... Initialize the spatial model, including NEWMOD.

       call DMINIT
    end if

    !.... Common return.

    return
  end subroutine MISIN0_FAMILY

end module MISIN0_FAMILY_MOD
