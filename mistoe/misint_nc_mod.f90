!=======================!
!   mistoe : misintnc   !
!=======================!
! MISTOE $Id$
! NC implementation of MISINT (SP08 + MOD14), renamed MISINT_NC. The NC
! BINDIMPL routine binds it to the dispatcher in dispatch/exmist_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module MISINT_NC_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NC
  implicit none
  private
  public :: MISINT_NC

contains

  subroutine MISINT_NC

    !  Purpose:
    !     Mistletoe parameter initialization routine. This routine is
    !  variant dependent and sets the variant dependent variables for other
    !  mistletoe routines. This is the Klamath Mountains (Northern
    !  California) version.

    !  Call list definitions:

    !  Local variable definitions:
    !     DEBUG:  Logical flag to turn debug on and off.
    !     AFIT:   Array of MISFIT data.
    !     ACSP:   Array of CSPARR data.
    !     ADGP:   Array of DGPMDR data.
    !     APMC:   Array of PMCSP data.

    !  Common block variables and parameters:
    !     CSPARR: From MISCOM; 2-char. representations of all species.
    !     DGPDMR: From MISCOM; diameter growth potentials based on species
    !                and DMR (0-6).
    !     ICYC:   From CONTRL; cycle index number.
    !     JOSTND: From CONTRL; logical unit number for stand output.
    !     MISFIT: From MISCOM; tells which species are affected by DM.
    !     PMCSP:  From MISCOM; percent mortality coefficients by species.

    !  Revisions:
    !  21-APR-2009 Lance R. David (FMSC)
    !    Change speceis codes OC to OS, M to MA.
    !  12-JUL-2011 Lance R. David (FMSC)
    !    Added arrays for height growth impacts.
    !    Impact values must be supplied by MistHMod keyword.

    use VARCFG_MOD, only: CFG_MAXSP
    use DBCHK_MOD, only: DBCHK
    use MISCOM_MOD, only: CSPARR, MISFIT, DGPDMR, HGPDMR, PMCSP
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !.... Parameter statements.

    !.... Parameter include files.

    ! Common blocks
    include 'PRGPRM.f90'

    !.... Common include files.


    !.... Variable declarations.

    ! Variables
    logical :: DEBUG
    real    :: ADGP(MAXSP,7),AHGP(MAXSP,7),APMC(MAXSP,3)
    character(len=2) :: ACSP(MAXSP)
    integer :: I,J,AFIT(MAXSP)

    !.... Data statements.

    !.... Species character representations

    data (ACSP(I),I = 1,MAXSP_TABLE)&
         &/'OS','SP','DF','WF','MA','IC','BO','TO','RF','PP','OH', 'RW'/

    !.... Species affected by mistletoe

    data (AFIT(I),I = 1,MAXSP_TABLE)&
         &/  0,   1,   1,   1,   0,   0,   0,   0,   1,   1,   0,   0/

    !.... Diameter growth rates

    data ((ADGP(I,J),J = 1,7),I = 1,MAXSP_TABLE)&
         &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,.94,.80,.59,&
         &1.0,.98,.97,.85,.80,.52,.44,&
         &1.0,1.0,1.0,.98,.95,.70,.50,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,.98,.95,.70,.50,&
         &1.0,1.0,1.0,.98,.86,.73,.50,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0/

    !.... Height growth potential rates
    !....
    !.... Using Douglas-fir height growth impact values described in:
    !....
    !.... Marshall, Katy 2007. Permanent plots for measuring spread and
    !.... impact of Douglas-fir dwarf mistletoe in the Southern Oregon
    !.... Cascades, Pacific Northwest Region: Results of the ten year
    !.... remeasurement. USDA Forest Service, Pacific Northwest Region,
    !.... Southwest Oregon Forest Insect and Disease Service Center,
    !.... Central Point, Oregon. SWOFIDSC-07-04. 34 pp.
    !....
    !.... Default values for DF in this table would be:
    !.... &   1.0,1.0,1.0,.95,.65,.50,.10,
    !.... So that impacts are not unknowingly applied to projections,
    !.... the values must be supplied with the MistHMod keyword.
    !.... when appropriat default values are developed, they will be
    !.... set here.

    data ((AHGP(I,J),J = 1,7),I = 1,MAXSP_TABLE)&
         &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0/

    !.... Mortality coefficients

    data ((APMC(I,J),J = 1,3),I = 1,MAXSP_TABLE)&
         &/0.0,0.0,0.0,&
         &0.00112,0.02170,-0.00171,&
         &0.01319,-0.01627,0.00822,&
         &0.0,0.00159,0.00508,&
         &0.0,0.0,0.0,&
         &0.0,0.0,0.0,&
         &0.0,0.0,0.0,&
         &0.0,0.0,0.0,&
         &0.0,0.00159,0.00508,&
         &0.00681,-0.00580,0.00935,&
         &0.0,0.0,0.0,&
         &0.0,0.0,0.0/

    !.... Check for debug.

    call DBCHK(DEBUG,'MISINT',6,ICYC)

    if (DEBUG) write(JOSTND,10)ICYC
    10 format(' Begin/end MISINTNC: Cycle = ',I5)

    !.... Mistletoe model initializations.

    do I = 1,CFG_MAXSP
       MISFIT(I) = AFIT(I)
       CSPARR(I) = ACSP(I)
       do J = 1,7
          DGPDMR(I,J) = ADGP(I,J)
          HGPDMR(I,J) = AHGP(I,J)
          100 continue
       end do
       do J = 1,3
          PMCSP(I,J) = APMC(I,J)
          150 continue
       end do
       200 continue
    end do

    return
  end subroutine MISINT_NC

end module MISINT_NC_MOD
