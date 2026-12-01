!=====================!
!   canada/bc : log   !
!=====================!
! CANADA-BC $Id$
! External compatibility wrappers for LOG_MOD's LOG, VLM (MOD12f). They keep
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine LOG(IO,IZ,IM,DBH,HT,SH,TD,GOL,NL,VLOG,TDL,HLL,DBT,TVOL,GROS,BAR,HTRUNC)
  use LOG_MOD, only: LOG_CHECKED => LOG
  implicit none
  integer*2 :: IO
  integer*2 :: IZ
  integer*2 :: IM
  real :: DBH
  real :: HT
  real :: SH
  real :: TD
  real :: GOL
  integer*2 :: NL
  real :: VLOG(50)
  real :: TDL(50)
  real :: HLL
  real :: DBT
  real :: TVOL
  real :: GROS
  real :: BAR
  real :: HTRUNC
  call LOG_CHECKED(IO,IZ,IM,DBH,HT,SH,TD,GOL,NL,VLOG,TDL,HLL,DBT,TVOL,GROS,BAR,HTRUNC)
  return
end subroutine LOG
function VLM(HL,HU,D1,D2)
  use LOG_MOD, only: VLM_CHECKED => VLM
  implicit none
  real :: HL
  real :: HU
  real :: D1
  real :: D2
  real :: VLM
  VLM = VLM_CHECKED(HL,HU,D1,D2)
  return
end function VLM
