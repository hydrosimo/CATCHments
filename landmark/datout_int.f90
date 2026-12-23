!-----------------------------------------------------------------------------
!
! DATOUT
!
! The program write  *.DAT files in intrger format
!
!-----------------------------------------------------------------------------

subroutine datout_int 

use pnt_net

implicit none

! integer (kind=ISP) :: cnt_qoi,ir,ic
integer (kind=ISP) :: ir,ic,cnt_el
integer (kind=ISP), dimension(:,:), allocatable :: idtm
character(len=24) :: fstr

!allocate(mat_id(N*2-1,M*2-1)) ! double DTM resolution

allocate (idtm(N,M))

do ir=1,N   ! righe
    do ic=1,M   ! colonne
        ! if (associated(mat_id(ir*2-1,ic*2-1)%id_pnt)) then
        !    rdtm(ir,ic)=dr_pt(mat_id(ir,ic)%id_pnt)%dpl
        ! else
           idtm(ir,ic)=int(nodata)
        !end if
    end do
end do

do cnt_el=1,n_drpt 
    ir=dr_pt(cnt_el)%i
    ic=dr_pt(cnt_el)%j
    idtm(ir,ic)=dr_pt(cnt_el)%A_in
end do


! open(80,file='dpl.asc',status='unknown')
! open(80,file='A_in_fill.dat',status='unknown')
! open(80,file='A_in_fill.asc',status='unknown')

if (al ==  0_ISP) then
    open(80,file='A_in_A.asc',status='unknown')
 else
    open(80,file='A_in_L.asc',status='unknown')
 end if

write(fstr,'(i10)') M
fstr='('//trim(adjustl(fstr))//'i10'//')'


write(80,"(a,8x,i5)") 'ncols',M
write(80,"(a,9x,i5)") 'nrows',N
write(80,"(a,1x,f20.8)") 'xllcorner',xllcorner
write(80,"(a,1x,f20.8)") 'yllcorner',yllcorner
write(80,"(a,8x,f6.2)") 'cellsize',delta_x
write(80,"(a,4x,i5)") 'NODATA_value',-9999 


!do j=M,1,-1
do ir=1,N
    write(80,fstr) (idtm(ir,ic),ic=1,M)
end do

! open(80,file='dr_pt.dat',status='unknown')

! do cnt_qoi=1,n_drpt    
!     write(80,'(i6,1x,i6,1x,i6,1x,f6.2,1x,i6,1x,f10.2,1x,f10.2,1x,i6,1x,i6)') dr_pt(cnt_qoi)%i, &
!         dr_pt(cnt_qoi)%j, dr_pt(cnt_qoi)%id_pnt, dr_pt(cnt_qoi)%Z, dr_pt(cnt_qoi)%fldir, & 
!         dr_pt(cnt_qoi)%upl, dr_pt(cnt_qoi)%dpl, dr_pt(cnt_qoi)%id_ch, dr_pt(cnt_qoi)%id_endo
! end do




end subroutine datout_int
