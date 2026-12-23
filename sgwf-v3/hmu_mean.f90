!-----------------------------------------------------------------------------
!
! hydromorphological unit mean
!
! The subroutine calculates the mean of metereological variables for each
! hydromofological unit
!
!-----------------------------------------------------------------------------
subroutine hmu_mean

use iso_fortran_env
use sgwf_mod

implicit none 

integer(int64) :: id_gu

do cnt_nd=1,n_node
    node(cnt_nd)%var=0  
end do
do cnt_lk=1,n_link
    link(cnt_lk)%var=0
end do

do cnt_el=1,n_pt
    select case(tw_pt(cnt_el)%id_gu)
        case (:-1)   ! tw_pt(cnt_el)%id_gu < 0 
            id_gu=tw_pt(cnt_el)%id_gu*(-1)
            link(id_gu)%var=link(id_gu)%var+tw_pt(cnt_el)%var
        case (1:)   ! tw_pt(cnt_el)%id_gu > 0
            node(tw_pt(cnt_el)%id_gu)%var=node(tw_pt(cnt_el)%id_gu)%var+tw_pt(cnt_el)%var
        case default
    end select
end do

do cnt_nd=1,n_node
    node(cnt_nd)%p(k)=node(cnt_nd)%var/node(cnt_nd)%A(node(cnt_nd)%dim_dac)/(delta_x*delta_y)
!!! INSERIRE UN WRITE QUI PER CAPIRE PERCHè LA pioggia e anche le altre variabili sono 0. 
!!! La temperatura è sempre > 0.
end do
do cnt_lk=1,n_link
    link(cnt_lk)%p(k)=link(cnt_lk)%var/link(cnt_lk)%A(link(cnt_lk)%dim_dac)/(delta_x*delta_y)
end do



end subroutine hmu_mean
