program test_dlasq2
    implicit none

    external dlasq2

    integer, parameter :: n = 4
    double precision :: z(4*n)
    integer :: info
    integer :: i

    ! Test data
    z = (/ &
        100.0d0, 4.0d0, 81.0d0, 3.0d0, &
         64.0d0, 2.5d0, 49.0d0, 2.0d0, &
         36.0d0, 1.5d0, 25.0d0, 1.0d0, &
         16.0d0, 0.5d0,  9.0d0, 0.0d0 /)

    print *, 'Z before DLASQ2:'
    do i = 1, 4*n
        write(*,'(ES25.17E3)') z(i)
    end do

    call dlasq2( n, z, info )

    print *
    print *, 'INFO = ', info

    print *
    print *, 'Z after DLASQ2:'
    do i = 1, 4*n
        write(*,'(ES25.17E3)') z(i)
    end do

end program test_dlasq2