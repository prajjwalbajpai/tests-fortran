program test_dlasq2
    implicit none

    external dlasq2

    integer, parameter :: n = 5
    double precision :: z(28)
    integer :: info
    integer :: i

    ! Test data
    z = (/ &
		25.0d0, 4.0d0, 16.0d0, 3.0d0, &
		9.0d0, 2.0d0,  4.0d0, 1.0d0, &
		1.0d0, 0.0d0,  0.0d0, 0.0d0, &
		0.0d0, 0.0d0,  0.0d0, 0.0d0, &
		0.0d0, 0.0d0,  0.0d0, 0.0d0, &
		0.0d0, 0.0d0,  0.0d0, 0.0d0, &
		0.0d0, 0.0d0,  0.0d0, 0.0d0 /)


    print *, 'Z before DLASQ2:'
    do i = 1, 28
        write(*,'(ES25.17E3)') z(i)
    end do

    call dlasq2( n, z, info )

    print *
    print *, 'INFO = ', info

    print *
    print *, 'Z after DLASQ2:'
    do i = 1, 28
        write(*,'(ES25.17E3)') z(i)
    end do

end program test_dlasq2