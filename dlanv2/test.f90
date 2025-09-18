program test_dlanv2_b_becomes_zero
    implicit none

    double precision :: a, b, c, d
    double precision :: rt1r, rt1i, rt2r, rt2i
    double precision :: cs, sn

    external dlanv2

    ! Initialize a matrix designed to hit the specific branch where an
    ! intermediate B becomes zero while C is non-zero.
    ! This matrix has a repeated real eigenvalue of 1.
    ! The transformation inside dlanv2 should result in B=0 and C!=0
    ! after the first rotation, which triggers the 'IF ( b.NE.zero )'
    ! condition to take its ELSE branch.
    a = 2.0d0
    b = -1.0d0
    c = 1.0d0
    d = 0.0d0

    print *, 'Input 2x2 Matrix (Designed to make B zero post-rotation):'
    write(*, '(2(D24.17, 2x))') a, b
    write(*, '(2(D24.17, 2x))') c, d
    print *, ''

    ! Call the dlanv2 subroutine
    call dlanv2(a, b, c, d, rt1r, rt1i, rt2r, rt2i, cs, sn)

    ! Print the results
    print *, 'Output from DLANV2:'
    print *, ''

    print *, 'Eigenvalues:'
    write(*, '(a, D24.17, a, D24.17, a)') '  Eigenvalue 1: ', rt1r, ' + ', rt1i, 'i'
    write(*, '(a, D24.17, a, D24.17, a)') '  Eigenvalue 2: ', rt2r, ' + ', rt2i, 'i'
    print *, ''

    print *, 'Schur Form (Transformed):'
    write(*, '(2(D24.17, 2x))') a, b
    write(*, '(2(D24.17, 2x))') c, d
    print *, ''

    print *, 'Rotation:'
    write(*, '(a, D24.17)') '  CS = ', cs
    write(*, '(a, D24.17)') '  SN = ', sn

end program test_dlanv2_b_becomes_zero
