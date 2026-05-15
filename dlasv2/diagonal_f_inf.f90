program test_dlasv2
	use, intrinsic :: ieee_arithmetic
	implicit none

	! Inputs
	double precision :: F, G, H

	! Outputs
	double precision :: SSMIN, SSMAX
	double precision :: SNR, CSR, SNL, CSL

	! External LAPACK routine
	external dlasv2

	F = ieee_value(0.0d0, ieee_positive_inf)
	G = 2.0d0
	H = 1.0d0

	! Call LAPACK routine
	call dlasv2(F, G, H, SSMIN, SSMAX, SNR, CSR, SNL, CSL)

	print '(ES24.16)', SSMIN
	print '(ES24.16)', SSMAX
	print '(ES24.16)', SNR
	print '(ES24.16)', CSR
	print '(ES24.16)', SNL
	print '(ES24.16)', CSL

end program test_dlasv2