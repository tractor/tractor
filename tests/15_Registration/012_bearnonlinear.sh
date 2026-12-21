#@desc Checking uninitialised nonlinear registration
${TRACTOR} reg-nonlinear $TRACTOR_TEST_DATA/transform.xfmb/source $TRACTOR_TEST_DATA/transform.xfmb/target TransformName:transform EstimateOnly:true 2>&1 | grep -v NiftyReg
${TRACTOR} reg-info transform | grep -v orient | grep -v path
