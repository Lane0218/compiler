#include "ir/IR.h"
class IR2MIRLowering {
public:
    MachineFunction* lowerFunction(Function* irFunc);
};
