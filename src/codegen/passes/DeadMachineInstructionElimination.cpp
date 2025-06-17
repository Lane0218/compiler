#include "mir/passes/DeadMachineInstructionElimination.h"
#include "utils/Debug.h"

namespace MIR {

bool DeadMachineInstructionElimination::runOnFunction(MachineFunction *func) {
    Utils::Debug::info("运行DeadMachineInstructionElimination pass");
    // 简单的实现，实际上不进行任何消除
    return false;
}

} // namespace MIR 