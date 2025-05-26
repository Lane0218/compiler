#include "ir/IROptimizer.h"
#include "utils/Debug.h"

namespace IR
{

IROptimizer::IROptimizer()
    : statisticsEnabled(false)
{
    DEBUG_DEBUG("IROptimizer created");
}

} // namespace IR
