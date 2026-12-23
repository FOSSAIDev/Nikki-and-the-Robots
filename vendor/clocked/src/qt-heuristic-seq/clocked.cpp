

#include <chrono>
#include <thread>

extern "C" void qtUSleep(int microSeconds) {
    if (microSeconds > 0) {
        std::this_thread::sleep_for(std::chrono::microseconds(microSeconds));
    }
}
