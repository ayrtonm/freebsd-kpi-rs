#include <sys/param.h>
#include <sys/conf.h>
#include <sys/kernel.h>
#include <sys/module.h>

int cmd_runner_modevent(module_t mod, int type, void *data);

DEV_MODULE(cmd_runner, cmd_runner_modevent, NULL);
