#include <stdbool.h>
#include "hardware/gpio.h"
#include <mruby/gpio.h>

/* The pico-sdk gpio functions index the bank registers by pin unchecked
   in release builds.  Only mrb_gpio_init() can report a bad pin, so the
   other functions ignore one past the bank, and it reads as low. */
#define PIN_CHECK(pin) if ((pin) >= NUM_BANK0_GPIOS) return

int
mrb_gpio_init(uint8_t pin)
{
  PIN_CHECK(pin) -1;
  gpio_init(pin);
  return 0;
}

void
mrb_gpio_set_dir(uint8_t pin, uint8_t flags)
{
  PIN_CHECK(pin);
  if (flags & MRB_GPIO_IN) {
    gpio_set_dir(pin, false);
  }
  else if (flags & MRB_GPIO_OUT) {
    gpio_set_dir(pin, true);
  }
  /* HIGH_Z: not yet implemented */
}

void
mrb_gpio_pull_up(uint8_t pin)
{
  PIN_CHECK(pin);
  gpio_pull_up(pin);
}

void
mrb_gpio_pull_down(uint8_t pin)
{
  PIN_CHECK(pin);
  gpio_pull_down(pin);
}

void
mrb_gpio_open_drain(uint8_t pin)
{
  /* not yet implemented */
}

int
mrb_gpio_read(uint8_t pin)
{
  PIN_CHECK(pin) 0;
  return gpio_get(pin);
}

void
mrb_gpio_write(uint8_t pin, uint8_t val)
{
  PIN_CHECK(pin);
  gpio_put(pin, val == 1);
}
