#include <mruby.h>
#include <mruby/presym.h>
#include <mruby/variable.h>
#include <mruby/string.h>
#include <mruby/data.h>
#include <mruby/class.h>
#include <mruby/uart.h>

#define E_IO_ERROR mrb_exc_get_id(mrb, MRB_SYM(IOError))

#define DEFAULT_RX_BUF_SIZE 256

typedef struct {
  int unit;               /* -1 until the port has the buffer */
  mrb_uart_ringbuf *rb;
} uart_data;

static void
uart_free(mrb_state *mrb, void *ptr)
{
  uart_data *u = (uart_data*)ptr;
  /* the port pushes received bytes into the buffer until told to stop */
  if (u->unit >= 0) mrb_uart_deinit(u->unit);
  mrb_free(mrb, u->rb);
  mrb_free(mrb, u);
}

static const struct mrb_data_type uart_type = { "UART", uart_free };

static uart_data*
uart_get(mrb_state *mrb, mrb_value self)
{
  uart_data *u = (uart_data*)mrb_data_get_ptr(mrb, self, &uart_type);
  if (u == NULL || u->rb == NULL) mrb_raise(mrb, E_IO_ERROR, "UART not opened");
  return u;
}

#define uart_rxbuf(mrb, self) (uart_get(mrb, self)->rb)

#if MRB_INT_MAX < UINT32_MAX
# define U32_MAX MRB_INT_MAX
#else
# define U32_MAX ((mrb_int)UINT32_MAX)
#endif

/* the HAL takes types narrower than mrb_int */
static mrb_int
uart_in_range(mrb_state *mrb, mrb_int n, mrb_int min, mrb_int max,
              const char *name)
{
  if (n < min || max < n) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "%s out of range (%i)", name, n);
  }
  return n;
}

static int
uart_unit(mrb_state *mrb, mrb_value self)
{
  mrb_int unit = mrb_as_int(mrb, mrb_iv_get(mrb, self, MRB_IVSYM(unit_num)));
  return (int)uart_in_range(mrb, unit, 0, INT8_MAX, "unit");
}

/* pop up to len bytes into a new string */
static mrb_value
uart_pop_str(mrb_state *mrb, mrb_uart_ringbuf *rb, int len)
{
  mrb_value str = mrb_str_new(mrb, NULL, len);
  int n = mrb_uart_ringbuf_pop(rb, (uint8_t*)RSTRING_PTR(str), len);
  return mrb_str_resize(mrb, str, n);
}

/* UART#__open_rx_buffer(size) */
static mrb_value
mrb_uart_m_open_rxbuf(mrb_state *mrb, mrb_value self)
{
  mrb_int size;
  mrb_get_args(mrb, "i", &size);
  if (size <= 0) size = DEFAULT_RX_BUF_SIZE;
  /* the port may still hold a buffer already given to it */
  if (DATA_PTR(self)) mrb_raise(mrb, E_IO_ERROR, "UART already opened");
  if (size > INT32_MAX / 2 || (size & (size - 1)) != 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "rx_buffer_size must be a power of two");
  }

  uart_data *u = (uart_data*)mrb_malloc(mrb, sizeof(uart_data));
  u->unit = -1;
  u->rb = NULL;
  DATA_PTR(self) = u;
  DATA_TYPE(self) = &uart_type;
  u->rb = (mrb_uart_ringbuf*)mrb_malloc(mrb,
      sizeof(mrb_uart_ringbuf) + sizeof(uint8_t) * size);
  mrb_uart_ringbuf_init(u->rb, (int)size);
  return mrb_nil_value();
}

/* UART#__open_connection(unit_name, tx_pin, rx_pin) */
static mrb_value
mrb_uart_m_open_conn(mrb_state *mrb, mrb_value self)
{
  const char *name;
  mrb_int tx_pin, rx_pin;
  mrb_get_args(mrb, "zii", &name, &tx_pin, &rx_pin);

  int num = mrb_uart_unit_name_to_num(name);
  if (num < 0) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown UART unit: %s", name);
  }
  /* -1, as UINT32_MAX, leaves the choice to the port */
  uart_in_range(mrb, tx_pin, -1, INT8_MAX, "tx_pin");
  uart_in_range(mrb, rx_pin, -1, INT8_MAX, "rx_pin");

  uart_data *u = uart_get(mrb, self);
  if (u->unit >= 0) mrb_raise(mrb, E_IO_ERROR, "UART already opened");
  mrb_uart_status st = mrb_uart_init(num, (uint32_t)tx_pin, (uint32_t)rx_pin, u->rb);
  if (st == MRB_UART_ERROR_BUSY) {
    /* a UART object that is no longer referenced may still hold the unit */
    mrb_full_gc(mrb);
    st = mrb_uart_init(num, (uint32_t)tx_pin, (uint32_t)rx_pin, u->rb);
  }
  if (st == MRB_UART_ERROR_BUSY) {
    mrb_raisef(mrb, E_IO_ERROR, "UART unit in use: %s", name);
  }
  if (st != MRB_UART_OK) {
    mrb_raise(mrb, E_IO_ERROR, "UART init failed");
  }
  u->unit = num;
  return mrb_fixnum_value(num);
}

/* UART#__set_baudrate(baud) */
static mrb_value
mrb_uart_m_set_baudrate(mrb_state *mrb, mrb_value self)
{
  mrb_int baud;
  mrb_get_args(mrb, "i", &baud);
  uart_in_range(mrb, baud, 1, U32_MAX, "baudrate");
  uint32_t actual = mrb_uart_set_baudrate(uart_unit(mrb, self), (uint32_t)baud);
  return mrb_fixnum_value(actual);
}

/* UART#__set_format(data_bits, stop_bits, parity) */
static mrb_value
mrb_uart_m_set_format(mrb_state *mrb, mrb_value self)
{
  mrb_int data_bits, stop_bits, parity;
  mrb_get_args(mrb, "iii", &data_bits, &stop_bits, &parity);
  uart_in_range(mrb, data_bits, 5, 8, "data_bits");
  uart_in_range(mrb, stop_bits, 1, 2, "stop_bits");
  uart_in_range(mrb, parity, MRB_UART_PARITY_NONE, MRB_UART_PARITY_ODD, "parity");
  mrb_uart_set_format(uart_unit(mrb, self), (uint32_t)data_bits, (uint32_t)stop_bits, (uint8_t)parity);
  return mrb_nil_value();
}

/* UART#__set_flow_control(cts, rts) */
static mrb_value
mrb_uart_m_set_flow(mrb_state *mrb, mrb_value self)
{
  mrb_bool cts, rts;
  mrb_get_args(mrb, "bb", &cts, &rts);
  mrb_uart_set_flow_control(uart_unit(mrb, self), cts, rts);
  return mrb_nil_value();
}

/* UART#write(str) */
static mrb_value
mrb_uart_m_write(mrb_state *mrb, mrb_value self)
{
  mrb_value str;
  mrb_get_args(mrb, "S", &str);
  int unit = uart_unit(mrb, self);
  size_t len = RSTRING_LEN(str);
  mrb_uart_write(unit, (const uint8_t*)RSTRING_PTR(str), len);
  return mrb_fixnum_value(len);
}

/* UART#read(len=nil) */
static mrb_value
mrb_uart_m_read(mrb_state *mrb, mrb_value self)
{
  mrb_int len = -1;
  mrb_get_args(mrb, "|i", &len);

  mrb_uart_ringbuf *rb = uart_rxbuf(mrb, self);
  int avail = mrb_uart_ringbuf_available(rb);
  if (avail == 0) return mrb_nil_value();

  if (len >= 0) {
    if (avail < len) return mrb_nil_value();
    avail = (int)len;
  }
  return uart_pop_str(mrb, rb, avail);
}

/* UART#readpartial(maxlen) */
static mrb_value
mrb_uart_m_readpartial(mrb_state *mrb, mrb_value self)
{
  mrb_int maxlen;
  mrb_get_args(mrb, "i", &maxlen);
  if (maxlen < 0) mrb_raisef(mrb, E_ARGUMENT_ERROR, "negative length (%i)", maxlen);

  mrb_uart_ringbuf *rb = uart_rxbuf(mrb, self);
  int avail = mrb_uart_ringbuf_available(rb);
  if (avail == 0) return mrb_nil_value();
  if (avail > maxlen) avail = (int)maxlen;
  return uart_pop_str(mrb, rb, avail);
}

/* UART#bytes_available */
static mrb_value
mrb_uart_m_bytes_available(mrb_state *mrb, mrb_value self)
{
  mrb_uart_ringbuf *rb = uart_rxbuf(mrb, self);
  return mrb_fixnum_value(mrb_uart_ringbuf_available(rb));
}

/* UART#gets */
static mrb_value
mrb_uart_m_gets(mrb_state *mrb, mrb_value self)
{
  mrb_uart_ringbuf *rb = uart_rxbuf(mrb, self);
  int pos = mrb_uart_ringbuf_search(rb, (uint8_t)'\n');
  if (pos < 0) return mrb_nil_value();
  return uart_pop_str(mrb, rb, pos + 1);
}

/* UART#flush */
static mrb_value
mrb_uart_m_flush(mrb_state *mrb, mrb_value self)
{
  mrb_uart_flush(uart_unit(mrb, self));
  return self;
}

/* UART#clear_tx_buffer */
static mrb_value
mrb_uart_m_clear_tx(mrb_state *mrb, mrb_value self)
{
  mrb_uart_clear_tx(uart_unit(mrb, self));
  return self;
}

/* UART#clear_rx_buffer */
static mrb_value
mrb_uart_m_clear_rx(mrb_state *mrb, mrb_value self)
{
  mrb_uart_ringbuf *rb = uart_rxbuf(mrb, self);
  int unit = uart_unit(mrb, self);
  mrb_uart_ringbuf_clear(rb);
  mrb_uart_clear_rx(unit);
  return self;
}

/* UART#send_break(duration_ms=100) */
static mrb_value
mrb_uart_m_send_break(mrb_state *mrb, mrb_value self)
{
  mrb_int ms = 100;
  mrb_get_args(mrb, "|i", &ms);
  uart_in_range(mrb, ms, 0, U32_MAX, "duration_ms");
  mrb_uart_send_break(uart_unit(mrb, self), (uint32_t)ms);
  return self;
}

void
mrb_hw_uart_gem_init(mrb_state *mrb)
{
  struct RClass *cls = mrb_define_class_id(mrb, MRB_SYM(UART), mrb->object_class);
  MRB_SET_INSTANCE_TT(cls, MRB_TT_CDATA);

  mrb_define_method_id(mrb, cls, MRB_SYM(__open_rx_buffer), mrb_uart_m_open_rxbuf, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(__open_connection), mrb_uart_m_open_conn, MRB_ARGS_REQ(3));
  mrb_define_method_id(mrb, cls, MRB_SYM(__set_baudrate), mrb_uart_m_set_baudrate, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(__set_format), mrb_uart_m_set_format, MRB_ARGS_REQ(3));
  mrb_define_method_id(mrb, cls, MRB_SYM(__set_flow_control), mrb_uart_m_set_flow, MRB_ARGS_REQ(2));
  mrb_define_method_id(mrb, cls, MRB_SYM(write), mrb_uart_m_write, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(read), mrb_uart_m_read, MRB_ARGS_OPT(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(readpartial), mrb_uart_m_readpartial, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(bytes_available), mrb_uart_m_bytes_available, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, cls, MRB_SYM(gets), mrb_uart_m_gets, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, cls, MRB_SYM(flush), mrb_uart_m_flush, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, cls, MRB_SYM(clear_tx_buffer), mrb_uart_m_clear_tx, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, cls, MRB_SYM(clear_rx_buffer), mrb_uart_m_clear_rx, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, cls, MRB_SYM(send_break), mrb_uart_m_send_break, MRB_ARGS_OPT(1));
}

void
mrb_hw_uart_gem_final(mrb_state *mrb)
{
}
