# Opt-in HFI Saturation and saturated flux observer, including both
# on-board calibrations. VESC Tool finds them by their status reply to COMM_HFI_SAT.
CSRC += motor/hfi_saturation.c motor/hfi_foc.c motor/foc_flux.c
# The BLDC and DC drive is built only for controllers that can select it.
CSRC := $(filter-out motor/mcpwm.c,$(CSRC)) motor/mcpwm_optional.c
CSRC += motor/hfi_calibration.c motor/foc_calibration.c motor/foc_flux_calibration.c
USE_OPT += -DFOC_FLUX_OBSERVER -DHFI_SAT_FOC
HFI_MATH_OBJS = foc_flux.o hfi_saturation.o hfi_foc.o \
	hfi_calibration.o foc_calibration.o foc_flux_calibration.o

# The estimator is tuned and tested without fused multiply-add.
$(addprefix $(BUILDDIR)/obj/,$(HFI_MATH_OBJS)): COPT += -ffp-contract=off

# Keep LispBM at the upstream settings, including function alignment.
# Use section anchors for the other C objects to share address loads.
HFI_LISP_OBJS = $(notdir $(LISPBMSRC:.c=.o))
HFI_FAST_OBJS = mcpwm_foc.o foc_math.o mc_interface.o foc_flux.o hfi_foc.o \
	irq_handlers.o stm32_dma.o ledpwm.o timer.o enc_abi.o enc_sincos.o
HFI_SIZE_OBJS = $(filter-out $(HFI_FAST_OBJS) $(HFI_LISP_OBJS),$(notdir $(CSRC:.c=.o)))
# The estimator opts individual hot functions back into -O2.
$(BUILDDIR)/obj/hfi_saturation.o: COPT += -fno-reorder-blocks
$(addprefix $(BUILDDIR)/obj/,$(HFI_FAST_OBJS)): COPT += -fno-data-sections
$(addprefix $(BUILDDIR)/obj/,$(HFI_SIZE_OBJS)): COPT += -Os -fno-align-functions -freorder-blocks-algorithm=stc -fno-data-sections \
	-fno-if-conversion -fno-move-loop-invariants -fno-tree-dominator-opts -fno-schedule-insns2
# Legacy HFI needs only the fundamental sine and cosine tables.
$(BUILDDIR)/obj/utils_math.o: COPT += -fdata-sections
# A controller without USB drops the buffers and the thread of its serial port.
$(addprefix $(BUILDDIR)/obj/,comm_usb.o comm_usb_serial.o): COPT += -fdata-sections
ifneq ($(USE_LDOPT),)
USE_LDOPT := $(USE_LDOPT),--sort-section=alignment
else
USE_LDOPT := --sort-section=alignment
endif

# Keep shared paths together and avoid duplicating branch tails.
$(BUILDDIR)/obj/mcpwm_foc.o: COPT += -fno-reorder-blocks
