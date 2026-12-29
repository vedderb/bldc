# Motors

* `motors.csv` has the values of each motor per phase, with the inductances at zero current, and the
  conditions of the tests: current limit in A peak, supply in V and `foc_f_zv`. A motor with a `map` can be a
  rewind of it, with `turns` times its turns. The units are mΩ, µH, mWb and kg cm².
* `magnetics.csv` has the saturation, the slotting and the eddy currents of the motors without a map.
  [motor.c](../motor.c) has the equation. A motor without a row is linear.
* The maps are the magnetic energy over both flux axes and the rotor angle, from a field solution or from
  measured currents. `map_header_t` in [motor.c](../motor.c) is their format.

To add a motor, a row in `motors.csv` with the values of the motor detection is enough. Run
`make calibration` after that for the LC-HFI tests. The detection finds up to about 10 % less inductance than there
is without current, and too much of it on small motors with a high resistance. `detect` shows both.

## Where they come from

The resistance, inductance and flux linkage are from the sources in this table, or fitted to them. The saturation
under load was only known for the traction and industrial motors and is an assumption for the others, so a test shows
how the control handles a motor of this kind, and not what the real one will do.

| Motors | Source |
| --- | --- |
| `mk3_6374`, `radium_6485` | Motor detection and LC-HFI calibration of two 63 mm outrunners |
| `skate*`, `wide`, `short`, `faded` | Field solutions of 63 mm outrunners with different teeth, gaps and magnets. `skate_delta` is wound in delta, with a current around its loop |
| `lrk`, `ten` | Field solutions of the [FEMM benchmark motor](https://www.femm.info/doku/doku.php?id=SlidingBandBenchmark), and of one with 10 poles |
| `fs6384` | [VESC settings](https://foil.zone/t/help-with-vesc-tool-config/26458) |
| `pancake5010` | [VESC detection](https://vesc-project.com/node/3887) |
| `gl35`, `ro80_lite` | Data sheets, [GL35](https://www.cubemars.com/product/gl35-kv100-gimbal-motor.html) and [RO80](https://www.cubemars.com/goods-1186-RO80KV105Litewithouthall.html) |
| `ec4_30` | [Data sheet](https://www.maxongroup.com/medias/sys_master/root/9402694500382/Cataloge-Page-EN-293.pdf), ironless winding |
| `rc*` | Field solutions for the [NeuMotors 1515](https://neumotors.com/wp-content/uploads/2024/02/2024-02-FEB-12-neumotors-15xx-datasheet.pdf#page=6). `rc_6s` has twice the supply and `rc_r` twice the resistance |
| `tm_*` | Field solutions for T-Motor drawings and data sheets, inductance of the U8 from [measurements](https://dspace.lib.ntua.gr/xmlui/bitstream/handle/123456789/64420/Hardware_and_Software_Design_of_a_Motion_Control_System_for_Three_Degrees_of_Freedom_Legs.pdf#page=50) |
| `foil*` | Field solutions for the [Flipsky 65161](https://flipsky.net/blogs/vesc-tool/more-known-about-fs65161-motor) and [photos of its inside](https://foil.zone/t/pictures-from-65161-inside/7247) |
| `takuma_v1` | [VESC settings](https://foil.zone/t/bringing-a-dead-takuma-cruiser-v1-back-to-life/27157) |
| `superflux`, `hypercore` | Field solution and [detection values](https://pev.dev/t/float-hub-documentation/2406) |
| `hub_114v` | VESC settings of a hub motor with the saturation model. Pole pairs and inertia are assumed |
| `qs205_*` | Field solutions for the [drawing](https://ae-pic-a1.aliexpress-media.com/kf/S68b5c8c63cb145b298ebe6df91e16535o.pdf#page=3) and [measured inductances](https://endless-sphere.com/sphere/threads/qs205-3000w-vs-qs205-5000w.119451/page-4) |
| `g30*` | Field solutions for [teardowns](https://rollerplausch.com/threads/ninebot-g30d2-controller-tausch-schwarz-auf-silber.7996/page-2) |
| `mxus_5t` | [VESC detection](https://endless-sphere.com/sphere/threads/72v-8kw-rockrider-with-mxus-3k-turbo-and-vesc-controller.129559/page-2) |
| `g310*` | Field solutions for [measurements by Grin](https://ebikes.ca/mg310-26.html) |
| `bbshd*` | Field solutions for a [bench test](https://endless-sphere.com/sphere/threads/2019-motor-simulator-mid-drives-and-other-updates.100461/) and a [VESC detection](https://endless-sphere.com/sphere/threads/bbshd-vesc-settings.125185/) |
| `qs138_90*` | Field solutions for a [teardown](https://www.youtube.com/watch?v=gU2IS0dB96M) |
| `qs138_70`, `qs138_v3`, `qs138_5k*` | [Three](https://endless-sphere.com/sphere/threads/yamaha-yz250f.109878/page-8) [measured](https://community.st.com/stm32-mcus-motor-control-34/setting-motor-parameters-rs-ld-and-ld-lq-ratio-149224) windings, the saturation of `ipm750` |
| `qsj165`, `india9kw` | VESC settings, `qsj165` with the field of `qs138_90` |
| `hairpin*` | [Measured values](https://endless-sphere.com/sphere/threads/sia155-48-hairpin-motor.120965/) of a SIA155-48 with assumed windings: `hairpin_thin` has thinner bars and `hairpin_weak` less saturation |
| `sting` | [Detection in the STR500 manual](https://trampaboards.com/dcdc-heatsink-thermal-pad-small-for-vesc-str500--p-36359.html?download=279#page=10) |
| `ipm750`, `spm1500` | Saturation measured by [Jebai et al.](https://arxiv.org/abs/1207.5743) |
| `baldor`, `brusa` | Flux maps measured by [Aalto Electric Drives](https://github.com/Aalto-Electric-Drives/motulator-gradnet) |
| `model3_*`, `icem24`, `thor`, `peic_v12` | Field solutions of [SyR-e](https://github.com/SyR-e/syre_public) |
| `ornl_ipm`, `prius04` | Fitted to measured torques, [Pub31483](https://info.ornl.gov/sites/publications/files/Pub31483.pdf#page=98) and [TM-2007/247](https://www.osti.gov/servlets/purl/921783#page=29) of ORNL. The limit of `prius04` is below its 250 A, as the map ends there |
| `bmw_i3` | Field solution of [Gierczyński and Grzesiak](https://doi.org/10.3390/en14092343). The limit is below its 566 A, as the map ends at 600 A |
| `upb52` | Fitted to the [measurements](https://www.kaggle.com/datasets/wkirgsn/electric-motor-temperature) of Kirchgässner, Wallscheid and Böcker |
| `outrunner`, `hub`, `linear`, `round`, `roundpm`, `interior`, `salient`, `magnet*`, `smooth`, `steep` | Made up. In `magnet*` only the flux of the magnets makes the saliency, `smooth` and `steep` have none and saturate slowly and suddenly |

The field solver and the fits that the maps come from are in `tests/hfi_lab` of the
[research branch](https://github.com/Jfriesen222/bldc/tree/research/hfi-lean-1dof/tests/hfi_lab).

## Licences

These maps are fits to the data of others, in the format of the simulator:

* `baldor.map` and `brusa.map`: MIT, see [LICENSE-Aalto.txt](LICENSE-Aalto.txt)
* `model3_21.map`, `model3_3d6.map`, `icem24.map`, `thor.map` and `peic_v12.map`: Apache 2.0, see
  [LICENSE-SyR-e.txt](LICENSE-SyR-e.txt)
* `bmw_i3.map`: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
* `upb52.map`: [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/)
