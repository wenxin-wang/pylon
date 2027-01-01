# ASUS Adol Book Air 14 (M5451GA) ACPI SSDT10 patch

This directory stores only the public ASL patch (`SSDT10.patch`) and its
documentation.  The unmodified firmware dump `SSDT10.aml` extracted from the
machine has no redistribution license and therefore lives in the private host
configuration repository (`$PYLON_PRIVATE_DIR/privacy/firmware/asus-adolbook-air14/SSDT10.aml`).

Expected SHA-256 of the unmodified firmware dump:

    91114b70f98961d7437368e8302a6a5a9dd39e295a7837f77b1b8ddd28337d01

Header metadata of the original dump:

    SSDT, 7040 bytes, OEM ID "AMD\0\0\0", OEM table ID "AOD     ",
    OEM revision 1, compiler INTL 20230331

## Why this table has to be replaced

Loading the stock table panics the kernel during `acpi_init`.  SSDT10
re-declares root names `ASMI` and `ISMI` that the DSDT already defines as
methods, so ACPICA cannot create them; `OperationRegion (PSMI, SystemIO, ASMI, 0x02)`
is left without a region object and `acpi_ex_prep_field_value()` dereferences
a null pointer before keyboard, touchpad, or graphics come up.

## How `(pylon packages asus)` applies the fix

`make-asus-adolbook-air14-hacked-acpi-table` verifies the private `SSDT10.aml`
against the expected SHA-256, disassembles it (`iasl -d`), applies
`SSDT10.patch` (removing the two colliding names, inlining `0x00B2`/`0xB9`,
and bumping OEM revision to 2), and re-assembles it (`iasl -tc`).
`(pylon hardware asus)` prepends the resulting uncompressed cpio archive to
the initrd for Linux's ACPI table override (note: kernel lockdown / Secure
Boot disables initrd ACPI table overrides).
