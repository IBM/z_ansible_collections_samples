# Query DASD Volume Space and Status

This sample playbook demonstrates how to query free space and status
information for z/OS DASD volumes using the `zos_volume_free` module from the
Red Hat Ansible Certified Content for IBM Z core collection.

These playbooks use:

    collection:
        ibm.ibm_zos_core
    modules:
        zos_volume_free
        zos_volume_init
        zos_operator
        zos_data_set
        zos_mount
        zos_copy
        zos_job_submit
        zos_job_output

It is a good practice to review the playbook contents before executing them.
It will help you understand the requirements in terms of authority and the
information that will be retrieved.

## Playbook Requirements

This playbook requires:

- [IBM® z/OS® core collection 2.2.0 or later](https://galaxy.ansible.com/ibm/ibm_zos_core)
- [ansible-core 2.16 or later](https://docs.ansible.com/ansible/latest/installation_guide/intro_installation.html)

## Configuration

- Configure the included [inventory.yml](inventories/inventory.yml) with the
  information from the managed z/OS host.
  - Review [inventory documentation](../../../../docs/share/zos_core/configure_inventory.md)
- Configure the included **host_vars** [zos_host.yml](inventories/host_vars/zos_host.yml)
  with the information from your z/OS system.
  - Review [host_vars documentation](../../../../docs/share/zos_core/configure_host_vars.md)
    and any additional noted variables in the configuration.

## Playbooks

| Playbook | Description |
|---|---|
| `zos_volume_free.yml` | Query free space and status of DASD volumes (tagged blocks) |
| `zos_volume_init_with_free_check.yml` | Use `zos_volume_free` as a pre-check, then initialize a volume, create and mount a ZFS data set, submit [HELLO.jcl](files/HELLO.jcl), check the volume again before cleanup, clean up, and query the volume with a final `zos_volume_free` post-check |

## Run the playbook

This project includes a `site.yml` playbook that serves as the primary
playbook. It performs prerequisite checks (Ansible version and collection
version) and then invokes `zos_volume_free.yml`.

```bash
ansible-playbook -i inventories site.yml
```

You can skip the prerequisite check and run `zos_volume_free.yml` directly:

```bash
ansible-playbook -i inventories zos_volume_free.yml
```

The playbook is organised into tagged blocks so you can run only the sections
relevant to your environment:

| Tag | Description |
|---|---|
| `query_all` | Query all active DASD volumes |
| `query_volser` | Query volumes by VOLSER (single and multiple) |
| `query_device` | Query volumes by device number; combined VOLSER + device |
| `filter_space` | Filter by free-space and percentage-free thresholds |
| `filter_status` | Filter by UCB device status flags and allocation mode (`status_match: all`) |
| `filter_status_any` | Filter by status flags using `status_match: any` (OR logic) |
| `automation` | Report online volumes at or below `low_space_threshold` percent free |

Examples:

```bash
# Run only the free-space filter examples
ansible-playbook -i inventories zos_volume_free.yml --tags filter_space

# Run the low-space automation report
ansible-playbook -i inventories zos_volume_free.yml --tags automation

# Run with verbose output
ansible-playbook -i inventories zos_volume_free.yml -v
```

The volume initialization sample is run directly. `vol_unit` and `new_volser`
must be set to a real device and VOLSER, either in the playbook `vars` or with
extra vars:

```bash
ansible-playbook -i inventories zos_volume_init_with_free_check.yml \
  -e vol_unit=<device_number> -e new_volser=<volser>
```

> **Warning:** `zos_volume_init_with_free_check.yml` varies a device offline and
> initializes it, which destroys existing data. Use a spare device that is
> already defined to the system (HCD or z/VM). If initialization fails, the
> device stays offline and must be varied online manually.

### Customising the playbook variables

The following variables at the top of `zos_volume_free.yml` can be adjusted:

| Variable | Default | Description |
|---|---|---|
| `target_volser` | `000000` | Single VOLSER for the single-volume and combined VOLSER + device queries |
| `target_volsers` | `[222222, 333333]` | VOLSERs for the multi-volume query block |
| `target_device` | `0E5B` | Unit address for the device queries |
| `low_space_threshold` | `20` | Percent-free ceiling for the automation report |

The following variables at the top of `zos_volume_init_with_free_check.yml` can
be adjusted:

| Variable | Default | Description |
|---|---|---|
| `vol_unit` | `0941` | Hex device address of the target DASD device, e.g. `0A80` |
| `new_volser` | `222222` | VOLSER (1-6 characters) assigned during initialization |
| `mount_point` | `/tmp/sample` | USS path where the ZFS is mounted |

# Changelog

All changes are maintained chronologically by date found in the
[changelog](changelog.yml).

# Copyright

© Copyright IBM Corporation 2026

# License

Licensed under [Apache License,
Version 2.0](https://opensource.org/licenses/Apache-2.0).

# Support

Please refer to the [support section](../../../../README.md#support) for more
details.
