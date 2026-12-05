# Provision Event-Driven Ansible (EDA) on Ansible Automation Platform (AAP) for z/OS

This project provides a sample playbook and task files, which can be used to set up everything needed to run an existing Event-Driven Ansible for IBM Z collection on Ansible Automation Platform (AAP). The EDA rulebook consumes events from Kafka and launches Automation Controller job and workflow templates that run against z/OS hosts.

It is a good practice to review the playbook sample contents before executing
them. It will help you understand the requirements in terms of access,
names, tokens, registries, and the objects that will be created and removed.
Although samples are generally written to operate with as little of the user's
configuration as possible, flexibility is written into the samples because it
is not easy to determine if a sample has access to the host's resources.
Review the notes in the playbooks and in [vars/main.example.yml](vars/main.example.yml) for additional details and configuration.


## Playbook Summary

- [**setup.yml**](setup.yml) - Runs on `localhost` and handles the following tasks:
  - Checking the required variables, the AAP connection and the control node tools ([tasks/preflight.yml](tasks/preflight.yml))
    - Required variables are set and are not the `CHANGE_ME` placeholder
    - The AAP API is reachable and the token is valid
    - The target organization exists
    - `ansible-builder` and `podman` are installed
  - Building and pushing the decision environment (DE) image ([tasks/build_de.yml](tasks/build_de.yml))
    - Rendering `execution-environment.yml` from [templates/execution-environment.yml.j2](templates/execution-environment.yml.j2)
    - Logging in to the container registry
    - Building the image with `ansible-builder`
    - Pushing the image to the registry
  - Configuring Automation Controller ([tasks/controller.yml](tasks/controller.yml))
    - Creating the inventory and the z/OS hosts with their host variables
    - Creating the Machine credential for SSH access to z/OS
    - Creating the Git project and waiting for the sync to finish
    - Creating the job templates and workflow templates, including the workflow nodes and their links
    - Granting the EDA launch user the `execute` role on the templates
  - Configuring Event-Driven Ansible ([tasks/eda.yml](tasks/eda.yml))
    - Creating the AAP and container registry credentials
    - Creating the EDA project from the same Git repository
    - Creating the decision environment
    - Creating the rulebook activation and waiting for it to reach the `running` status (skipped when `activation.enabled` is `false`)
    - Printing a summary of the created objects

- [**teardown.yml**](teardown.yml) - Optional. Handles the following tasks:
  - Requiring `confirm_teardown=true` before anything is deleted
  - Removing the EDA rulebook activation, decision environment, project, and credentials
  - Removing the Controller workflow templates, job templates, project, Machine credential, hosts, and inventory
  - Leaving the organization, the AAP user named in `eda_launch_user`, the registry image, the local `build/` files and the Kafka topic untouched

## Task File Summary

- [**preflight.yml**](tasks/preflight.yml) - Validate variables, control node tools, AAP token, and organization.
- [**build_de.yml**](tasks/build_de.yml) - Build the decision environment image and push it to the registry.
- [**controller.yml**](tasks/controller.yml) - Create the Controller objects with the `ansible.controller` collection.
- [**eda.yml**](tasks/eda.yml) - Create the EDA objects with the `ansible.eda` collection, wait for the activation to be running, and print a summary.

The task files pass facts to each other, such as the Controller template names and the activation ID. They must run in the order that [**setup.yml**](setup.yml) imports them.

The modules fail the play as soon as an object cannot be created, so there is no separate verification step.

## Requirements

On the control node:

- [ansible-core](https://docs.ansible.com/ansible-core/devel/index.html) and Python 3
  - version: 2.19.14
- [ansible-builder](https://ansible.readthedocs.io/projects/builder/en/latest/)
  - version: 3.1.0
- `podman`, logged in to `registry.redhat.io` so that the base image (`de.base_image`) can be pulled
  - version: 5.2.5
- [ansible.controller collection](https://console.redhat.com/ansible/automation-hub/) - not available on public Galaxy; install it from Red Hat Automation Hub
  - version: 4.8.12
- [ansible.eda collection](https://galaxy.ansible.com/ui/repo/published/ansible/eda/)
  - version: 2.12.1

On the target environment (these are not created by the playbooks):

- An existing AAP 2.6 **organization**
- A **token with write permissions** for AAP
- A **personal access token (PAT)** for an existing AAP user, which launches the templates. Set that user's name in `eda_launch_user`
- A **z/OS** target with SSH access, [IBM Open Enterprise SDK for Python](https://www.ibm.com/products/open-enterprise-python-zos), and [Z Open Automation Utilities](https://www.ibm.com/docs/en/zoau)
- A **container registry** where you can push the decision environment image
- A running **Kafka** instance and topic

## Getting Started

If you are unfamiliar with playbooks, you can review our
[detailed configuration guide](https://github.com/IBM/z_ansible_collections_samples/blob/master/docs/share/zos_core/configuration_guide.md) or continue with the steps below.

> **_NOTE:_** Values set to `CHANGE_ME` in [vars/main.example.yml](vars/main.example.yml) are marked `REQUIRED` and must be replaced. The preflight checks fail the run if any are left unchanged. Values marked `REVIEW` (such as the z/OS install paths, the organization, the registry host and the Kafka port) are example values that are not checked, so confirm them for your environment.

1. Install the collections. Uncomment `ansible.controller` in the `requirements.yml` file. `ansible.controller` is downloaded from Red Hat Automation Hub, so provide the Hub token through the environment first. See [ansible.cfg](ansible.cfg).

```bash
export ANSIBLE_GALAXY_SERVER_AUTOMATION_HUB_TOKEN=<token>
ansible-galaxy collection install -r requirements.yml
```

2. Copy the variables template to `vars/main.yml`.

```bash
cp vars/main.example.yml vars/main.yml
```

3. Update the AAP connection information in `vars/main.yml`

```yaml
# Gateway URL, no trailing slash
aap_host: https://your-aap-gateway.example.com

# Name of an existing organization
aap_organization: Default

# Existing AAP user that owns the PAT and is granted the `execute` role on the templates
eda_launch_user: your-aap-user
```

4. Update the z/OS information in `vars/main.yml`

```yaml
# The path to the root where IBM Python is installed
zos_pyz: /allpython/3.12/usr/lpp/IBM/cyp/v3r12/pyz

# The path to the root where ZOAU is installed
zos_zoau: /zoau/v1.4.1.0

# The hosts to create in the Controller inventory
zos_hosts:
  - name: your-zos-host.example.com
    description: z/OS target
    variables:
      ansible_user: "{{ zos_ssh_user }}"
      ansible_python_interpreter: "{{ zos_pyz }}/bin/python3.12"

# The SSH user on z/OS
zos_ssh_user: USRTEST
```

> **_NOTE:_** The `variables` section of `zos_hosts` also contains the `system_environment` values (`ZOAU_HOME`, `PYTHONPATH`, `LIBPATH`, `PATH`, and so on). Adjust them to your system.

5. Update the container registry and decision environment in `vars/main.yml`

```yaml
registry:
  host: quay.io
  namespace: your-namespace

de:
  name: eda-zos-de
  image_name: ibm-custom-de
  image_tag: latest
  base_image: registry.redhat.io/ansible-automation-platform-26/de-supported-rhel9:latest
```

6. Update the alert email settings in `vars/main.yml`. The `Send Alert Email` job template passes them to its playbook as extra vars

```yaml
alert_email:
  recipients:
    - alerts@example.com
  sender: eda-alerts@example.com
  smtp_server: smtp.example.com
  smtp_port: 25
```

> **_NOTE:_** `recipients`, `sender` and `smtp_server` are set to `CHANGE_ME` in the template and must be replaced. Change `smtp_port` if your SMTP server does not use port 25.

7. Update the Kafka information and the rulebook activation in `vars/main.yml`

```yaml
kafka:
  host: kafka.example.com
  port: 9092
  topic: authority-alerts
```

> **_NOTE:_** Kafka is assumed to be plaintext with no authentication, so no Kafka credential is created in EDA. The activation passes `kafka_host`, `kafka_port`, `kafka_topic`, `security_protocol` and `cafile` as extra vars, and **your rulebook's Kafka source must read these**. The playbook does not pass the Controller template names to the rulebook, so the rulebook must reference them by name, as defined in `job_templates` and `workflow_templates`.

8. Create the secrets file and encrypt it. Secrets are never stored in `vars/main.yml`; it refers to `vault_*` variables instead.

```bash
cp vars/secrets.example.yml vars/secrets.yml
# fill in the values you need; leave the unused ones as "" (do not delete them)
ansible-vault encrypt vars/secrets.yml
```

| Secret | Used for |
|---|---|
| `vault_aap_token` | Creating objects in Controller and EDA |
| `vault_eda_aap_pat` | The EDA credential that lets the rulebook launch Controller templates |
| `vault_machine_ssh_key` or `vault_machine_password` (and optionally `vault_machine_ssh_key_unlock`) | Machine credential for z/OS |
| `vault_registry_username`, `vault_registry_password` | Pushing the image and the EDA pull credential |

> **_NOTE:_** Do not commit an unencrypted `vars/secrets.yml`. Use `ansible-vault edit vars/secrets.yml` to change it later.

9. Run the playbook

To run the **setup** playbook:
```bash
ansible-playbook setup.yml --ask-vault-pass
```

Useful options:

- `-e de_skip_rebuild=true` reuses a local image with the same tag instead of rebuilding it. Without it, every run logs in, rebuilds and pushes the image, and those tasks always report `changed`.
- `-e controller_update_secrets=true` rewrites credential secrets in Controller. By default, existing secrets are left alone on re-runs.

> **_NOTE:_** The Controller and EDA objects are created with `state: present`, so re-running `setup.yml` updates them without duplicates. The image build and push are the exception, because they cannot tell whether anything changed.

To run the **teardown** playbook:
```bash
ansible-playbook teardown.yml -e confirm_teardown=true --ask-vault-pass
```

## Expected Output

### Setup
A successful invocation ends with the message `Rulebook activation '<name>' is running`, followed by an `EDA configuration complete.` summary that lists the activation (with its ID and status), the EDA project, the decision environment, the AAP credential and the EDA API URL of the activation.

If the activation does not reach `running` within `activation.wait_timeout` seconds, the playbook fails in [**eda.yml**](tasks/eda.yml) and reports the final status, the status message and the URL of the activation in the EDA API.

### Teardown
A successful invocation removes the objects that **setup.yml** created and prints a summary. Objects that no longer exist are skipped.

## Copyright
© Copyright IBM Corporation 2026

## License
Licensed under [Apache License, Version 2.0](https://opensource.org/licenses/Apache-2.0)

## Author Information
Stephanie Lieu - @stephanie-lieu

## Support
Refer to the [support section](https://github.com/IBM/z_ansible_collections_samples/blob/master/README.md#support) for more details.
