<!-- scripths: 0.5.5.0 -->

## NAME

kitab — Documentation and Infrastructure for service-oriented architectures

## SYNOPSIS

### Generate

Usage: kitab generate [-q|--quiet] [--version-stamp] (-f|--format FORMAT)
                      (-o|--output-dir DIRECTORY) [--context CONTEXT]
                      [--cloud CLOUD] [--region REGION] [--env ENVIRONMENT]
                      [-i|--inventory DIRECTORY] FILES

  Produce artifacts from definition files

### Dump

Usage: kitab dump FILE

  Dump the parsed Haskell AST of a single KDL file

## DESCRIPTION

Kitab gathers service definition files and assembles them to create an infrastructure graph.
This graph can then be used to create network access policies and architecture diagrams.

## OPTIONS

<dl>
  <dt>-q,--quiet</dt>
  <dd style="margin-left: 3rem"> Make the program less verbose </dd>

  <dt>--version-stamp</dt>
  <dd>Insert a Kitab version stamp at the beginning of generated files</dd>

  <dt>-f,--format=FORMAT</dt>
  <dd style="margin-left: 3rem"> Output format </dd>

  <dt>-o,--output-dir=DIRECTORY</dt>
  <dd style="margin-left: 3rem"> Output directory </dd>

  <dt>--context=CONTEXT</dt>
  <dd style="margin-left: 3rem"> Only output services belonging to a specific context </dd>

  <dt>--cloud=CLOUD</dt>
  <dd style="margin-left: 3rem"> Specify inventory values for a specific cloud provider </dd>

  <dt>--region=REGION</dt>
  <dd style="margin-left: 3rem"> Specify inventory values for a specific cloud region </dd>

  <dt>--env=ENVIRONMENT</dt>
  <dd style="margin-left: 3rem"> Specify inventory values for a specific deployment environment </dd>

  <dt>-i,--inventory=DIRECTORY</dt>
  <dd style="margin-left: 3rem"> Path to an inventory directory</dd>

  <dt>--version</dt>
  <dd style="margin-left: 3rem"> Show version information </dd>

  <dt>-h,--help</dt>
  <dd style="margin-left: 3rem"> Show this help text </dd>
</dl>

## CONCEPTS

### Service

A service is a logical application. It can live inside or outside of a context
(like a Kubernetes cluster), and declares its dependencies to resources
like other services, access to entities, and usage of external tools.

### Context

A context represents a boundary between resources inside and outside.
Contexts are used to distinguish between internal deployments and external
services, as well as more granularly distinguish between services
within clusters are without.
They can nest, in order to let renderers know how to represent them.

### CIDR Set

A named IP range with exceptions and port numbers. Useful when you need
to reach out to a whole IP range.

### Entity

An entity is an abstract resource that is mostly used for things that do not
map cleanly to services or CIDR sets. The host of a Kubernetes pod
may be represented as such, for instance.

### External Tool

Services can depend on external executables that are present in their
runtime environment, like `curl`, `pngquant`, or `tar`.

## CONFIGURATION

Service definitions are written in [KDL](https://kdl.dev) files.

### <a name="context"></a> `context`

At the top-level, `context` node defines a system boundary, like a Kubernetes cluster.

This node can contain nested contexts so that renderers may deeply nest entities.

| Argument | Type | Description         |
|----------|------|---------------------|
| name     | text | Name of the context |


#### Example

```kdl
context "company" {
  context "k8s"
}
```

### <a name="entity"></a> `entity`

Declare an abstract entity linked to a context, oftentimes used by specific renderers.

This node can contain the following children

* [`in-context`](#in-context)
* [`port`](#port)

| Argument | Type | Description         |
|----------|------|---------------------|
| name     | text | Name of the context |

#### Examples

This defines a `"host"` entity that will be used by the Cilium renderer
to emit a `toEntities` section.

```kdl
entity "host" {
  in-context "k8s"
  port 123 "UDP"
  port 23432 "TCP"
}
```

### <a name="in-context"></a> `in-context`

Within a [`service`](#service) or an [`entity`](#entity) node, this indicates that it belongs to the named context.

| Argument | Type | Description         |
|----------|------|---------------------|
| name     | text | Name of the context |

#### Example

```kdl
service "media-proxy" {
  in-context "cluster"
  depends-on "cluster:host"
}
```

### <a name="service"></a> `service`

A service node in your infrastructure.

This node can contain the following children
* [`fqdn`](#fqdn);
* [`cidr`](#service-cidr), zero or more times;
* [`port`](#port);
* [`context`](#context);
* [`depends-on`](#depends-on);

| Argument | Type |
|----------|------|
| name     | text |

Additionally, this node takes custom props that can help the desired renderer with some decisions.
See [`Optional Props`](#optional-props)

#### Example

```kdl
service "opensearch" {
  fqdn "opensearch.internal.network"
  port 4317
}

service "media-proxy" {
  context "k8s"

  // This creates a edge between `media-proxy` and `opensearch`.
  depends-on "opensearch" {
    // And we label this edge with the connection method.
    via "https"
  }
}
```

### <a name="fqdn"></a> `fqdn`

The Fully Qualified Domain Name ([FQDN]) of a service.
It is used to allow egress connections to out-of-context services when generating Cilium policies.

It has no child nodes.

| Argument | Type |
|----------|------|
| name     | text |

#### Example

```kdl
service "opensearch" {
  fqdn "opensearch.internal.network"
}
```

### <a name="service-cidr"></a> `cidr` (in a `service`)

An address of a service, in [CIDR] notation. Use it for a service that has no DNS name.
In Cilium policies, a connection to this service gets a `toCIDRSet` rule, with the same ports as an [`fqdn`](#fqdn) rule.
If the service also has an `fqdn`, the connection gets both rules.

The syntax is the same as the [`cidr`](#cidr) node of a `cidr-rule`: a literal value takes a label as its second argument, and a `(var)` value uses the description of the variable.

#### Example

```kdl
service "guardtime" {
  fqdn (var)"guardtime-fqdn"
  cidr (var)"guardtime-cidr"
  port 8080
  port 8081
}

service "gateway" {
  cidr "192.0.2.10/32" "Gateway load balancer"
}
```

### <a name="depends-on"></a> `depends-on`

Declare an outgoing connection to another service. This node can contain the following children:

* [`via`](#via);
* [`port`](#port).

| Argument | Type |
|----------|------|
| name     | text |

#### Example

```kdl
service "media-proxy" {
  context "k8s"

  depends-on "otel-tracing" {
    via "https"
    port 4317
    port 4318
  } 
}
```

### <a name="via"></a> `via`

Declare the connection method to the service being depended on.

It has no child nodes.

#### Values

<!-- scripths:mime text/plain -->
* https
* smtps
* function-call
* redis
* postgres
* domain
* external-tool
* browser
* network
<!-- /scripths:mime -->

#### Example

```kdl
depends-on "some-service" {
  via "https"
} 

depends-on "user-registry" {
  via "function-call"
}
```

### <a name="port"></a> `port`

Declare a port for an incoming or outgoing connection.
It is an optional node, and can be repeated within a [`depends-on`](#depends-on),
a [`service`](#service),  or a [`cidr-set`](#cidr-set) node.

It has no child nodes.

| Argument | Type |
|----------|------|
| port     | 16-bit unsigned integer (between 0 and 65535) |
| protocol | text (optional) |

#### Example

```kdl
cidr-set "ntp" {
	cidr-rule {
		cidr "10.42.42.0/24" "NTP"
	}
	port 123 "UDP"
}

service "some-service" {
  port 4317
  port 4318
  
}
depends-on "some-service" {
  via "https"
  port 4317
}
```

### <a name="cidr-set"></a> `cidr-set`

Top-level declaration of a set of ([CIDR]) IP addresses or ranges, used for broad coverage of a third-party network.
This is mainly used by the Cilium renderer. See https://docs.cilium.io/en/stable/security/policy/language/#ip-cidr-based

This node can contain the following children:

* [`cidr-rule`](#cidr-rule) (at least one is required);
* [`port`](#port)

#### Examples

```kdl
cidr-set "network" {
  cidr-rule {
    cidr "0.0.0.0/0" "Internet"
    except "10.0.0.0/8" "Internal network, to be refined further down"
  }
}

cidr-set "mysql" {
  cidr-rule {
    cidr "10.147.128.0/24" "MySQL"
  }
  port 3306
}

service "my-app" {
  connect "network"
  connect "mysql"
}
```

### <a name="cidr-rule"></a> `cidr-rule`

Declare a CIDR range and its exceptions inside a [`cidr-set`](#cidr-set).
A `cidr-set` can contain several `cidr-rule` nodes.

This node can contain the following children:

* [`cidr`](#cidr) (exactly one is required);
* [`except`](#except).

#### Examples

```kdl
cidr-set "integrations" {
  cidr-rule {
    cidr "10.23.32.0/24" "Integrations"
  }
  cidr-rule {
    cidr "10.23.31.0/24" "Internal shenanigans"
  }
}
```

### <a name="cidr"></a> `cidr`

Declare a CIDR IP range or address, and a comment to clarify what it represents.
Instead of a literal range and comment, a [variable](#inventory) reference can
be given; the comment is then taken from the variable's `description`.

It has no child nodes.

| Argument   | Type |
|------------|------|
| CIDR range | text or `(var)` reference |
| Comment    | text (only with a literal CIDR range) |

#### Examples

```kdl
cidr-set "mysql" {
  cidr-rule {
    cidr "10.147.128.0/24" "MySQL"
  }
}

cidr-set "opensearch" {
  cidr-rule {
    cidr (var)opensearch-cidr
  }
}
```

### <a name="except"></a> `except`

Declare an exception to the [`cidr`](#cidr) node of the same [`cidr-rule`](#cidr-rule).
A `cidr-rule` can contain several `except` nodes.

It has no child nodes.

| Argument   | Type |
|------------|------|
| CIDR range | text or `(var)` reference |
| Comment    | text (only with a literal CIDR range) |

#### Examples

```kdl
cidr-set "network" {
  cidr-rule {
    cidr "0.0.0.0/0" "Internet"
    except "10.0.0.0/8" "Internal network, to be refined further down"
    except "192.168.0.0/16" "Local network"
  }
}
```

### <a name="connect"></a> `connect`

Declare a connection to a [CIDR Set](#cidr-set).

```kdl
service "my-app" {
  connect "network"
}
```

### <a name="access"></a> `access`

Declare an access to an [`entity`](#entity).

| Argument    | Type |
|-------------|------|
| Entity name | text |

#### Examples

```kdl
service "media-proxy" {
	access "host"
}
```

### <a name="version"></a> `version`

Top-level declaration for the version of the configuration language that `kitab` should parse.

| Argument    | Type |
|-------------|------|
| Version number | number |

#### Examples

```kdl
version 1
```

## Optional Props

Kitab tries to infer as much as possible from the user-provided configuration files to make decision, but there are concepts which are fundamentally linked to the
renderer used which are hard or impossible to infer from the user-level configuration. As such, the end-user can provide some "hints" to the underlying renderers,
giving them some options to force Kitab's hand.

These options are namespaced by renderer.

### `puml:` namespace

| Key         | Accepted values | Used by | Description |
|-------------|-----------------|---------|-------------|
| `puml:type` | `service` (default), `database`, `queue` | [`service`](#service) | Helps the PUML renderer decide if the container will be stylised as service (generic), database or a message queue  |


## INVENTORY

In a scenario where some values change betweeen deployment environment and infrastructure providers, you can use the inventory system.

An inventory is a directory of KDL files that declare an `inventory` node
and attributes that will allow you to select the node: cloud, env, region.

Inventories are combined by order of specificity. If you have two inventories, one with only a `cloud` property, and another with both `cloud` and `env`,
then the second one, more specific, will overwrite the variables defined in the first one, but will leave the ones it does not replace.

### Example 1: FQDN

```kdl
inventory cloud=aws region=eu-west-1 env=prod {
	var "opensearch-fqdn" {
		value "opensearch.aws.internal.network"
		description "OpenSearch instance in AWS"
	}
}

service "opensearch" {
	fqdn (var)opensearch-fqdn
}
```

To pick the values from such an inventory, call `kitab` like this:

```bash
$ kitab -i ./inventory --cloud aws --region eu-west-1 --env prod
```

### Example 2: CIDR

```kdl
inventory cloud=aws region=eu-west-1 env=prod {
	var "mysql-cluster-cidr" {
		value "10.147.128.0/24"
		description "MySQL cluster"
	}
}

cidr-set "mysql" {
	cidr-rule {
		cidr (var)mysql-cluster-cidr
	}
	port 3306
}
```

When using the Cilium renderer, this gives us:

```yaml
- toCIDRSet:
    - cidr: "10.147.128.0/24" # MySQL cluster
  toPorts:
    - ports:
        - port: "3306"
          protocol: TCP
```

### Absent values

A variable can have the value `#null`. This means that the thing it describes does not exist in the selected cloud, region or environment.
A variable that is not declared in any selected inventory is still an error (KITAB-523).
A more specific inventory can replace an absent value with a real value, and the reverse.

When a variable is absent:

* A `service` whose `fqdn` and `cidr` variables are all absent, with no literal `fqdn` or `cidr`, is removed, even if it has an `in-context`.
  Each `depends-on` towards it is removed too.
* A `cidr-rule` whose `cidr` is absent is removed, and so is an absent `except`.
  A `cidr-set` with no rule left is removed, together with each `connect` towards it.
* Each removal is printed as a warning, unless `--quiet` is given.

```kdl
inventory cloud=on-premises env=prod {
	var "tracing-ingest-fqdn" {
		value #null
		description "No tracing ingest in this cloud"
	}
}
```

## ENVIRONMENT VARIABLES

* `NO_COLORS`: Disable terminal styling.
* `DEBUG`: Force verbosity. Takes priority over `--quiet`.

## ERRORS

Kitab prints each error as `Error: [KITAB-NNN] <message>`.
The words in angle brackets are replaced by the real values at runtime.

<!-- scripths:mime text/plain -->
| Code | Message |
|------|---------|
| KITAB-100 | Could not find file at "&lt;path&gt;". |
| KITAB-154 | Could not find context &lt;context&gt; to filter services. |
| KITAB-234 | Could not parse file "&lt;path&gt;". Got the following error: &lt;decode error&gt; |
| KITAB-241 | &lt;source&gt; connects to &lt;target&gt; via &lt;connection type&gt;, but &lt;target&gt; connects to &lt;source&gt; via &lt;connection type&gt;. Both sides must use the same connection type. |
| KITAB-241 | &lt;source&gt; declares more than one connection type to &lt;target&gt;: &lt;connection types&gt;. Keep only one. |
| KITAB-241 | &lt;service&gt; declares a connection to itself. |
| KITAB-241 | &lt;kind&gt; &lt;name&gt; is declared more than once. The last declaration would replace the others. |
| KITAB-327 | Service &lt;source&gt; connects to undeclared service &lt;target&gt;. |
| KITAB-368 | Service &lt;source&gt; cannot reach service &lt;target&gt;: it has no fqdn and is not in the same context. Cilium needs either a shared context or an fqdn to emit an egress rule. Note that each context is a separate cluster: a parent and a nested sub-context are not the same context, so nesting alone does not make services reachable. |
| KITAB-381 | Service &lt;source&gt; connects to undeclared cidr-set &lt;cidr-set&gt;. |
| KITAB-396 | Service &lt;source&gt; accesses undeclared entity &lt;entity&gt;. |
| KITAB-412 | &lt;service&gt; has unknown value for &lt;prop&gt;: &lt;value&gt;. Supported values are &lt;supported values&gt; |
| KITAB-412 | &lt;service&gt; has unknown puml prop: &lt;prop&gt;. Known props are puml:type |
| KITAB-523 | Could not find a definition for &lt;variable&gt; in provided inventories. |
<!-- /scripths:mime -->

## BUGS

To report bugs, please visit https://github.com/scrive/kitab/issues.

[FQDN]: https://en.wikipedia.org/wiki/Fully_qualified_domain_name
[CIDR]: https://en.wikipedia.org/wiki/Classless_Inter-Domain_Routing
