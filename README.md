# eutopia-protocol

English | [中文](#中文)

How another party reaches an instance, and what it may ask of it.

## What this repository is

Four components: the host that gives a session an address, the adapters that speak to it, and the
bundle that makes one deployment reachable.

| Component | Responsibility |
|:--|:--|
| `eutopia-protocol-host` | The control-plane operations, the mapping, and the adapter contract |
| `eutopia-protocol-acp` | The Agent Client Protocol adapter |
| `eutopia-protocol-a2a` | The Agent-to-Agent protocol adapter |
| `eutopia-acp-app` | The bundle that makes a deployment reachable over ACP |

**Control and data are separate paths.** The host carries create, resume, prompt, cancel and the
mapping that makes them addressable; tokens, events and projections reach the caller through the
session's own surface. That split is why a UI client is not an adapter.

**An adapter translates; it does not implement.** Two adapters may be mounted at once because
they speak different protocols rather than competing for the same one.

## Read in this order

| Document | States |
|:--|:--|
| [Protocol host](docs/reference/protocol-host.md) | The operations, the mapping, and what an adapter implements |
| [ACP](docs/reference/acp.md) | How a client drives a session, and what the adapter supplies |
| [A2A](docs/reference/a2a.md) | How another agent reaches this one, and what the adapter supplies |
| [ACP app](docs/reference/acp-app.md) | The bundle that makes one deployment reachable |
| [Session ownership](docs/reference/session-ownership.md) | Who may observe and who may write when several connections are attached |
| [Input modes](docs/reference/input-modes.md) | What a message does once admitted: queue, steer, interrupt, inject |

## Ground

The design this repository implements is in
[Eutopia's architecture](https://github.com/Astra-Lab-Group/eutopia), at the layer and boundary
level. This repository states the components' contracts; where the two disagree, the
architecture is what the components are written against.

## Build and check

```
guix shell -D -f guix.scm -- make check
```

## Licence

AGPL-3.0-or-later. See [LICENSE](LICENSE).

## 中文

# eutopia-protocol（中文）

## 这是什么

四个组件：给会话一个地址的宿主、与它说话的适配器、以及使一个部署可被抵达的组合包。

| 组件 | 职责 |
|:--|:--|
| `eutopia-protocol-host` | 控制面的操作、映射，以及适配器契约 |
| `eutopia-protocol-acp` | 智能体客户端协议适配器 |
| `eutopia-protocol-a2a` | 智能体到智能体协议适配器 |
| `eutopia-acp-app` | 使一个部署经由 ACP 可被抵达的组合包 |

**控制与数据是分开的路径。** 宿主承载创建、恢复、提示、取消，以及使它们可寻址的映射；令牌、
事件与投影通过会话自己的表面抵达调用者。正是这个划分使一个界面客户端不是适配器。

**适配器翻译；它不实现。** 两个适配器可以同时装载，因为它们说的是不同的协议，而不是争抢
同一个。

## 按这个顺序读

| 文档 | 陈述什么 |
|:--|:--|
| [协议宿主](docs/reference/protocol-host.zh.md) | 那些操作、映射，以及适配器实现什么 |
| [ACP](docs/reference/acp.zh.md) | 一个客户端如何驱动一个会话，以及适配器提供什么 |
| [A2A](docs/reference/a2a.zh.md) | 另一个智能体如何抵达这一个，以及适配器提供什么 |
| [ACP 应用](docs/reference/acp-app.zh.md) | 使一个部署可被抵达的组合包 |
| [会话归属](docs/reference/session-ownership.zh.md) | 多个连接附着时，谁能观察、谁能写 |
| [输入模式](docs/reference/input-modes.zh.md) | 消息被准入之后做什么：queue、steer、interrupt、inject |

## 许可

AGPL-3.0-or-later。见 [LICENSE](LICENSE)。
