# eutopia-protocol

Four components: the host that gives a session an address, the adapters that speak to it, and the
bundle that makes one deployment reachable.

| Component | Contract |
|:--|:--|
| `eutopia-protocol-host` | [Protocol host](reference/protocol-host.md) |
| `eutopia-protocol-acp` | [ACP](reference/acp.md) |
| `eutopia-protocol-a2a` | [A2A](reference/a2a.md) |
| `eutopia-acp-app` | [ACP app](reference/acp-app.md) |

**Control and data are separate paths.** The host carries create, resume, prompt, cancel and the
mapping that makes them addressable; tokens, events and projections reach the caller through the
session's own surface. That split is why a UI client is not an adapter.

**An adapter translates; it does not implement.** Two adapters may be mounted at once because
they speak different protocols rather than competing for the same one.

**The design this repository implements is in
[Eutopia's architecture](https://github.com/Astra-Lab-Group/eutopia).**

## 中文

# eutopia-protocol（中文）

四个组件：给会话一个地址的宿主、与它说话的适配器、以及使一个部署可被抵达的组合包。

| 组件 | 契约 |
|:--|:--|
| `eutopia-protocol-host` | [协议宿主](reference/protocol-host.zh.md) |
| `eutopia-protocol-acp` | [ACP](reference/acp.zh.md) |
| `eutopia-protocol-a2a` | [A2A](reference/a2a.zh.md) |
| `eutopia-acp-app` | [ACP 应用](reference/acp-app.zh.md) |

**控制与数据是分开的路径。** 宿主承载创建、恢复、提示、取消，以及使它们可寻址的映射；令牌、
事件与投影通过会话自己的表面抵达调用者。正是这个划分使一个界面客户端不是适配器。

**适配器翻译；它不实现。** 两个适配器可以同时装载，因为它们说的是不同的协议，而不是争抢
同一个。

**本仓库实现的设计在
[Eutopia 的体系结构](https://github.com/Astra-Lab-Group/eutopia)中。**
