<div class="centered" align="center">

# PeaZip 免费压缩文件管理器

|    GitHub      |  GitHub Latest |   SourceForge  |     Flathub    |
|:--------------:|:--------------:|:--------------:|:--------------:|
| ![GitHub 全部版本下载量](https://img.shields.io/github/downloads/peazip/PeaZip/total) | ![GitHub 最新版本下载量](https://img.shields.io/github/downloads/peazip/PeaZip/latest/total) | ![SourceForge](https://img.shields.io/sourceforge/dt/peazip) | ![Flathub](https://img.shields.io/flathub/downloads/io.github.peazip.PeaZip) |

</div>

PeaZip 是一款适用于 BSD、Linux、macOS 和 Windows 的免费压缩文件管理器，是专有软件（WinZip、WinRAR 等）的跨平台开源替代品，另提供免安装的便携版。

支持 200 多种存档类型和变体（7z、ace、arc、brotli、bz2、cab、gz、iso、pea、rar、tar、wim、zip、zipx、zpaq、zstandard 等），可处理分卷存档（001、r01、z01 等）。

可转换现有存档、分割/合并文件、编辑注释、在存档内搜索、将文件分别打包为独立存档。

支持多种存档加密标准，提供文件哈希工具，并可将 GUI 任务导出为命令行脚本。

PeaZip 还提供了功能完善的文件管理器：书签、搜索、即时内容筛选、重复文件检测，以及集成的文本、十六进制和图片查看器。

![PeaZip 截图](https://peazip.github.io/linux-dark-mode.png)

## 功能特点
- **跨平台**，以**原生应用**方式运行于：
  - **BSD**（x86-64）
  - **Linux**（x86-64 与 aarch64）
  - **macOS/Darwin**（Intel x86-64 与 aarch64，如 Mx Apple Silicon SoC 系列）
  - **Windows/Win64**（x86 与 x86-64），兼容 Wine/ReactOS
- **开源**：采用 LGPLv3 许可证。
- **注重安全**：强加密、双因素认证、加密密码管理器与安全删除。
- **强大压缩**：采用来自 7-Zip/p7zip、FreeArc、PAQ/ZPAQ、PEA、UPX、Brotli 和 Zstd 项目的开源技术。

![PeaZip 最大压缩基准测试](https://peazip.github.io/maximum-compression-benchmark.png)

## 构建说明
- 源代码位于 [peazip-sources Git 目录](https://github.com/peazip/PeaZip/blob/sources/peazip-sources/)，并可在 [Sources 网页](https://peazip.github.io/peazip-sources.html) 获取，其中包含为各目标系统编译二进制文件、构建可安装包与便携包的详细说明。
- 各版本的源代码快照可在 Releases 页面以 `peazip-x.y.z.src.zip` 包的形式获取。
- PeaZip 使用 **Lazarus/FreePascal** 编写，Windows 安装器使用 **InnoSetup** 脚本编写（语法类似 Delphi/Pascal）。

## 实用链接
- **[下载](https://peazip.github.io)** | **[主题](https://peazip.github.io/peazip-themes.html)** | **[翻译](https://github.com/peazip/PeaZip-Translations)**
- **[常见问题](https://peazip.github.io/peazip-help-faq.html)** | **[技术支持](https://peazip.github.io/peazip-help.html)** | **[问题追踪](https://peazip.github.io/peazip-more.html)**
- **[截图](https://peazip.github.io/screenshots-peazip-1.html)**
- **[压缩基准测试](https://peazip.github.io/peazip-compression-benchmark.html)**
- **[捐赠](https://peazip.github.io/donations.html)**
- **[附加组件和插件（UNRAR5、UNACE 等）](https://peazip.github.io/peazip-add-ons.html)**

![GitHub 许可证](https://img.shields.io/github/license/peazip/PeaZip)
