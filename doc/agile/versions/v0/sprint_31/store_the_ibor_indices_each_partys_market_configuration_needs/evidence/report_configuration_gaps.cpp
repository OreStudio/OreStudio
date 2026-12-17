// Usage: build against libores.ore.core with the compile flags of forwarding_curves.cpp,
// then run report_configuration_gaps <run package dir>. It assembles the package the
// way the run assembly does and prints each gap configuration_gaps reports.
#include "ores.ore.core/xml/forwarding_curves.hpp"
#include <filesystem>
#include <fstream>
#include <iostream>
#include <sstream>

int main(int argc, char** argv) {
    const std::filesystem::path in = std::filesystem::path(argv[1]) / "Input";
    ores::ore::xml::input_files files;
    for (const auto& e : std::filesystem::directory_iterator(in)) {
        std::ifstream f(e.path());
        std::stringstream ss;
        ss << f.rdbuf();
        files[e.path().filename().string()] = ss.str();
    }
    std::ifstream m(in / "market.txt");
    std::stringstream md;
    md << m.rdbuf();
    std::ifstream p(in / "portfolio.xml");
    std::stringstream pf;
    pf << p.rdbuf();
    const auto configured = ores::ore::xml::name_discounting_curves(
        ores::ore::xml::name_forwarding_curves(files, md.str(), pf.str()), md.str(), pf.str());
    const auto gaps = ores::ore::xml::configuration_gaps(configured);
    for (const auto& g : gaps)
        std::cout << "gap: " << g.object << " missing " << g.missing << "\n";
    std::cout << gaps.size() << " gaps\n";
}
