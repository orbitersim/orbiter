target_sources(Orbiter PRIVATE
    Controller.cpp
    Graph.cpp
    GraphWizard.cpp
    GraphWizardIndicators.cpp
    Icon.cpp
    Joystick.cpp
    Node.cpp
    "Node/NodeCamera.cpp"
    "Node/NodeCustomActionGroup.cpp"
    "Node/NodeDLatch.cpp"
    "Node/NodeFilter.cpp"
    "Node/NodeHat2Buttons.cpp"
    "Node/NodeHUDCtl.cpp"
    "Node/NodeInvert.cpp"
    "Node/NodeJoystick.cpp"
    "Node/NodeKeyBinds.cpp"
    "Node/NodeLegacyControls.cpp"
    "Node/NodeModSelector.cpp"
    "Node/NodeRCSMode.cpp"
    "Node/NodeRCSPrograms.cpp"
    "Node/NodeSequence.cpp"
    "Node/NodeTimeAccel.cpp"
    Pin.cpp
)
target_include_directories(Orbiter PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}
)
