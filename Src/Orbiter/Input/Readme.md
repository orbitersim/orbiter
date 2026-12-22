# Overview

This subdirectory contains the implementation of the controller input subsystem for Orbiter.

In order to give maximum freedom in controller configuration, the subsystem uses a graph of nodes to
route controller inputs to simulation actions.

NodeJoystick nodes provide signals from the controllers, "action" nodes consume signals and can call
Orbiter methods to provide the associated action.

Because lots of addons provide key bindings for performing actions, a KeyBinds node type exists to send key events.

Several signal types are supported :
- Axis : a value in [-1;1] representing the deflection of a controller stick, slider, trigger, etc. Note that triggers usually must be rescaled to
provide a signal in the [0;1] range since they return -1 when depressed and it's not always what you want.
- Hat : an enumeration of cardinal directions provided by a hat or DPad control
- Button : the state of a button

For buttons, they can either serve as state (e.g. full main thrust) or trigger an event (pause/unpause). To make things easier,
nodes can specify a ButtonPressed or ButtonReleased input pin type that provides the triggering behavior.

A number of other node types exist to support more advances behaviors (not exhaustive):
- filters, to conditionally block signals and allow the same control to be used in different contexts
- convertors, to convert e.g. a hat or stick direction to a button
- latches, to hold a signal at the last provided value
- decoder and sequence detectors, to detect button "chords"
- vesselclass, one button signal per known class, with the one for the current vessel signalled.

# Input controller

The input controller lives in Controller.cpp/.h.

It owns the graph and the Joystick objects. There is one Joystick object per detected controller.
Whenever a controller is detected or disappears, the input controller notifies the graph with
the AttachJoystick/DetachJoystick methods.

When a new joystick is attached, the graph will try to match an existing NodeJoystick to attach it to,
or will create a new NodeJoystick if it cannot find a suitable one.

Joystick detection, updates and graph evaluation occur each time the core calls InputController::GetJoystickCtrl() (i.e. each frame).

# The graph

There is only one graph instanciated, it owns its Nodes and the Nodes owns their Pins.
Nodes and Pins must have unique IDs, the current scheme is to have a global counter for node IDs, and a per node counter for pin IDs using
this formula : pinid = (nodeid << 16) + pinidgen++

It means there is a limit of 65535 nodes in the graph, and 65535 pins per node. It should not be an issue.

Nodes that provide actions are always instanciated.

When the graph is modified, a topological sort is performed (cf ControllerGraph::TopologicalSort()) to determine the correct order of evaluation for each node.

The graph is evaluated using the GetJoystickCtrl method. Because keyboard handling is still done in Orbiter.cpp, it does not
call Vessel::ApplyUserAttitudeControls directly but returns arrays representing the thrusters/airfoils controls.

The core then calls ApplyUserAttitudeControls() with the keyboard and controllers inputs.


## Serialization

The graph is serialized in JSON (see FromJSON/ToJSON methods).
To prepare in case of future internationalization support, nodes and pins have a stable name and a display name. The stable name is used whenever
a relationship must be established between elements, the display name can change between locales.

To limit code duplication between creating a node from scratch and instanciating one from a save, the creation is done in several steps :
- object creation (Node constructor)
- object initialisation (InitDefault/InitFromXXX/InitFromJSON)
- pin registration (RegisterPins)

When an object is created from scratch, the sequence is Node constructor -> InitDefault -> RegisterPins

When creating from JSON : Node constructor -> InitFromJSON -> RegisterPins

The AddInput/AddOuput methods called during RegisterPins behave differently if a JSON template has been provided.
This is necessary to ensure pin IDs are restored correctly without having to handle them directly in the NodeXXX implementations.

For specific cases where nodes can create pins dynamically (e.g. NodeFilter, NodeMode) the handling of the JSON template must be done
explicitly (cf NodeFilter::RegisterPins()).


## Editor

A graph editor is provided that uses [imgui-node-editor](https://github.com/thedmd/imgui-node-editor). It's registered as a custom function.
Nothing prevents the modification of the graph while the simulation is running.

Most complexity in Graph.cpp is from the graph editor.


# Wizard

The wizard provide a simpler way to create a controller mapping. It lives in GraphWizard.cpp/.h
It's accessible via an Orbiter "custom function".

It's divided in tabs and has two layers :
- a visual wizard that asks the user to perform basic controller movements to configure pitch/roll/yaw/thrusters and camera configuration
- a list of action mappings to configure more actions

The visual part creates actions in the action list and is quite complex (CreateGraphFromWizard())

The action list is serialized in the same JSON as the graph but in a separate part.
When applying the configuration, the action list is used to create a new graph.

## Action tab

The action tab has 4 sections :
- modifiers configuration
- custom modes
- action list
- key bindings list

### Modifiers

The user can configure up to 2 modifier buttons that can then be used as filters in the action list.

With 2 buttons, there can be up to 5 cases :
- no modifier pressed
- only mod1
- only mod2
- both pressed
- both pressed, taking into account which one was pressed first

It's possible to specify "Any" that works as a "Don't care" modifier.

NodeModSelector, NodeSequence and NodeFilter nodes are created in the graph to provide the behavior.

### Custom modes

The wizard maintains a list of user modifiable custom modes as a vector of strings.
They can be used as mode selectors in the action list and will generate a NodeMode node named "Custom modes" when applying the configuration.

During the simulation, a menu overlay is shown when selecting the mode. In order not to propagate signals when the
user uses controls to choose the mode, a latch and an inverter are instanciated to isolate the rest of the graph when the menu is open.

### Actions

An action links a controller button/axis to a simulation action.
It can be conditionned on a modifier, mode and vessel class.

Actions are listed in an ImGui table.
A "Hold" column is available to hold the value of the signal sent to the action node when the modifier is released.

To limit clutter, the vessel class is specified with a combo.

### Key bindings

Bindings for keys works the same as actions. They generate a NodeKeyBinds node in the graph.


# Custom actions

In order to allow addon developpers to provide actions for their vessels, several OAPI functions are provided :
- OAPIFUNC ACTIONGROUP_HANDLE oapiRegisterActionGroup(const char *stablename, const char *name, ActionDesc *actionDesc);
- OAPIFUNC void oapiUnregisterActionGroup(ACTIONGROUP_HANDLE);
- void VESSEL::SubscribeActionGroup(ACTIONGROUP_HANDLE, CbAction, void *context = NULL);
- void VESSEL::UnsubscribeActionGroup(ACTIONGROUP_HANDLE);

A module can register an action group when it loads, vessels then register to an action group when they are created.

For example, here is the registration in the HST module :

```
static ACTIONGROUP_HANDLE actiongroup = NULL;

#define ACTION_HATCH   1
#define ACTION_ARRAY   2
#define ACTION_ANTENNA 3

DLLCLBK void InitModule (HINSTANCE hModule)
{
    ActionDesc desc[] = {
        { "Toggle hatch",   ACTION_HATCH,   ACTION_INPUTTYPE_BUTTON, ACTION_EVENTTYPE_BUTTON_PRESSED },
        { "Toggle array",   ACTION_ARRAY,   ACTION_INPUTTYPE_BUTTON, ACTION_EVENTTYPE_BUTTON_PRESSED },
        { "Toggle antenna", ACTION_ANTENNA, ACTION_INPUTTYPE_BUTTON, ACTION_EVENTTYPE_BUTTON_PRESSED },
        { NULL, 0, 0, 0}
    };
    actiongroup = oapiRegisterActionGroup("HSTCtrl", "HST controls", desc);
}
```

And then at vessel creation/deletion :

```
void cbHstAction(Action *action, void *pdata)
{
    HST *self = (HST *)pdata;
    switch(action->id) {
        case ACTION_HATCH: self->RevertHatch(); break;
        case ACTION_ARRAY: self->RevertArray(); break;
        case ACTION_ANTENNA: self->RevertAntenna(); break;
    }
}

HST::HST (OBJHANDLE hObj, int fmodel) : VESSEL3 (hObj, fmodel)
{
    ant_proc = 0.0;
    ant_status = DOOR_CLOSED;
    hatch_proc = 0.0;
    hatch_status = DOOR_CLOSED;
    array_proc = 1.0;
    array_status = DOOR_OPEN;
    DefineAnimations ();

    SubscribeActionGroup(actiongroup, cbHstAction, this);
}

HST::~HST()
{
    UnsubscribeActionGroup(actiongroup);
}
```

This is inspired after the way it's done in NASSP's VESIM.


# TODO

- pin removing (replacing the dequeue with a list will probably be necessary)
- node deletion
- add save to/load from file in the graph editor, maybe also in the wizard
- probably replace the NodeTrait mechanism, there's too many special cases. It does not look suitable for that.
- Lua vessels support
- move keyboard support inhere (far future)
