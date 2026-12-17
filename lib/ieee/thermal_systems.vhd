package thermal_systems is
    subtype temperature is real;
    subtype heat_flow is real;
    nature thermal is temperature across heat_flow;
    terminal thermal_ref : thermal;
end package thermal_systems;
