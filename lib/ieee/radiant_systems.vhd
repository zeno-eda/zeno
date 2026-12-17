package radiant_systems is
    subtype illuminance is real;
    subtype luminous_flux is real;
    nature radiant is illuminance across luminous_flux;
    terminal radiant_ref : radiant;
end package radiant_systems;
