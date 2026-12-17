package mechanical_systems is
    subtype displacement is real;
    subtype force_mag is real;
    nature translational is displacement across force_mag;
    terminal translational_ref : translational;
    subtype angle is real;
    subtype torque is real;
    nature rotational is angle across torque;
    terminal rotational_ref : rotational;
    terminal shaft_ref : rotational;
end package mechanical_systems;
