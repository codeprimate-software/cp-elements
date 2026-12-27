/*
 * Copyright 2011-Present Author or Authors.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package org.cp.elements.lang;

import java.util.UUID;

/**
 * Abstract Data Type (ADT) modeling an {@literal identifier} uniquely identifying
 * a {@link Class} of {@link Object objects}.
 *
 * @author John Blum
 * @param <T> {@link Class type} of the {@link Identifier Identifier's} {@link Object value}.
 * @see FunctionalInterface
 * @see java.util.UUID
 * @since 3.0.0
 */
@FunctionalInterface
public interface Identifier<T> {

  /**
   * Factory method used to construct a new {@link Identifier} with a {@link UUID}.
   *
   * @return a new {@link UUID} as an {@link Identifier}.
   * @see UUID
   */
  static Identifier<UUID> uuid() {
    var uuid = UUID.randomUUID();
    return () -> uuid;
  }

  /**
   * Unique {@link T value} of this {@link Identifier}.
   *
   * @return the unique {@link T value} of this {@link Identifier}.
   */
  T value();

}
